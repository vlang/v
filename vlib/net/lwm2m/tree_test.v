module lwm2m

import time

fn sample_tree() ObjectTree {
	return ObjectTree{
		objects: [
			Object{
				id:        3
				instances: [
					Instance{
						id:        0
						resources: [
							Resource{
								id:    0
								value: ResourceValue(i64(21))
							},
							Resource{
								id:    1
								value: ResourceValue('tcp')
							},
							Resource{
								id:    2
								value: ResourceValue(true)
							},
							Resource{
								id:    4
								value: ResourceValue([]u8{})
							},
							Resource{
								id:    6
								value: ResourceValue(MultiResource{
									instances: [
										ResourceInstance{
											id:    0
											value: ResourceValue(i64(1))
										},
										ResourceInstance{
											id:    1
											value: ResourceValue(i64(5))
										},
									]
								})
							},
						]
					},
					Instance{
						id:        1
						resources: [
							Resource{
								id:    0
								value: ResourceValue(i64(-5))
							},
						]
					},
				]
			},
		]
	}
}

fn find_error(t &ObjectTree, path string) string {
	_ := t.find(path) or { return err.msg() }
	return ''
}

fn set_error(mut t ObjectTree, path string, value ResourceValue) string {
	t.set(path, value) or { return err.msg() }
	return ''
}

fn test_find_values() {
	tree := sample_tree()
	assert value_equal(tree.find('/3/0/0')!, ResourceValue(i64(21)))
	assert value_equal(tree.find('/3/0/1')!, ResourceValue('tcp'))
	assert value_equal(tree.find('/3/0/2')!, ResourceValue(true))
	assert value_equal(tree.find('/3/1/0')!, ResourceValue(i64(-5)))
	assert value_equal(tree.find('/3/0/6')!, ResourceValue(MultiResource{
		instances: [
			ResourceInstance{
				id:    0
				value: ResourceValue(i64(1))
			},
			ResourceInstance{
				id:    1
				value: ResourceValue(i64(5))
			},
		]
	}))
}

fn test_find_errors() {
	tree := sample_tree()
	assert find_error(tree, '/9/0/0') == err_object_not_found.msg()
	assert find_error(tree, '/3/9/0') == err_instance_not_found.msg()
	assert find_error(tree, '/3/0/9') == err_resource_not_found.msg()
	assert find_error(tree, '3/0/0') == err_bad_path.msg()
	assert find_error(tree, '/3/0') == err_bad_path.msg()
	assert find_error(tree, '/3') == err_bad_path.msg()
	assert find_error(tree, '/3/a/0') == err_bad_path.msg()
	assert find_error(tree, '/3/0/0/1') == err_bad_path.msg()
	assert find_error(tree, '/3/65536/0') == err_bad_path.msg()
	assert find_error(tree, '//3/0/0') == err_bad_path.msg()
	assert find_error(tree, '') == err_bad_path.msg()
}

fn test_set_and_errors() {
	mut tree := sample_tree()
	tree.set('/3/0/0', ResourceValue(i64(42)))!
	assert value_equal(tree.find('/3/0/0')!, ResourceValue(i64(42)))
	tree.set('/3/0/1', ResourceValue('udp'))!
	assert value_equal(tree.find('/3/0/1')!, ResourceValue('udp'))
	assert set_error(mut tree, '/3/0/0', ResourceValue('text')) == err_type_mismatch.msg()
	assert set_error(mut tree, '/9/0/0', ResourceValue(i64(1))) == err_object_not_found.msg()
	assert set_error(mut tree, '/3/9/0', ResourceValue(i64(1))) == err_instance_not_found.msg()
	assert set_error(mut tree, '/3/0/9', ResourceValue(i64(1))) == err_resource_not_found.msg()
	assert set_error(mut tree, '/3/0', ResourceValue(i64(1))) == err_bad_path.msg()
}

fn test_has() {
	tree := sample_tree()
	assert tree.has('/3')
	assert tree.has('/3/0')
	assert tree.has('/3/0/0')
	assert tree.has('/3/1/0')
	assert !tree.has('/3/2')
	assert !tree.has('/3/0/9')
	assert !tree.has('/9')
	assert !tree.has('nonsense')
}

fn test_instance_tlv_roundtrip() {
	original := sample_tree()
	data := original.to_tlv('/3/0') or { panic(err) }
	mut target := sample_tree()
	target.set('/3/0/0', ResourceValue(i64(0)))!
	target.set('/3/0/1', ResourceValue('xxx'))!
	target.set('/3/0/2', ResourceValue(false))!
	target.apply_tlv('/3/0', data) or { panic(err) }
	for path in ['/3/0/0', '/3/0/1', '/3/0/2', '/3/0/6'] {
		assert value_equal(original.find(path) or { panic(err) }, target.find(path) or {
			panic(err)
		}), path
	}
}

fn test_object_tlv_roundtrip() {
	original := sample_tree()
	data := original.to_tlv('/3') or { panic(err) }
	mut target := sample_tree()
	target.set('/3/0/0', ResourceValue(i64(0)))!
	target.set('/3/1/0', ResourceValue(i64(0)))!
	target.apply_tlv('/3', data) or { panic(err) }
	for path in ['/3/0/0', '/3/0/1', '/3/0/2', '/3/0/6', '/3/1/0'] {
		assert value_equal(original.find(path) or { panic(err) }, target.find(path) or {
			panic(err)
		}), path
	}
}

fn test_multiple_resource_tlv() {
	tree := sample_tree()
	data := tree.to_tlv('/3/0/6') or { panic(err) }
	entries := decode_tlv(data) or { panic(err) }
	assert entries.len == 1
	assert entries[0].typ == .multiple_resource
	assert entries[0].id == 6
	assert entries[0].children.len == 2
	assert entries[0].children[1].id == 1
	assert entries[0].children[1].value == [u8(5)]
}

fn apply_tlv_fails(mut tree ObjectTree, path string, data []u8) bool {
	tree.apply_tlv(path, data) or { return true }
	return false
}

fn test_apply_tlv_errors() {
	mut tree := sample_tree()
	// A resource instance cannot appear at the top level of an instance write.
	bad_type := encode_tlv([TlvEntry{
		typ:   .resource_instance
		id:    0
		value: [u8(1)]
	}])
	assert apply_tlv_fails(mut tree, '/3/0', bad_type)
	// The object instance does not exist.
	unknown_instance := encode_tlv([TlvEntry{
		typ:      .object_instance
		id:       9
		children: [TlvEntry{
			typ:   .resource_with_value
			id:    0
			value: [u8(1)]
		}]
	}])
	assert apply_tlv_fails(mut tree, '/3', unknown_instance)
	// The resource does not exist.
	unknown_resource := encode_tlv([TlvEntry{
		typ:   .resource_with_value
		id:    99
		value: [u8(1)]
	}])
	assert apply_tlv_fails(mut tree, '/3/0', unknown_resource)
}

fn has_executable(t &ObjectTree, path string) bool {
	_, ok := t.executable(path)
	return ok
}

fn test_execute_handlers() {
	mut tree := sample_tree()
	executed := chan []u8{cap: 1}
	tree.on_execute('/3/0/4', fn [executed] (args []u8) ! {
		executed <- args
	})!
	assert has_executable(tree, '/3/0/4')
	assert !has_executable(tree, '/3/0/0')
	handler, _ := tree.executable('/3/0/4')
	handler('go'.bytes())!
	received := <-executed
	assert received.bytestr() == 'go'
}

fn test_on_execute_requires_resource() {
	mut tree := sample_tree()
	assert on_execute_fails(mut tree, '/3/0/99')
	assert on_execute_fails(mut tree, '/3/0')
	assert on_execute_fails(mut tree, 'bad')
}

fn on_execute_fails(mut tree ObjectTree, path string) bool {
	tree.on_execute(path, fn (args []u8) ! {}) or { return true }
	return false
}

fn test_time_value_in_tree() {
	mut tree := ObjectTree{
		objects: [
			Object{
				id:        3
				instances: [
					Instance{
						id:        0
						resources: [Resource{
							id:    13
							value: ResourceValue(time.unix(1700000000))
						}]
					},
				]
			},
		]
	}
	data := tree.to_tlv('/3/0') or { panic(err) }
	entries := decode_tlv(data) or { panic(err) }
	assert entries.len == 1
	// Time is an integer in TLV.
	assert i64_from_bytes(entries[0].value) or { panic(err) } == 1700000000
	tree.set('/3/0/13', ResourceValue(time.unix(1700000001)))!
	assert value_equal(tree.find('/3/0/13')!, ResourceValue(time.unix(1700000001)))
}

fn test_resource_write_requires_matching_id() {
	mut tree := sample_tree()
	mut source := sample_tree()
	source.set('/3/0/1', ResourceValue('udp'))!
	data := source.to_tlv('/3/0/1')!
	assert apply_tlv_fails(mut tree, '/3/0/0', data)
	assert tree.find('/3/0/1')! as string == 'tcp'
	tree.apply_tlv('/3/0/1', data)!
	assert tree.find('/3/0/1')! as string == 'udp'
}

fn test_failed_instance_write_preserves_earlier_resources() {
	mut tree := sample_tree()
	data := encode_tlv([TlvEntry{
		typ:   .resource_with_value
		id:    0
		value: [u8(23)]
	}, TlvEntry{
		typ:   .resource_with_value
		id:    99
		value: [u8(1)]
	}])
	assert apply_tlv_fails(mut tree, '/3/0', data)
	assert value_equal(tree.find('/3/0/0')!, ResourceValue(i64(21)))
}

fn test_failed_object_write_preserves_earlier_instances() {
	mut tree := sample_tree()
	data := encode_tlv([TlvEntry{
		typ:      .object_instance
		id:       0
		children: [TlvEntry{
			typ:   .resource_with_value
			id:    0
			value: [u8(23)]
		}]
	}, TlvEntry{
		typ: .object_instance
		id:  99
	}])
	assert apply_tlv_fails(mut tree, '/3', data)
	assert value_equal(tree.find('/3/0/0')!, ResourceValue(i64(21)))
}
