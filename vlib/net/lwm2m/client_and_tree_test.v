module lwm2m

import net
import net.coap
import sync
import time

fn literal_bytes(text string) []u8 {
	// Only borrow static literals. The encoders and assertions read these bytes.
	return unsafe { text.str.vbytes(text.len) }
}

// FakeRequest is one request the fake LwM2M server received.
struct FakeRequest {
	code           u8
	path           string
	queries        []string
	payload        []u8
	content_format ?u16
}

// FakeServer records the requests of the LwM2M client and answers them like a
// minimal LwM2M server: 2.01 Created with a Location-Path for Register, 2.04
// Changed for Update and 2.02 Deleted for Deregister.
struct FakeServer {
mut:
	mu       &sync.Mutex = unsafe { nil }
	requests []FakeRequest
}

fn (mut f FakeServer) record(request FakeRequest) {
	f.mu.lock()
	f.requests << request
	f.mu.unlock()
}

fn (f &FakeServer) requests_snapshot() []FakeRequest {
	f.mu.lock()
	defer {
		f.mu.unlock()
	}
	return f.requests.clone()
}

fn (f &FakeServer) request_count() int {
	f.mu.lock()
	defer {
		f.mu.unlock()
	}
	return f.requests.len
}

fn fake_handler(request coap.Message, _addr net.Addr, state &FakeServer) coap.Message {
	mut queries := []string{}
	for option in request.options {
		if option.number == coap.opt_uri_query {
			queries << option.value.bytestr()
		}
	}
	state.record(FakeRequest{
		code:           request.code
		path:           request.uri_path()
		queries:        queries
		payload:        request.payload.clone()
		content_format: request.content_format()
	})
	path := request.uri_path()
	if path == '/rd' && request.code == coap.code_post {
		mut reply := coap.response(coap.code_created, []u8{}, none)
		reply.options << coap.string_option(coap.opt_location_path, 'rd')
		reply.options << coap.string_option(coap.opt_location_path, '1')
		return reply
	}
	if path == '/rd/1' {
		if request.code == coap.code_post {
			return coap.response(coap.code_changed, []u8{}, none)
		}
		if request.code == coap.code_delete {
			return coap.response(coap.code_deleted, []u8{}, none)
		}
	}
	return coap.response(coap.code_not_found, []u8{}, none)
}

fn fake_serve(mut server coap.Server) {
	server.serve() or {}
}

// port_of returns the port of a bound server address.
fn port_of(addr net.Addr) int {
	return addr.str().all_after_last(':').int()
}

// TestEnv is a fake LwM2M server and a served client on loopback.
struct TestEnv {
mut:
	fake   &FakeServer  = unsafe { nil }
	server &coap.Server = unsafe { nil }
	client &Client      = unsafe { nil }
}

fn sample_test_tree() ObjectTree {
	return ObjectTree{
		objects: [
			Object{
				id:        1
				instances: [Instance{
					id: 0
				}]
			},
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
						]
					},
				]
			},
		]
	}
}

fn setup_env() !TestEnv {
	fake := &FakeServer{
		mu: sync.new_mutex()
	}
	handler := fn [fake] (request coap.Message, addr net.Addr) coap.Message {
		return fake_handler(request, addr, fake)
	}
	mut server := coap.new_server('127.0.0.1:0', handler, coap.ServerOptions{})!
	port := port_of(server.local_addr()!)
	spawn fake_serve(mut server)
	mut client := new_client(ClientOptions{
		server:   '127.0.0.1:${port}'
		endpoint: 'opencode-test'
		objects:  sample_test_tree()
		lifetime: 3600 * time.second
	})!
	client.serve()!
	return TestEnv{
		fake:   fake
		server: server
		client: client
	}
}

fn (mut env TestEnv) close() {
	env.client.stop()
	env.client.close() or {}
	env.server.stop()
}

// server_side returns a CoAP client towards the LwM2M client's serve port,
// playing the LwM2M server in the tests.
fn (mut env TestEnv) server_side() !&coap.Client {
	port := port_of(env.client.local_addr()!)
	return coap.new_client('127.0.0.1:${port}', coap.ClientOptions{
		timeout: time.second
	})
}

fn test_register_update_deregister() ! {
	mut env := setup_env()!
	defer {
		env.close()
	}
	env.client.register()!
	assert env.client.location() == '/rd/1'
	requests := env.fake.requests_snapshot()
	assert requests.len == 1
	registration := requests[0]
	assert registration.path == '/rd'
	assert registration.code == coap.code_post
	assert registration.payload == literal_bytes('</1/0>,</3/0>')
	assert (registration.content_format or { u16(0) }) == coap.format_application_link_format
	assert 'ep=opencode-test' in registration.queries
	assert 'lt=3600' in registration.queries
	assert 'lwm2m=1.1' in registration.queries
	assert 'b=U' in registration.queries
	env.client.update()!
	env.client.deregister()!
	after := env.fake.requests_snapshot()
	assert after.len == 3
	assert after[1].code == coap.code_post
	assert after[1].path == '/rd/1'
	assert after[2].code == coap.code_delete
	assert after[2].path == '/rd/1'
	assert env.client.location() == ''
}

fn test_read_write_execute_discover() ! {
	mut env := setup_env()!
	defer {
		env.close()
	}
	env.client.register()!
	executed := chan []u8{cap: 1}
	env.client.on_execute('/3/0/4', fn [executed] (args []u8) ! {
		executed <- args
	})!
	mut server_side := env.server_side()!
	defer {
		server_side.close() or {}
	}
	assert format_lwm2m_tlv == 11542
	for path in ['/3', '/3/0', '/3/0/1'] {
		rejected := server_side.put(path, literal_bytes('changed'), ?u16(50))!
		assert rejected.code == coap.code_unsupported_content_format
	}
	// READ an instance: TLV.
	read := server_side.get('/3/0')!
	assert read.code == coap.code_content
	assert (read.content_format() or { u16(0) }) == format_lwm2m_tlv
	entries := decode_tlv(read.payload)!
	assert entries.len == 4
	assert entries[0].id == 0
	assert entries[0].value == [u8(21)]
	// READ a resource: text/plain.
	read_single := server_side.get('/3/0/1')!
	assert read_single.code == coap.code_content
	assert read_single.payload.bytestr() == 'tcp'
	assert (read_single.content_format() or { u16(0) }) == coap.format_text_plain
	// READ a whole object: TLV with one Object Instance entry.
	read_object := server_side.get('/3')!
	assert read_object.code == coap.code_content
	object_entries := decode_tlv(read_object.payload)!
	assert object_entries.len == 1
	assert object_entries[0].typ == .object_instance
	// WRITE a resource as text.
	write := server_side.put('/3/0/0', literal_bytes('42'), ?u16(coap.format_text_plain))!
	assert write.code == coap.code_changed
	written := env.client.find('/3/0/0')!
	assert written is i64
	if written is i64 {
		assert written == 42
	}
	// WRITE an instance as TLV.
	instance_payload := encode_tlv([TlvEntry{
		typ:   .resource_with_value
		id:    0
		value: [u8(100)]
	}, TlvEntry{
		typ:   .resource_with_value
		id:    2
		value: [u8(0)]
	}])
	write_instance := server_side.put('/3/0', instance_payload, ?u16(format_lwm2m_tlv))!
	assert write_instance.code == coap.code_changed
	written_instance := env.client.find('/3/0/0')!
	if written_instance is i64 {
		assert written_instance == 100
	} else {
		assert false
	}
	written_bool := env.client.find('/3/0/2')!
	if written_bool is bool {
		assert !written_bool
	} else {
		assert false
	}
	// WRITE an object as TLV.
	object_payload := encode_tlv([TlvEntry{
		typ:      .object_instance
		id:       0
		children: [TlvEntry{
			typ:   .resource_with_value
			id:    0
			value: [u8(7)]
		}]
	}])
	write_object := server_side.put('/3', object_payload, ?u16(format_lwm2m_tlv))!
	assert write_object.code == coap.code_changed
	written_object := env.client.find('/3/0/0')!
	if written_object is i64 {
		assert written_object == 7
	} else {
		assert false
	}
	// EXECUTE the executable resource.
	execute := server_side.post('/3/0/4', literal_bytes('reboot'), none)!
	assert execute.code == coap.code_changed
	arguments := <-executed
	assert arguments.bytestr() == 'reboot'
	// EXECUTE a resource without a handler, and an unknown path.
	assert (server_side.post('/3/0/0', []u8{}, none)!).code == coap.code_method_not_allowed
	assert (server_side.post('/9/0/0', []u8{}, none)!).code == coap.code_not_found
	// DISCOVER the object.
	discover := server_side.get_with('/3', coap.RequestOptions{
		options: [coap.uint_option(coap.opt_accept, u32(coap.format_application_link_format))]
	})!
	assert discover.code == coap.code_content
	assert discover.payload.bytestr() == '</3>,</3/0>,</3/0/0>,</3/0/1>,</3/0/2>,</3/0/4>'
	// Unknown paths are 4.04.
	assert (server_side.get('/9/0/0')!).code == coap.code_not_found
}

fn test_observe_and_notify() ! {
	mut env := setup_env()!
	defer {
		env.close()
	}
	env.client.register()!
	mut observer := env.server_side()!
	defer {
		observer.close() or {}
	}
	notifications := chan string{cap: 4}
	mut handle := observer.observe('/3/0/0', fn [notifications] (msg coap.Message) {
		notifications <- msg.payload.bytestr()
	})!
	env.client.notify('/3/0/0')!
	select {
		first := <-notifications {
			assert first == '21'
		}
		2 * time.second {
			assert false, 'no notification received'
		}
	}
	env.client.set('/3/0/0', ResourceValue(i64(22)))!
	env.client.notify('/3/0/0')!
	select {
		second := <-notifications {
			assert second == '22'
		}
		2 * time.second {
			assert false, 'no second notification received'
		}
	}
	handle.cancel()!
}

fn client_create_fails(options ClientOptions) bool {
	_ := new_client(options) or { return true }
	return false
}

fn test_registration_requires_server() {
	assert client_create_fails(ClientOptions{
		endpoint: 'x'
	})
	assert client_create_fails(ClientOptions{
		server: '127.0.0.1:1'
	})
}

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

fn tlv_entry(typ TlvType, id u16, value []u8) TlvEntry {
	return TlvEntry{
		typ:   typ
		id:    id
		value: value
	}
}

fn decode_fails(data []u8) bool {
	_ := decode_tlv(data) or { return true }
	return false
}

fn integer_decode_fails(data []u8) bool {
	_ := i64_from_bytes(data) or { return true }
	return false
}

fn value_to_bytes_fails(value ResourceValue) bool {
	_ := value_to_bytes(value) or { return true }
	return false
}

fn value_from_bytes_fails(data []u8, hint ResourceValue) bool {
	_ := value_from_bytes(data, hint) or { return true }
	return false
}

fn value_to_text_fails(value ResourceValue) bool {
	_ := value_to_text(value) or { return true }
	return false
}

fn text_to_value_fails(text string, hint ResourceValue) bool {
	_ := text_to_value(text, hint) or { return true }
	return false
}

fn test_encode_resource_with_value_golden() {
	assert encode_tlv([tlv_entry(.resource_with_value, 0, [u8(1)])]) == [u8(0xC1), 0x00, 0x01]
}

fn test_encode_object_instance_golden() {
	instance := TlvEntry{
		typ:      .object_instance
		id:       0
		children: [tlv_entry(.resource_with_value, 0, [u8(1)])]
	}
	assert encode_tlv([instance]) == [u8(0x03), 0x00, 0xC1, 0x00, 0x01]
}

fn test_encode_16_bit_id_golden() {
	assert encode_tlv([tlv_entry(.resource_with_value, 0x0102, [u8(0xaa)])]) == [
		u8(0xE1),
		0x01,
		0x02,
		0xaa,
	]
}

fn test_encode_extended_length_golden() {
	// A length of 8 needs the one byte extension.
	assert encode_tlv([tlv_entry(.resource_with_value, 5, literal_bytes('abcdefgh'))]) == [
		u8(0xC8),
		0x05,
		0x08,
		`a`,
		`b`,
		`c`,
		`d`,
		`e`,
		`f`,
		`g`,
		`h`,
	]
}

fn test_encode_long_length() {
	value := []u8{len: 300, init: index}
	encoded := encode_tlv([tlv_entry(.resource_with_value, 1, value)])
	// Two length extension bytes, 300 = 0x012c, in bits 4-3 of the header.
	assert encoded[0] == 0xD0
	assert encoded[1] == 0x01
	assert encoded[2] == 0x01
	assert encoded[3] == 0x2c
	assert encoded.len == 4 + 300
	decoded := decode_tlv(encoded) or { panic(err) }
	assert decoded.len == 1
	assert decoded[0].value == value
}

fn test_encode_multiple_resource_golden() {
	multiple := TlvEntry{
		typ:      .multiple_resource
		id:       1
		children: [tlv_entry(.resource_instance, 0, [u8(1)]),
			tlv_entry(.resource_instance, 1, [u8(2)])]
	}
	assert encode_tlv([multiple]) == [u8(0x86), 0x01, 0x41, 0x00, 0x01, 0x41, 0x01, 0x02]
}

fn test_decode_golden() {
	decoded := decode_tlv([u8(0x03), 0x00, 0xC1, 0x00, 0x01]) or { panic(err) }
	assert decoded.len == 1
	assert decoded[0].typ == .object_instance
	assert decoded[0].id == 0
	assert decoded[0].children.len == 1
	assert decoded[0].children[0].typ == .resource_with_value
	assert decoded[0].children[0].id == 0
	assert decoded[0].children[0].value == [u8(1)]
}

fn test_decode_16_bit_id() {
	decoded := decode_tlv([u8(0xE1), 0x01, 0x02, 0xaa]) or { panic(err) }
	assert decoded[0].id == 0x0102
	assert decoded[0].value == [u8(0xaa)]
}

fn test_decode_extended_lengths() {
	// One length extension byte: length 8.
	mut one := [u8(0xC8), 0x01, 0x08]
	one << [u8(7)].repeat(8)
	assert (decode_tlv(one) or { panic(err) })[0].value.len == 8
	// Two length extension bytes: length 256.
	mut two := [u8(0xD0), 0x01, 0x01, 0x00]
	two << [u8(7)].repeat(256)
	assert (decode_tlv(two) or { panic(err) })[0].value.len == 256
	// Three length extension bytes: length 65536.
	mut three := [u8(0xD8), 0x01, 0x01, 0x00, 0x00]
	three << [u8(7)].repeat(65536)
	assert (decode_tlv(three) or { panic(err) })[0].value.len == 65536
}

fn test_roundtrip_nested() {
	entries := [
		TlvEntry{
			typ:      .object_instance
			id:       0
			children: [
				tlv_entry(.resource_with_value, 0, [u8(21)]),
				TlvEntry{
					typ:      .multiple_resource
					id:       6
					children: [tlv_entry(.resource_instance, 0, [u8(1)]),
						tlv_entry(.resource_instance, 1, [u8(5)])]
				},
				tlv_entry(.resource_with_value, 0x0102, literal_bytes('long value')),
			]
		},
	]
	encoded := encode_tlv(entries)
	decoded := decode_tlv(encoded) or { panic(err) }
	assert decoded.len == 1
	assert decoded[0].children.len == 3
	assert decoded[0].children[1].typ == .multiple_resource
	assert decoded[0].children[1].children.len == 2
	assert decoded[0].children[2].id == 0x0102
	// Re-encoding the decoded entries reproduces the payload byte for byte.
	assert encode_tlv(decoded) == encoded
}

fn test_decode_rejects_truncated() {
	// Object instance header promising three bytes with only two present.
	assert decode_fails([u8(0x03), 0x00, 0xC1, 0x00])
	// Missing the length extension byte.
	assert decode_fails([u8(0xC8), 0x01])
	// Missing the second length extension byte.
	assert decode_fails([u8(0xD0), 0x01, 0x01])
	// Missing the third length extension byte.
	assert decode_fails([u8(0xD8), 0x01, 0x01, 0x00])
	// Missing id.
	assert decode_fails([u8(0xC1)])
	// Missing value.
	assert decode_fails([u8(0xC1), 0x01])
	// A nested entry that is itself truncated.
	assert decode_fails([u8(0x02), 0x00, 0xC1])
}

fn test_decode_empty() {
	assert (decode_tlv([]u8{}) or { panic(err) }).len == 0
}

fn test_integer_bytes() {
	assert i64_bytes(0) == [u8(0)]
	assert i64_bytes(127) == [u8(0x7f)]
	assert i64_bytes(-1) == [u8(0xff)]
	assert i64_bytes(128) == [u8(0x00), 0x80]
	assert i64_bytes(-129) == [u8(0xff), 0x7f]
	assert i64_bytes(32768) == [u8(0x00), 0x00, 0x80, 0x00]
	assert i64_bytes(2147483648) == [u8(0x00), 0x00, 0x00, 0x00, 0x80, 0x00, 0x00, 0x00]
	values := [i64(0), 1, -1, 127, 128, -128, -129, 32767, 32768, -32769, 2147483647, 2147483648,
		-2147483649, 9223372036854775807, -9223372036854775808]
	for value in values {
		assert i64_from_bytes(i64_bytes(value)) or { panic(err) } == value
	}
	assert i64_from_bytes([u8(0xff), 0xff]) or { panic(err) } == -1
}

fn test_integer_rejects_bad_length() {
	assert integer_decode_fails([u8(1), 2, 3])
	assert integer_decode_fails([]u8{})
}

fn test_value_bytes_roundtrip() {
	values := [
		ResourceValue(true),
		ResourceValue(false),
		ResourceValue(i64(-42)),
		ResourceValue(f32(2.5)),
		ResourceValue(f64(1.0 / 3)),
		ResourceValue(ObjLink{
			object_id:   3
			instance_id: 1
		}),
		ResourceValue('hello'),
		ResourceValue(time.unix(1700000000)),
		ResourceValue([u8(0xde), 0xad, 0xbe, 0xef]),
	]
	for value in values {
		bytes := value_to_bytes(value) or { panic(err) }
		back := value_from_bytes(bytes, value) or { panic(err) }
		assert value_equal(back, value), '${value_type_name(value)} bytes roundtrip'
	}
}

fn test_value_bytes_golden() {
	assert value_to_bytes(ResourceValue(true)) or { panic(err) } == [u8(1)]
	assert value_to_bytes(ResourceValue(i64(1))) or { panic(err) } == [u8(1)]
	assert value_to_bytes(ResourceValue('abc')) or { panic(err) } == literal_bytes('abc')
	assert value_to_bytes(ResourceValue(ObjLink{
		object_id:   3
		instance_id: 0
	})) or { panic(err) } == [u8(0), 3, 0, 0]
	assert value_to_bytes(ResourceValue(time.unix(0x0102))) or { panic(err) } == [
		u8(1),
		2,
	]
}

fn test_value_from_bytes_rejects_bad_length() {
	assert value_from_bytes_fails([u8(1), 2], ResourceValue(f32(0)))
	assert value_from_bytes_fails([u8(1)], ResourceValue(f64(0)))
	assert value_from_bytes_fails([u8(1), 2], ResourceValue(ObjLink{}))
	assert value_from_bytes_fails([u8(1), 2], ResourceValue(bool(false)))
}

fn test_value_text_roundtrip() {
	values := [
		ResourceValue(true),
		ResourceValue(false),
		ResourceValue(i64(-42)),
		ResourceValue(f64(2.5)),
		ResourceValue(ObjLink{
			object_id:   3
			instance_id: 0
		}),
		ResourceValue('hello world'),
		ResourceValue(time.unix(1700000000)),
		ResourceValue([u8(0xde), 0xad, 0xbe, 0xef]),
	]
	for value in values {
		text := value_to_text(value) or { panic(err) }
		back := text_to_value(text, value) or { panic(err) }
		assert value_equal(back, value), '${value_type_name(value)} text roundtrip'
	}
}

fn test_value_text_golden() {
	assert value_to_text(ResourceValue(true)) or { panic(err) } == '1'
	assert value_to_text(ResourceValue(false)) or { panic(err) } == '0'
	assert value_to_text(ResourceValue(i64(42))) or { panic(err) } == '42'
	assert value_to_text(ResourceValue('tcp')) or { panic(err) } == 'tcp'
	assert value_to_text(ResourceValue(ObjLink{
		object_id:   3
		instance_id: 1
	})) or { panic(err) } == '3:1'
	assert value_to_text(ResourceValue(time.unix(100))) or { panic(err) } == '100'
}

fn test_value_text_rejects_bad_input() {
	assert text_to_value_fails('2', ResourceValue(true))
	assert text_to_value_fails('x', ResourceValue(i64(0)))
	assert text_to_value_fails('3', ResourceValue(ObjLink{}))
	assert text_to_value_fails('3:0:1', ResourceValue(ObjLink{}))
}

fn test_multiple_resource_has_no_single_value() {
	multiple := ResourceValue(MultiResource{
		instances: [ResourceInstance{
			id:    0
			value: ResourceValue(i64(1))
		}]
	})
	assert value_to_bytes_fails(multiple)
	assert value_to_text_fails(multiple)
	assert value_from_bytes_fails([u8(1)], multiple)
}

fn test_value_equal_and_type_name() {
	assert value_equal(ResourceValue(i64(1)), ResourceValue(i64(1)))
	assert !value_equal(ResourceValue(i64(1)), ResourceValue(i64(2)))
	assert !value_equal(ResourceValue(i64(1)), ResourceValue('1'))
	assert value_equal(ResourceValue(time.unix(5)), ResourceValue(time.unix(5)))
	assert !value_equal(ResourceValue(time.unix(5)), ResourceValue(time.unix(6)))
	assert value_equal(ResourceValue(MultiResource{
		instances: [ResourceInstance{
			id:    0
			value: ResourceValue(i64(1))
		}]
	}), ResourceValue(MultiResource{
		instances: [ResourceInstance{
			id:    0
			value: ResourceValue(i64(1))
		}]
	}))
	assert value_type_name(ResourceValue(i64(0))) == 'integer'
	assert value_type_name(ResourceValue([]u8{})) == 'opaque'
}
