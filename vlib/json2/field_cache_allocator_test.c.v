module json2

$if !prealloc && !vgc && !no_builtin_arena ? {
	import arena
}

struct AllocatorCacheMessage {
	id    int    @[json: 'identifier']
	label string @[json: 'quoted"name']
}

fn initialize_field_caches_in_scoped_allocator() {
	mut encoder := Encoder{}
	mut decoder := Decoder{}
	$if prealloc {
		outer := unsafe { prealloc_scope_begin() }
		inner := unsafe { prealloc_scope_begin() }
		defer {
			unsafe {
				prealloc_scope_end(inner)
				prealloc_scope_end(outer)
			}
		}
		encoded := unsafe { encoder.cached_field_infos[AllocatorCacheMessage]() }
		decoded := unsafe { decoder.cached_struct_field_infos[AllocatorCacheMessage]() }
		transient := encoder_field_info('original', [VAttribute{
			name:    'json'
			has_arg: true
			arg:     'renamed'
		}])
		assert unsafe { prealloc_scope_owns(inner, transient.key_name.str) }
		assert unsafe { prealloc_scope_owns(inner, transient.compact_key.str) }
		for scope in [outer, inner] {
			assert !unsafe { prealloc_scope_owns(scope, encoded) }
			assert !unsafe { prealloc_scope_owns(scope, encoded.field_infos.data) }
			assert !unsafe { prealloc_scope_owns(scope, decoded) }
			assert !unsafe { prealloc_scope_owns(scope, decoded.field_infos.data) }
			for field in encoded.field_infos {
				assert !unsafe { prealloc_scope_owns(scope, field.key_name.str) }
				assert !unsafe { prealloc_scope_owns(scope, field.compact_key.str) }
			}
			for field in decoded.field_infos {
				assert !unsafe { prealloc_scope_owns(scope, field.name.str) }
				assert !unsafe { prealloc_scope_owns(scope, field.json_name_ptr) }
			}
		}
	} $else $if !vgc && !no_builtin_arena ? {
		mut storage := arena.new(chunk_size: 4096)
		storage.push()
		defer {
			storage.pop()
			storage.free()
		}
		encoded := unsafe { encoder.cached_field_infos[AllocatorCacheMessage]() }
		decoded := unsafe { decoder.cached_struct_field_infos[AllocatorCacheMessage]() }
		transient := encoder_field_info('original', [VAttribute{
			name:    'json'
			has_arg: true
			arg:     'renamed'
		}])
		assert storage.owns(transient.key_name.str)
		assert storage.owns(transient.compact_key.str)
		assert !storage.owns(encoded)
		assert !storage.owns(encoded.field_infos.data)
		assert !storage.owns(decoded)
		assert !storage.owns(decoded.field_infos.data)
		for field in encoded.field_infos {
			assert !storage.owns(field.key_name.str)
			assert !storage.owns(field.compact_key.str)
		}
		for field in decoded.field_infos {
			assert !storage.owns(field.name.str)
			assert !storage.owns(field.json_name_ptr)
		}
	}
}

fn test_field_caches_outlive_the_initializing_allocator() ! {
	initialize_field_caches_in_scoped_allocator()
	// The process-wide metadata is reused after the initializing allocator is gone.
	value := AllocatorCacheMessage{ id: 7, label: 'ready' }
	json := '{"identifier":7,"quoted\\"name":"ready"}'
	assert encode(value) == json
	assert decode[AllocatorCacheMessage](json)! == value
}
