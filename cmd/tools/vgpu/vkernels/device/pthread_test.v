module device

fn test_pthread_field_storage() {
	for name, bytes in {
		'pthread_mutex_t':      64
		'pthread_rwlock_t':     200
		'pthread_cond_t':       48
		'pthread_condattr_t':   16
		'pthread_rwlockattr_t': 24
	} {
		field := pthread_field(name.bytes(), Token{0, u32(name.len), u32(Kind.name)})
		assert pthread_bytes(field) == bytes
		mut a := ArrayCode{ code: []u32{len: 32}, limit: 32 }
		emit_pthread_storage(mut a, field)
		assert a.err == 0
		assert a.relocs == 1
		assert a.code[0] == u32(0x52800000) | (u32(bytes) << 5)
		assert a.code[1] == call_malloc
		assert a.pc == 4 + bytes / 8
		for i in 0 .. bytes / 8 {
			assert a.code[i + 4] == u32(0xf900001f) | (u32(i) << 10)
		}
	}
	assert pthread_bytes(0) == 0
}

fn test_pthread_argument_positions() {
	name := 'pthread_cond_timedwait'
	t := Token{0, u32(name.len), u32(Kind.name)}
	assert pthread_parameter(name.bytes(), t, 0) == cond_field
	assert pthread_parameter(name.bytes(), t, 1) == mutex_field
	assert pthread_parameter(name.bytes(), t, 2) == 0
	assert pthread_field(name.bytes(), t) == 0
}
