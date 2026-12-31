module device

// Opaque Darwin records occupy a single V field slot holding an address.
// Keep their tags distinct from scalar types and from one another.
const mutex_field = u32(256)
const rwlock_field = u32(257)
const cond_field = u32(258)
const condattr_field = u32(259)
const rwlockattr_field = u32(260)

fn pthread_field(src []u8, name Token) u32 {
	if spelling(src, name, 'pthread_mutex_t') { return mutex_field }
	if spelling(src, name, 'pthread_rwlock_t') { return rwlock_field }
	if spelling(src, name, 'pthread_cond_t') { return cond_field }
	if spelling(src, name, 'pthread_condattr_t') { return condattr_field }
	if spelling(src, name, 'pthread_rwlockattr_t') { return rwlockattr_field }
	return 0
}

// sizeof on Darwin arm64. The state is private to libSystem.
fn pthread_bytes(field u32) u32 {
	if field == mutex_field { return 64 }
	if field == rwlock_field { return 200 }
	if field == cond_field { return 48 }
	if field == condattr_field { return 16 }
	if field == rwlockattr_field { return 24 }
	return 0
}

// sync declares pthread parameters as voidptr. Check the operation and
// argument position before borrowing a field through that erased type.
@[noinline]
fn pthread_parameter(src []u8, name Token, arg u32) u32 {
	if arg == 1 {
		if spelling(src, name, 'pthread_rwlock_init') { return rwlockattr_field }
		if spelling(src, name, 'pthread_cond_init') { return condattr_field }
		if spelling(src, name, 'pthread_cond_wait')
			|| spelling(src, name, 'pthread_cond_timedwait') {
			return mutex_field
		}
	}
	if arg != 0 { return 0 }
	if spelling(src, name, 'pthread_mutex_init') || spelling(src, name, 'pthread_mutex_lock')
		|| spelling(src, name, 'pthread_mutex_trylock') || spelling(src, name, 'pthread_mutex_unlock')
		|| spelling(src, name, 'pthread_mutex_destroy') {
		return mutex_field
	}
	if spelling(src, name, 'pthread_rwlock_init') || spelling(src, name, 'pthread_rwlock_rdlock')
		|| spelling(src, name, 'pthread_rwlock_wrlock') || spelling(src, name, 'pthread_rwlock_tryrdlock')
		|| spelling(src, name, 'pthread_rwlock_trywrlock') || spelling(src, name, 'pthread_rwlock_unlock')
		|| spelling(src, name, 'pthread_rwlock_destroy') {
		return rwlock_field
	}
	if spelling(src, name, 'pthread_cond_init') || spelling(src, name, 'pthread_cond_signal')
		|| spelling(src, name, 'pthread_cond_broadcast') || spelling(src, name, 'pthread_cond_wait')
		|| spelling(src, name, 'pthread_cond_timedwait') || spelling(src, name, 'pthread_cond_destroy') {
		return cond_field
	}
	if spelling(src, name, 'pthread_condattr_init') || spelling(src, name, 'pthread_condattr_setpshared')
		|| spelling(src, name, 'pthread_condattr_destroy') {
		return condattr_field
	}
	if spelling(src, name, 'pthread_rwlockattr_init') || spelling(src, name, 'pthread_rwlockattr_destroy')
		|| spelling(src, name, 'pthread_rwlockattr_setkind_np') {
		return rwlockattr_field
	}
	return 0
}

// Each constructor allocates fresh storage. The explicit pthread_*_init
// call in V initializes it, including any caller-selected attributes.
fn emit_pthread_storage(mut a ArrayCode, field u32) {
	size := pthread_bytes(field)
	array_alloc(mut a, size)
	put(mut a, 0xb5000040) // cbnz x0, allocated
	put(mut a, 0xd4200020) // brk #1
	mut offset := u32(0)
	for offset < size {
		put(mut a, 0xf900001f | (offset << 7)) // str xzr, [x0, #offset]
		offset += 8
	}
}
