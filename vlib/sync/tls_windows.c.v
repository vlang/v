module sync

// Windows TLS API functions (via C interface)
fn C.TlsAlloc() u32
fn C.TlsSetValue(key u32, voidptr) bool
fn C.TlsGetValue(key u32) voidptr
fn C.TlsFree(key u32) bool

// new_tls creates a TLS key initialized with the given value. In ownership
// mode the key is released at scope exit. Otherwise call destroy explicitly.
// Join all workers before releasing the key.
pub fn new_tls[T](value T) !ThreadLocalStorage[T] {
	$if T !in [i8, i16, i32, i64, u8, u16, u32, u64, int, uint, f32, f64, rune, isize, voidptr, $pointer] {
		return error('new_tls: invalid type ${T.name}')
	}

	initial := convert_t_to_voidptr(value)!
	key := C.TlsAlloc()
	// Validate key allocation
	if key != C.TLS_OUT_OF_INDEXES {
		// Initialize storage and verify success
		if C.TlsSetValue(key, initial) {
			return ThreadLocalStorage[T]{
				key:    key
				in_use: true
			}
		} else {
			C.TlsFree(key)
			return error('new_tls: Failed to initialize TLS value: ${value}')
		}
	}
	// Handle allocation failure
	return error('new_tls: Failed to allocate TLS index')
}

// set updates the `value` in TLS storage.
@[inline]
pub fn (mut t ThreadLocalStorage[T]) set(value T) ! {
	if t.in_use {
		if !C.TlsSetValue(t.key, convert_t_to_voidptr(value)!) {
			return error('set: Failed to update TLS value: ${value}')
		}
	} else {
		return error('set: TLS storage is already destroyed')
	}
}

// get retrieves the current value from TLS storage.
@[inline]
pub fn (mut t ThreadLocalStorage[T]) get() !T {
	if t.in_use {
		return convert_voidptr_to_t[T](C.TlsGetValue(t.key))
	}
	return error('get: TLS storage is already destroyed')
}

// destroy releases the TLS key early. Outside ownership mode, callers must
// invoke destroy explicitly. All workers using the key must have finished.
@[inline]
pub fn (mut t ThreadLocalStorage[T]) destroy() ! {
	if !t.in_use {
		return error('destroy: TLS storage is already destroyed')
	}
	if C.TlsFree(t.key) {
		t.in_use = false
	} else {
		return error('destroy: Failed to release TLS resources')
	}
}
