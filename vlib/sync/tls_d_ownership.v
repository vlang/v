module sync

// ThreadLocalStorage provides thread-local storage for values of type T.
// The owner must outlive all threads using the key.
// Callers retain ownership of memory addressed by stored pointers.
@[noinit]
struct ThreadLocalStorage[T] implements Drop {
mut:
	key    u64  // TLS key identifier. Note: While Linux uses unsigned int, Darwin requires unsigned long. u64 accommodates both.
	in_use bool // Allocation status flag
}

// drop releases the native key at scope exit unless destroy was called explicitly.
pub fn (mut t ThreadLocalStorage[T]) drop() {
	if t.in_use {
		t.destroy() or { panic(err) }
	}
}
