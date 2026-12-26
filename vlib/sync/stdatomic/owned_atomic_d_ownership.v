module stdatomic

// OwnedAtomic keeps an atomic value at a stable address and releases it at
// scope exit in ownership mode. Join all users before releasing it.
@[noinit]
pub struct OwnedAtomic[T] implements Drop {
mut:
	inner &AtomicVal[T]
}

// new_owned_atomic creates a scope-owned alternative to new_atomic.
// A voidptr payload remains the caller's responsibility.
pub fn new_owned_atomic[T](value T) OwnedAtomic[T] {
	return OwnedAtomic[T]{
		inner: new_atomic(value)
	}
}

// get borrows the atomic value for the lifetime of this owner.
pub fn (owner &'a OwnedAtomic[T]) get['a]() &'a AtomicVal[T] {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the atomic cell without following any pointer stored in it.
pub fn (mut owner OwnedAtomic[T]) drop() {
	if isnil(owner.inner) {
		return
	}
	// Only the heap cell was allocated by new_atomic.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
