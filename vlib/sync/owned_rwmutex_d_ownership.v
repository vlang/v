module sync

// OwnedRwMutex keeps a read/write mutex at a stable address and releases it at scope exit
// in ownership mode. Release all locks and join all users before releasing it.
@[noinit]
pub struct OwnedRwMutex implements Drop {
mut:
	inner &RwMutex
}

// new_owned_rwmutex creates a scope-owned alternative to new_rwmutex.
pub fn new_owned_rwmutex() OwnedRwMutex {
	return OwnedRwMutex{
		inner: new_rwmutex()
	}
}

// get borrows the read/write mutex for the lifetime of this owner. Do not destroy it manually.
pub fn (owner &'a OwnedRwMutex) get['a]() &'a RwMutex {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the read/write mutex and its heap allocation.
pub fn (mut owner OwnedRwMutex) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.destroy()
	// This read/write mutex was allocated by new_rwmutex and has no remaining users.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
