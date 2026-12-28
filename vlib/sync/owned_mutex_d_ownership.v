module sync

// OwnedMutex keeps a mutex at a stable address and releases it at scope exit
// in ownership mode. Unlock the mutex and join all users before releasing it.
@[noinit]
pub struct OwnedMutex implements Drop {
mut:
	inner &Mutex
}

// new_owned_mutex creates a scope-owned alternative to new_mutex.
pub fn new_owned_mutex() OwnedMutex {
	return OwnedMutex{
		inner: new_mutex()
	}
}

// get borrows the mutex for the lifetime of this owner. Do not destroy it manually.
pub fn (owner &'a OwnedMutex) get['a]() &'a Mutex {
	assert !isnil(owner.inner)
	return owner.inner
}

fn dispose_mutex(m &Mutex) {
	m.destroy()
	// This mutex was allocated by new_mutex and has no remaining users.
	unsafe { free(m) }
}

// drop destroys the native mutex and releases its heap allocation.
pub fn (mut owner OwnedMutex) drop() {
	if isnil(owner.inner) {
		return
	}
	dispose_mutex(owner.inner)
	owner.inner = unsafe { nil }
}
