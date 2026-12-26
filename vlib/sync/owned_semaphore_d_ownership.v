module sync

// OwnedSemaphore keeps a semaphore at a stable address and releases it at scope exit
// in ownership mode. Join all waiters and posters before releasing it.
@[noinit]
pub struct OwnedSemaphore implements Drop {
mut:
	inner &Semaphore
}

// new_owned_semaphore creates a scope-owned alternative to new_semaphore.
pub fn new_owned_semaphore() OwnedSemaphore {
	return OwnedSemaphore{
		inner: new_semaphore()
	}
}

// get borrows the semaphore for the lifetime of this owner. Do not destroy it manually.
pub fn (owner &'a OwnedSemaphore) get['a]() &'a Semaphore {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the semaphore and its heap allocation.
pub fn (mut owner OwnedSemaphore) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.destroy()
	// This semaphore was allocated by new_semaphore and has no remaining users.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
