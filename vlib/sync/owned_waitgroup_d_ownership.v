module sync

// OwnedWaitGroup keeps a wait group at a stable address and releases it at scope exit
// in ownership mode. Finish all tasks and join all users before releasing it.
@[noinit]
pub struct OwnedWaitGroup implements Drop {
mut:
	inner &WaitGroup
}

// new_owned_waitgroup creates a scope-owned alternative to new_waitgroup.
pub fn new_owned_waitgroup() OwnedWaitGroup {
	return OwnedWaitGroup{
		inner: new_waitgroup()
	}
}

// get borrows the wait group for the lifetime of this owner. Do not reinitialize it.
pub fn (owner &'a OwnedWaitGroup) get['a]() &'a WaitGroup {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the wait group and its heap allocation.
pub fn (mut owner OwnedWaitGroup) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.destroy()
	// This wait group was allocated by new_waitgroup and has no remaining users.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}

// destroy releases the semaphore of an initialized wait group without freeing its storage.
// Call once after all users have finished, never on a borrowed OwnedWaitGroup.
pub fn (mut wg WaitGroup) destroy() {
	wg.sem.destroy()
}
