module sync

// OwnedStampedLock owns a stamped lock and releases its synchronization resources
// at scope exit. Join all workers that borrow it before the owner is dropped.
@[noinit]
pub struct OwnedStampedLock implements Drop {
mut:
	inner &StampedLock
}

// new_owned_stamped_lock creates a stamped lock managed by ownership mode.
// Release all read and write locks before dropping it.
pub fn new_owned_stamped_lock() OwnedStampedLock {
	return OwnedStampedLock{
		inner: new_stamped_lock()
	}
}

// get borrows the StampedLock for the lifetime of the owner.
pub fn (owner &'a OwnedStampedLock) get['a]() &'a StampedLock {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the condition variable, its mutex and the StampedLock allocation.
pub fn (mut owner OwnedStampedLock) drop() {
	if isnil(owner.inner) {
		return
	}
	dispose_cond(owner.inner.cond)
	dispose_mutex(owner.inner.mutex)
	// The owner holds the last reference to the heap object.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
