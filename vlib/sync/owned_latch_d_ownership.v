module sync

// OwnedLatch owns a countdown latch and releases its synchronization resources
// at scope exit. Join all workers that borrow it before the owner is dropped.
@[noinit]
pub struct OwnedLatch implements Drop {
mut:
	inner &Latch
}

// new_owned_latch creates a countdown latch managed by ownership mode.
// n must be nonnegative.
pub fn new_owned_latch(n int) OwnedLatch {
	return OwnedLatch{
		inner: new_latch(n)
	}
}

// get borrows the Latch for the lifetime of the owner.
pub fn (owner &'a OwnedLatch) get['a]() &'a Latch {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the condition variable, its mutex and the Latch allocation.
pub fn (mut owner OwnedLatch) drop() {
	if isnil(owner.inner) {
		return
	}
	dispose_cond(owner.inner.cond)
	dispose_mutex(owner.inner.mutex)
	// The owner holds the last reference to the heap object.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
