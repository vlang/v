module sync

// OwnedBarrier owns a reusable barrier and releases its synchronization resources
// at scope exit. Join all workers that borrow it before the owner is dropped.
@[noinit]
pub struct OwnedBarrier implements Drop {
mut:
	inner &Barrier
}

// new_owned_barrier creates a reusable barrier managed by ownership mode.
// n must be positive.
pub fn new_owned_barrier(n int) OwnedBarrier {
	return OwnedBarrier{
		inner: new_barrier(n)
	}
}

// get borrows the Barrier for the lifetime of the owner.
pub fn (owner &'a OwnedBarrier) get['a]() &'a Barrier {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the condition variable, its mutex and the Barrier allocation.
pub fn (mut owner OwnedBarrier) drop() {
	if isnil(owner.inner) {
		return
	}
	dispose_cond(owner.inner.cond)
	dispose_mutex(owner.inner.mutex)
	// The owner holds the last reference to the heap object.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
