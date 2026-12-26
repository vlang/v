module sync

// OwnedCond releases a condition variable at scope exit in ownership mode.
// The caller retains the associated mutex and must join all waiters first.
@[noinit]
pub struct OwnedCond['m] implements Drop {
mut:
	inner &Cond
}

// new_owned_cond creates a scope-owned condition variable borrowing m.
pub fn new_owned_cond['m](m &'m Mutex) OwnedCond['m] {
	return OwnedCond['m]{
		inner: new_cond(m)
	}
}

// get borrows the condition variable for the lifetime of this owner.
pub fn (owner &'a OwnedCond['m]) get['a, 'm]() &'a Cond {
	assert !isnil(owner.inner)
	return owner.inner
}

fn dispose_cond(c &Cond) {
	c.inner_mutex.destroy()
	// No waiters remain. The associated external mutex belongs to the caller.
	unsafe {
		c.waiters.free()
		free(c)
	}
}

// drop releases the condition variable's internal lock, waiter storage and allocation.
pub fn (mut owner OwnedCond['m]) drop['m]() {
	if isnil(owner.inner) {
		return
	}
	dispose_cond(owner.inner)
	owner.inner = unsafe { nil }
}
