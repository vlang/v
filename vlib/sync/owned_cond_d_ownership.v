module sync

// OwnedCond releases a condition variable and its associated mutex at scope
// exit in ownership mode. Unlock the mutex and join all waiters first.
@[noinit]
pub struct OwnedCond implements Drop {
mut:
	inner &Cond
}

// new_owned_cond creates a condition variable with a dedicated mutex.
// Use owner.mutex() to guard the condition checked around owner.get().wait().
pub fn new_owned_cond() OwnedCond {
	return OwnedCond{
		inner: new_cond(new_mutex())
	}
}

// get borrows the condition variable for the lifetime of this owner.
pub fn (owner &'a OwnedCond) get['a]() &'a Cond {
	assert !isnil(owner.inner)
	return owner.inner
}

// mutex borrows the associated mutex. Do not destroy it manually.
pub fn (owner &'a OwnedCond) mutex['a]() &'a Mutex {
	assert !isnil(owner.inner)
	return owner.inner.mutex
}

fn dispose_cond(c &Cond) {
	c.inner_mutex.destroy()
	// No waiters remain. The owner releases the associated mutex separately.
	unsafe {
		c.waiters.free()
		free(c)
	}
}

// drop releases both locks, the waiter storage and the condition variable.
pub fn (mut owner OwnedCond) drop() {
	if isnil(owner.inner) {
		return
	}
	m := owner.inner.mutex
	dispose_cond(owner.inner)
	dispose_mutex(m)
	owner.inner = unsafe { nil }
}
