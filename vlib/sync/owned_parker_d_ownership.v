module sync

// OwnedParker keeps a Parker at a stable address until scope exit.
// Join all users before releasing it.
// The allocation stays fixed when moved. Concurrent borrowers use Parker's mutex.
@[noinit; send; sync]
pub struct OwnedParker implements Drop {
mut:
	inner &Parker
}

// new_owned_parker creates a scope-owned alternative to new_parker.
pub fn new_owned_parker() OwnedParker {
	return OwnedParker{ inner: new_parker() }
}

// get borrows the Parker for the lifetime of the owner.
pub fn (owner &'a OwnedParker) get['a]() &'a Parker {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the Parker and its synchronization resources.
@[manualfree]
pub fn (mut owner OwnedParker) drop() {
	if isnil(owner.inner) { return }
	assert owner.inner.waiters.len == 0
	dispose_mutex(owner.inner.mutex)
	// After joining, free both registries without autofree allocating replacements.
	unsafe {
		owner.inner.permits.free()
		owner.inner.waiters.free()
	}
	// Only this owner retains the heap allocation after all users have joined.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}

$if test {
	// has_waiter_for_test checks registration without racing the worker.
	pub fn (mut p Parker) has_waiter_for_test(tid u64) bool {
		p.mutex.lock()
		defer { p.mutex.unlock() }
		return tid in p.waiters
	}
}
