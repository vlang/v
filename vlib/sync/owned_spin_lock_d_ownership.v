module sync

// OwnedSpinLock keeps a spin lock at a stable address and releases it at scope exit
// in ownership mode. Unlock it and join all users before releasing it.
@[noinit]
pub struct OwnedSpinLock implements Drop {
mut:
	inner &SpinLock
}

// new_owned_spin_lock creates a scope-owned alternative to new_spin_lock.
pub fn new_owned_spin_lock() OwnedSpinLock {
	return OwnedSpinLock{
		inner: new_spin_lock()
	}
}

// get borrows the spin lock for the lifetime of this owner. Do not destroy it manually.
pub fn (owner &'a OwnedSpinLock) get['a]() &'a SpinLock {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the spin lock and its heap allocation.
pub fn (mut owner OwnedSpinLock) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.destroy()
	// This spin lock was allocated by new_spin_lock and has no remaining users.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
