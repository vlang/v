module sync

// OwnedOnce keeps a once guard at a stable address and releases it at scope exit
// in ownership mode. Finish all calls and join all users before releasing it.
@[noinit]
pub struct OwnedOnce implements Drop {
mut:
	inner &Once
}

// new_owned_once creates a scope-owned alternative to new_once.
pub fn new_owned_once() OwnedOnce {
	return OwnedOnce{
		inner: new_once()
	}
}

// get borrows the once guard for the lifetime of this owner.
pub fn (owner &'a OwnedOnce) get['a]() &'a Once {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the once guard and its heap allocation.
pub fn (mut owner OwnedOnce) drop() {
	if isnil(owner.inner) {
		return
	}
	owner.inner.m.destroy()
	// This once guard was allocated by new_once and has no remaining users.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
