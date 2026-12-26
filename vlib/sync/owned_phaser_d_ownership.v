module sync

// OwnedPhaser owns a reusable phaser and releases its synchronization resources
// at scope exit. Join all workers that borrow it before the owner is dropped.
@[noinit]
pub struct OwnedPhaser implements Drop {
mut:
	inner &Phaser
}

// new_owned_phaser creates a reusable phaser managed by ownership mode.
// The phaser starts with no parties.
pub fn new_owned_phaser() OwnedPhaser {
	return OwnedPhaser{
		inner: new_phaser()
	}
}

// get borrows the Phaser for the lifetime of the owner.
pub fn (owner &'a OwnedPhaser) get['a]() &'a Phaser {
	assert !isnil(owner.inner)
	return owner.inner
}

// drop releases the condition variable, its mutex and the Phaser allocation.
pub fn (mut owner OwnedPhaser) drop() {
	if isnil(owner.inner) {
		return
	}
	dispose_cond(owner.inner.cond)
	dispose_mutex(owner.inner.mutex)
	// The owner holds the last reference to the heap object.
	unsafe { free(owner.inner) }
	owner.inner = unsafe { nil }
}
