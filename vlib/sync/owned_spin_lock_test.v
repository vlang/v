// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_spin_lock_scope() {
	for _ in 0 .. 10 {
		owner := sync.new_owned_spin_lock()
		spin := owner.get()
		assert voidptr(spin) == voidptr(owner.get())
		spin.lock()
		assert !spin.try_lock()
		spin.unlock()
	}
}

fn test_owned_spin_lock_early_release() {
	mut owner := sync.new_owned_spin_lock()
	owner.drop()
	owner.drop()
}
