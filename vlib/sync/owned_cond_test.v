// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_cond_scope() {
	for _ in 0 .. 10 {
		owner := sync.new_owned_cond()
		m := owner.mutex()
		c := owner.get()
		m.lock()
		c.signal()
		c.broadcast()
		m.unlock()
		assert voidptr(m) == voidptr(owner.mutex())
	}
}

fn test_owned_cond_early_release() {
	mut owner := sync.new_owned_cond()
	owner.drop()
	owner.drop()
}
