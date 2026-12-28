// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_mutex_scope() {
	for _ in 0 .. 10 {
		owner := sync.new_owned_mutex()
		m := owner.get()
		assert voidptr(m) == voidptr(owner.get())
		m.lock()
		m.unlock()
		owner.get().lock()
		m.unlock()
	}
}

fn test_owned_mutex_early_release() {
	mut owner := sync.new_owned_mutex()
	owner.drop()
	owner.drop()
}
