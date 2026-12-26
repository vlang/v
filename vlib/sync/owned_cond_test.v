// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_cond_borrows_mutex() {
	guard := sync.new_owned_mutex()
	m := guard.get()
	for _ in 0 .. 10 {
		owner := sync.new_owned_cond(m)
		c := owner.get()
		m.lock()
		c.signal()
		c.broadcast()
		m.unlock()
	}
	m.lock()
	m.unlock()
}

fn test_owned_cond_early_release() {
	guard := sync.new_owned_mutex()
	mut owner := sync.new_owned_cond(guard.get())
	owner.drop()
	owner.drop()
}
