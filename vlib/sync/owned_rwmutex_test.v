// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_rwmutex_scope() {
	for _ in 0 .. 10 {
		owner := sync.new_owned_rwmutex()
		m := owner.get()
		assert voidptr(m) == voidptr(owner.get())
		m.rlock()
		m.runlock()
		m.lock()
		m.unlock()
	}
}

fn test_owned_rwmutex_early_release() {
	mut owner := sync.new_owned_rwmutex()
	owner.drop()
	owner.drop()
}
