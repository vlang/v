// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_waitgroup_scope() {
	for _ in 0 .. 10 {
		owner := sync.new_owned_waitgroup()
		wg := owner.get()
		assert voidptr(wg) == voidptr(owner.get())
		wg.add(1)
		wg.done()
		wg.wait()
	}
}

fn test_owned_waitgroup_early_release() {
	mut owner := sync.new_owned_waitgroup()
	owner.drop()
	owner.drop()
}
