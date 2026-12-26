// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_once_scope() {
	for _ in 0 .. 10 {
		owner := sync.new_owned_once()
		once := owner.get()
		assert voidptr(once) == voidptr(owner.get())
		once.do(fn () {})
		once.do(fn () { panic('ran twice') })
		assert once.count == 1
	}
}

fn test_owned_once_early_release() {
	mut owner := sync.new_owned_once()
	owner.drop()
	owner.drop()
}
