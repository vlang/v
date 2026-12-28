// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_parker_scope() {
	owner := sync.new_owned_parker()
	mut p := owner.get()
	p.unpark(sync.thread_id())
	p.park()
	p.unpark(0)
}

fn test_owned_parker_early_drop() {
	mut owner := sync.new_owned_parker()
	owner.drop()
	owner.drop()
}
