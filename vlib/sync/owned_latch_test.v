// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_latch_scope() {
	owner := sync.new_owned_latch(1)
	mut value := owner.get()
	assert value.count() == 1
	value.count_down()
	value.wait()
	assert value.count() == 0
}

fn test_owned_latch_early_drop() {
	mut owner := sync.new_owned_latch(1)
	owner.drop()
	owner.drop()
}
