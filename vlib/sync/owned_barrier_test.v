// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_barrier_scope() {
	owner := sync.new_owned_barrier(1)
	mut value := owner.get()
	first := value.wait()
	second := value.wait()
	assert first && second
}

fn test_owned_barrier_early_drop() {
	mut owner := sync.new_owned_barrier(1)
	owner.drop()
	owner.drop()
}
