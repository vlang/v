// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_phaser_scope() {
	owner := sync.new_owned_phaser()
	mut value := owner.get()
	value.register()
	first := value.arrive_and_wait()
	second := value.arrive_and_deregister()
	assert first == 0
	assert second == 1
	assert value.phase_number() == 2
}

fn test_owned_phaser_early_drop() {
	mut owner := sync.new_owned_phaser()
	owner.drop()
	owner.drop()
}
