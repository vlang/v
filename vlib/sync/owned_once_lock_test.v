// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_once_lock_scope() {
	owner := sync.new_owned_once_lock[int]()
	mut cell := owner.get()
	assert cell.get() == none
	assert cell.set(7)
	assert !cell.set(8)
	assert cell.get() or { 0 } == 7
}

struct OncePayload implements Drop {
	drops chan bool
}

fn (mut payload OncePayload) drop() {
	payload.drops <- true
}

fn test_owned_once_lock_drops_only_initialized_values() {
	drops := chan bool{cap: 2}
	{
		mut empty := sync.new_owned_once_lock[OncePayload]()
		empty.drop()
		empty.drop()
		owner := sync.new_owned_once_lock[OncePayload]()
		mut cell := owner.get()
		assert cell.set(OncePayload{ drops: drops })
		assert drops.len == 0
	}
	assert drops.len == 1
}
