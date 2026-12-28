// vtest ownership
// vtest vflags: -ownership
module main

import sync

fn test_owned_once_lock_scope() {
	cell := sync.new_owned_once_lock[int]()
	assert !cell.is_initialized()
	inserted := cell.set(fn () int { return 7 })
	assert inserted && cell.is_initialized()
	second := cell.set(fn () int { panic('already initialized') })
	assert !second
	stored := cell.get()
	assert *stored == 7
	again := cell.get_or_init(fn () int { return 9 })
	assert voidptr(stored) == voidptr(again)
	other := sync.new_owned_once_lock[int]()
	assert *other.get_or_init(fn () int { return 3 }) == 3
}

struct OncePayload implements Drop {
	drops chan bool
}

fn (mut payload OncePayload) drop() {
	payload.drops <- true
}

fn test_owned_once_lock_drops_only_initialized_values() {
	drops := chan bool{cap: 8}
	{
		mut empty := sync.new_owned_once_lock[OncePayload]()
		empty.drop()
		empty.drop()
		cell := sync.new_owned_once_lock[OncePayload]()
		make_payload := fn [drops] () OncePayload { return OncePayload{ drops: drops } }
		inserted := cell.set(make_payload)
		assert inserted
		{
			stored := cell.get()
			assert stored.drops.len == 0
		}
		assert drops.len == 0
		repeated := cell.set(make_payload)
		assert !repeated
		assert drops.len == 0
	}
	assert drops.len == 1
}
