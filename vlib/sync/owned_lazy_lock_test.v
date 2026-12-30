// vtest ownership
// vtest vflags: -ownership
module main

import sync

struct LazyPayload implements Drop {
	value int
	drops chan bool
}

fn (mut value LazyPayload) drop() {
	value.drops <- true
}

struct LazyInitializer implements Drop {
	seed        int
	calls       chan bool
	drops       chan bool
	value_drops chan bool
}

fn (init &LazyInitializer) initialize() LazyPayload {
	init.calls <- true
	return LazyPayload{init.seed, init.value_drops}
}

fn (mut init LazyInitializer) drop() {
	init.drops <- true
}

fn test_owned_lazy_lock_releases_initializer() {
	calls := chan bool{cap: 3}
	drops := chan bool{cap: 3}
	value_drops := chan bool{cap: 3}
	make_initializer := fn [calls, drops, value_drops] () LazyInitializer {
		return LazyInitializer{7, calls, drops, value_drops}
	}
	{
		owner := sync.new_owned_lazy_lock[LazyPayload, LazyInitializer](make_initializer)
		assert calls.len == 0
		a := owner.get()
		b := owner.get()
		assert a.value == 7
		assert voidptr(a) == voidptr(b)
		assert calls.len == 1
		assert drops.len == 0
		assert value_drops.len == 0
	}
	assert drops.len == 1
	assert value_drops.len == 1
	{
		mut unused := sync.new_owned_lazy_lock[LazyPayload, LazyInitializer](make_initializer)
		unused.drop()
		unused.drop()
	}
	assert calls.len == 1
	assert drops.len == 2
	assert value_drops.len == 1
}
