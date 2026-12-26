// vtest ownership
// vtest vflags: -ownership
module arc

fn initialize_map() map[string]int {
	return {
		'a': 42
	}
}

fn fail_if_called() map[string]int {
	panic('unexpected second call to initializer')
}

fn test_once_initialized_map_is_shared() {
	owner := new_once[map[string]int]()
	other := owner.clone()
	assert owner.get() == none
	first := other.get_or_init(initialize_map)
	assert (*first)['a'] == 42
	second := owner.get_or_init(fail_if_called)
	assert (*second)['a'] == 42
	ready := owner.get() or { panic('expected value') }
	assert (*ready)['a'] == 42
}

struct TrackedOnceValue implements Drop {
	released chan int
}

fn (mut v TrackedOnceValue) drop() {
	v.released <- 1
}

fn test_once_drops_initialized_payload_once() {
	released := chan int{cap: 2}
	{
		empty := new_once[TrackedOnceValue]()
		assert empty.get() == none
		value := new_once_with(TrackedOnceValue{ released: released })
		copy := value.clone()
		assert copy.get() != none
	}
	mut count := 0
	assert released.try_pop(mut count) == .success
	assert count == 1
	assert released.try_pop(mut count) == .not_ready
}
