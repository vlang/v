// vtest ownership
// vtest vflags: -ownership
module arc

@[markused]
fn unexpected_once_default() string {
	panic('empty Once must not construct a payload')
}

struct OnceAllocatingDefault {
	entries map[string]int
	name    string = unexpected_once_default()
}

fn test_empty_once_does_not_initialize_payload() {
	mut cell := new_once[OnceAllocatingDefault]()
	assert cell.get() == none
	cell.drop()
	mut maps := new_once[map[string]int]()
	assert maps.get() == none
	maps.drop()
}

fn once_answer() int {
	return 42
}

fn test_once_clones_share_the_initialized_payload() {
	cell := new_once[int]()
	other := cell.clone()
	value := cell.get_or_init(once_answer)
	assert *value == 42
	again := other.get() or { panic('missing value') }
	assert voidptr(value) == voidptr(again)
}

struct OnceTracked implements Drop {
	released chan int
}

fn (mut value OnceTracked) drop() {
	value.released <- 1
}

fn test_initialized_once_drops_payload_only_after_last_owner() {
	released := chan int{cap: 2}
	mut first := new_once_with(OnceTracked{ released: released })
	mut last := first.clone()
	first.drop()
	mut signal := 0
	assert released.try_pop(mut signal) == .not_ready
	last.drop()
	assert released.try_pop(mut signal) == .success
	assert signal == 1
	assert released.try_pop(mut signal) == .not_ready
}
