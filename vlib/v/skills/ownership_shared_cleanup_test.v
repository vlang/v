// vtest vflags: -ownership -gc none

struct SharedInner implements Drop {
	released chan int
}

fn (mut inner SharedInner) drop() {
	inner.released <- 1
}

struct SharedOuter {
	SharedInner
	value string
}

fn use_shared_outer(released chan int) {
	shared outer := SharedOuter{
		SharedInner: SharedInner{ released: released }
		value:       'data'.clone()
	}
	rlock outer {
		assert outer.value.len == 4
	}
}

fn test_shared_struct_cleanup_reaches_embedded_destructor() {
	released := chan int{cap: 2}
	use_shared_outer(released)
	mut count := 0
	assert released.try_pop(mut count) == .success
	assert count == 1
	assert released.try_pop(mut count) == .not_ready
}

fn test_shared_array_cleanup_after_read_lock() {
	shared values := [1, 2, 3]
	rlock values {
		assert values.map(it * 2) == [2, 4, 6]
		assert values.filter(it > 1) == [2, 3]
	}
}
