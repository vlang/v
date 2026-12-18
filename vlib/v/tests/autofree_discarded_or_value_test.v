// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// The value of a call with an `or` block is freed when the statement discards
// it, the same as the value of a call without one.
__global freed_sum int

struct Test {
mut:
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn make_test(a int) !Test {
	if a == 0 {
		return error('zero')
	}
	return Test{a}
}

fn discard_with_or_block() {
	make_test(1) or { return }
	make_test(0) or {}
}

fn discard_with_propagation() ! {
	make_test(2)!
}

fn test_discarded_or_value_is_freed() {
	unsafe {
		freed_sum = 0
	}
	discard_with_or_block()
	discard_with_propagation() or { panic(err) }
	assert unsafe { freed_sum } == 3
}
