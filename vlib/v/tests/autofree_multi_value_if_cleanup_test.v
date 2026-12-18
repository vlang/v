// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// An `if` expression with more than one value does not shift the cleanup of the
// blocks after it.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn make(a int) Test {
	return Test{a}
}

fn pick(right bool, l int, r int) int {
	outer, inner := if right {
		r, l
	} else {
		l, r
	}
	mut total := outer * 10 + inner
	if total > 0 {
		t := make(1)
		total += t.a
	}
	if total > 1 {
		t := make(10)
		total += t.a
	}
	return total
}

fn test_multi_value_if_cleanup() {
	unsafe {
		freed_sum = 0
	}
	assert pick(true, 1, 2) == 32
	assert unsafe { freed_sum } == 11
}
