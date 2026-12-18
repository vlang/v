// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// A local sum type value from a call that returns `!Sum` (`e := make(1)!`) is
// freed, as it is with `or { }`.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

struct Other {
	x int
}

type Value = Other | Test

fn make(a int) !Value {
	if a < 0 {
		return error('negative')
	}
	return Value(Test{a})
}

fn run() ! {
	e := make(1)!
	if e is Test {
		assert e.a == 1
	}
	f := make(10)!
	assert f is Test
}

fn test_sum_result_local() {
	unsafe {
		freed_sum = 0
	}
	run()!
	assert unsafe { freed_sum } == 11
}
