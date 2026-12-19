// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// A local set from a propagated result (`x := f()!`) owns the value, the same
// as a local set from `f() or { ... }`, so it is freed at the end of its scope.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn tests(n int) ![]Test {
	if n < 0 {
		return error('negative')
	}
	return [Test{n}, Test{n * 10}]
}

fn count(n int) !int {
	t := tests(n)!
	return t.len
}

fn pick(n int, first bool) !int {
	t := if first { tests(n)! } else { tests(n * 100)! }
	return t.len
}

fn test_propagated_local() {
	unsafe {
		freed_sum = 0
	}
	assert count(1)! == 2
	assert unsafe { freed_sum } == 11
}

fn test_propagated_local_in_if_expr() {
	unsafe {
		freed_sum = 0
	}
	assert pick(1, false)! == 2
	assert unsafe { freed_sum } == 1100
}
