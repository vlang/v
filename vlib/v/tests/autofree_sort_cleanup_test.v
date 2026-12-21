// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// `sort_with_compare` and `sort` do not shift the cleanup of the blocks after them.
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

fn run(n int) int {
	mut values := [3, 1, 2]
	values.sort_with_compare(fn (a &int, b &int) int {
		return *a - *b
	})
	values.sort(a > b)
	mut total := values[0]
	if n > 0 {
		t := make(1)
		total += t.a
	}
	if n > 1 {
		t := make(10)
		total += t.a
	}
	return total
}

fn test_sort_cleanup() {
	unsafe {
		freed_sum = 0
	}
	assert run(5) == 14
	assert unsafe { freed_sum } == 11
}
