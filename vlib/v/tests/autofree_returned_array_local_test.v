// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// An array that a function builds in a local and returns is freed by the
// caller, with its elements.
__global freed_sum int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

fn build() []Test {
	mut parts := []Test{}
	parts << Test{1}
	parts << Test{10}
	return parts
}

fn build_map() map[string]Test {
	mut m := map[string]Test{}
	m['a'] = Test{100}
	return m
}

fn run() int {
	e := build()
	m := build_map()
	return e.len + m.len
}

fn test_returned_array_local() {
	unsafe {
		freed_sum = 0
	}
	assert run() == 3
	assert unsafe { freed_sum } == 111
}
