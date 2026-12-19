// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// An array that a function builds in a local and returns is freed by the
// caller, with its elements.
__global freed_sum int
__global named_frees int

struct Test {
	a int
}

fn (t &Test) free() {
	unsafe {
		freed_sum += t.a
	}
}

// Named owns heap storage, so freeing one value twice aborts the program.
struct Named {
	name string
}

fn (n &Named) free() {
	unsafe {
		named_frees++
		n.name.free()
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

fn build_literal() []Test {
	parts := [Test{1000}]
	return parts
}

fn run() int {
	e := build()
	m := build_map()
	return e.len + m.len
}

fn run_literal() int {
	e := build_literal()
	return e.len
}

fn test_returned_array_local() {
	unsafe {
		freed_sum = 0
	}
	assert run() == 3
	assert unsafe { freed_sum } == 111
	assert run_literal() == 1
	assert unsafe { freed_sum } == 1111
}

// Every element of `[]T{len: n, init: value}` copies the same `value`. The
// caller must not free that value once per element.
fn fill(n int) []Named {
	value := Named{'x'.repeat(n)}
	parts := []Named{len: n, init: value}
	return parts
}

// An appended local is not new storage: the array shares it with the local.
fn build_shared(n int) []Named {
	value := Named{'y'.repeat(n)}
	mut parts := []Named{}
	parts << value
	parts << value
	return parts
}

fn run_fill() int {
	e := fill(3)
	return e.len + e[2].name.len
}

fn run_shared() int {
	e := build_shared(2)
	return e.len + e[1].name.len
}

fn test_returned_array_shares_init_value() {
	unsafe {
		named_frees = 0
	}
	assert run_fill() == 6
	assert unsafe { named_frees } <= 1
	unsafe {
		named_frees = 0
	}
	assert run_shared() == 4
	assert unsafe { named_frees } <= 1
}
