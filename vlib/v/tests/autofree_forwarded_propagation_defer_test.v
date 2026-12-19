// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// `return f()!` runs the defers once, and does not shift the cleanup of the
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

fn inner(n int) !int {
	if n < 0 {
		return error('negative')
	}
	return n
}

fn run(n int, flag bool) !int {
	mut count := 0
	defer {
		if flag {
			count++
		}
	}
	if n > 10 {
		return inner(n)!
	}
	mut total := 0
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

fn test_forwarded_propagation_defer() {
	unsafe {
		freed_sum = 0
	}
	assert run(5, true)! == 11
	assert unsafe { freed_sum } == 11
	assert run(20, true)! == 20
}
