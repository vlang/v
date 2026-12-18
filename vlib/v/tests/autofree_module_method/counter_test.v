// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module counter

// A method in a module other than main frees the locals of a loop iteration,
// of a block, and of the function, the same as a function does.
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

struct Maker {}

fn (m Maker) in_loop(n int) {
	for i in 1 .. n + 1 {
		t := make(i)
		_ = t
	}
}

fn (m Maker) in_block() {
	{
		t := make(10)
		_ = t
	}
}

fn (m Maker) at_end() {
	t := make(100)
	_ = t
}

fn test_method_frees_locals() {
	unsafe {
		freed_sum = 0
	}
	m := Maker{}
	m.in_loop(3)
	assert unsafe { freed_sum } == 6
	m.in_block()
	assert unsafe { freed_sum } == 16
	m.at_end()
	assert unsafe { freed_sum } == 116
}
