// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// The callers come before the functions they call, so the checker sees each call
// before the body of the called function. What the caller frees must not depend
// on that order.
__global named_frees int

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

fn run_shared() int {
	e := build_shared(2)
	return e.len + e[1].name.len
}

fn run_fresh() int {
	e := build_fresh(2)
	return e.len + e[1].name.len
}

// An appended local is not new storage: the array shares it with the local.
fn build_shared(n int) []Named {
	value := Named{'y'.repeat(n)}
	mut parts := []Named{}
	parts << value
	parts << value
	return parts
}

// Freshly built elements belong to the returned array alone.
fn build_fresh(n int) []Named {
	mut parts := []Named{}
	parts << Named{'z'.repeat(n)}
	parts << Named{'w'.repeat(n)}
	return parts
}

fn test_caller_checked_before_callee() {
	unsafe {
		named_frees = 0
	}
	assert run_shared() == 4
	assert unsafe { named_frees } <= 1
	unsafe {
		named_frees = 0
	}
	assert run_fresh() == 4
	assert unsafe { named_frees } == 2
}
