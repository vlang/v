// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// A discarded recursive call must free its whole result, including nested elements.
__global freed int

struct Name {
	id int
}

fn (n &Name) free() {
	unsafe {
		freed += n.id
	}
}

struct Expr {
	name Name
	args []Expr
}

fn build(depth int) Expr {
	if depth == 0 {
		return Expr{
			name: Name{1}
			args: []
		}
	}
	return Expr{
		name: Name{1}
		args: [build(depth - 1)]
	}
}

fn test_discarded_recursive_call_is_freed() {
	unsafe {
		freed = 0
	}
	build(2)
	assert unsafe { freed } == 3
}
