// vtest build: !sanitize-address-gcc && !sanitize-address-clang
// vtest vflags: -autofree
@[has_globals]
module main

// `_ = f()!`, `_ = f()?` and `_ = f() or {}` must free the discarded value
// the same way the expression statement `f()!` does.
__global freed int

struct Value {
	id int
}

fn (v &Value) free() {
	unsafe {
		freed += v.id
	}
}

fn make_value(id int) !Value {
	if id < 0 {
		return error('negative')
	}
	return Value{id}
}

fn maybe_value(id int) ?Value {
	if id < 0 {
		return none
	}
	return Value{id}
}

fn discard_result() ! {
	_ = make_value(1)!
	_ = make_value(2) or { return error('failed') }
}

fn discard_option() ? {
	_ = maybe_value(3)?
}

fn test_discarded_result_with_propagation_is_freed() {
	unsafe {
		freed = 0
	}
	discard_result() or { panic(err) }
	discard_option() or { panic('none') }
	assert unsafe { freed } == 6
}
