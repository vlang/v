// vtest vflags: -autofree
module main

import selecting_mod

struct Part {
	n int = 8
}

type Group = bool | Part | []Part

fn new_part() Part {
	return Part{
		n: 31
	}
}

struct Outer {
	part  Part  = Part{}
	call  Group = new_part()
	parts Group = [Part{}, new_part()]
}

fn check(outer Outer) {
	assert outer.part.n == 8
	assert outer.call is Part
	assert outer.parts is []Part
	if outer.call is Part {
		assert outer.call.n == 31
	}
	if outer.parts is []Part {
		assert outer.parts.map(it.n) == [8, 31]
	}
}

fn test_the_default_of_a_main_struct_is_a_function_of_main_for_another_module() {
	check(Outer{})
	check(selecting_mod.zero[Outer]())
	assert selecting_mod.new_part().n == 3
}
