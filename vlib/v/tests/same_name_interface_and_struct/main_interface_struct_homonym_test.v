module main

import tallies

interface Counter {
mut:
	n int
}

struct Plain {
mut:
	n int
}

type Mark = int | string

fn bump(mut c Counter) {
	c.n++
}

// The box of a local interface must not become a literal of the struct with the same
// name in an imported module, nor get the default values of its fields.
fn test_box_of_an_interface_named_like_a_struct_of_a_module() {
	mut a := &Plain{
		n: 5
	}
	mut c := Counter(a)
	bump(mut c)
	assert a.n == 6
	assert c.n == 6
	assert tallies.total() == 11
}

fn test_sum_type_named_like_a_struct_of_a_module() {
	m := Mark(7)
	assert m is int
	assert m as int == 7
	assert tallies.mark_text() == 'module mark'
}
