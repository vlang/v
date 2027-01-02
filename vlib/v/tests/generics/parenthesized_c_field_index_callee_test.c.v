import v.tests.generics.paren_callee_tables

#include "@DIR/parenthesized_c_field_index_callee_test.h"

struct C.paren_index_c_selection {
	N int
}

const c_field_table = [fn (x int) int {
	return x + 1
}, fn (x int) int {
	return x - 1
}]

fn call_by_reference(selection &C.paren_index_c_selection, x int) int {
	return (paren_callee_tables.ops[selection.N])(x)
}

fn test_parenthesized_callee_indexed_by_capitalized_c_field() {
	selection := C.paren_index_c_selection{
		N: 1
	}
	by_number := {
		1: c_field_table[1]
	}
	assert (c_field_table[selection.N])(5) == 4
	assert (paren_callee_tables.ops[selection.N])(5) == 4
	assert (by_number[selection.N])(5) == 4
	assert call_by_reference(&selection, 5) == 4
}
