// A program type spelled like a generic parameter (`struct T`) must not make the
// generic templates of an imported module concrete: `math.Saturating[T]` and its
// methods would otherwise be specialized for `main.T`, which fails C compilation.
import datatypes
import math

struct T {
	x int
}

fn test_module_templates_keep_their_parameter() {
	sum := math.saturating(u8(250)) + math.saturating(u8(10))
	assert sum.value == 255
	assert sum.str() == '255'
	wrapped := math.wrapping(u8(250)) + math.wrapping(u8(10))
	assert wrapped.value == 4
}

fn test_module_generic_struct_of_main_struct_named_t() {
	mut stack := datatypes.Stack[T]{}
	stack.push(T{
		x: 3
	})
	top := stack.pop() or { T{} }
	assert top.x == 3
}
