module main

import calc

// Regression test for https://github.com/vlang/v/issues/39220: a constant that
// holds a function taking a `@[params]` struct was not resolved as the constant
// in the parallel transform, so the generated C called a nonexistent C function.
fn test_const_fn_value_with_params_struct_arg() {
	assert calc.get_from_return() == 1006
	assert calc.get_from_assign() == 1006
	assert calc.get_from_interpolation() == '1004 1006'
}
