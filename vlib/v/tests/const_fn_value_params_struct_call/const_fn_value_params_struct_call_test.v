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

fn test_local_struct_after_call() {
	assert calc.local_0() == 1001
	assert calc.local_1() == 1002
	assert calc.local_2() == 1003
	assert calc.local_3() == 1004
	assert calc.local_4() == 1005
	assert calc.local_5() == 1006
	assert calc.local_6() == 1007
	assert calc.local_7() == 1008
	assert calc.local_8() == 1009
	assert calc.local_9() == 1010
	assert calc.local_10() == 1011
	assert calc.local_11() == 1012
	assert calc.local_12() == 1013
	assert calc.local_13() == 1014
	assert calc.local_14() == 1015
	assert calc.local_15() == 1016
}
