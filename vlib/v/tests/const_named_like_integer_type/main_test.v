module main

import consts

const u2 = 3

fn test_const_of_another_module() {
	assert consts.i5 == 9
}

fn test_const_in_its_own_module() {
	assert consts.sum() == 16
	assert consts.cast() == 5
}

fn test_const_made_from_such_a_const() {
	half := consts.half
	assert half * 2 == 3.0
	big := consts.big
	assert u64(big) * 2 == 8000000002
	assert consts.count == 2
	assert consts.list == ['a', 'b']
	assert consts.text() == "1.5 4000000001 2 ['a', 'b']"
}

fn test_local_names() {
	assert consts.shadow(4) == 4
	assert consts.local() == 2
}

fn test_const_of_main() {
	assert u2 == 3
	assert int(u2(1)) == 1
}
