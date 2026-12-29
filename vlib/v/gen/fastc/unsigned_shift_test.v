module fastc

import v.pref

// `>>>` has no C spelling. With a cast operand, `i64(u64(x) >>> n)` as v.eval spells it,
// the operator went through the binary renderer and was copied into C as is; it is lowered
// like the C backend's guarded shift of the operand's unsigned form.
fn test_unsigned_right_shift_of_a_cast_operand_is_lowered() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate('module main

fn cast_shift(left i64, right i64) i64 {
	return i64(u64(left) >>> right)
}

fn plain_shift(left i32, right int) i32 {
	return left >>> right
}

fn main() {
	println(cast_shift(-1, 60))
	println(plain_shift(-16, 2))
}
',
		'unsigned_shift.v', prefs) or { panic(err) }
	assert !c_source.contains('>>>'), c_source
	assert c_source.contains('u64 __vf_shift_value = (u64)('), c_source
	assert c_source.contains('__vf_shift_count >= 64 ? (u64)0'), c_source
	assert c_source.contains('__vf_shift_count >= 32 ? (u32)0'), c_source
}

fn test_unsigned_right_shift_literal_uses_int_width() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate('module main
fn shift(count int) u64 {
	return -1 >>> count
}
fn main() {
	println(shift(60))
}
', 'literal_unsigned_shift.v', prefs) or { panic(err) }
	bits := prefs.target.pointer_bits
	assert c_source.contains('__vf_shift_count >= ${bits} ? (u${bits})0'), c_source
}
