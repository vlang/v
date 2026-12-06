const answer_u64 = u64(9223372036854775805)

const answer_u32 = u32(2147483645)
const answer_u16 = u16(32765)
const answer_u8 = u8(125)

fn test_unsigned_right_shift_expr_isize_usize() {
	$if x32 {
		assert int(-5) >>> 1 == answer_u32
		assert uint(-5) >>> 1 == answer_u32
	}
	$if x64 {
		assert int(-5) >>> 1 == answer_u64
		assert uint(-5) >>> 1 == answer_u64
	}
}

fn test_unsigned_right_shift_expr() {
	assert i64(-5) >>> 1 == answer_u64
	assert -5 >>> 1 == answer_u32 // because int literal's size defaults to int's size, without an explicit cast
	$if new_int ?&& x64 {
		assert int(-5) >>> 1 == answer_u64
	} $else {
		assert int(-5) >>> 1 == answer_u32
	}
	assert i16(-5) >>> 1 == answer_u16
	assert i8(-5) >>> 1 == answer_u8
}

fn test_unsigned_right_shift_assignment() {
	mut x, mut y, mut z := i64(-5), -5, int(-5)
	x >>>= 1
	y >>>= 1
	z >>>= 1
	assert x == answer_u64
	$if new_int ?&& x64 {
		assert y == answer_u64
		assert z == answer_u64
	} $else {
		assert y == answer_u32
		assert z == answer_u32
	}
}

fn oversized_unsigned_shift_count() u64 {
	return u64(64)
}

fn test_unsigned_right_shift_oversized_count() {
	shift := oversized_unsigned_shift_count()
	assert u64(1) >>> shift == u64(0)
	mut x := u64(1)
	x >>>= shift
	assert x == u64(0)
}

@[noinline]
fn shift_signed_local_and_element(value i32, count u64) (i32, i16) {
	mut local := value
	mut values := [i16(value)]!
	local >>>= count
	values[0] >>>= count
	return local, values[0]
}

fn test_unsigned_right_shift_assignment_preserves_bits_and_count() {
	local, element := shift_signed_local_and_element(-16, 3)
	assert local == 536870910
	assert element == 8190
	oversized_local, oversized_element := shift_signed_local_and_element(-16, u64(1) << 32)
	assert oversized_local == 0
	assert oversized_element == 0
}

@[noinline]
fn shift_signed_value(value i32, count u64) u32 {
	return value >>> count
}

fn test_unsigned_right_shift_preserves_narrow_and_literal_width() {
	assert shift_signed_value(-16, 3) == u32(536870910)
	assert -16 >>> 3 == u32(536870910)
}
