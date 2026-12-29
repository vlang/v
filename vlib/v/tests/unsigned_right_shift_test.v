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
	$if new_int ?&& x64 {
		assert -5 >>> 1 == answer_u64
		assert int(-5) >>> 1 == answer_u64
	} $else {
		assert -5 >>> 1 == answer_u32
		assert int(-5) >>> 1 == answer_u32
	}
	assert i16(-5) >>> 1 == answer_u16
	assert i8(-5) >>> 1 == answer_u8
}

const shifted_literal = -1 >>> 60

fn test_unsigned_right_shift_literal_uses_int_width() {
	count := 60
	shifted := -1 >>> count
	assert shifted == (int(-1) >>> count)
	assert shifted_literal == shifted
	assert typeof(shifted).name == typeof(int(-1) >>> count).name
	if sizeof(int) == 8 {
		assert -1 >>> 60 == 15
		assert i32(-1) >>> count == 0
	} else {
		assert -1 >>> count == 0
	}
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
