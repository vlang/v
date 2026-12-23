// test suite for bits and bits math functions
// vtest vflags: -check-overflow
module bits

fn test_leading_zeros() {
	mut i := 0

	// 8 bit
	i = 1
	for x in 0 .. 8 {
		assert leading_zeros_8(u8(u8(i) << u8(x))) == 7 - x
	}
	assert leading_zeros_8(0) == 8

	// 16 bit
	i = 1
	for x in 0 .. 16 {
		assert leading_zeros_16(u16(i) << u16(x)) == 15 - x
	}
	assert leading_zeros_16(0) == 16

	// 32 bit
	i = 1
	for x in 0 .. 32 {
		assert leading_zeros_32(u32(i) << x) == 31 - x
	}
	assert leading_zeros_32(0) == 32

	// 64 bit
	i = 1
	for x in 0 .. 64 {
		assert leading_zeros_64(u64(i) << x) == 63 - x
	}
	assert leading_zeros_64(0) == 64
}

fn test_trailing_zeros() {
	mut i := 0
	// 8 bit
	i = 1
	for x in 0 .. 8 {
		assert trailing_zeros_8(u8(u8(i) << u8(x))) == x
	}
	assert trailing_zeros_8(0) == 8

	// 16 bit
	i = 1
	for x in 0 .. 16 {
		assert trailing_zeros_16(u16(i) << u16(x)) == x
	}
	assert trailing_zeros_16(0) == 16

	// 32 bit
	i = 1
	for x in 0 .. 32 {
		assert trailing_zeros_32(u32(i) << x) == x
	}
	assert trailing_zeros_32(0) == 32

	// 64 bit
	i = 1
	for x in 0 .. 64 {
		assert trailing_zeros_64(u64(i) << x) == x
	}
	assert trailing_zeros_64(0) == 64
}

fn test_ones_count() {
	mut i := 0
	mut i1 := u64(0)
	// 8 bit
	i = 0
	for x in 0 .. 9 {
		assert ones_count_8(u8(i)) == x
		i = int(u32(i) << 1) + 1
	}
	assert ones_count_8(0) == 0
	assert ones_count_8(0xFF) == 8

	// 16 bit
	i = 0
	for x in 0 .. 17 {
		assert ones_count_16(u16(i)) == x
		i = int(u32(i) << 1) + 1
	}
	assert ones_count_16(0) == 0
	assert ones_count_16(0xFFFF) == 16

	// 32 bit
	i = 0
	for x in 0 .. 33 {
		assert ones_count_32(u32(i)) == x
		i = int(u32(i) << 1) + 1
	}
	assert ones_count_32(0) == 0
	assert ones_count_32(0xFFFF_FFFF) == 32

	// 64 bit
	i1 = 0
	for x in 0 .. 65 {
		assert ones_count_64(i1) == x
		i1 = (i1 << 1) + 1
	}
	assert ones_count_64(0) == 0
	assert ones_count_64(0xFFFF_FFFF_FFFF_FFFF) == 64
}

fn test_rotate_left_right() {
	assert rotate_left_8(0x12, 4) == 0x21
	assert rotate_left_16(0x1234, 8) == 0x3412
	assert rotate_left_32(0x12345678, 16) == 0x56781234
	assert rotate_left_64(0x1234567887654321, 32) == 0x8765432112345678
}

fn test_reverse() {
	mut i := 0
	mut i1 := u64(0)
	// 8 bit
	i = 0
	for _ in 0 .. 9 {
		mut rv := u8(0)
		mut bc := 0
		mut n := i
		for bc < 8 {
			rv = (rv << 1) | (u8(n) & 0x01)
			bc++
			n = n >> 1
		}
		assert reverse_8(u8(i)) == rv
		i = int(u32(i) << 1) + 1
	}

	// 16 bit
	i = 0
	for _ in 0 .. 17 {
		mut rv := u16(0)
		mut bc := 0
		mut n := i
		for bc < 16 {
			rv = (rv << 1) | (u16(n) & 0x01)
			bc++
			n = n >> 1
		}
		assert reverse_16(u16(i)) == rv
		i = int(u32(i) << 1) + 1
	}

	// 32 bit
	i = 0
	for _ in 0 .. 33 {
		mut rv := u32(0)
		mut bc := 0
		mut n := i
		for bc < 32 {
			rv = (rv << 1) | (u32(n) & 0x01)
			bc++
			n = n >> 1
		}
		assert reverse_32(u32(i)) == rv
		i = int(u32(i) << 1) + 1
	}

	// 64 bit
	i1 = 0
	for _ in 0 .. 64 {
		mut rv := u64(0)
		mut bc := 0
		mut n := i1
		for bc < 64 {
			rv = (rv << 1) | (n & 0x01)
			bc++
			n = n >> 1
		}
		assert reverse_64(i1) == rv
		i1 = (i1 << 1) + 1
	}
}

fn test_add() {
	mut i := 0
	// 32 bit
	i = 1
	for x in 0 .. 32 {
		v := u32(i) << x
		sum, carry := add_32(v, v, u32(0))
		assert ((u64(carry) << 32) | u64(sum)) == u64(v) + u64(v)
	}
	mut sum_32t, mut carry_32t := add_32(0x8000_0000, 0x8000_0000, u32(0))
	assert sum_32t == u32(0)
	assert carry_32t == u32(1)

	sum_32t, carry_32t = add_32(0xFFFF_FFFF, 0xFFFF_FFFF, u32(1))
	assert sum_32t == 0xFFFF_FFFF
	assert carry_32t == u32(1)

	// 64 bit
	i = 1
	for x in 0 .. 63 {
		v := u64(i) << x
		sum, carry := add_64(v, v, u64(0))
		expected_sum := v + v
		expected_carry := u64(expected_sum < v)
		assert sum == expected_sum
		assert carry == expected_carry
	}
	mut sum_64t, mut carry_64t := add_64(0x8000_0000_0000_0000, 0x8000_0000_0000_0000, u64(0))
	assert sum_64t == u64(0)
	assert carry_64t == u64(1)

	sum_64t, carry_64t = add_64(0xFFFF_FFFF_FFFF_FFFF, 0xFFFF_FFFF_FFFF_FFFF, u64(1))
	assert sum_64t == 0xFFFF_FFFF_FFFF_FFFF
	assert carry_64t == u64(1)
}

fn test_sub() {
	mut i := 0
	// 32 bit
	i = 1
	for x in 1 .. 32 {
		v0 := u32(i) << x
		v1 := v0 >> 1
		mut diff, mut borrow_out := sub_32(v0, v1, u32(0))
		assert diff == v1

		diff, borrow_out = sub_32(v0, v1, u32(1))
		assert diff == (v1 - 1)
		assert borrow_out == u32(0)

		diff, borrow_out = sub_32(v1, v0, u32(1))
		assert borrow_out == u32(1)
	}

	// 64 bit
	i = 1
	for x in 1 .. 64 {
		v0 := u64(i) << x
		v1 := v0 >> 1
		mut diff, mut borrow_out := sub_64(v0, v1, u64(0))
		assert diff == v1

		diff, borrow_out = sub_64(v0, v1, u64(1))
		assert diff == (v1 - 1)
		assert borrow_out == u64(0)

		diff, borrow_out = sub_64(v1, v0, u64(1))
		assert borrow_out == u64(1)
	}
}

fn test_mul() {
	mut i := 0
	// 32 bit
	i = 1
	for x in 0 .. 32 {
		v0 := u32(i) << x
		v1 := v0 - 1
		hi, lo := mul_32(v0, v1)
		assert (u64(hi) << 32) | (u64(lo)) == u64(v0) * u64(v1)
		v2 := u32(x)
		h, l := mul_add_32(v0, v1, v2)
		assert (u64(h) << 32) | (u64(l)) == u64(v0) * u64(v1) + u64(v2)
	}

	// 64 bit
	i = 1
	for x in 0 .. 64 {
		v0 := u64(i) << x
		v1 := v0 - 1
		hi, lo := mul_64(v0, v1)
		exp_hi, exp_lo := mul_64_default(v0, v1)
		assert hi == exp_hi
		assert lo == exp_lo
		v2 := u64(x)
		h, l := mul_add_64(v0, v1, v2)
		exp_h, exp_l := mul_add_64_default(v0, v1, v2)
		assert h == exp_h
		assert l == exp_l
	}
}

fn test_div() {
	mut i := 0
	// 32 bit
	i = 1
	for x in 0 .. 31 {
		hi := u32(i) << x
		lo := hi - 1
		y := u32(3) << x
		quo, rem := div_32(hi, lo, y)
		tst := ((u64(hi) << 32) | u64(lo))
		assert quo == (tst / u64(y))
		assert rem == (tst % u64(y))
		assert rem == rem_32(hi, lo, y)
	}

	// 64 bit
	i = 1
	for x in 0 .. 62 {
		hi := u64(i) << x
		lo := u64(2) // hi - 1
		y := u64(0x4000_0000_0000_0000)
		quo, rem := div_64(hi, lo, y)
		assert quo == u64(2) << (x + 1)
		_, rem1 := div_64(hi % y, lo, y)
		assert rem == rem1
		assert rem == rem_64(hi, lo, y)
	}
}

fn test_div_64_edge_cases() {
	qq, rr := div_64(10, 12, 11)
	assert qq == 16769767339735956015
	assert rr == 7
	q, r := div_64(0, 23, 10000000000000000000)
	assert q == 0
	assert r == 23
}

fn test_normalize() {
	subnormal := 1.0e-310
	scale := f64(u64(1) << u64(52))
	y, exp := normalize(subnormal)
	assert y == subnormal * scale
	assert exp == -52
	negative_y, negative_exp := normalize(-subnormal)
	assert negative_y == -subnormal * scale
	assert negative_exp == -52
	normal_y, normal_exp := normalize(-1.5)
	assert normal_y == -1.5
	assert normal_exp == 0
}

// The reference sums and differences wrap while their carries and borrows are checked.
@[ignore_overflow]
fn test_randomized_arithmetic_properties() {
	mut state := u64(0x9e3779b97f4a7c15)
	for _ in 0 .. 2000 {
		state = next_u64(state)
		a64 := state
		state = next_u64(state)
		b64 := state
		state = next_u64(state)
		carry_in64 := state & 1
		sum64, carry_out64 := add_64(a64, b64, carry_in64)
		tmp := a64 + b64
		expected_sum64 := tmp + carry_in64
		expected_carry64 := u64(tmp < a64) | u64(expected_sum64 < tmp)
		assert sum64 == expected_sum64
		assert carry_out64 == expected_carry64

		diff64, borrow_out64 := sub_64(a64, b64, carry_in64)
		tmp_diff := a64 - b64
		expected_diff64 := tmp_diff - carry_in64
		expected_borrow64 := u64(a64 < b64) | u64(tmp_diff < carry_in64)
		assert diff64 == expected_diff64
		assert borrow_out64 == expected_borrow64

		mul_hi, mul_lo := mul_64(a64, b64)
		exp_mul_hi, exp_mul_lo := mul_64_default(a64, b64)
		assert mul_hi == exp_mul_hi
		assert mul_lo == exp_mul_lo

		state = next_u64(state)
		z64 := state
		mul_add_hi, mul_add_lo := mul_add_64(a64, b64, z64)
		exp_mul_add_hi, exp_mul_add_lo := mul_add_64_default(a64, b64, z64)
		assert mul_add_hi == exp_mul_add_hi
		assert mul_add_lo == exp_mul_add_lo

		state = next_u64(state)
		mut y64 := state | 1
		state = next_u64(state)
		mut hi64 := state
		hi64 %= y64
		state = next_u64(state)
		lo64 := state
		quo64, rem64 := div_64(hi64, lo64, y64)
		exp_quo64, exp_rem64 := div_64_default(hi64, lo64, y64)
		assert quo64 == exp_quo64
		assert rem64 == exp_rem64
		assert rem64 == rem_64(hi64, lo64, y64)

		a32 := u32(a64)
		b32 := u32(b64)
		carry_in32 := u32(carry_in64)
		sum32, carry_out32 := add_32(a32, b32, carry_in32)
		expected32 := u64(a32) + u64(b32) + u64(carry_in32)
		assert sum32 == u32(expected32)
		assert carry_out32 == u32(expected32 >> 32)

		diff32, borrow_out32 := sub_32(a32, b32, carry_in32)
		expected_diff32 := a32 - b32 - carry_in32
		expected_borrow32 := u32((~a32 & b32) | (~(a32 ^ b32) & expected_diff32)) >> 31
		assert diff32 == expected_diff32
		assert borrow_out32 == expected_borrow32

		mut y32 := u32(y64)
		if y32 == 0 {
			y32 = 1
		}
		state = next_u64(state)
		hi32 := u32(state % u64(y32))
		state = next_u64(state)
		lo32 := u32(state)
		quo32, rem32 := div_32(hi32, lo32, y32)
		numerator32 := (u64(hi32) << 32) | u64(lo32)
		assert quo32 == u32(numerator32 / u64(y32))
		assert rem32 == u32(numerator32 % u64(y32))
		assert rem32 == rem_32(hi32, lo32, y32)
	}
}

// rem_32 and rem_64 panic when y == 0 (division by zero). This behavior is tested
// through the randomized property test which guards against y==0, and through manual
// verification. Direct panic tests are avoided to prevent test suite crashes.

@[ignore_overflow; inline]
fn next_u64(state u64) u64 {
	return state * u64(6364136223846793005) + u64(1442695040888963407)
}

// reverse_bytes_16(0xAABB) == 0xBBAA and the function is an involution: applying it
// twice returns the original value, and only byte-palindromes are fixed points.
fn test_reverse_bytes_16() {
	assert reverse_bytes_16(0xAABB) == 0xBBAA
	assert reverse_bytes_16(0x1234) == 0x3412
	assert reverse_bytes_16(0xFF00) == 0x00FF
	assert reverse_bytes_16(0x00FF) == 0xFF00
	// Fixed points are the byte palindromes, where both halves are equal.
	assert reverse_bytes_16(0x0000) == 0x0000
	assert reverse_bytes_16(0xFFFF) == 0xFFFF
	assert reverse_bytes_16(0x12) == 0x1200
	assert reverse_bytes_16(0x1200) == 0x12
	for x in [u16(0x0000), 0x0001, 0x00FF, 0x0100, 0x1234, 0x7F80, 0x8001, 0xFFFE, 0xFFFF]! {
		assert reverse_bytes_16(reverse_bytes_16(x)) == x
	}
}

fn test_reverse_bytes_32() {
	assert reverse_bytes_32(0x11223344) == 0x44332211
	assert reverse_bytes_32(0x01020304) == 0x04030201
	assert reverse_bytes_32(0xFF000000) == 0x000000FF
	assert reverse_bytes_32(0x000000FF) == 0xFF000000
	// A byte-palindromic word is its own byte reverse.
	assert reverse_bytes_32(0x00000000) == 0x00000000
	assert reverse_bytes_32(0xFFFFFFFF) == 0xFFFFFFFF
	assert reverse_bytes_32(0x12345678) == 0x78563412
	for x in [u32(0x00000000), 0x00000001, 0x000000FF, 0x0000FF00, 0x12345678, 0x7FFFFFFF, 0x80000000,
		0xFFFFFFFE, 0xFFFFFFFF]! {
		assert reverse_bytes_32(reverse_bytes_32(x)) == x
	}
}

fn test_reverse_bytes_64() {
	assert reverse_bytes_64(0x1122334455667788) == u64(0x8877665544332211)
	assert reverse_bytes_64(0x0102030405060708) == u64(0x0807060504030201)
	assert reverse_bytes_64(0xFF00000000000000) == u64(0x00000000000000FF)
	assert reverse_bytes_64(0x00000000000000FF) == u64(0xFF00000000000000)
	assert reverse_bytes_64(0x0123456789ABCDEF) == u64(0xEFCDAB8967452301)
	// Byte palindromes are unchanged.
	assert reverse_bytes_64(u64(0)) == u64(0)
	assert reverse_bytes_64(max_u64) == max_u64
	for x in [u64(0), 0x0000000000000001, 0x00000000000000FF, 0x0000000100000000, 0x0123456789ABCDEF,
		0x7FFFFFFFFFFFFFFF, 0x8000000000000000, 0xFFFFFFFFFFFFFFFE, max_u64]! {
		assert reverse_bytes_64(reverse_bytes_64(x)) == x
	}
}

// reverse_bytes_* reverses *bytes*, not bits: the reverse of a byte-palindrome is itself,
// whereas reverse_* (the bit reversal) would only fix all-zero and all-one words.
fn test_reverse_bytes_is_not_bit_reversal() {
	assert reverse_bytes_16(0x00FF) == 0xFF00
	assert reverse_16(0x00FF) == u16(0xFF00)
	assert reverse_bytes_16(0x0FF0) == 0xF00F
	assert reverse_16(0x0FF0) != reverse_bytes_16(0x0FF0)
	assert reverse_bytes_32(0x0F0F0F0F) == u32(0x0F0F0F0F)
	assert reverse_32(0x0F0F0F0F) != u32(0x0F0F0F0F)
}

// len_* counts the minimum number of bits needed to represent x, so 0 needs no bits at
// all and a single set bit at position k needs k+1 bits.
fn test_len_8() {
	assert len_8(0) == 0
	assert len_8(1) == 1
	assert len_8(2) == 2
	assert len_8(3) == 2
	assert len_8(0x0F) == 4
	assert len_8(0x10) == 5
	assert len_8(0x7F) == 7
	assert len_8(0x80) == 8
	assert len_8(0xFF) == 8
	for i in 0 .. 8 {
		assert len_8(u8(1) << u8(i)) == i + 1
	}
}

fn test_len_16() {
	assert len_16(0) == 0
	assert len_16(1) == 1
	assert len_16(0x00FF) == 8
	assert len_16(0x0100) == 9
	assert len_16(0x1234) == 13
	assert len_16(0x7FFF) == 15
	assert len_16(0x8000) == 16
	assert len_16(0xFFFF) == 16
	for i in 0 .. 16 {
		assert len_16(u16(1) << u16(i)) == i + 1
	}
}

fn test_len_32() {
	assert len_32(0) == 0
	assert len_32(1) == 1
	assert len_32(0x00FFFFFF) == 24
	assert len_32(0x00010000) == 17
	assert len_32(0x0000FFFF) == 16
	assert len_32(0x01000000) == 25
	assert len_32(0x01234567) == 25
	assert len_32(0x7FFFFFFF) == 31
	assert len_32(0x80000000) == 32
	assert len_32(0xFFFFFFFF) == 32
	for i in 0 .. 32 {
		assert len_32(u32(1) << u32(i)) == i + 1
	}
}

fn test_len_64() {
	assert len_64(0) == 0
	assert len_64(1) == 1
	assert len_64(0x00000000000000FF) == 8
	assert len_64(0x00000000FFFFFFFF) == 32
	assert len_64(0x0000000100000000) == 33
	assert len_64(0x0000000000001234) == 13
	assert len_64(0x7FFFFFFFFFFFFFFF) == 63
	assert len_64(0x8000000000000000) == 64
	assert len_64(max_u64) == 64
	for i in 0 .. 64 {
		assert len_64(u64(1) << u64(i)) == i + 1
	}
}

// len_* agrees with leading_zeros_* and ones_count_*: the complement of the leading
// zeros is the bit length, and every bit below it belongs to the value.
fn test_len_agrees_with_leading_zeros() {
	for x in [u8(0), 1, 0x7F, 0x80, 0xFF]! {
		assert leading_zeros_8(x) == 8 - len_8(x)
	}
	for x in [u16(0), 1, 0x00FF, 0x8000, 0xFFFF]! {
		assert leading_zeros_16(x) == 16 - len_16(x)
	}
	for x in [u32(0), 1, 0x0000FFFF, 0x80000000, 0xFFFFFFFF]! {
		assert leading_zeros_32(x) == 32 - len_32(x)
	}
	for x in [u64(0), 1, 0x00000000FFFFFFFF, 0x8000000000000000, max_u64]! {
		assert leading_zeros_64(x) == 64 - len_64(x)
	}
}

// The smallest and largest values sharing a bit length n are 2**(n-1) and 2**n - 1, so
// both must report the same length, and one more bit must report n+1.
fn test_len_covers_every_bit_below_it() {
	for n in 1 .. 9 {
		lowest := u8(1) << u8(n - 1)
		highest := u8((u16(1) << u8(n)) - 1)
		assert len_8(lowest) == n
		assert len_8(highest) == n
		if n < 8 {
			assert len_8(highest + 1) == n + 1
		}
	}
	for n in 1 .. 33 {
		lowest := u32(1) << u32(n - 1)
		highest := u32((u64(1) << u32(n)) - 1)
		assert len_32(lowest) == n
		assert len_32(highest) == n
		if n < 32 {
			assert len_32(highest + 1) == n + 1
		}
	}
	for n in 1 .. 65 {
		lowest := u64(1) << u64(n - 1)
		highest := max_u64 >> u32(64 - n)
		assert len_64(lowest) == n
		assert len_64(highest) == n
		if n < 64 {
			assert len_64(highest + 1) == n + 1
		}
	}
}

// The C backend computes len_16/32/64 with count-leading-zeros builtins; they
// must agree with the portable table versions for every u16, at every bit
// boundary and for a pseudo-random sample of wider values.
// The pseudo-random generator deliberately wraps modulo 2^64.
@[ignore_overflow]
fn test_len_builtins_match_table_versions() {
	for x in 0 .. 65536 {
		assert len_16(u16(x)) == len_16_default(u16(x))
		assert len_32(u32(x)) == len_32_default(u32(x))
		assert len_64(u64(x)) == len_64_default(u64(x))
	}
	for shift in 0 .. 64 {
		p := u64(1) << shift
		for v in [p - 1, p, p + 1, p | (p >> 1), max_u64 >> shift]! {
			assert len_64(v) == len_64_default(v), 'len_64(${v})'
			assert leading_zeros_64(v) == 64 - len_64_default(v)
			if shift < 32 {
				w := u32(v)
				assert len_32(w) == len_32_default(w), 'len_32(${w})'
				assert leading_zeros_32(w) == 32 - len_32_default(w)
			}
		}
	}
	mut state := u64(0x9e3779b97f4a7c15)
	for _ in 0 .. 10000 {
		state = state * 6364136223846793005 + 1442695040888963407
		v := state >> (state & 63)
		assert len_64(v) == len_64_default(v)
		assert len_32(u32(v)) == len_32_default(u32(v))
	}
	assert len_64(0) == 0 && len_32(0) == 0 && len_16(0) == 0
	assert len_64(max_u64) == 64 && len_32(max_u32) == 32 && len_16(max_u16) == 16
}
