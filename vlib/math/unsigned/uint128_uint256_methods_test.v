import math.unsigned

fn n128(lo u64, hi u64) unsigned.Uint128 {
	return unsigned.uint128_new(lo, hi)
}

fn n256(lo unsigned.Uint128, hi unsigned.Uint128) unsigned.Uint256 {
	return unsigned.uint256_new(lo, hi)
}

fn test_uint128_equals_and_cmp_64() {
	a := n128(5, 0)
	assert a.equals(n128(5, 0))
	assert !a.equals(n128(5, 1))
	assert a.equals_64(5)
	assert !a.equals_64(4)
	// equals_64 only matches when the high half is zero
	assert !n128(5, 1).equals_64(5)
	assert a.cmp_64(5) == 0
	assert a.cmp_64(7) == -1
	assert a.cmp_64(3) == 1
	// a non-zero high half is always greater than any u64
	assert n128(0, 2).cmp_64(max_u64) == 1
}

fn test_uint128_bitwise_64() {
	a := n128(u64(0x8000000000000001), u64(0x8000000000000000))
	assert a.and_64(0xffff) == n128(1, 0)
	assert a.or_64(0x2) == n128(u64(0x8000000000000003), u64(0x8000000000000000))
	assert a.xor_64(u64(0x8000000000000001)) == n128(0, u64(0x8000000000000000))
	assert n128(0x0f, 0xf0).or_(n128(0xf0, 0x0f)) == n128(0xff, 0xff)
}

fn test_uint128_sub_and_mul_64() {
	// the borrow of sub_64 propagates into the high half
	assert n128(0, 1).sub_64(1) == n128(max_u64, 0)
	assert n128(10, 2).sub_64(3) == n128(7, 2)
	// the carry of mul_64 lands in the high half, which also accumulates u.hi * v
	assert n128(u64(1) << 63, 1).mul_64(2) == n128(0, 3)
	assert n128(3, 4).mul_64(2) == n128(6, 8)
}

fn test_uint128_mod() {
	assert n128(7, 0).mod(n128(3, 0)) == n128(1, 0)
	assert n128(10, 0).mod_64(7) == 3
	// a high half greater than or equal to the divisor takes the two-step path
	assert n128(5, 2).mod_64(2) == 1
}

fn test_uint128_bit_scan_and_count() {
	assert n128(0x10, 0).trailing_zeros() == 4
	assert n128(0, 0x100).trailing_zeros() == 72
	assert n128(0, 0).trailing_zeros() == 128
	assert n128(0xff, 1).ones_count() == 9
	assert n128(0, 0).len() == 0
	assert n128(1, 0).len() == 1
	assert n128(0, 1).len() == 65
	assert unsigned.uint128_max.len() == 128
}

fn test_uint128_rotate_and_reverse() {
	assert n128(1, 0).rotate_left(0) == n128(1, 0)
	assert n128(1, 0).rotate_left(1) == n128(2, 0)
	assert n128(u64(1) << 63, 0).rotate_left(1) == n128(0, 1)
	assert n128(1, 0).rotate_left(64) == n128(0, 1)
	assert n128(1, 0).rotate_left(128) == n128(1, 0)
	assert n128(0, 1).rotate_right(1) == n128(u64(1) << 63, 0)
	assert n128(0, 1).rotate_right(64) == n128(1, 0)
	assert n128(1, 0).reverse() == n128(0, u64(1) << 63)
	a := n128(u64(0x0123456789abcdef), u64(0xfedcba9876543210))
	assert a.reverse().reverse() == a
	// rotations are inverses of each other
	assert a.rotate_left(37).rotate_right(37) == a
}

fn test_uint128_percent_operator() {
	a := n128(10, 0)
	b := n128(4, 0)
	assert a % b == n128(2, 0)
	assert a % b == a.mod(b)
}

fn test_uint256_equals_and_cmp_128() {
	a := n256(n128(5, 0), n128(0, 0))
	assert a.equals(n256(n128(5, 0), n128(0, 0)))
	assert !a.equals(n256(n128(5, 0), n128(1, 0)))
	assert a.equals_128(n128(5, 0))
	assert !a.equals_128(n128(5, 1))
	assert !a.equals_128(n128(4, 0))
	assert a.cmp_128(n128(7, 0)) == -1
	assert a.cmp_128(n128(5, 0)) == 0
	assert a.cmp_128(n128(3, 0)) == 1
	// a non-zero high half is always greater
	assert n256(n128(0, 0), n128(1, 0)).cmp_128(unsigned.uint128_max) == 1
}

fn test_uint256_bitwise_128() {
	a := n256(n128(0xff, 0xff), n128(1, 1))
	assert a.and_128(n128(0x0f, 0x0f)) == n256(n128(0x0f, 0x0f), n128(0, 0))
	assert n256(n128(0x0f, 0), n128(0, 0x0f)).or_(n256(n128(0xf0, 0), n128(0, 0xf0))) == n256(n128(0xff,
		0), n128(0, 0xff))
	// or_128 and xor_128 keep the high half, and_128 clears it
	assert n256(n128(1, 0), n128(7, 0)).or_128(n128(2, 0)) == n256(n128(3, 0), n128(7, 0))
	assert n256(n128(3, 0), n128(7, 0)).xor_128(n128(1, 0)) == n256(n128(2, 0), n128(7, 0))
}

fn test_uint256_arithmetic_128() {
	// a carry out of the low 128 bits is added to the high half
	assert n256(n128(max_u64, max_u64), n128(0, 0)).add_128(n128(1, 0)) == n256(n128(0, 0),
		n128(1, 0))
	// a borrow out of the low 128 bits is subtracted from the high half
	assert n256(n128(0, 0), n128(1, 0)).sub_128(n128(1, 0)) == n256(n128(max_u64, max_u64),
		n128(0, 0))
	assert n256(n128(u64(1) << 63, 0), n128(1, 0)).mul_128(n128(2, 0)) == n256(n128(0, 1),
		n128(2, 0))
}

fn test_uint256_division_128_and_64() {
	a := n256(n128(10, 0), n128(0, 0))
	b := n128(3, 0)
	q, r := a.quo_rem_128(b)
	assert q == n256(n128(3, 0), n128(0, 0))
	assert r == n128(1, 0)
	assert a.div_128(b) == q
	// a high half greater than or equal to the divisor takes the two-step path:
	// (5 * 2^128 + 7) / 5 == 2^128 + 1, remainder 2
	p := n256(n128(7, 0), n128(5, 0))
	q2, r2 := p.quo_rem_128(n128(5, 0))
	assert q2 == n256(n128(1, 0), n128(1, 0))
	assert r2 == n128(2, 0)
	assert a.div_64(2) == n256(n128(5, 0), n128(0, 0))
}

fn test_uint256_mod() {
	a := n256(n128(10, 0), n128(0, 0))
	b := n256(n128(4, 0), n128(0, 0))
	assert a.mod(b) == n256(n128(2, 0), n128(0, 0))
	assert a.mod_128(n128(4, 0)) == n128(2, 0)
	assert a.mod_64(4) == 2
	assert a % b == n256(n128(2, 0), n128(0, 0))
	assert a % b == a.mod(b)
}

fn test_uint256_rotate_right_len_and_counts() {
	a := n256(n128(1, 0), n128(2, 0))
	// rotating by 128 (in either direction) swaps the two 128-bit halves
	assert a.rotate_right(128) == n256(n128(2, 0), n128(1, 0))
	assert a.rotate_right(0) == a
	assert a.rotate_right(256) == a
	assert a.rotate_right(37).rotate_left(37) == a
	assert n256(n128(0, 0), n128(0, 0)).len() == 0
	assert n256(n128(1, 0), n128(0, 0)).len() == 1
	assert n256(n128(0, 0), n128(1, 0)).len() == 129
	assert unsigned.uint256_max.len() == 256
	assert n256(n128(0x10, 0), n128(0, 0)).trailing_zeros() == 4
	assert n256(n128(0, 0), n128(0x100, 0)).trailing_zeros() == 136
	assert n256(n128(0, 0), n128(0, 0)).trailing_zeros() == 256
	assert n256(n128(0xff, 1), n128(0xf, 0)).ones_count() == 13
}
