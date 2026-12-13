module big

import math.bits

const decimal_pairs = '00010203040506070809101112131415161718192021222324252627282930313233343536373839404142434445464748495051525354555657585960616263646566676869707172737475767778798081828384858687888990919293949596979899'
const decimal_conversion_limit = 16

fn (integer Integer) decimal_str() string {
	// Ignore redundant high zero limbs without changing the input's digits or sign.
	mut len := integer.digits.len
	for len > 0 && integer.digits[len - 1] == 0 {
		len--
	}
	bit_len := if integer.signum == 0 || len == 0 {
		0
	} else {
		len * digit_bits - (bits.leading_zeros_64(integer.digits[len - 1]) - (64 - digit_bits))
	}
	// 30103 / 100000 is an upper bound for log10(2). Round up to whole chunks.
	size := int(i64(bit_len) * 30103 / 100000) + 1
	mut buf := []u8{len: (size + 8) / 9 * 9 + 1, init: `0`}
	// The output string owns a copy. free also clears the owned array header,
	// keeping this explicit cleanup compatible with a later automatic drop.
	defer { unsafe { buf.free() } }
	mut powers := if len >= decimal_conversion_limit {
		decimal_powers(size)
	} else {
		[]DecimalPower{}
	}
	// Recursive writes borrow this cache; release it after the complete conversion.
	defer {
		for i in 0 .. powers.len {
			unsafe { powers[i].value.free() }
		}
		unsafe { powers.free() }
	}
	mut start := decimal_write(integer.digits[..len], powers, powers.len - 1, mut buf, buf.len)
	if integer.signum == -1 {
		start--
		buf[start] = `-`
	}
	result := unsafe { tos(&buf[start], buf.len - start) }.clone()
	return result
}

fn decimal_write(digits []u64, powers []DecimalPower, level int, mut buf []u8, end int) int {
	if digits.len == 0 {
		return end - 1
	}
	if digits.len < decimal_conversion_limit || level < 0 {
		return decimal_write_small(digits, mut buf, end)
	}
	power := &powers[level]
	if compare_digit_array(digits, power.value.digits) < 0 {
		return decimal_write(digits, powers, level - 1, mut buf, end)
	}
	mut q := []u64{len: int_max(1, digits.len - power.value.digits.len + 1)}
	// Knuth division needs one extra remainder limb, including for equal-length inputs.
	mut r := []u64{len: digits.len + 1}
	defer {
		unsafe {
			q.free()
			r.free()
		}
	}
	divide_digit_array(digits, power.value.digits, mut q, mut r)
	// The buffer starts with zeroes, including the fixed-width remainder's padding.
	decimal_write(r, powers, level - 1, mut buf, end)
	return decimal_write(q, powers, level - 1, mut buf, end - power.width)
}

@[direct_array_access]
fn decimal_write_small(digits []u64, mut buf []u8, end int) int {
	mut q := digits.clone()
	mut pos := end
	for q.len > 1 {
		mut rem := u64(0)
		for i := q.len - 1; i >= 0; i-- {
			// Each intermediate fits in 60 bits; no double-width division is needed.
			hi := (rem << 30) | (q[i] >> 30)
			qh := hi / 1_000_000_000
			lo := ((hi - qh * 1_000_000_000) << 30) | (q[i] & 0x3fffffff)
			ql := lo / 1_000_000_000
			rem = lo - ql * 1_000_000_000
			q[i] = (qh << 30) | ql
		}
		shrink_tail_zeros(mut q)
		for _ in 0 .. 4 {
			pair := int(rem % 100) * 2
			pos -= 2
			buf[pos] = decimal_pairs[pair]
			buf[pos + 1] = decimal_pairs[pair + 1]
			rem /= 100
		}
		pos--
		buf[pos] = u8(rem) + `0`
	}
	mut last := q[0]
	for last >= 100 {
		pair := int(last % 100) * 2
		pos -= 2
		buf[pos] = decimal_pairs[pair]
		buf[pos + 1] = decimal_pairs[pair + 1]
		last /= 100
	}
	if last >= 10 {
		pos -= 2
		buf[pos] = decimal_pairs[int(last) * 2]
		buf[pos + 1] = decimal_pairs[int(last) * 2 + 1]
	} else {
		pos--
		buf[pos] = u8(last) + `0`
	}
	return pos
}
