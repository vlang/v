// Native and WebAssembly SSA pass private, little-endian copies of each operand and an
// equally sized result slot. No operand aliases the user's storage. The top
// byte is always masked, including after signed operations.
module builtin

import strings

@[inline]
fn v3_multi_get(data &u8, index int) int {
	// SSA supplies a byte span with ceil(width / 8) readable bytes.
	return unsafe { int(data[index]) }
}

@[inline]
fn v3_multi_put(data &u8, index int, value int) {
	// Only private operand copies and the result slot are writable.
	unsafe { data[index] = u8(value) }
}

fn v3_multi_mask(data &u8, bits int) {
	last := (bits - 1) / 8
	mask := 255 >> ((8 - (bits & 7)) & 7)
	v3_multi_put(data, last, v3_multi_get(data, last) & mask)
}

fn v3_multi_negative(data &u8, bits int) bool {
	return v3_multi_get(data, (bits - 1) / 8) & (1 << ((bits - 1) & 7)) != 0
}

fn v3_multi_negate(data &u8, bits int) {
	mut carry := 1
	for i in 0 .. (bits + 7) / 8 {
		n := 255 - v3_multi_get(data, i) + carry
		v3_multi_put(data, i, n)
		carry = n >> 8
	}
	v3_multi_mask(data, bits)
}

fn v3_multi_cast(dst &u8, bits int, src &u8, from int, signed bool) {
	negative := signed && v3_multi_negative(src, from)
	ext := if negative { 255 } else { 0 }
	size := (from + 7) / 8
	for i in 0 .. (bits + 7) / 8 {
		mut byte := if i < size { v3_multi_get(src, i) } else { ext }
		if negative && i == size - 1 && (from & 7) != 0 {
			byte |= 255 << (from & 7)
		}
		v3_multi_put(dst, i, byte)
	}
	v3_multi_mask(dst, bits)
}

fn v3_multi_compare(a &u8, b &u8, bits int, signed_a bool, signed_b bool) int {
	negative := signed_a && v3_multi_negative(a, bits)
	if negative != (signed_b && v3_multi_negative(b, bits)) {
		return if negative { -1 } else { 1 }
	}
	for i := (bits - 1) / 8; i >= 0; i-- {
		diff := v3_multi_get(a, i) - v3_multi_get(b, i)
		if diff != 0 { return diff }
	}
	return 0
}

fn v3_multi_binary(dst &u8, a &u8, b &u8, bits int, op int) {
	mut carry := 0
	for i in 0 .. (bits + 7) / 8 {
		x := v3_multi_get(a, i)
		y := v3_multi_get(b, i)
		n := match op {
			`+` { x + y + carry }
			`-` { x - y + carry }
			`&` { x & y }
			`|` { x | y }
			else { x ^ y }
		}
		v3_multi_put(dst, i, n)
		carry = n >> 8
	}
	v3_multi_mask(dst, bits)
}

// A base-256 product plus the previous digit and carry fits in 16 bits.
fn v3_multi_multiply(dst &u8, a &u8, b &u8, bits int) {
	size := (bits + 7) / 8
	for i in 0 .. size {
		v3_multi_put(dst, i, 0)
	}
	for i in 0 .. size {
		x := v3_multi_get(a, i)
		if x == 0 { continue }
		mut carry := 0
		for j in 0 .. size - i {
			n := x * v3_multi_get(b, j) + v3_multi_get(dst, i + j) + carry
			v3_multi_put(dst, i + j, n)
			carry = n >> 8
		}
	}
	v3_multi_mask(dst, bits)
}

// Long division consumes the dividend from the high bit down. Each consumed
// bit becomes a quotient bit. The result slot holds the running remainder.
fn v3_multi_divide(dst &u8, a &u8, b &u8, bits int, signed bool, remainder bool) {
	size := (bits + 7) / 8
	neg_a := signed && v3_multi_negative(a, bits)
	neg_b := signed && v3_multi_negative(b, bits)
	if neg_a { v3_multi_negate(a, bits) }
	if neg_b { v3_multi_negate(b, bits) }
	mut nonzero := 0
	for i in 0 .. size {
		nonzero |= v3_multi_get(b, i)
		v3_multi_put(dst, i, 0)
	}
	if nonzero == 0 { panic('division by zero') }
	for bit := bits - 1; bit >= 0; bit-- {
		mask := 1 << (bit & 7)
		byte := v3_multi_get(a, bit / 8)
		mut carry := (byte >> (bit & 7)) & 1
		for i in 0 .. size {
			n := 2 * v3_multi_get(dst, i) + carry
			v3_multi_put(dst, i, n)
			carry = n >> 8
		}
		subtract := v3_multi_compare(dst, b, bits, false, false) >= 0
		if subtract {
			v3_multi_binary(dst, dst, b, bits, `-`)
		}
		v3_multi_put(a, bit / 8, if subtract { byte | mask } else { byte & ~mask })
	}
	if !remainder {
		for i in 0 .. size {
			v3_multi_put(dst, i, v3_multi_get(a, i))
		}
	}
	if (remainder && neg_a) || (!remainder && neg_a != neg_b) { v3_multi_negate(dst, bits) }
}

fn v3_multi_shift(dst &u8, src &u8, bits int, count int, left bool, arithmetic bool) {
	negative := arithmetic && v3_multi_negative(src, bits)
	amount := if count < 0 || count >= bits { bits } else { count }
	size := (bits + 7) / 8
	for i in 0 .. size {
		mut value := 0
		for offset in 0 .. 8 {
			pos := i * 8 + offset
			k := if left { pos - amount } else { pos + amount }
			if k >= 0 && k < bits {
				value |= ((v3_multi_get(src, k / 8) >> (k & 7)) & 1) << offset
			} else if negative && k >= bits {
				value |= 1 << offset
			}
		}
		v3_multi_put(dst, i, value)
	}
	v3_multi_mask(dst, bits)
}

fn v3_multi_format(src &u8, bits int, signed bool, base int) string {
	if base < 2 || base > 36 { panic('invalid integer base') }
	negative := signed && base == 10 && v3_multi_negative(src, bits)
	if negative { v3_multi_negate(src, bits) }
	mut end := (bits + 7) / 8
	mut digits := []u8{len: bits + 1}
	mut index := digits.len
	for end > 0 {
		mut rem := 0
		for i := end - 1; i >= 0; i-- {
			n := rem * 256 + v3_multi_get(src, i)
			v3_multi_put(src, i, n / base)
			rem = n % base
		}
		index--
		digits[index] = u8(if rem < 10 { 48 + rem } else { 87 + rem })
		for end > 0 && v3_multi_get(src, end - 1) == 0 { end-- }
	}
	if negative {
		index--
		digits[index] = `-`
	}
	return digits[index..].bytestr()
}

// The largest possible width fits in 16 bits. Any higher count saturates.
fn v3_multi_count(src &u8, bits int) int {
	for i in 2 .. (bits + 7) / 8 {
		if v3_multi_get(src, i) != 0 { return 65535 }
	}
	return v3_multi_get(src, 0) | (v3_multi_get(src, 1) << 8)
}

// A nonzero upper limb (including a negative sign) cannot index an
// array. Preserve every valid low word and let the normal bounds check
// reject the sentinel before the address is computed.
fn v3_multi_index(src &u8, bits int) i64 {
	for i in 8 .. (bits + 7) / 8 {
		if v3_multi_get(src, i) != 0 { return -1 }
	}
	mut index := u64(0)
	for i in 0 .. 8 {
		index |= u64(v3_multi_get(src, i)) << (8 * i)
	}
	return i64(index)
}

// Copy a field between disjoint spans. A fragment ends at the next byte
// boundary in either span, including the last partial byte of the array.
fn v3_packed_copy(dst &u8, dst_bit int, src &u8, src_bit int, bits int) {
	mut pos := 0
	for pos < bits {
		d := dst_bit + pos
		s := src_bit + pos
		mut count := 8 - (d & 7)
		if count > 8 - (s & 7) { count = 8 - (s & 7) }
		if count > bits - pos { count = bits - pos }
		mask := ((1 << count) - 1) << (d & 7)
		value := (v3_multi_get(src, s / 8) >> (s & 7)) << (d & 7)
		old := v3_multi_get(dst, d / 8)
		v3_multi_put(dst, d / 8, (old & ~mask) | (value & mask))
		pos += count
	}
}

// Some SSA targets do not register the general array bounds panic stub.
// Validate the original index before multiplying it by the element width.
fn v3_packed_offset(index i64, length int, bits int) i64 {
	$if !no_bounds_checking ? {
		if index < 0 || index >= i64(length) {
			panic('fixed array index out of range')
		}
	}
	return index * bits
}

fn v3_packed_format(src &u8, length int, bits int, signed bool) string {
	mut out := strings.new_builder(32)
	mut value := []u8{len: (bits + 7) / 8}
	out.write_string('[')
	for i in 0 .. length {
		if i != 0 { out.write_string(', ') }
		v3_packed_copy(value.data, 0, src, i * bits, bits)
		out.write_string(v3_multi_format(value.data, bits, signed, 10))
	}
	out.write_string(']')
	return out.str()
}
