module strconv

// Float conversions for the WASM backend, which compiles neither the C sources
// of this module nor their tables. The intermediate numbers are exact, so the
// results are the ones of the C backend. A big number is an array of 32-bit
// limbs, the lowest one first, without zero limbs at its end.
//
// An Emscripten build compiles this file too, but uses the C sources.
$if @BACKEND == 'wasm' {
	// max_parsed_digits bounds the significant digits read from a number. A midpoint
	// between two f64 values has at most 768 of them, so later digits only tell
	// whether the number is above the kept ones.
	const max_parsed_digits = 800

	// big_number returns a big number that releases the buffers it outgrows.
	fn big_number(value u64) []u32 {
		mut a := []u32{cap: 8}
		unsafe { a.flags.set(.noslices) }
		if value > 0 {
			a << u32(value)
		}
		if value >> 32 != 0 {
			a << u32(value >> 32)
		}
		return a
	}

	// big_mul_add sets `a` to `a * m + add`, for `m` and `add` below 2^32.
	fn big_mul_add(mut a []u32, m u64, add u64) {
		mut carry := add
		for i in 0 .. a.len {
			carry += u64(a[i]) * m
			a[i] = u32(carry)
			carry >>= 32
		}
		if carry > 0 {
			a << u32(carry)
		}
	}

	// big_scale multiplies `a` by `base` to the power `n`.
	fn big_scale(mut a []u32, base u64, n int) {
		mut m := u64(1)
		for _ in 0 .. n {
			m *= base
			if (m * base) >> 32 != 0 {
				big_mul_add(mut a, m, 0)
				m = 1
			}
		}
		if m > 1 {
			big_mul_add(mut a, m, 0)
		}
	}

	// big_compare returns the sign of `a + b * k - c`, for a `k` between 0 and 2.
	fn big_compare(a []u32, b []u32, k i64, c []u32) int {
		mut i := if a.len > c.len { a.len } else { c.len }
		if b.len > i {
			i = b.len
		}
		// The lower limbs add less than `k + 1` to the difference of the higher ones
		// and take less than 1 from it, so the highest limbs usually decide.
		mut difference := i64(0)
		for i > 0 && difference <= 0 && difference >= -k {
			i--
			difference <<= 32
			if i < a.len {
				difference += i64(a[i])
			}
			if i < b.len {
				difference += i64(b[i]) * k
			}
			if i < c.len {
				difference -= i64(c[i])
			}
		}
		return if difference > 0 {
			1
		} else if difference < 0 {
			-1
		} else {
			0
		}
	}

	// big_subtract subtracts `b * times`, which is not above `a`, from `a`.
	fn big_subtract(mut a []u32, b []u32, times i64) {
		mut acc := i64(0)
		mut used := 0
		for i in 0 .. a.len {
			acc += i64(a[i])
			if i < b.len {
				acc -= i64(b[i]) * times
			}
			a[i] = u32(acc)
			acc >>= 32
			if a[i] != 0 {
				used = i + 1
			}
		}
		for a.len > used {
			a.delete_last()
		}
	}

	// big_divide returns `r / s` and leaves the remainder in `r`. The quotient must
	// be below 2^16, and the highest limb of `s` must have 28 bits, see
	// big_divisor_shift: then the two highest limbs of `r` give the quotient, or the
	// number below it.
	fn big_divide(mut r []u32, s []u32) u64 {
		n := s.len
		mut top := u64(0)
		if r.len > n {
			top = u64(r[n]) << 32
		}
		if r.len >= n {
			top |= u64(r[n - 1])
		}
		mut quotient := top / (u64(s[n - 1]) + 1)
		if quotient > 0 {
			big_subtract(mut r, s, i64(quotient))
		}
		for big_compare(r, r, 0, s) >= 0 {
			big_subtract(mut r, s, 1)
			quotient++
		}
		return quotient
	}

	// big_divisor_shift returns the power of two that prepares `s` for big_divide.
	fn big_divisor_shift(s []u32) int {
		bits := bit_length(u64(s[s.len - 1]))
		return if bits <= 28 { 28 - bits } else { 60 - bits }
	}

	fn bit_length(x u64) int {
		mut n := 0
		for v := x; v > 0; v >>= 1 {
			n++
		}
		return n
	}

	fn big_bit_length(a []u32) int {
		return if a.len == 0 { 0 } else { (a.len - 1) * 32 + bit_length(u64(a[a.len - 1])) }
	}

	// shortest_decimal returns the shortest decimal digits, and their power of ten,
	// that read back as `mantissa * 2^exponent`. Among the shortest ones they are the
	// closest to the value, and the even ones of two that are equally close. The
	// value below is only half as far away as the one above for a `near_below`
	// value, the lowest one with its exponent.
	fn shortest_decimal(mantissa u64, exponent int, near_below bool) (u64, int) {
		// The value is r / s, and the numbers that round to it lie between
		// (r - margin) / s and (r + margin * above) / s.
		above := if near_below { i64(2) } else { i64(1) }
		mut r := big_number(mantissa)
		mut s := big_number(1)
		mut margin := big_number(1)
		if exponent > 0 {
			big_scale(mut r, 2, exponent)
			big_scale(mut margin, 2, exponent)
		} else {
			big_scale(mut s, 2, -exponent)
		}
		big_mul_add(mut r, u64(above * 2), 0)
		big_mul_add(mut s, u64(above * 2), 0)
		// The ends of the range round to the value itself when its mantissa is even.
		ends_included := int(mantissa & 1 == 0)
		// Scale the value by a power of ten into the range from 0.1 to 1. The
		// multiplier is log10(2) * 2^18: the estimate is right or one too low.
		mut power := int((i64(bit_length(mantissa) + exponent - 1) * 78913) >> 18) + 1
		if power > 0 {
			big_scale(mut s, 10, power)
		} else {
			big_scale(mut r, 10, -power)
			big_scale(mut margin, 10, -power)
		}
		if big_compare(r, margin, above, s) + ends_included > 0 {
			big_mul_add(mut s, 10, 0)
			power++
		}
		shift := big_divisor_shift(s)
		big_scale(mut r, 2, shift)
		big_scale(mut s, 2, shift)
		big_scale(mut margin, 2, shift)
		mut digits := u64(0)
		for {
			big_mul_add(mut r, 10, 0)
			big_mul_add(mut margin, 10, 0)
			power--
			digits = digits * 10 + big_divide(mut r, s)
			low := big_compare(r, margin, 0, margin) - ends_included < 0
			high := big_compare(r, margin, above, s) + ends_included > 0
			if low || high {
				half := big_compare(r, r, 1, s)
				if !low || (high && (half > 0 || (half == 0 && digits & 1 == 1))) {
					digits++
				}
				break
			}
		}
		unsafe {
			r.free()
			s.free()
			margin.free()
		}
		return digits, power
	}

	// float_to_str formats the float with the given bits, whose mantissa takes
	// `mantissa_bits` of them, in scientific or in plain decimal notation.
	fn float_to_str(negative bool, biased_exponent int, fraction u64, mantissa_bits int, scientific bool) string {
		max_exponent := if mantissa_bits == 52 { 0x7ff } else { 0xff }
		if biased_exponent == max_exponent {
			return if fraction != 0 {
				'nan'
			} else if negative {
				'-inf'
			} else {
				'+inf'
			}
		}
		mut digits := u64(0)
		mut power := 0
		if biased_exponent != 0 || fraction != 0 {
			implicit_bit := u64(1) << u32(mantissa_bits)
			mantissa := if biased_exponent == 0 { fraction } else { fraction | implicit_bit }
			lowest := if biased_exponent == 0 { 1 } else { biased_exponent }
			exponent := lowest - max_exponent / 2 - mantissa_bits
			digits, power = shortest_decimal(mantissa, exponent, fraction == 0 && biased_exponent > 1)
		}
		for digits > 0 && digits % 10 == 0 {
			digits /= 10
			power++
		}
		mut text := []u8{cap: 32}
		mut divisor := u64(1)
		mut count := 1
		for digits / divisor >= 10 {
			divisor *= 10
			count++
		}
		if negative {
			text << `-`
		}
		mut point := count + power
		if scientific {
			point = 1
		} else if point <= 0 {
			text << `0`
			text << `.`
			for _ in point .. 0 {
				text << `0`
			}
		}
		for i in 0 .. count {
			if i == point && i > 0 {
				text << `.`
			}
			text << u8(`0` + digits / divisor % 10)
			divisor /= 10
		}
		if scientific {
			mut exp10 := count + power - 1
			if digits == 0 {
				exp10 = 0
			}
			text << `e`
			text << if exp10 < 0 { `-` } else { `+` }
			if exp10 < 0 {
				exp10 = -exp10
			}
			if exp10 >= 100 {
				text << u8(`0` + exp10 / 100)
			}
			text << u8(`0` + exp10 / 10 % 10)
			text << u8(`0` + exp10 % 10)
		} else if point >= count {
			for _ in count .. point {
				text << `0`
			}
			text << `.`
			text << `0`
		}
		result := text.bytestr()
		unsafe { text.free() }
		return result
	}

	fn f64_to_notation(f f64, scientific bool) string {
		bits := unsafe { *(&u64(&f)) }
		return float_to_str(bits >> 63 != 0, int((bits >> 52) & 0x7ff), bits & 0x000f_ffff_ffff_ffff,
			52, scientific)
	}

	fn f32_to_notation(f f32, scientific bool) string {
		bits := unsafe { *(&u32(&f)) }
		return float_to_str(bits >> 31 != 0, int((bits >> 23) & 0xff), u64(bits & 0x007f_ffff), 23,
			scientific)
	}

	// ftoa_long_64 returns `f` as a `string` in decimal notation.
	pub fn ftoa_long_64(f f64) string {
		return f64_to_notation(f, false)
	}

	// ftoa_64 returns `f` as a `string` in scientific notation.
	pub fn ftoa_64(f f64) string {
		return f64_to_notation(f, true)
	}

	// ftoa_long_32 returns `f` as a `string` in decimal notation.
	pub fn ftoa_long_32(f f32) string {
		return f32_to_notation(f, false)
	}

	// ftoa_32 returns `f` as a `string` in scientific notation.
	pub fn ftoa_32(f f32) string {
		return f32_to_notation(f, true)
	}

	// is_float_digit accepts decimal digits and separators between two digits.
	fn is_float_digit(s string, i int) bool {
		return s[i].is_digit() || (s[i] == `_` && i > 0 && i + 1 < s.len
			&& s[i - 1].is_digit() && s[i + 1].is_digit())
	}

	// round_ratio returns the bits of the f64 nearest to `r / s`, with ties to even.
	// A `sticky` ratio stands for a slightly larger number.
	fn round_ratio(mut r []u32, mut s []u32, sticky bool) u64 {
		// Find the scale that leaves 54 or 55 bits in the quotient, but at most one
		// bit below the lowest one of a subnormal value.
		mut scale := 54 - big_bit_length(r) + big_bit_length(s)
		if scale > 1075 {
			scale = 1075
		}
		// The long division below makes 55 quotient bits.
		if scale > 55 {
			big_scale(mut r, 2, scale - 55)
		} else {
			big_scale(mut s, 2, 55 - scale)
		}
		shift := big_divisor_shift(s)
		big_scale(mut r, 2, shift)
		big_scale(mut s, 2, shift)
		mut quotient := u64(0)
		for _ in 0 .. 5 {
			big_mul_add(mut r, 1 << 11, 0)
			quotient = quotient << 11 | big_divide(mut r, s)
		}
		dropped := if bit_length(quotient) > 54 { 2 } else { 1 }
		rest := quotient & ((u64(1) << u32(dropped)) - 1)
		half := u64(1) << u32(dropped - 1)
		mut mantissa := quotient >> u32(dropped)
		if rest > half || (rest == half && (sticky || r.len > 0 || mantissa & 1 == 1)) {
			mantissa++
		}
		// Adding the mantissa with its implicit bit, or with a carry out of it,
		// also steps the exponent.
		exponent := dropped - scale + 1074
		if exponent > 2045 || (exponent == 2045 && mantissa >> 53 != 0) {
			return u64(0x7ff0_0000_0000_0000)
		}
		return (u64(exponent) << 52) + mantissa
	}

	fn f64_with_bits(bits u64) f64 {
		return unsafe { *(&f64(&bits)) }
	}

	@[params]
	pub struct AtoF64Param {
	pub:
		allow_extra_chars bool // allow extra characters after number
		allow_overflow    bool // allow numbers too large for an f64, returning +inf or -inf for them
	}

	// atof64 parses a decimal string into an f64, including case-insensitive NaN
	// and signed Inf or Infinity. Underscores may separate digits.
	// Conversion rounds to the nearest f64 value, with ties to even.
	// Set allow_extra_chars to accept trailing characters after a decimal number, and
	// allow_overflow to get +inf or -inf for a number that is too large for an f64.
	pub fn atof64(s string, param AtoF64Param) !f64 {
		if s.len == 0 {
			return error('expected a number found an empty string')
		}
		infinity := u64(0x7ff0_0000_0000_0000)
		sign := if s[0] == `-` { u64(1) << 63 } else { u64(0) }
		mut i := if s[0] == `-` || s[0] == `+` { 1 } else { 0 }
		if i < s.len && byte_to_lower(s[i]) in [`i`, `n`] {
			word := s.to_lower_ascii()
			if word in ['inf', '+inf', '-inf', 'infinity', '+infinity', '-infinity'] {
				return f64_with_bits(sign | infinity)
			}
			if word == 'nan' {
				return f64_with_bits(0x7ff8_0000_0000_0000)
			}
		}
		// Read the digits as an integer times a power of ten.
		mut r := big_number(0)
		mut power := 0
		mut kept := 0
		mut truncated := false
		mut in_fraction := false
		mut has_digit := false
		mut chunk := u64(0)
		mut chunk_scale := u64(1)
		for i < s.len {
			c := s[i]
			if c == `.` && !in_fraction {
				in_fraction = true
				i++
				continue
			}
			if !is_float_digit(s, i) {
				break
			}
			i++
			if c == `_` {
				continue
			}
			has_digit = true
			if kept == max_parsed_digits {
				truncated = truncated || c != `0`
				power += if in_fraction { 0 } else { 1 }
				continue
			}
			power -= if in_fraction { 1 } else { 0 }
			if kept == 0 && c == `0` {
				continue
			}
			kept++
			chunk = chunk * 10 + u64(c - `0`)
			chunk_scale *= 10
			if chunk_scale == 1_000_000_000 {
				big_mul_add(mut r, chunk_scale, chunk)
				chunk = 0
				chunk_scale = 1
			}
		}
		if chunk_scale > 1 {
			big_mul_add(mut r, chunk_scale, chunk)
		}
		if !has_digit {
			unsafe { r.free() }
			return error('not a number')
		}
		if i < s.len && (s[i] == `e` || s[i] == `E`) {
			i++
			negative_power := i < s.len && s[i] == `-`
			if i < s.len && (s[i] == `-` || s[i] == `+`) {
				i++
			}
			has_digit = false
			mut written_power := 0
			for i < s.len && is_float_digit(s, i) {
				if s[i] != `_` {
					has_digit = true
					if written_power < 100_000_000 {
						written_power = written_power * 10 + int(s[i] - `0`)
					}
				}
				i++
			}
			if !has_digit {
				unsafe { r.free() }
				return error('not a number')
			}
			power += if negative_power { -written_power } else { written_power }
		}
		if i < s.len && !param.allow_extra_chars {
			unsafe { r.free() }
			return error('extra char after number')
		}
		mut bits := u64(0)
		// The number lies between 10^(kept + power - 1) and 10^(kept + power).
		if kept > 0 && kept + power > 310 {
			bits = infinity
		} else if kept > 0 && kept + power >= -324 {
			mut divisor := big_number(1)
			if power > 0 {
				big_scale(mut r, 10, power)
			} else {
				big_scale(mut divisor, 10, -power)
			}
			bits = round_ratio(mut r, mut divisor, truncated)
			unsafe { divisor.free() }
		}
		unsafe { r.free() }
		if bits == infinity && !param.allow_overflow {
			return error('strconv.atof64: parsing "' + s + '": value out of range')
		}
		return f64_with_bits(sign | bits)
	}
}
