module big

// Each block of 18 decimal digits fits in one 60-bit limb. Format it
// with native integer arithmetic to keep the reference independent of decimal_str.
fn decimal_magnitude(value Integer) string {
	divisor := integer_from_u64(1_000_000_000_000_000_000)
	mut current := value
	mut chunks := []string{}
	for current >= divisor {
		quotient, remainder := current.div_mod(divisor)
		block := remainder.digits[0] or { u64(0) }
		chunks << '${block:018}'
		current = quotient
	}
	chunks << (current.digits[0] or { u64(0) }).str()
	return chunks.reverse().join('')
}

fn check_decimal_pair_text(value Integer, expected string) {
	check_decimal_text(value, expected)
	check_decimal_text(value.neg(), if value.signum == 0 { '0' } else { '-' + expected })
}

fn check_decimal_text(value Integer, expected string) {
	assert value.str() == expected
	assert value.radix_str(10) == expected
	assert (integer_from_string(expected) or { panic(err) }) == value
}

// A positive power of two ends in 2, 4, 6 or 8, so neither neighbor
// needs a carry or borrow beyond the last decimal digit.
fn power_of_two_boundary_texts(power Integer) []string {
	text := decimal_magnitude(power)
	prefix := text[..text.len - 1]
	last := text[text.len - 1]
	return [prefix + (last - 1).ascii_str(), text, prefix + (last + 1).ascii_str()]
}

fn test_decimal_boundaries() {
	check_decimal_text(zero_int, '0')
	ten := integer_from_int(10)
	for exp in [0, 1, 8, 9, 10, 17, 18, 19, 20, 99, 100, 143, 144, 145, 287, 288, 289, 575, 576,
		577, 1000, 1151, 1152, 1153, 2000, 10_000]! {
		power := ten.pow(u32(exp))
		// The three decimal strings follow directly from the exponent.
		zeros := '0'.repeat(exp)
		check_decimal_pair_text(power - one_int, if exp == 0 { '0' } else { '9'.repeat(exp) })
		check_decimal_pair_text(power, '1' + zeros)
		check_decimal_pair_text(power + one_int, if exp == 0 { '2' } else { '1' + zeros[1..] + '1' })
	}
	for limbs in [1, 2, 3, 15, 16, 17, 31, 32, 33, 63, 64, 65, 69, 70, 71, 359, 360, 361, 554]! {
		power := one_int.left_shift(u32(limbs * digit_bits))
		texts := power_of_two_boundary_texts(power)
		for i, value in [power - one_int, power, power + one_int]! {
			check_decimal_pair_text(value, texts[i])
		}
	}
}

fn test_decimal_large_boundaries() {
	// These values have a known decimal text, so they need no comparison with the slower formatter.
	exp := 20_000
	power := integer_from_int(10).pow(u32(exp))
	power_text := '1' + '0'.repeat(exp)
	assert (power - one_int).str() == '9'.repeat(exp)
	assert power.str() == power_text
	assert (power + one_int).str() == '1' + '0'.repeat(exp - 1) + '1'
	assert power.neg().str() == '-' + power_text
}

fn test_decimal_random() {
	mut seed := u64(0x6a09e667f3bcc909)
	for limbs in [1, 2, 6, 15, 16, 17, 31, 32, 33, 56, 111, 554]! {
		mut digits := []u64{len: limbs}
		for _ in 0 .. 5 {
			for i in 0 .. limbs {
				seed ^= seed << 13
				seed ^= seed >> 7
				seed ^= seed << 17
				digits[i] = seed & max_digit
			}
			digits[limbs - 1] |= 1
			value := Integer{ digits: digits, signum: 1 }
			check_decimal_pair_text(value, decimal_magnitude(value))
		}
	}
}

fn test_decimal_other_radices() {
	for text in ['0', '1', '-1', '1234567890123456789012345678901234567890', '-1000000000000000001'] {
		value := integer_from_string(text)!
		assert value.str() == text
		for radix in 2 .. 37 {
			old := if value.signum == 0 { '0' } else { value.general_radix_str(radix) }
			assert value.radix_str(u32(radix)) == old
			assert integer_from_radix(old, u32(radix))! == value
		}
		assert value.radix_str(0) == '0'
	}
}

fn test_decimal_split_boundaries() {
	ten := integer_from_int(10)
	for exp in [144, 288, 576, 1152, 2304]! {
		power := ten.pow(u32(exp))
		remainders := [zero_int, one_int, power - one_int]!
		// Multiplication by 10^exp leaves exactly exp digits for the remainder.
		zeros := '0'.repeat(exp)
		suffixes := [zeros, zeros[1..] + '1', '9'.repeat(exp)]!
		for limbs in [1, 2, power.digits.len - 1, power.digits.len]! {
			q := one_int.left_shift(u32(limbs * digit_bits))
			prefixes := power_of_two_boundary_texts(q)
			for j, quotient in [q - one_int, q, q + one_int]! {
				multiple := quotient * power
				prefix := prefixes[j]
				for i, remainder in remainders {
					value := multiple + remainder
					check_decimal_text(value, prefix + suffixes[i])
				}
			}
		}
	}
}

fn test_decimal_signum_values() {
	for signum in [-2, -1, 0, 1, 2] {
		for value in [Integer{ signum: signum }, integer_from_bytes([u8(123)], signum: signum)] {
			old := if signum == 0 { '0' } else { value.general_radix_str(10) }
			assert value.str() == old
		}
	}
}

fn test_decimal_non_normalized_digits() {
	for limbs in [1, 2, 3, 15, 16, 17, 32]! {
		mut digits := []u64{len: limbs}
		mut expected_digits := []u64{len: limbs}
		for low in [u64(0), 1, 123, 999_999_999, 1_000_000_000, max_digit]! {
			digits[0] = low
			expected_digits[0] = low
			low_text := low.str()
			for signum in [-2, -1, 0, 1, 2]! {
				value := Integer{ digits: digits, signum: signum }
				expected := if signum == 0 {
					'0'
				} else if signum == -1 {
					'-' + low_text
				} else {
					low_text
				}
				assert value.str() == expected
				assert value.radix_str(10) == expected
				assert value.digits == expected_digits
			}
		}
	}
}
