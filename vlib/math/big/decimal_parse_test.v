module big

fn test_decimal_parse_boundaries() {
	ten := integer_from_int(10)
	prefixes := ['', '+', '-']!
	mut previous_size := 0
	mut next_magnitude := one_int
	for size in [1, 2, 8, 9, 10, 17, 18, 19, 20, 99, 100, 143, 144, 145, 287, 288, 289, 575, 576,
		577, 1000, 1151, 1152, 1153, 2000, 10_000, 16_383, 16_384, 16_385, 18_432, 18_433]! {
		// Use powers of ten as the reference for these patterned inputs.
		zeros := '0'.repeat(size)
		power := '1' + zeros[1..]
		// Adjacent sizes share a power of ten.
		magnitude := if size == previous_size + 1 { next_magnitude } else { ten.pow(u32(size - 1)) }
		next_magnitude = magnitude * ten
		previous_size = size
		magnitudes := [zero_int, next_magnitude - one_int, magnitude, next_magnitude + one_int]!
		first_prefix := if size < 10_000 { 0 } else { 2 }
		for i, text in [zeros, '9'.repeat(size), power, power + '1']! {
			for j in first_prefix .. prefixes.len {
				prefix := prefixes[j]
				input := if prefix == '' { text } else { prefix + text }
				expected := if prefix == '-' { magnitudes[i].neg() } else { magnitudes[i] }
				value := integer_from_string(input)!
				assert value == expected
				assert !value.is_const
				assert integer_from_radix(input, 10)! == expected
			}
		}
	}
}

fn test_decimal_parse_limb_boundaries() {
	for limbs in [1, 2, 3, 15, 16, 17, 64, 65, 907, 908, 1024]! {
		power := one_int.left_shift(u32(limbs * digit_bits))
		// A positive power of two ends in 2, 4, 6 or 8. Only the last digit
		// changes for its neighbors, and both signs share the same magnitude.
		text := power.str()
		prefix := text[..text.len - 1]
		last := text[text.len - 1]
		inputs := [prefix + (last - 1).ascii_str(), text, prefix + (last + 1).ascii_str()]!
		for i, value in [power - one_int, power, power + one_int]! {
			assert integer_from_string(inputs[i])! == value
			assert integer_from_string('-' + inputs[i])! == value.neg()
		}
	}
}

// Keep the regular parser as the reference, but combine large inputs
// in halves so it never has to scale a long prefix for each 18 digits.
fn decimal_reference(input string, mut scales map[int]Integer) Integer {
	if input.len <= 2500 {
		return integer_from_regular_string(input, 10)
	}
	mid := input.len / 2
	hi := decimal_reference(input[..mid], mut scales)
	lo := decimal_reference(input[mid..], mut scales)
	// Equal-width halves share a scale. A doubled width needs just one square.
	width := input.len - mid
	if width !in scales {
		scales[width] = if width % 2 == 0 && width / 2 in scales {
			half := scales[width / 2]
			half * half
		} else {
			integer_from_int(10).pow(u32(width))
		}
	}
	return hi * scales[width] + lo
}

fn test_decimal_parse_random() {
	mut scales := map[int]Integer{}
	mut seed := u64(0xbb67ae8584caa73b)
	for size in [20, 100, 1000, 10_000, 40_000]! {
		mut text := []u8{len: size}
		for i in 0 .. size {
			seed ^= seed << 13
			seed ^= seed >> 7
			seed ^= seed << 17
			text[i] = u8(seed % 10) + `0`
		}
		input := text.bytestr()
		value := integer_from_string(input)!
		expected := decimal_reference(input, mut scales)
		assert value == expected
		assert value.str() == input.trim_left('0')
	}
}

fn test_decimal_parse_validation() {
	for input, expected in {
		'':     'math.big: No digits in the given string'
		'+':    'math.big: No digits in the given string'
		'-':    'math.big: No digits in the given string'
		' 1':   'math.big: Invalid character 32'
		'1 ':   'math.big: Invalid character 32'
		'1_0':  'math.big: Invalid character 95'
		'1.0':  'math.big: Invalid character 46'
		'1e2':  'math.big: Invalid character 101 for base 10'
		'1a':   'math.big: Invalid character 97 for base 10'
		'--1':  'math.big: Invalid character 45'
		'+-1':  'math.big: Invalid character 45'
		'+0x1': 'math.big: Invalid character 120 for base 10'
		'1/2':  'math.big: Invalid character 47'
		'1:2':  'math.big: Invalid character 58'
	} {
		if _ := integer_from_string(input) {
			assert false
		} else {
			assert err.msg() == expected
		}
	}
}

fn test_decimal_parse_validation_after_long_prefix() {
	zeros := '0'.repeat(1000)
	cases := {
		'_A': 'math.big: Invalid character 95'
		'/0': 'math.big: Invalid character 47'
		':0': 'math.big: Invalid character 58'
		'A_': 'math.big: Invalid character 97 for base 10'
	}
	for sign in ['', '+', '-']! {
		prefix := sign + zeros
		for suffix, expected in cases {
			input := prefix + suffix
			if _ := integer_from_string(input) {
				assert false
			} else {
				assert err.msg() == expected
			}
			if _ := integer_from_radix(input, 10) {
				assert false
			} else {
				assert err.msg() == expected
			}
		}
	}
}
