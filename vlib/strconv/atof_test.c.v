import strconv
import math

/**********************************************************************
*
* String to float Test
*
**********************************************************************/

fn test_atof() {
	//
	// test set
	//

	// float64
	src_num := [
		f64(0.3),
		-0.3,
		0.004,
		-0.004,
		0.0,
		-0.0,
		31234567890123,
		0.01,
		2000,
		-300,
	]

	// strings
	src_num_str := [
		'0.3',
		'-0.3',
		'0.004',
		'-0.004',
		'0.0',
		'-0.0',
		'31234567890123',
		'1e-2',
		'+2e+3',
		'-3.0e+2',
	]

	// check conversion case 1 string <=> string
	for c, x in src_num {
		// slow atof
		val := strconv.atof64(src_num_str[c]) or { panic(err) }
		assert val.strlong() == x.strlong()

		// quick atof
		mut s1 := (strconv.atof_quick(src_num_str[c]).str())
		mut s2 := (x.str())
		delta := s1.f64() - s2.f64()
		// println("${s1} ${s2} ${delta}")
		assert delta < f64(1e-16)

		// test C.atof
		n1 := x.strsci(18)
		n2 := f64(C.atof(&char(src_num_str[c].str))).strsci(18)
		// println("${n1} ${n2}")
		assert n1 == n2
	}

	// check conversion case 2 string <==> f64
	// we don't test atof_quick because we already know the rounding error
	for c, x in src_num_str {
		b := src_num[c].strlong()
		value := strconv.atof64(x) or { panic(err) }
		a1 := value.strlong()
		assert a1 == b
	}

	// special cases
	mut f1 := f64(0.0)
	mut ptr := unsafe { &u64(&f1) }
	ptr = unsafe { &u64(&f1) }

	// double_plus_zero
	f1 = 0.0
	assert *ptr == u64(0x0000000000000000)
	// double_minus_zero
	f1 = -0.0
	assert *ptr == u64(0x8000000000000000)
	println('DONE!')
}

fn test_atof_subnormal() {
	// Test subnormal (denormalized) float numbers and edge cases
	// These are very small numbers close to the f64 minimum
	// IMPORTANT: Compare with hardcoded f64 literals, not .f64() which uses the same parser

	// Normal numbers
	assert strconv.atof64('1.0e-250') or { panic('parse error') } == 1.0e-250
	assert strconv.atof64('2.5e-260') or { panic('parse error') } == 2.5e-260

	// Transition zone
	assert strconv.atof64('1.0e-300') or { panic('parse error') } == 1.0e-300
	assert strconv.atof64('2.2250738585072014e-308') or { panic('parse error') } == 2.2250738585072014e-308

	// Subnormal numbers (these fail without the fix)
	assert strconv.atof64('1.23e-308') or { panic('parse error') } == 1.23e-308
	assert strconv.atof64('1.0e-310') or { panic('parse error') } == 1.0e-310
	assert strconv.atof64('5.0e-320') or { panic('parse error') } == 5.0e-320
	assert strconv.atof64('5e-324') or { panic('parse error') } == 5e-324

	// Negative subnormal
	assert strconv.atof64('-1.0e-320') or { panic('parse error') } == -1.0e-320
}

fn test_atof_small_decimal_with_many_leading_zeroes() {
	assert strconv.atof64('0.0000000000000000005') or { panic('parse error') } == strconv.atof64('5e-19') or {
		panic('parse error')
	}
	assert strconv.atof64('-0.0000000000000000005') or { panic('parse error') } == strconv.atof64('-5e-19') or {
		panic('parse error')
	}
}

fn test_atof_errors() {
	if x := strconv.atof64('') {
		eprintln('> x: ${x}')
		assert false // strconv.atof64 should have failed
	} else {
		assert err.str() == 'expected a number found an empty string'
	}
	if x := strconv.atof64('####') {
		eprintln('> x: ${x}')
		assert false // strconv.atof64 should have failed
	} else {
		assert err.str() == 'not a number'
	}
	if x := strconv.atof64('uu577.01') {
		eprintln('> x: ${x}')
		assert false // strconv.atof64 should have failed
	} else {
		assert err.str() == 'not a number'
	}
	if x := strconv.atof64('123.33xyz') {
		eprintln('> x: ${x}')
		assert false // strconv.atof64 should have failed
	} else {
		assert err.str() == 'extra char after number'
	}
}

fn test_atof_special_values() {
	for input in ['inf', '+inf', 'Inf', 'INF', 'infinity', '+Infinity', 'iNfInItY'] {
		assert math.is_inf(strconv.atof64(input)!, 1)
	}
	for input in ['-inf', '-INF', '-Infinity'] {
		assert math.is_inf(strconv.atof64(input)!, -1)
	}
	for input in ['nan', 'NaN', 'NAN'] {
		assert math.is_nan(strconv.atof64(input)!)
	}
}

// Numbers whose magnitude exceeds the f64 range, with and without an exponent.
const atof_overflow_inputs = ['1.7976931348623159e308', '1.8e308', '2e308', '1e309', '1e310', '1e400',
	'0.001e312', '1_0e3_99', '1e2147483647', '1e99999999999999999999', '1' + '0'.repeat(309),
	'17976931348623159' + '0'.repeat(292), '1' + '0'.repeat(400) + '.5']

fn test_atof_overflow_is_an_error() {
	// The largest finite f64, and the values that still round to it, are in range.
	max_f64_bits := u64(0x7fefffffffffffff)
	for input in ['1.7976931348623157e308', '1.7976931348623158e308',
		'17976931348623157' + '0'.repeat(292)] {
		assert math.f64_bits(strconv.atof64(input)!) == max_f64_bits, input
		assert math.f64_bits(strconv.atof64('-' + input)!) == max_f64_bits | (u64(1) << 63), input
	}
	assert strconv.atof64('1' + '0'.repeat(308))! == 1e308
	for input in atof_overflow_inputs {
		for s in [input, '+' + input, '-' + input] {
			if value := strconv.atof64(s) {
				assert false, '${s} parsed as ${value}'
			} else {
				assert err.msg() == 'strconv.atof64: parsing "${s}": value out of range'
			}
		}
	}
	// Trailing characters do not hide the overflow of the number before them.
	if value := strconv.atof64('1e400 units', allow_extra_chars: true) {
		assert false, 'parsed as ${value}'
	} else {
		assert err.msg() == 'strconv.atof64: parsing "1e400 units": value out of range'
	}
}

fn test_atof_allow_overflow_returns_infinity() {
	for input in atof_overflow_inputs {
		unsigned := strconv.atof64(input, allow_overflow: true)!
		positive := strconv.atof64('+' + input, allow_overflow: true)!
		negative := strconv.atof64('-' + input, allow_overflow: true)!
		assert math.f64_bits(unsigned) == strconv.double_plus_infinity, input
		assert math.f64_bits(positive) == strconv.double_plus_infinity, input
		assert math.f64_bits(negative) == strconv.double_minus_infinity, input
	}
	with_unit := strconv.atof64('1e400 units', allow_extra_chars: true, allow_overflow: true)!
	assert math.is_inf(with_unit, 1)
	// allow_overflow changes nothing else: finite values, and the other errors.
	assert strconv.atof64('1.5', allow_overflow: true)! == 1.5
	largest := strconv.atof64('1.7976931348623157e308', allow_overflow: true)!
	assert math.f64_bits(largest) == u64(0x7fefffffffffffff)
	for input in ['', '1e', 'x', '1e400 units'] {
		if value := strconv.atof64(input, allow_overflow: true) {
			assert false, '${input} parsed as ${value}'
		}
	}
}

fn test_atof_extra_chars_with_extreme_exponents() {
	for input in ['1e99999999999999999999 units', '-1e99999999999999999999 units'] {
		if value := strconv.atof64(input, allow_extra_chars: true) {
			assert false, '${input} parsed as ${value}'
		} else {
			assert err.msg() == 'strconv.atof64: parsing "${input}": value out of range'
		}
		value := strconv.atof64(input, allow_extra_chars: true, allow_overflow: true)!
		assert math.is_inf(value, if input[0] == `-` { -1 } else { 1 })
	}
	for input in ['1e-99999999999999999999 units', '0e99999999999999999999 units',
		'0e-99999999999999999999 units'] {
		assert math.f64_bits(strconv.atof64(input, allow_extra_chars: true)!) == strconv.double_plus_zero
		assert math.f64_bits(strconv.atof64('-' + input, allow_extra_chars: true)!) == strconv.double_minus_zero
	}
}

fn test_atof_infinity_spellings_are_not_an_overflow() {
	for param in [strconv.AtoF64Param{}, strconv.AtoF64Param{
		allow_overflow: true
	}] {
		for input in ['inf', '+inf', 'Inf', 'INF', 'infinity', '+Infinity'] {
			value := strconv.atof64(input, param)!
			assert math.f64_bits(value) == strconv.double_plus_infinity, input
		}
		for input in ['-inf', '-INF', '-infinity', '-Infinity'] {
			value := strconv.atof64(input, param)!
			assert math.f64_bits(value) == strconv.double_minus_infinity, input
		}
	}
}

fn test_atof_underflow_is_not_an_error() {
	// A number too small for an f64 rounds to a signed zero, without an error.
	for input in ['1e-400', '2e-324', '1e-2147483647', '1e-99999999999999999999',
		'0.' + '0'.repeat(400) + '1'] {
		assert math.f64_bits(strconv.atof64(input)!) == strconv.double_plus_zero, input
		assert math.f64_bits(strconv.atof64('-' + input)!) == strconv.double_minus_zero, input
	}
	// The smallest subnormal is still reached.
	assert math.f64_bits(strconv.atof64('5e-324')!) == u64(1)
	// A zero mantissa is zero, whatever the exponent is.
	assert math.f64_bits(strconv.atof64('0e400')!) == strconv.double_plus_zero
	assert math.f64_bits(strconv.atof64('-0.0e999999')!) == strconv.double_minus_zero
}

fn test_string_f64_and_f32_keep_infinity_on_overflow() {
	// `string.f64()` and `string.f32()` have no error to return.
	assert math.is_inf('1e400'.f64(), 1)
	assert math.is_inf('-1e400'.f64(), -1)
	assert math.is_inf('1e400 units'.f64(), 1)
	assert math.is_inf(f64('1e400'.f32()), 1)
	assert math.is_inf(f64('-1e400'.f32()), -1)
}

fn test_atof_digit_separators() {
	assert strconv.atof64('1_000')! == 1000
	assert strconv.atof64('-1_234.5_6')! == -1234.56
	assert strconv.atof64('1_0e+1_0')! == 1e11
	assert strconv.atof64('0_0.0_1')! == 0.01
	assert strconv.atof64('.1_2')! == 0.12
}

fn test_atof_invalid_syntax() {
	for input in [' ', ' 1', '\t1', '\n1', '+', '-', '.', '+.', '-.', '-+1', '1e', '1e+', '1e-',
		'.e1', '_1', '1_', '1__0', '1_.0', '1._0', '1_e1', '1e_1', '1e1_', '+nan', '-nan', 'infx',
		'nanx', '1 2', '1\x00'] {
		if value := strconv.atof64(input) {
			assert false, '${input} parsed as ${value}'
		}
	}
	for input in ['+', '-', '.', ' ', ' 1', '-+1', '1e', '1e-'] {
		if value := strconv.atof64(input, allow_extra_chars: true) {
			assert false, '${input} parsed as ${value}'
		}
	}
	assert strconv.atof64('1.5units', allow_extra_chars: true)! == 1.5
	assert strconv.atof64('-0')!.str() == '-0.0'
}

fn test_atof_rounds_once_with_guard_and_sticky_bits() {
	// Compare IEEE 754 bits directly, without parsing expected floating-point literals.
	cases := {
		'9007199254740993':        u64(0x4340000000000000)
		'9007199254740995':        u64(0x4340000000000002)
		'9007199254740997':        u64(0x4340000000000002)
		'1e23':                    u64(0x44b52d02c7e14af6)
		'9007199254740993.01':     u64(0x4340000000000001)
		'9007199254740992.99':     u64(0x4340000000000000)
		'9007199254740994.99':     u64(0x4340000000000001)
		'18014398509481983':       u64(0x4350000000000000)
		'2.2250738585072012e-308': u64(0x0010000000000000)
		'2.4703282292062327e-324': u64(0x0000000000000000)
		'2.4703282292062328e-324': u64(0x0000000000000001)
		'1.7976931348623157e308':  u64(0x7fefffffffffffff)
	}
	for input, expected in cases {
		assert math.f64_bits(strconv.atof64(input)!) == expected, input
		assert math.f64_bits(strconv.atof64('-' + input)!) == expected | (u64(1) << 63), input
	}
	assert math.f64_bits(strconv.atof64('9_007_199_254_740_993')!) == u64(0x4340000000000000)
	assert math.f64_bits(strconv.atof64('1e23 units', allow_extra_chars: true)!) ==
		u64(0x44b52d02c7e14af6)
}

fn test_atof_rounds_long_digit_strings_correctly() {
	// Inputs with more significant digits than the 18 digit mantissa holds:
	// the dropped digits decide the rounding for these (from #34880).
	cases := {
		'0.045717618637287311296265962094964':                                 u64(0x3fa7684cb9cbda33)
		'0.75927519486452127470188399280002170':                               u64(0x3fe84bfb7e536dbe)
		'0.287039874859535443807861019842315603374':                           u64(0x3fd25edc7ecadb57)
		'0.106457126829817873363596079763230269':                              u64(0x3fbb40c636290257)
		'1234567890123456789012':                                              u64(0x4450bb448ec2f608)
		'0.00000000000000000000000000000000000000000123456789012345678901234': u64(0x373b8822fe28e680)
		'9007199254740993.0000000000000000001':                                u64(0x4340000000000001)
		'2.2250738585072011e-308':                                             u64(0x000fffffffffffff)
	}
	for input, expected in cases {
		assert math.f64_bits(strconv.atof64(input)!) == expected, input
		assert math.f64_bits(strconv.atof64('-' + input)!) == expected | (u64(1) << 63), input
	}
}

fn test_atof_rounds_exactly_at_a_midpoint_with_many_digits() {
	// 1 + 2^-53 is exactly halfway between 1.0 and the next f64 up, and needs
	// more digits than the mantissa holds to write it down. Ties round to even,
	// and one extra digit on either side decides the other two cases.
	midpoint := '1.00000000000000011102230246251565404236316680908203125'
	assert math.f64_bits(strconv.atof64(midpoint)!) == u64(0x3ff0000000000000)
	assert math.f64_bits(strconv.atof64(midpoint + '1')!) == u64(0x3ff0000000000001)
	assert math.f64_bits(strconv.atof64(midpoint[..midpoint.len - 1] + '4')!) == u64(0x3ff0000000000000)
}

// The exact value of 2^-1075, halfway between zero and the smallest subnormal f64.
const smallest_subnormal_half_digits = '24703282292062327208828439643411068618252990130716238221279284125033775363510437' +
	'59326499181808179961898982823477228588654633283551779698981993873980053909390631' +
	'50356595155702263922908583924491051844359318028499365361525003193704576782492193' +
	'65623669863658480757001585769269903706311928279558551332927834338409351978015531' +
	'24659726357957462276646527282722005637400648549997709659947045402082816622623785' +
	'73934507363390079677619305775067401763246736009689513405355374585166611342237666' +
	'78604162159680461914467291840300530057530849048765391711386591646239524912623653' +
	'88187963623937328042389101867234849766823508986338858792562830275599565752445550' +
	'72551893136908362547791869486679949683240497058210285131854513962138377228261454' +
	'37693412532098591327667236328125'

fn test_atof_rounds_long_subnormal_midpoints() {
	d := smallest_subnormal_half_digits
	midpoint := d[..1] + '.' + d[1..] + 'e-324'
	assert math.f64_bits(strconv.atof64(midpoint)!) == u64(0)
	assert math.f64_bits(strconv.atof64(midpoint.replace('e', '1e'))!) == u64(1)
	below := d[..1] + '.' + d[1..d.len - 1] + '4e-324'
	assert math.f64_bits(strconv.atof64(below)!) == u64(0)
	assert math.f64_bits(strconv.atof64('1.23456789012345678901234567890123456789e-320')!) == u64(0x9c3)
}

fn test_atof_rounds_digits_past_the_exact_prefix() {
	// More than 800 significant digits: the digits past the kept prefix only
	// decide whether the number is above an exact midpoint.
	midpoint := '1.00000000000000011102230246251565404236316680908203125'
	zeros := '0'.repeat(900)
	assert math.f64_bits(strconv.atof64(midpoint + zeros)!) == u64(0x3ff0000000000000)
	assert math.f64_bits(strconv.atof64(midpoint + zeros + '1')!) == u64(0x3ff0000000000001)
	// The same with the dropped digits in the integer part: 2^53 + 1 is halfway
	// between 2^53 and 2^53 + 2.
	int_mid := '9007199254740993'
	assert math.f64_bits(strconv.atof64(int_mid + zeros + 'e-900')!) == u64(0x4340000000000000)
	assert math.f64_bits(strconv.atof64(int_mid + zeros + '1e-901')!) == u64(0x4340000000000001)
	assert math.f64_bits(strconv.atof64(int_mid + '0'.repeat(899) + '100000e-905')!) == u64(0x4340000000000001)
}

fn test_atof_long_digit_inputs_stay_cheap() {
	// The exact rounding check runs for every input with more than 18 significant
	// digits, which can come from untrusted text (string.f64(), json2). Building
	// the midpoint one digit multiplication at a time took about 6 ms per parse
	// in a debug build for these inputs; this loop would then take minutes.
	cases := {
		'1.23456789012345678901234567890e-310': u64(0x16b9f4d3cd48)
		'1.23456789012345678901234567890e-300': u64(0x1aa74fe1c1e8908)
		'1.23456789012345678901234567890e300':  u64(0x7e3d7ee8bcbbd352)
	}
	for _ in 0 .. 10000 {
		for input, expected in cases {
			assert math.f64_bits(strconv.atof64(input)!) == expected
		}
	}
}

fn test_atof_round_trips_shortest_format_near_decimal_ties() {
	// 1e23 is exactly halfway between adjacent f64 values before ties-to-even rounding.
	// Test the formatter/parser pair as well as neighboring values on both sides.
	for center in [u64(0x44b52d02c7e14af6), u64(0x4340000000000000), u64(0x4350000000000000)] {
		for offset in -8 .. 9 {
			bits := u64(i64(center) + offset)
			for sign in [u64(0), u64(1) << 63] {
				expected := bits | sign
				value := math.f64_from_bits(expected)
				shortest := strconv.f64_to_str(value, 17)
				assert math.f64_bits(strconv.atof64(shortest)!) == expected, shortest
			}
		}
	}
	assert strconv.f64_to_str(math.f64_from_bits(u64(0x44b52d02c7e14af6)), 17) == '1e+23'
	assert math.f64_bits(strconv.atof64('1e+23')!) == u64(0x44b52d02c7e14af6)
}
