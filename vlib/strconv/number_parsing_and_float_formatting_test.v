// Copyright (c) 2019-2024 V language community. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
import strconv
import math

fn test_atof_quick_parses_signed_decimals() {
	assert strconv.atof_quick('1.5') == 1.5
	assert strconv.atof_quick('-1.5') == -1.5
	assert strconv.atof_quick('+2.25') == 2.25
	assert strconv.atof_quick('.5') == 0.5
}

fn test_atof_quick_skips_leading_spaces() {
	assert strconv.atof_quick('  3.5') == 3.5
}

fn test_atof_quick_parses_zero() {
	assert strconv.atof_quick('0') == 0.0
	assert strconv.atof_quick('-0') == -0.0
}

fn test_atof_quick_parses_exponents() {
	assert strconv.atof_quick('1e3') == 1000.0
	assert strconv.atof_quick('1E3') == 1000.0
	assert strconv.atof_quick('1.5e-2') == 0.015
}

fn test_atof_quick_parses_signed_infinity() {
	assert strconv.atof_quick('inf') == math.inf(1)
	assert strconv.atof_quick('-inf') == math.inf(-1)
}

fn test_atof_quick_ignores_trailing_garbage() {
	// documented limitation: parsing stops at the first unexpected byte
	assert strconv.atof_quick('42abc') == 42.0
}

const test_invalid_i_words = ['invalid', 'indigo', 'info', 'infinity']!

fn test_l_parse_rejects_words_beginning_with_i() {
	for input in test_invalid_i_words {
		assert strconv.fxx_to_str_l_parse(input) == 'Float conversion error!!'
		assert strconv.fxx_to_str_l_parse_with_dot(input) == 'Float conversion error!!'
	}
}

fn test_ftoa_long_64_uses_long_decimal_notation() {
	assert strconv.ftoa_long_64(34.2) == '34.2'
	assert strconv.ftoa_long_64(0.0) == '0.0'
	assert strconv.ftoa_long_64(-12.5) == '-12.5'
	assert strconv.ftoa_long_64(123.1234567891011121) == '123.12345678910111'
}

const test_f32_centers = [f32(1e-12), 1e-9, 1e-6, 1e-4, 0.1, 0.2, 0.5, 1, 2, 5, 10, 1e6, 1e7, 1e9,
	1e12]!

fn test_around() {
	// do not pass 0
	for f in test_f32_centers {
		check_around(f, 1000)
	}
}

fn check_around(fval f32, total int) {
	check(fval, total)
	check(-fval, total)
}

fn check(fval f32, total int) {
	middle_bits := math.f32_bits(fval)
	start_bits := middle_bits - u32(total / 2)
	end_bits := middle_bits + u32(total / 2)
	min, max := if start_bits < end_bits { start_bits, end_bits } else { end_bits, start_bits }
	println('> check_around ${total} f32 values around fval: ${fval:26.12f}, middle_bits for fval: ${middle_bits:12} | min: ${min:12} | max: ${max:12}')
	for ux in min .. max {
		x := math.f32_from_bits(ux)
		if math.is_nan(x) {
			continue
		}
		uy := ux - 1
		y := math.f32_from_bits(uy)
		if x == y {
			continue
		}
		sx := x.str()
		sy := y.str()
		assert sx != sy, 'math.f32_from_bits(${ux})'
	}
}

// Large integral fixtures use the exact decimal values printed by C's `printf("%.*f")`.
// Fractional halfway cases below follow V's rounding away from zero.

const exact_1e300 = '1000000000000000052504760255204420248704468581108159154915854115511802457988908195786371375080447864043704443832883878176942523235360430575644792184786706982848387200926575803737830233794788090059368953234970799945081119038967640880074652742780142494579258788820056842838115669472196386865459400540160'

const exact_max_f64 = '179769313486231570814527423731704356798070567525844996598917476803157260780028538760589558632766878171540458953514382464234321326889464182768467546703537516986049910576551282076245490090389328944075868508455133942304583236903222948165808559332123348274797826204144723168738177180919299881250404026184124858368'

struct ExactInt {
	f      f64
	digits string
}

const exact_ints = [
	ExactInt{1e15, '1000000000000000'},
	ExactInt{1e16, '10000000000000000'},
	ExactInt{1e17, '100000000000000000'},
	ExactInt{1e18, '1000000000000000000'},
	ExactInt{1e19, '10000000000000000000'},
	ExactInt{1e20, '100000000000000000000'},
	ExactInt{1e21, '1000000000000000000000'},
	ExactInt{1e22, '10000000000000000000000'},
	ExactInt{1e23, '99999999999999991611392'},
	ExactInt{1e24, '999999999999999983222784'},
	ExactInt{1e25, '10000000000000000905969664'},
	ExactInt{1e300, exact_1e300},
	ExactInt{math.max_f64, exact_max_f64},
	// 2^52, 2^52 + 1, 2^53 - 1, 2^53, 2^55, 2^63, 2^64
	ExactInt{4503599627370496.0, '4503599627370496'},
	ExactInt{4503599627370497.0, '4503599627370497'},
	ExactInt{9007199254740991.0, '9007199254740991'},
	ExactInt{9007199254740992.0, '9007199254740992'},
	ExactInt{36028797018963968.0, '36028797018963968'},
	ExactInt{9223372036854775808.0, '9223372036854775808'},
	ExactInt{18446744073709551616.0, '18446744073709551616'},
	ExactInt{123456789012345678901234567890.0, '123456789012345677877719597056'},
	// an f32 has the same value as an f64
	ExactInt{f64(f32(1e20)), '100000002004087734272'},
]

fn test_v_sprintf_f_of_a_large_float_has_all_the_digits() {
	assert unsafe { strconv.v_sprintf('%f', 1e23) } == '99999999999999991611392.000000'
	assert unsafe { strconv.v_sprintf('%f', -1e23) } == '-99999999999999991611392.000000'
	assert unsafe { strconv.v_sprintf('%f', 1e300) } == exact_1e300 + '.000000'
	assert unsafe { strconv.v_sprintf('%F', 1e300) } == exact_1e300 + '.000000'
	assert unsafe { strconv.v_sprintf('%.0f|%.2f', 1e23, -1e24) } == '99999999999999991611392|-999999999999999983222784.00'
}

const test_negative_flags = [false, true]!

fn test_fixed_notation_of_exact_integers() {
	for x in exact_ints {
		assert strconv.f64_to_str_lnd1(x.f, 0) == x.digits
		assert strconv.f64_to_str_lnd1(x.f, 2) == x.digits + '.00'
		assert strconv.f64_to_str_lnd1(x.f, 6) == x.digits + '.000000'
		for neg in test_negative_flags {
			f := if neg { -x.f } else { x.f }
			sign := if neg { '-' } else { '' }
			// format_fl and format_fl_old take the sign from their parameters
			p0 := strconv.BF_param{
				len1:     0
				positive: !neg
			}
			p6 := strconv.BF_param{
				len1:     6
				positive: !neg
			}
			assert strconv.format_fl(f, p0) == sign + x.digits
			assert strconv.format_fl(f, p6) == sign + x.digits + '.000000'
			assert strconv.format_fl_old(f, p0) == sign + x.digits
			assert strconv.format_fl_old(f, p6) == sign + x.digits + '.000000'
			assert unsafe { strconv.v_sprintf('%.0f', f) } == sign + x.digits
			assert unsafe { strconv.v_sprintf('%.2f', f) } == sign + x.digits + '.00'
			assert unsafe { strconv.v_sprintf('%f', f) } == sign + x.digits + '.000000'
		}
	}
	assert strconv.f64_to_str_lnd1(-1e23, 2) == '-99999999999999991611392.00'
	assert strconv.f64_to_str_lnd1(1e23, 40) == '99999999999999991611392.' + '0'.repeat(40)
	assert strconv.f64_to_str_lnd1(math.max_f64, 400) == exact_max_f64 + '.' + '0'.repeat(400)
}

fn test_format_fl_pads_an_exact_integer() {
	assert strconv.format_fl(1e23, strconv.BF_param{ len0: 30, len1: 2 }) == '    99999999999999991611392.00'
	assert strconv.format_fl(1e23, strconv.BF_param{ len0: 30, len1: 2, align: .left }) == '99999999999999991611392.00    '
	assert strconv.format_fl(-1e23, strconv.BF_param{
		len0:     30
		len1:     2
		pad_ch:   `0`
		positive: false
	}) == '-00099999999999999991611392.00'
	assert strconv.format_fl(1e23, strconv.BF_param{ len1: 1, sign_flag: true }) == '+99999999999999991611392.0'
	assert strconv.format_fl_old(1e23, strconv.BF_param{ len0: 30, len1: 2 }) == '    99999999999999991611392.00'
}

// dec_double doubles the decimal number in `digits`, that has its last digit first.
fn dec_double(mut digits []u8) {
	mut carry := u8(0)
	for i in 0 .. digits.len {
		d := digits[i] * 2 + carry
		digits[i] = d % 10
		carry = d / 10
	}
	if carry > 0 {
		digits << carry
	}
}

fn dec_str(digits []u8) string {
	mut s := []u8{cap: digits.len}
	for i := digits.len - 1; i >= 0; i-- {
		s << digits[i] + `0`
	}
	return s.bytestr()
}

const test_f64_fractions = [u64(0), 0xfffffffffffff, 0x5555555555555, 0x999999999999a, 0x123456789abcd,
	0x8000000000001]!

// Every f64 from 2^52 on is `mant * 2^shift`, with a `mant` of 53 bits and a `shift` of 0 to 971.
// The expected digits come from doubling the decimal digits of `mant`, `shift` times.
fn test_exact_integers_of_every_exponent() {
	for fraction in test_f64_fractions {
		mant := (u64(1) << 52) | fraction
		mut digits := []u8{}
		for m := mant; m > 0; m /= 10 {
			digits << u8(m % 10)
		}
		for shift in 0 .. 972 {
			f := math.f64_from_bits((u64(1075 + shift) << 52) | fraction)
			expected := dec_str(digits)
			assert strconv.f64_to_str_lnd1(f, 0) == expected, 'fraction: ${fraction:x}, shift: ${shift}'
			if shift % 97 == 0 {
				assert unsafe { strconv.v_sprintf('%.3f', -f) } == '-' + expected + '.000'
			}
			dec_double(mut digits)
		}
	}
}

fn test_precision_0_of_a_float_that_rounds_to_a_multiple_of_100() {
	assert strconv.f64_to_str_lnd1(99.5, 0) == '100'
	assert strconv.f64_to_str_lnd1(199.5, 0) == '200'
	assert strconv.f64_to_str_lnd1(999.5, 0) == '1000'
	assert strconv.f64_to_str_lnd1(99999.5, 0) == '100000'
	assert unsafe { strconv.v_sprintf('%.0f', 99.5) } == '100'
	assert unsafe { strconv.v_sprintf('%.0f', -999.5) } == '-1000'
	assert strconv.format_fl(99.5, strconv.BF_param{ len1: 0 }) == '100'
	// these were right already
	assert strconv.f64_to_str_lnd1(9.5, 0) == '10'
	assert strconv.f64_to_str_lnd1(239.5, 0) == '240'
	assert strconv.f64_to_str_lnd1(100.0, 0) == '100'
}

// Preserve the exact binary-value rounding already supported below 2^52.
fn test_floats_below_2_pow_52_keep_exact_binary_rounding() {
	assert strconv.f64_to_str_lnd1(0.1, 20) == '0.10000000000000000555'
	assert strconv.f64_to_str_lnd1(-0.125, 2) == '-0.13'
	assert strconv.f64_to_str_lnd1(math.f64_from_bits(u64(1) << 63), 3) == '-0.000'
	assert strconv.f64_to_str_lnd1(4503599627370495.5, 1) == '4503599627370495.5'
	assert strconv.f64_to_str_lnd1(4503599627370495.5, 0) == '4503599627370496'
	assert strconv.f64_to_str_lnd1(0.125, 2) == '0.13'
	assert unsafe { strconv.v_sprintf('%f|%.2f', 123456.789, 1e15) } == '123456.789000|1000000000000000.00'
}

const test_special_float_strings = ['inf', '+inf', '-inf', 'nan']!

// The special-value guard skipped the exponent letter only when the value
// started with a sign, so unsigned inf puts its i at index 0 where the
// guard did not look for it. Both l_parse functions then fell into the digit
// parser and returned 'Float conversion error!!'.
fn test_l_parse_passes_through_every_special_value() {
	for input in test_special_float_strings {
		assert strconv.fxx_to_str_l_parse(input) == input, input
		assert strconv.fxx_to_str_l_parse_with_dot(input) == input, input
	}
}

// The expected values are the ones that C's `printf("%.*e", n_digit, x)` prints. The listed
// cases are those in which the shortest decimal digits of `x`, that the functions work on,
// lead to the same result as its exact value (see the doc comments of the two functions).

struct F64PadCase {
	x       f64
	n_digit int
	want    string
}

struct F32PadCase {
	x       f32
	n_digit int
	want    string
}

const pad_smallest_normal_f64 = math.f64_from_bits(0x0010_0000_0000_0000)
const largest_subnormal_f64 = math.f64_from_bits(0x000f_ffff_ffff_ffff)
const smallest_subnormal_f64 = math.f64_from_bits(1)
const pad_smallest_normal_f32 = math.f32_from_bits(0x0080_0000)
const largest_subnormal_f32 = math.f32_from_bits(0x007f_ffff)
const smallest_subnormal_f32 = math.f32_from_bits(1)

fn check_f64(cases []F64PadCase) {
	for c in cases {
		got := strconv.f64_to_str_pad(c.x, c.n_digit)
		assert got == c.want, 'f64_to_str_pad(${c.x}, ${c.n_digit})'
	}
}

fn check_f32(cases []F32PadCase) {
	for c in cases {
		got := strconv.f32_to_str_pad(c.x, c.n_digit)
		assert got == c.want, 'f32_to_str_pad(${c.x}, ${c.n_digit})'
	}
}

fn test_f64_to_str_pad_ordinary_values() {
	check_f64([
		F64PadCase{1.0, 0, '1e+00'},
		F64PadCase{1.0, 1, '1.0e+00'},
		F64PadCase{1.0, 2, '1.00e+00'},
		F64PadCase{1.0, 8, '1.00000000e+00'},
		F64PadCase{1.0, 17, '1.00000000000000000e+00'},
		F64PadCase{-1.0, 0, '-1e+00'},
		F64PadCase{-1.0, 2, '-1.00e+00'},
		F64PadCase{0.5, 0, '5e-01'},
		F64PadCase{0.5, 1, '5.0e-01'},
		F64PadCase{1.5, 0, '2e+00'},
		F64PadCase{1.5, 1, '1.5e+00'},
		F64PadCase{1.5, 17, '1.50000000000000000e+00'},
		F64PadCase{-1.5, 0, '-2e+00'},
		F64PadCase{-1.5, 1, '-1.5e+00'},
		F64PadCase{123456.0, 0, '1e+05'},
		F64PadCase{123456.0, 1, '1.2e+05'},
		F64PadCase{123456.0, 2, '1.23e+05'},
		F64PadCase{123456.0, 3, '1.235e+05'},
		F64PadCase{123456.0, 8, '1.23456000e+05'},
		F64PadCase{123456.0, 17, '1.23456000000000000e+05'},
		F64PadCase{1234.5678, 0, '1e+03'},
		F64PadCase{1234.5678, 1, '1.2e+03'},
		F64PadCase{1234.5678, 2, '1.23e+03'},
		F64PadCase{1234.5678, 3, '1.235e+03'},
		F64PadCase{1234.5678, 7, '1.2345678e+03'},
		F64PadCase{1234.5678, 8, '1.23456780e+03'},
		F64PadCase{1234.5678, 16, '1.2345678000000000e+03'},
		F64PadCase{-1234.5678, 2, '-1.23e+03'},
		F64PadCase{0.1, 0, '1e-01'},
		F64PadCase{0.1, 1, '1.0e-01'},
		F64PadCase{0.1, 8, '1.00000000e-01'},
		F64PadCase{3.14159, 0, '3e+00'},
		F64PadCase{3.14159, 1, '3.1e+00'},
		F64PadCase{3.14159, 2, '3.14e+00'},
		F64PadCase{3.14159, 3, '3.142e+00'},
		F64PadCase{3.14159, 8, '3.14159000e+00'},
		F64PadCase{0.000123456, 0, '1e-04'},
		F64PadCase{0.000123456, 2, '1.23e-04'},
		F64PadCase{0.000123456, 8, '1.23456000e-04'},
		F64PadCase{6.02214076e23, 0, '6e+23'},
		F64PadCase{6.02214076e23, 2, '6.02e+23'},
		F64PadCase{6.02214076e23, 8, '6.02214076e+23'},
		F64PadCase{1e23, 0, '1e+23'},
		F64PadCase{1e23, 1, '1.0e+23'},
		F64PadCase{1e23, 8, '1.00000000e+23'},
	])
}

// the rounding to `n_digit` digits carries into a new leading digit in most of these
fn test_f64_to_str_pad_rounding_carry() {
	check_f64([
		F64PadCase{9.5, 0, '1e+01'},
		F64PadCase{9.5, 1, '9.5e+00'},
		F64PadCase{9.5, 17, '9.50000000000000000e+00'},
		F64PadCase{-9.5, 0, '-1e+01'},
		F64PadCase{9.95, 0, '1e+01'},
		F64PadCase{9.95, 2, '9.95e+00'},
		F64PadCase{9.95, 8, '9.95000000e+00'},
		F64PadCase{-9.95, 0, '-1e+01'},
		F64PadCase{99.5, 0, '1e+02'},
		F64PadCase{99.5, 1, '1.0e+02'},
		F64PadCase{99.5, 2, '9.95e+01'},
		F64PadCase{999984.0, 0, '1e+06'},
		F64PadCase{999984.0, 1, '1.0e+06'},
		F64PadCase{999984.0, 2, '1.00e+06'},
		F64PadCase{999984.0, 3, '1.000e+06'},
		F64PadCase{999984.0, 7, '9.9998400e+05'},
		F64PadCase{999984.0, 8, '9.99984000e+05'},
		F64PadCase{999984.0, 17, '9.99984000000000000e+05'},
		F64PadCase{-999984.0, 0, '-1e+06'},
		F64PadCase{-999984.0, 1, '-1.0e+06'},
		F64PadCase{0.99996, 0, '1e+00'},
		F64PadCase{0.99996, 1, '1.0e+00'},
		F64PadCase{0.99996, 2, '1.00e+00'},
		F64PadCase{0.99996, 3, '1.000e+00'},
		F64PadCase{0.99996, 7, '9.9996000e-01'},
		F64PadCase{0.99996, 8, '9.99960000e-01'},
		F64PadCase{-0.99996, 3, '-1.000e+00'},
		F64PadCase{999999.0, 0, '1e+06'},
		F64PadCase{999999.0, 1, '1.0e+06'},
		F64PadCase{999999.0, 2, '1.00e+06'},
		F64PadCase{999999.0, 3, '1.000e+06'},
		F64PadCase{999999.0, 7, '9.9999900e+05'},
	])
}

fn test_f64_to_str_pad_zero() {
	check_f64([
		F64PadCase{0.0, 0, '0e+00'},
		F64PadCase{0.0, 1, '0.0e+00'},
		F64PadCase{0.0, 2, '0.00e+00'},
		F64PadCase{0.0, 8, '0.00000000e+00'},
		F64PadCase{0.0, 17, '0.00000000000000000e+00'},
		F64PadCase{-0.0, 0, '-0e+00'},
		F64PadCase{-0.0, 1, '-0.0e+00'},
		F64PadCase{-0.0, 2, '-0.00e+00'},
		F64PadCase{-0.0, 8, '-0.00000000e+00'},
		F64PadCase{-0.0, 17, '-0.00000000000000000e+00'},
	])
}

fn test_f64_to_str_pad_limits() {
	check_f64([
		F64PadCase{math.max_f64, 0, '2e+308'},
		F64PadCase{math.max_f64, 1, '1.8e+308'},
		F64PadCase{math.max_f64, 2, '1.80e+308'},
		F64PadCase{math.max_f64, 8, '1.79769313e+308'},
		F64PadCase{math.max_f64, 16, '1.7976931348623157e+308'},
		F64PadCase{pad_smallest_normal_f64, 0, '2e-308'},
		F64PadCase{pad_smallest_normal_f64, 1, '2.2e-308'},
		F64PadCase{pad_smallest_normal_f64, 2, '2.23e-308'},
		F64PadCase{pad_smallest_normal_f64, 8, '2.22507386e-308'},
		F64PadCase{pad_smallest_normal_f64, 16, '2.2250738585072014e-308'},
		F64PadCase{largest_subnormal_f64, 0, '2e-308'},
		F64PadCase{largest_subnormal_f64, 1, '2.2e-308'},
		F64PadCase{largest_subnormal_f64, 2, '2.23e-308'},
		F64PadCase{largest_subnormal_f64, 8, '2.22507386e-308'},
		F64PadCase{smallest_subnormal_f64, 0, '5e-324'},
		F64PadCase{-smallest_subnormal_f64, 0, '-5e-324'},
	])
}

fn test_f32_to_str_pad_ordinary_values() {
	check_f32([
		F32PadCase{1.0, 0, '1e+00'},
		F32PadCase{1.0, 1, '1.0e+00'},
		F32PadCase{1.0, 2, '1.00e+00'},
		F32PadCase{1.0, 8, '1.00000000e+00'},
		F32PadCase{1.0, 17, '1.00000000000000000e+00'},
		F32PadCase{-1.0, 0, '-1e+00'},
		F32PadCase{-1.0, 2, '-1.00e+00'},
		F32PadCase{0.5, 0, '5e-01'},
		F32PadCase{0.5, 1, '5.0e-01'},
		F32PadCase{1.5, 0, '2e+00'},
		F32PadCase{1.5, 1, '1.5e+00'},
		F32PadCase{1.5, 8, '1.50000000e+00'},
		F32PadCase{-1.5, 0, '-2e+00'},
		F32PadCase{-1.5, 1, '-1.5e+00'},
		F32PadCase{123456.0, 0, '1e+05'},
		F32PadCase{123456.0, 1, '1.2e+05'},
		F32PadCase{123456.0, 2, '1.23e+05'},
		F32PadCase{123456.0, 3, '1.235e+05'},
		F32PadCase{123456.0, 8, '1.23456000e+05'},
		F32PadCase{1234.5678, 0, '1e+03'},
		F32PadCase{1234.5678, 1, '1.2e+03'},
		F32PadCase{1234.5678, 2, '1.23e+03'},
		F32PadCase{1234.5678, 3, '1.235e+03'},
		F32PadCase{1234.5678, 7, '1.2345677e+03'},
		F32PadCase{-1234.5678, 2, '-1.23e+03'},
		F32PadCase{0.1, 0, '1e-01'},
		F32PadCase{0.1, 1, '1.0e-01'},
		F32PadCase{0.1, 7, '1.0000000e-01'},
		F32PadCase{3.14159, 0, '3e+00'},
		F32PadCase{3.14159, 1, '3.1e+00'},
		F32PadCase{3.14159, 2, '3.14e+00'},
		F32PadCase{3.14159, 3, '3.142e+00'},
		F32PadCase{0.000123456, 0, '1e-04'},
		F32PadCase{0.000123456, 2, '1.23e-04'},
		F32PadCase{0.000123456, 7, '1.2345600e-04'},
		F32PadCase{6.02214076e23, 0, '6e+23'},
		F32PadCase{6.02214076e23, 2, '6.02e+23'},
		F32PadCase{6.02214076e23, 7, '6.0221406e+23'},
		F32PadCase{1e23, 0, '1e+23'},
		F32PadCase{1e23, 1, '1.0e+23'},
		F32PadCase{1e23, 3, '1.000e+23'},
	])
}

// the rounding to `n_digit` digits carries into a new leading digit in most of these
fn test_f32_to_str_pad_rounding_carry() {
	check_f32([
		F32PadCase{9.5, 0, '1e+01'},
		F32PadCase{9.5, 1, '9.5e+00'},
		F32PadCase{9.5, 8, '9.50000000e+00'},
		F32PadCase{-9.5, 0, '-1e+01'},
		F32PadCase{9.95, 0, '1e+01'},
		F32PadCase{9.95, 2, '9.95e+00'},
		F32PadCase{9.95, 3, '9.950e+00'},
		F32PadCase{-9.95, 0, '-1e+01'},
		F32PadCase{99.5, 0, '1e+02'},
		F32PadCase{99.5, 1, '1.0e+02'},
		F32PadCase{99.5, 2, '9.95e+01'},
		F32PadCase{999984.0, 0, '1e+06'},
		F32PadCase{999984.0, 1, '1.0e+06'},
		F32PadCase{999984.0, 2, '1.00e+06'},
		F32PadCase{999984.0, 3, '1.000e+06'},
		F32PadCase{999984.0, 7, '9.9998400e+05'},
		F32PadCase{999984.0, 8, '9.99984000e+05'},
		F32PadCase{999984.0, 17, '9.99984000000000000e+05'},
		F32PadCase{-999984.0, 0, '-1e+06'},
		F32PadCase{-999984.0, 1, '-1.0e+06'},
		F32PadCase{0.99996, 0, '1e+00'},
		F32PadCase{0.99996, 1, '1.0e+00'},
		F32PadCase{0.99996, 2, '1.00e+00'},
		F32PadCase{0.99996, 3, '1.000e+00'},
		F32PadCase{-0.99996, 3, '-1.000e+00'},
		F32PadCase{999999.0, 0, '1e+06'},
		F32PadCase{999999.0, 1, '1.0e+06'},
		F32PadCase{999999.0, 2, '1.00e+06'},
		F32PadCase{999999.0, 3, '1.000e+06'},
		F32PadCase{999999.0, 7, '9.9999900e+05'},
	])
}

fn test_f32_to_str_pad_zero() {
	check_f32([
		F32PadCase{0.0, 0, '0e+00'},
		F32PadCase{0.0, 1, '0.0e+00'},
		F32PadCase{0.0, 2, '0.00e+00'},
		F32PadCase{0.0, 8, '0.00000000e+00'},
		F32PadCase{0.0, 17, '0.00000000000000000e+00'},
		F32PadCase{-0.0, 0, '-0e+00'},
		F32PadCase{-0.0, 1, '-0.0e+00'},
		F32PadCase{-0.0, 2, '-0.00e+00'},
		F32PadCase{-0.0, 8, '-0.00000000e+00'},
		F32PadCase{-0.0, 17, '-0.00000000000000000e+00'},
	])
}

fn test_f32_to_str_pad_limits() {
	check_f32([
		F32PadCase{math.max_f32, 0, '3e+38'},
		F32PadCase{math.max_f32, 1, '3.4e+38'},
		F32PadCase{math.max_f32, 2, '3.40e+38'},
		F32PadCase{math.max_f32, 7, '3.4028235e+38'},
		F32PadCase{pad_smallest_normal_f32, 0, '1e-38'},
		F32PadCase{pad_smallest_normal_f32, 1, '1.2e-38'},
		F32PadCase{pad_smallest_normal_f32, 2, '1.18e-38'},
		F32PadCase{pad_smallest_normal_f32, 7, '1.1754944e-38'},
		F32PadCase{largest_subnormal_f32, 0, '1e-38'},
		F32PadCase{largest_subnormal_f32, 1, '1.2e-38'},
		F32PadCase{largest_subnormal_f32, 2, '1.18e-38'},
		F32PadCase{largest_subnormal_f32, 7, '1.1754942e-38'},
		F32PadCase{smallest_subnormal_f32, 0, '1e-45'},
		F32PadCase{-smallest_subnormal_f32, 0, '-1e-45'},
	])
}

fn test_to_str_pad_inf_and_nan() {
	assert strconv.f64_to_str_pad(math.inf(1), 3) == '+inf'
	assert strconv.f64_to_str_pad(math.inf(-1), 3) == '-inf'
	assert strconv.f64_to_str_pad(math.nan(), 3) == 'nan'
	assert strconv.f32_to_str_pad(f32(math.inf(1)), 3) == '+inf'
	assert strconv.f32_to_str_pad(f32(math.inf(-1)), 3) == '-inf'
	assert strconv.f32_to_str_pad(f32(math.nan()), 3) == 'nan'
}

// a negative `n_digit` is the same as 0
fn test_to_str_pad_negative_n_digit() {
	assert strconv.f64_to_str_pad(1234.5, -1) == '1e+03'
	assert strconv.f64_to_str_pad(0.0, -1) == '0e+00'
	assert strconv.f32_to_str_pad(1234.5, -1) == '1e+03'
	assert strconv.f32_to_str_pad(0.0, -1) == '0e+00'
}

// the zeros that are appended must fit in the buffer of the result
fn test_to_str_pad_many_digits() {
	assert strconv.f64_to_str_pad(1.5, 60) == '1.5' + '0'.repeat(59) + 'e+00'
	assert strconv.f64_to_str_pad(-0.0, 60) == '-0.' + '0'.repeat(60) + 'e+00'
	assert strconv.f32_to_str_pad(1.5, 60) == '1.5' + '0'.repeat(59) + 'e+00'
	assert strconv.f32_to_str_pad(-0.0, 60) == '-0.' + '0'.repeat(60) + 'e+00'
	assert strconv.f32_to_str_pad(math.max_f32, 60) == '3.4028235' + '0'.repeat(53) + 'e+38'
}

// f32_to_str and f64_to_str round with the same code
fn test_to_str_rounding_carry() {
	assert strconv.f64_to_str(999984.0, 1) == '1.0e+06'
	assert strconv.f64_to_str(9.5, 0) == '1e+01'
	assert strconv.f64_to_str(0.99996, 3) == '1.000e+00'
	assert strconv.f32_to_str(999984.0, 1) == '1.0e+06'
	assert strconv.f32_to_str(9.5, 0) == '1e+01'
	assert strconv.f32_to_str(0.99996, 3) == '1.000e+00'
	assert strconv.f32_to_str(1.0, 0) == '1e+00'
	assert strconv.f32_to_str(-1234.5, 0) == '-1e+03'
	assert f64(999984.0).strsci(1) == '1.0e+06'
	assert f32(999984.0).strsci(1) == '1.0e+06'
}

fn test_v_sprintf_e_zero_and_rounding_carry() {
	assert unsafe { strconv.v_sprintf('%e', 0.0) } == '0.000000e+00'
	assert unsafe { strconv.v_sprintf('%.0e', 0.0) } == '0e+00'
	assert unsafe { strconv.v_sprintf('%.1e', 0.0) } == '0.0e+00'
	assert unsafe { strconv.v_sprintf('%+.1e', 0.0) } == '+0.0e+00'
	assert unsafe { strconv.v_sprintf('%.1E', 0.0) } == '0.0E+00'
	assert unsafe { strconv.v_sprintf('[%12.3e]', 0.0) } == '[   0.000e+00]'
	assert unsafe { strconv.v_sprintf('[%-12.3e]', 0.0) } == '[0.000e+00   ]'
	assert unsafe { strconv.v_sprintf('[%012.3e]', 0.0) } == '[0000.000e+00]'
	assert unsafe { strconv.v_sprintf('%.0e', 9.5) } == '1e+01'
	assert unsafe { strconv.v_sprintf('%.1e', 999984.0) } == '1.0e+06'
	assert unsafe { strconv.v_sprintf('%.1e', -999984.0) } == '-1.0e+06'
	assert unsafe { strconv.v_sprintf('%+.2e', 999984.0) } == '+1.00e+06'
	assert unsafe { strconv.v_sprintf('%.3E', 0.99996) } == '1.000E+00'
	assert unsafe { strconv.v_sprintf('[%12.3e]', 999984.0) } == '[   1.000e+06]'
	assert unsafe { strconv.v_sprintf('[%012.3e]', -999984.0) } == '[-001.000e+06]'
	// no rounding carry
	assert unsafe { strconv.v_sprintf('%e', 999984.0) } == '9.999840e+05'
	assert unsafe { strconv.v_sprintf('%.3e', -1234.5678) } == '-1.235e+03'
}

fn test_format_es_zero_and_rounding_carry() {
	assert strconv.format_es(0.0, strconv.BF_param{ len1: 0 }) == '0e+00'
	assert strconv.format_es(0.0, strconv.BF_param{ len1: 1 }) == '0.0e+00'
	assert strconv.format_es(0.0, strconv.BF_param{ len1: 3, sign_flag: true }) == '+0.000e+00'
	assert strconv.format_es(0.0, strconv.BF_param{ len1: 3, rm_tail_zero: true }) == '0e+00'
	assert strconv.format_es(0.0, strconv.BF_param{ len0: 12, len1: 3 }) == '   0.000e+00'
	assert strconv.format_es(999984.0, strconv.BF_param{ len1: 0 }) == '1e+06'
	assert strconv.format_es(999984.0, strconv.BF_param{ len1: 1 }) == '1.0e+06'
	assert strconv.format_es(-999984.0, strconv.BF_param{ len1: 1, positive: false }) == '-1.0e+06'
	assert strconv.format_es(999984.0, strconv.BF_param{ len1: 3, rm_tail_zero: true }) == '1e+06'
	assert strconv.format_es(0.99996, strconv.BF_param{ len0: 12, len1: 3 }) == '   1.000e+00'
}

fn test_float_strings_keep_independent_storage() {
	values := [f64(-0.125), 0.0, 1.5, 123456.75]
	expected := ['-0.125', '0.0', '1.5', '123456.75']
	mut saved := []string{}
	for value in values {
		saved << strconv.f64_to_str_l(value)
	}
	for i in 0 .. 1024 {
		assert strconv.f64_to_str_l(f64(i) + 0.5).ends_with('.5')
	}
	gc_collect()
	assert saved == expected
}

fn test_scientific_float_buffers_preserve_large_padding() {
	short := strconv.f64_to_str(1.25, 18)
	wide := strconv.f64_to_str_pad(1.25, 128)
	single := strconv.f32_to_str(f32(-1.25), 8)
	integer := strconv.f32_to_str(f32(7), 0)
	assert short == '1.25e+00'
	assert wide == '1.25' + '0'.repeat(126) + 'e+00'
	assert single == '-1.25e+00'
	assert integer == '7e+00'
	assert strconv.fxx_to_str_l_parse('1.25e+128').len == 131
	assert strconv.fxx_to_str_l_parse_with_dot('1.25e-128').len == 132
	gc_collect()
	assert short == '1.25e+00'
	assert wide.ends_with('e+00')
	assert single == '-1.25e+00'
	assert integer == '7e+00'
}

fn test_f32_rounding_carries_into_the_exponent() {
	assert strconv.f32_to_str(f32(9.75), 0) == '1e+01'
	assert strconv.f32_to_str(f32(-9.75), 0) == '-1e+01'
	assert strconv.f32_to_str(f32(99.75), 1) == '1.0e+02'
	assert strconv.f32_to_str_pad(f32(1.25), 128) == '1.25' + '0'.repeat(126) + 'e+00'
}

// Perform tests against basic check done on fn test_atou_common_check()
// used from atou_common.
fn test_atou_common_check() {
	// Parsing of these strings should fail on all types.
	ko := [
		'', // Empty string
		'+', // Only sign
		'-10', // - sign
		'_', // Only Underscore
		'_10', // Start with underscore
		'+_10', // Start with underscore after sign.
		'-_16', // Start with underscore after sign.
		'123_', // End with underscore
		'+12_3_', // Sign with trailing underscore
	]

	for v in ko {
		if r := strconv.atou(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string "${v}" should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for : "${v}')
			assert true
		}
	}
}

// Performs tests on possible errors from atou_common function.
// Function called from atou_common are tested above.
fn test_atou_common() {
	struct StrUint {
		str_value  string
		uint_value u64
	}

	ok := [
		StrUint{'0', 0},
		StrUint{'+0', 0},
		StrUint{'1', 1},
		StrUint{'+3_14159', 314159},
		StrUint{'1_00_1', 1001},
		StrUint{'+1_024', 1024},
		StrUint{'123_456_789', 123456789},
		StrUint{'00000006', 6},
		StrUint{'+0_0_0_0_0_0_0_6', 6},
		StrUint{'2147483647', 2147483647},
		StrUint{'+4294967295', 4294967295}, // max u32 bits
		StrUint{'+18446744073709551615', 18446744073709551615}, // max u64 bits
	]

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atou_common(v.str_value, max_u64)! == v.uint_value
	}

	// Parsing of these values should fail !
	ko := [
		'+1_2A', // Non radix 10 character.
		'++A', // double sign.
		'1__0', // 2 consecutive underscore
		'+18446744073709551616', // u64 overflow by 1.
	]

	for v in ko {
		if r := strconv.atou_common(v, max_u64) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} integer extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for: "${v} -> ${err}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over u8 type.
fn test_atou8() {
	struct StrU8 {
		str_value  string
		uint_value u8
	}

	ok := [
		StrU8{'0', 0},
		StrU8{'+0', 0},
		StrU8{'1', 1},
		StrU8{'+39', 39},
		StrU8{'1_23', 123},
		StrU8{'00000006', 6},
		StrU8{'+0_0_0_0_0_0_0_6', 6},
		StrU8{'255', 255}, // max u8
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atou8(v.str_value)! == v.uint_value
	}

	// Parsing of these values should fail !
	ko := [
		'256', // Overflow by one
		'+65535', // overflow of superior type.
	]

	for v in ko {
		if r := strconv.atou8(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} integer extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for: "${v} -> ${err}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over u16 type.
fn test_atou16() {
	struct StrU16 {
		str_value  string
		uint_value u16
	}

	ok := [
		StrU16{'0', 0},
		StrU16{'+0', 0},
		StrU16{'1', 1},
		StrU16{'+16384', 16384},
		StrU16{'1_23', 123},
		StrU16{'00000006', 6},
		StrU16{'+0_0_0_0_0_0_0_6', 6},
		StrU16{'+3_2_7_6_8', 32768},
		StrU16{'65535', 65535}, // max u16
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atou16(v.str_value)! == v.uint_value
	}

	// Parsing of these values should fail !
	ko := [
		'65536', // Overflow by one
		'+4294967295', // overflow of superior type.
	]

	for v in ko {
		if r := strconv.atou16(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} integer extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for: "${v} -> ${err}')
			assert true
		}
	}
}

// atou method acts actually with u32 boundary. In the future int may be mapped on 32/64bits
// depending on machine architecture. That's why we provide atou/atou32 code and tests.
fn test_atou() {
	struct StrU32 {
		str_value  string
		uint_value u32
	}

	ok := [
		StrU32{'0', 0},
		StrU32{'+0', 0},
		StrU32{'1', 1},
		StrU32{'+3_14159', 314159},
		StrU32{'1_00_1', 1001},
		StrU32{'+1_024', 1024},
		StrU32{'123_456_789', 123456789},
		StrU32{'00000006', 6},
		StrU32{'+0_0_0_0_0_0_0_6', 6},
		StrU32{'2147483647', 2147483647},
		StrU32{'+4294967295', 4294967295}, // max u32 bits
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atou(v.str_value)! == v.uint_value
	}

	// Parsing of these values should fail !
	ko := [
		'4294967296', // Overflow by one
		'+18446744073709551615', // overflow of superior type.
	]

	for v in ko {
		if r := strconv.atou(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} integer extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for: "${v} -> ${err}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over u64 type.
fn test_atou32() {
	struct StrU32 {
		str_value  string
		uint_value u32
	}

	ok := [
		StrU32{'0', 0},
		StrU32{'+0', 0},
		StrU32{'1', 1},
		StrU32{'+3_14159', 314159},
		StrU32{'1_00_1', 1001},
		StrU32{'+1_024', 1024},
		StrU32{'123_456_789', 123456789},
		StrU32{'00000006', 6},
		StrU32{'+0_0_0_0_0_0_0_6', 6},
		StrU32{'2147483647', 2147483647},
		StrU32{'+4294967295', 4294967295}, // max u32 bits
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atou32(v.str_value)! == v.uint_value
	}

	// Parsing of these values should fail !
	ko := [
		'4294967296', // Overflow by one
		'+18446744073709551615', // overflow of superior type.
	]

	for v in ko {
		if r := strconv.atou32(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} integer extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for: "${v} -> ${err}')
			assert true
		}
	}
}

// performs numeric (bounds) tests over u64 type.
fn test_atou64() {
	struct StrU64 {
		str_value  string
		uint_value u64
	}

	ok := [
		StrU64{'0', 0},
		StrU64{'+0', 0},
		StrU64{'1', 1},
		StrU64{'+3_14159', 314159},
		StrU64{'1_00_1', 1001},
		StrU64{'+1_024', 1024},
		StrU64{'123_456_789', 123456789},
		StrU64{'00000006', 6},
		StrU64{'+0_0_0_0_0_0_0_6', 6},
		StrU64{'2147483647', 2147483647},
		StrU64{'+18446744073709551615', 18446744073709551615}, // max u64 bits
	]!

	// Check that extracted int value matches its string.
	for v in ok {
		// println('Parsing ${v.str_value} should equals ${v.int_value}')
		assert strconv.atou64(v.str_value)! == v.uint_value
	}

	// Parsing of these values should fail !
	ko := [
		'18446744073709551616', // Overflow by one
		'+184467440214748364773709551615', // Large overflow .
		'430943843908439083411', // Overflow that wraps without falling under oldx (issue #27102).
	]

	for v in ko {
		if r := strconv.atou64(v) {
			// These conversions should fail so force assertion !
			assert false, 'The string ${v} integer extraction should not succeed or be considered as valid ${r}).'
		} else {
			// println('Parsing fails as it should for: "${v} -> ${err}')
			assert true
		}
	}
}

const test_negative_unsigned_inputs = ['-1', '-42', '-0']!

fn test_atou_negative_value_error_names_the_input() {
	for input in test_negative_unsigned_inputs {
		strconv.atou(input) or {
			assert err.msg() == 'strconv.atou: parsing "${input}": negative value'
			continue
		}
		assert false, 'atou should fail for ${input}'
	}
	strconv.atou8('-7') or {
		assert err.msg() == 'strconv.atou: parsing "-7": negative value'
		return
	}
	assert false, 'atou8 should fail for -7'
}
