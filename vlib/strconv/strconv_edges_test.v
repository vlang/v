module strconv

import math
import strings

// atof_quick saturates a huge exponent instead of wrapping it: a positive
// exponent is an infinity, a negative one a signed zero.
fn test_atof_quick_exponent_overflow_and_underflow() {
	assert atof_quick('1e400') == math.inf(1)
	assert atof_quick('-1e400') == math.inf(-1)
	assert atof_quick('1e-400') == 0.0
	neg_zero := atof_quick('-1e-400')
	assert neg_zero == 0.0
	assert math.signbit(neg_zero)
	// zeros at the start of the exponent digits are skipped, not counted
	assert atof_quick('1e0400') == math.inf(1)
	assert atof_quick('1e-0400') == 0.0
}

// The exponent tables end at 1e308 and 1e-323: the first exponent past each
// table must saturate instead of indexing one element past its end.
fn test_atof_quick_exponent_at_table_limit() {
	assert atof_quick('1e308') == 1e308
	assert atof_quick('1e309') == math.inf(1)
	assert atof_quick('-1e309') == math.inf(-1)
	assert atof_quick('1e-323') > 0.0
	assert atof_quick('1e-324') == 0.0
	neg_zero := atof_quick('-1e-324')
	assert neg_zero == 0.0
	assert math.signbit(neg_zero)
	// Exponents that do not fit in an int must not wrap back into the tables.
	assert atof_quick('1e9999999999999999999') == math.inf(1)
	assert atof_quick('-1e9999999999999999999') == math.inf(-1)
	assert atof_quick('1e18446744073709551626') == math.inf(1)
	assert atof_quick('1e-9999999999999999999') == 0.0
	assert atof_quick('1e-18446744073709551626') == 0.0
	// A zero mantissa stays zero, whatever the exponent is.
	assert atof_quick('0e309') == 0.0
	assert atof_quick('0e9999999999999999999') == 0.0
	neg_zero_mantissa := atof_quick('-0e309')
	assert neg_zero_mantissa == 0.0
	assert math.signbit(neg_zero_mantissa)
}

// A 65th binary digit overflows an u64, and parse_uint reports it.
fn test_binary_overflow_is_reported() {
	all_ones := '1'.repeat(65)
	n, code := common_parse_uint2(all_ones, 2, 64)
	assert n == max_u64
	assert code == -3
	if v := parse_uint(all_ones, 2, 64) {
		assert false, 'expected an overflow error, got ${v}'
	} else {
		assert err.msg().contains('integer overflow')
	}
}

// format_dec_sb writes a `+` sign before the zero padding, and before the
// digits when the padding is not zeros.
fn test_format_dec_sb_plus_sign() {
	mut sb := strings.new_builder(16)
	format_dec_sb(42, BF_param{
		len0:      6
		pad_ch:    `0`
		positive:  true
		sign_flag: true
	}, mut sb)
	assert sb.str() == '+00042'
	mut sb2 := strings.new_builder(16)
	format_dec_sb(42, BF_param{
		len0:      6
		pad_ch:    `*`
		positive:  true
		sign_flag: true
	}, mut sb2)
	assert sb2.str() == '***+42'
}

// add_thousands_sep keeps the edges of its input intact.
fn test_add_thousands_sep_edges() {
	assert add_thousands_sep('', Separator{}) == ''
	// without a decimal separator, the dot stays
	assert add_thousands_sep('1234.5', Separator{ integer: ',' }) == '1,234.5'
	assert add_thousands_sep('1234.5', ',') == '1,234.5'
}

// fxx_to_str_l_parse accepts an explicit plus sign on the mantissa.
fn test_fxx_to_str_l_parse_leading_plus() {
	assert fxx_to_str_l_parse('+2e+3') == '2000.0'
	assert fxx_to_str_l_parse_with_dot('+2e+3') == '2000.0'
}

// Invalid UTF-8 is never written between backquotes.
fn test_can_backquote_rejects_invalid_utf8() {
	assert !can_backquote('\xf0\x90\x80A')
	assert can_backquote('café')
}

// v_sprintf writes a pointer as `0x` and its address in hex.
fn test_sprintf_pointer() {
	assert unsafe { v_sprintf('%p', voidptr(0)) } == '0x0'
	x := 42
	s := unsafe { v_sprintf('%p', voidptr(&x)) }
	assert s.starts_with('0x')
	assert s.len > 2
	assert unsafe { v_sprintf('%p|%d', voidptr(0), 7) } == '0x0|7'
}

// A `+` sign is written before the zero padding of a number.
fn test_sprintf_plus_sign_with_zero_padding() {
	assert unsafe { v_sprintf('%+010.2f', 1.5) } == '+000001.50'
	assert unsafe { v_sprintf('%+010.2e', 1.5) } == '+01.50e+00'
	assert unsafe { v_sprintf('%+010d', 42) } == '+000000042'
}

// The `'` grouping flag is accepted, though digits are not grouped.
fn test_sprintf_quote_flag() {
	assert unsafe { v_sprintf("%'d", 1234567) } == '1234567'
}

// Byte classifiers used by the float parser.
fn test_atof_byte_classifiers() {
	assert is_digit(u8(`0`)) && is_digit(u8(`9`))
	assert !is_digit(u8(`/`)) && !is_digit(u8(`:`))
	for c in [u8(` `), `\t`, `\n`, `\v`, `\f`, `\r`] {
		assert is_space(c)
	}
	assert !is_space(u8(`a`)) && !is_space(u8(`0`))
	assert is_exp(u8(`e`)) && is_exp(u8(`E`))
	assert !is_exp(u8(`d`)) && !is_exp(u8(`0`))
}

fn test_bool_to_int() {
	assert bool_to_int(true) == 1
	assert bool_to_int(false) == 0
}
