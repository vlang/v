module strconv

import math
import strings

fn test_format_str_pads_to_len0() {
	p := BF_param{
		len0:   8
		pad_ch: ` `
	}
	assert format_str('hi', p) == '      hi'
	assert format_str('12345678', p) == '12345678'
	assert format_str('123456789', p) == '123456789'
}

fn test_format_str_pad_ch_and_align() {
	right := BF_param{
		len0:   8
		pad_ch: `*`
	}
	assert format_str('hi', right) == '******hi'
	left := BF_param{
		len0:   8
		pad_ch: `*`
		align:  .left
	}
	assert format_str('hi', left) == 'hi******'
}

fn test_format_str_ignores_len0_at_or_below_visible_length() {
	zero := BF_param{
		len0: 0
	}
	assert format_str('hi', zero) == 'hi'
	shorter := BF_param{
		len0: 1
	}
	assert format_str('hi', shorter) == 'hi'
	exact := BF_param{
		len0: 2
	}
	assert format_str('hi', exact) == 'hi'
}

fn test_format_str_default_len0_returns_unchanged() {
	// BF_param{} defaults len0 to -1, which must not pad.
	assert format_str('hi', BF_param{}) == 'hi'
}

fn test_format_str_counts_utf8_runes_as_one_column() {
	p := BF_param{
		len0:   6
		pad_ch: `.`
	}
	assert format_str('ána', p) == '...ána'
	assert format_str('año', p) == '...año'
}

fn test_format_str_sb_matches_format_str() {
	right := BF_param{
		len0:   8
		pad_ch: ` `
	}
	left := BF_param{
		len0:   8
		pad_ch: `*`
		align:  .left
	}
	mut sb := strings.new_builder(16)
	format_str_sb('hi', right, mut sb)
	sb.write_u8(`|`)
	format_str_sb('hi', left, mut sb)
	sb.write_u8(`|`)
	format_str_sb('hi', BF_param{}, mut sb)
	sb.write_u8(`|`)
	format_str_sb('longer than len0', BF_param{
		len0: 2
	}, mut sb)
	assert sb.str() == '      hi|hi******|hi|longer than len0'
}

fn test_format_dec_sb_right_pads_with_spaces() {
	p := BF_param{
		len0:   6
		pad_ch: ` `
	}
	mut sb := strings.new_builder(16)
	format_dec_sb(42, p, mut sb)
	sb.write_u8(`|`)
	format_dec_sb(0, p, mut sb)
	sb.write_u8(`|`)
	format_dec_sb(1234567, p, mut sb)
	assert sb.str() == '    42|     0|1234567'
}

fn test_format_dec_sb_zero_pad_fills_with_zeros() {
	p := BF_param{
		len0:   6
		pad_ch: `0`
	}
	mut sb := strings.new_builder(16)
	format_dec_sb(42, p, mut sb)
	sb.write_u8(`|`)
	format_dec_sb(0, p, mut sb)
	sb.write_u8(`|`)
	format_dec_sb(123456, p, mut sb)
	assert sb.str() == '000042|000000|123456'
}

fn test_format_dec_sb_zero_pad_writes_sign_before_padding() {
	// A negative value must not be swallowed by the zero padding.
	p := BF_param{
		len0:     6
		pad_ch:   `0`
		positive: false
	}
	mut sb := strings.new_builder(16)
	format_dec_sb(42, p, mut sb)
	sb.write_u8(`|`)
	with_flag := BF_param{
		len0:      6
		pad_ch:    `0`
		positive:  false
		sign_flag: true
	}
	format_dec_sb(42, with_flag, mut sb)
	assert sb.str() == '-00042|-00042'
}

fn test_format_dec_sb_non_zero_pad_writes_sign_before_padding() {
	p := BF_param{
		len0:      8
		pad_ch:    `*`
		positive:  false
		sign_flag: true
	}
	mut sb := strings.new_builder(16)
	format_dec_sb(42, p, mut sb)
	assert sb.str() == '*****-42'
}

fn test_format_dec_sb_left_aligns() {
	p := BF_param{
		len0:   6
		pad_ch: ` `
		align:  .left
	}
	mut sb := strings.new_builder(16)
	format_dec_sb(42, p, mut sb)
	sb.write_u8(`|`)
	shorter := BF_param{
		len0:  2
		align: .left
	}
	format_dec_sb(42, shorter, mut sb)
	assert sb.str() == '42    |42'
}

fn test_format_dec_sb_writes_max_u64() {
	p := BF_param{
		len0: 25
	}
	mut sb := strings.new_builder(32)
	format_dec_sb(u64(-1), p, mut sb)
	assert sb.str() == '     18446744073709551615'
}

fn test_format_dec_sb_zero_has_no_padding_without_len0() {
	mut sb := strings.new_builder(16)
	format_dec_sb(0, BF_param{}, mut sb)
	assert sb.str() == '0'
}

fn test_dec_digits() {
	assert dec_digits(u64(0)) == 1
	assert dec_digits(u64(5)) == 1
	assert dec_digits(u64(9)) == 1
	assert dec_digits(u64(10)) == 2
	assert dec_digits(u64(99)) == 2
	assert dec_digits(u64(100)) == 3
	assert dec_digits(u64(999)) == 3
	assert dec_digits(u64(1000)) == 4
	assert dec_digits(u64(9999)) == 4
	assert dec_digits(u64(10_000)) == 5
	assert dec_digits(u64(99_999)) == 5
	assert dec_digits(u64(100_000)) == 6
	assert dec_digits(u64(1_000_000)) == 7
	assert dec_digits(u64(10_000_000_000)) == 11
	assert dec_digits(u64(999_999_999_999_999_999)) == 18
	assert dec_digits(u64(-1)) == 20
}

fn test_format_fl_renders_fixed_decimals() {
	p := BF_param{
		len1: 3
	}
	assert format_fl(1.0 / 3.0, p) == '0.333'
	assert format_fl(2.0, p) == '2.000'
	assert format_fl(0.0, p) == '0.000'
	assert format_fl(1.5, p) == '1.500'
	assert format_fl(123.456, p) == '123.456'
}

fn test_format_fl_uses_the_magnitude_of_the_input() {
	// format_fl takes the absolute value; the caller supplies the sign.
	assert format_fl(-1.25, BF_param{
		len1: 3
	}) == '1.250'
}

fn test_format_fl_zero_pads_to_len0() {
	p := BF_param{
		len1:   3
		len0:   10
		pad_ch: `0`
	}
	assert format_fl(1.0 / 3.0, p) == '000000.333'
}

fn test_format_fl_sign_flag_prefixes_a_plus() {
	p := BF_param{
		len1:      3
		sign_flag: true
	}
	assert format_fl(1.0 / 3.0, p) == '+0.333'
}

fn test_format_fl_rm_tail_zero_drops_the_fraction() {
	p := BF_param{
		len1:         4
		rm_tail_zero: true
	}
	assert format_fl(1234.5, p) == '1234.5'
	assert format_fl(2.0, BF_param{
		len1:         3
		rm_tail_zero: true
	}) == '2'
}

fn test_format_es_renders_scientific_notation() {
	p := BF_param{
		len1: 3
	}
	assert format_es(1.0 / 3.0, p) == '3.333e-01'
	assert format_es(2.0, p) == '2.000e+00'
	assert format_es(1234.5, p) == '1.235e+03'
}

fn test_format_es_rm_tail_zero_and_padding() {
	assert format_es(2.0, BF_param{
		len1:         3
		rm_tail_zero: true
	}) == '2e+00'
	p := BF_param{
		len1:   3
		len0:   12
		pad_ch: ` `
	}
	assert format_es(2.0, p) == '   2.000e+00'
}

fn test_format_fl_old_matches_format_fl() {
	p := BF_param{
		len1: 3
	}
	assert format_fl_old(1.0 / 3.0, p) == '0.333'
	assert format_fl_old(2.0, p) == '2.000'
	assert format_fl_old(-1.25, p) == '1.250'
}

fn test_format_dec_old_pads_decimals() {
	spaces := BF_param{
		len0: 8
	}
	assert format_dec_old(u64(42), spaces) == '      42'
	zeros := BF_param{
		len0:   8
		pad_ch: `0`
	}
	assert format_dec_old(u64(42), zeros) == '00000042'
	signed := BF_param{
		len0:      8
		pad_ch:    `*`
		positive:  false
		sign_flag: true
	}
	assert format_dec_old(u64(42), signed) == '*****-42'
}

fn test_f64_to_str_lnd1_fixed_decimals() {
	assert f64_to_str_lnd1(0.0, 0) == '0'
	assert f64_to_str_lnd1(1.0, 0) == '1'
	assert f64_to_str_lnd1(1.0, 2) == '1.00'
	assert f64_to_str_lnd1(34.2, 2) == '34.20'
	assert f64_to_str_lnd1(34.2, 6) == '34.200000'
	assert f64_to_str_lnd1(123.456, 2) == '123.46'
	assert f64_to_str_lnd1(123.456, 6) == '123.456000'
}

fn test_f64_to_str_lnd1_rounds_positive_values() {
	assert f64_to_str_lnd1(0.5, 0) == '1'
	assert f64_to_str_lnd1(1.5, 0) == '2'
	assert f64_to_str_lnd1(2.5, 0) == '3'
	assert f64_to_str_lnd1(1.0 / 3.0, 2) == '0.33'
}

fn test_f64_to_str_lnd1_large_and_small_magnitudes() {
	assert f64_to_str_lnd1(1e21, 2) == '1000000000000000000000.00'
	assert f64_to_str_lnd1(1e-7, 2) == '0.00'
}

fn test_f32_to_str_pad_uses_scientific_notation() {
	assert f32_to_str_pad(f32(34.2), 2) == '3.42e+01'
	assert f32_to_str_pad(f32(34.2), 8) == '3.42000000e+01'
	assert f32_to_str_pad(f32(0.33333334), 2) == '3.33e-01'
	assert f32_to_str_pad(f32(0.33333334), 8) == '3.33333340e-01'
	assert f32_to_str_pad(f32(12345.678), 2) == '1.23e+04'
	assert f32_to_str_pad(f32(12345.678), 8) == '1.23456780e+04'
}

fn test_f32_to_str_pad_handles_zero_and_negatives() {
	assert f32_to_str_pad(f32(0.0), 4) == '0.0000e+00'
	assert f32_to_str_pad(f32(-1.5), 2) == '-1.50e+00'
}

fn test_f32_to_str_pad_specials() {
	assert f32_to_str_pad(f32(math.inf(1)), 4) == '+inf'
	assert f32_to_str_pad(f32(math.inf(-1)), 4) == '-inf'
	assert f32_to_str_pad(f32(math.nan()), 4) == 'nan'
}

fn test_f64_to_str_pad_uses_scientific_notation() {
	assert f64_to_str_pad(34.2, 2) == '3.42e+01'
	assert f64_to_str_pad(34.2, 8) == '3.42000000e+01'
	assert f64_to_str_pad(0.3333333333333333, 2) == '3.33e-01'
	assert f64_to_str_pad(0.3333333333333333, 8) == '3.33333333e-01'
	assert f64_to_str_pad(12345.678, 2) == '1.23e+04'
	assert f64_to_str_pad(12345.678, 8) == '1.23456780e+04'
}

fn test_f64_to_str_pad_handles_zero_and_negatives() {
	assert f64_to_str_pad(0.0, 4) == '0.0000e+00'
	assert f64_to_str_pad(-1.5, 2) == '-1.50e+00'
}

fn test_f64_to_str_pad_specials() {
	assert f64_to_str_pad(math.inf(1), 4) == '+inf'
	assert f64_to_str_pad(math.inf(-1), 4) == '-inf'
	assert f64_to_str_pad(math.nan(), 4) == 'nan'
}

fn test_ftoa_64_uses_scientific_notation() {
	assert ftoa_64(3.14) == '3.14e+00'
	assert ftoa_64(1.0) == '1e+00'
	assert ftoa_64(0.0) == '0e+00'
	assert ftoa_64(-1.5) == '-1.5e+00'
	assert ftoa_64(math.inf(1)) == '+inf'
	assert ftoa_64(math.nan()) == 'nan'
}

fn test_ftoa_32_uses_scientific_notation() {
	assert ftoa_32(f32(3.14)) == '3.14e+00'
	assert ftoa_32(f32(1.0)) == '1e+00'
	assert ftoa_32(f32(0.0)) == '0e+00'
	assert ftoa_32(f32(-1.5)) == '-1.5e+00'
	assert ftoa_32(f32(math.inf(1))) == '+inf'
	assert ftoa_32(f32(math.nan())) == 'nan'
}

fn test_f32_to_str_l_with_dot_appends_dot_to_integers() {
	assert f32_to_str_l_with_dot(f32(34.2)) == '34.2'
	assert f32_to_str_l_with_dot(f32(34.7)) == '34.7'
	assert f32_to_str_l_with_dot(f32(0.0)) == '0.0'
	assert f32_to_str_l_with_dot(f32(-0.0)) == '-0.0'
	assert f32_to_str_l_with_dot(f32(1.5)) == '1.5'
	assert f32_to_str_l_with_dot(f32(1.0 / 3.0)) == '0.33333334'
}

fn test_f64_to_str_l_with_dot_appends_dot_to_integers() {
	assert f64_to_str_l_with_dot(34.7) == '34.7'
	assert f64_to_str_l_with_dot(0.0) == '0.0'
	assert f64_to_str_l_with_dot(1.5) == '1.5'
	assert f64_to_str_l_with_dot(-12.5) == '-12.5'
	assert f64_to_str_l_with_dot(1.0 / 3.0) == '0.3333333333333333'
}

fn test_fxx_to_str_l_parse_expands_scientific_notation() {
	assert fxx_to_str_l_parse('34.22e+00') == '34.22'
	assert fxx_to_str_l_parse('1.0e+03') == '1000.0'
	assert fxx_to_str_l_parse('1.0e-03') == '0.0010'
	assert fxx_to_str_l_parse('-1.5e+01') == '-15.0'
	assert fxx_to_str_l_parse('0e+00') == '0.0'
}

fn test_fxx_to_str_l_parse_keeps_signed_specials() {
	assert fxx_to_str_l_parse('+inf') == '+inf'
	assert fxx_to_str_l_parse('-inf') == '-inf'
	assert fxx_to_str_l_parse('nan') == 'nan'
}

fn test_fxx_to_str_l_parse_with_dot_matches_parse() {
	assert fxx_to_str_l_parse_with_dot('34.22e+00') == '34.22'
	assert fxx_to_str_l_parse_with_dot('1.0e+03') == '1000.0'
	assert fxx_to_str_l_parse_with_dot('1.0e-03') == '0.0010'
	assert fxx_to_str_l_parse_with_dot('-1.5e+01') == '-15.0'
	assert fxx_to_str_l_parse_with_dot('0e+00') == '0.0'
	assert fxx_to_str_l_parse_with_dot('-inf') == '-inf'
	assert fxx_to_str_l_parse_with_dot('nan') == 'nan'
}

fn test_add_thousands_sep_basic() {
	assert add_thousands_sep('1', ' ') == '1'
	assert add_thousands_sep('123', ' ') == '123'
	assert add_thousands_sep('1234', ' ') == '1 234'
	assert add_thousands_sep('1234567', ' ') == '1 234 567'
	assert add_thousands_sep('12345678', ' ') == '12 345 678'
}

fn test_add_thousands_sep_sign_and_decimal() {
	assert add_thousands_sep('-1234567', ' ') == '-1 234 567'
	assert add_thousands_sep('+1234567', ' ') == '+1 234 567'
	assert add_thousands_sep('1234567.89', Separator{ integer: ' ', decimal: ',' }) == '1 234 567,89'
	assert add_thousands_sep('-1234567.89', Separator{ integer: ',', decimal: ',' }) == '-1,234,567,89'
}

fn test_add_thousands_sep_exponent_preserved_on_string_api() {
	// add_thousands_sep is the string-level API: an exponent it's given is
	// preserved as-is, it's format_thousands()'s job to expand exponents
	// before calling here.
	assert add_thousands_sep('1234567e10', ' ') == '1 234 567e10'
	assert add_thousands_sep('1.5e-07', ' ') == '1.5e-07'
}

fn test_add_thousands_sep_non_finite() {
	// Non-finite float representations must never be sliced into chunks.
	assert add_thousands_sep('Infinity', ',') == 'Infinity'
	assert add_thousands_sep('-Infinity', ',') == '-Infinity'
	assert add_thousands_sep('NaN', ',') == 'NaN'
	assert add_thousands_sep('inf', ',') == 'inf'
	assert add_thousands_sep('-inf', ',') == '-inf'
	assert add_thousands_sep('nan', ',') == 'nan'
}

fn test_expand_exponent() {
	assert expand_exponent('1234') == '1234'
	assert expand_exponent('1e+21') == '1' + '0'.repeat(21) + '.0'
	assert expand_exponent('1.234567e+06') == '1234567.0'
	assert expand_exponent('-2.5E10') == '-25000000000.0'
	assert expand_exponent('1.5e-07') == '0.00000015'
	assert expand_exponent('-1.5e-07') == '-0.00000015'
	assert expand_exponent('5e0') == '5.0'
}

fn test_format_thousands_int_types() {
	assert format_thousands(1234567, ' ') == '1 234 567'
	assert format_thousands(i8(-128), ',') == '-128'
	assert format_thousands(i16(-32768), ',') == '-32,768'
	assert format_thousands(i32(-2147483648), ',') == '-2,147,483,648'
	assert format_thousands(i64(-1234567), ',') == '-1,234,567'
	assert format_thousands(u8(255), ',') == '255'
	assert format_thousands(u16(65535), ',') == '65,535'
	assert format_thousands(u32(4294967295), ',') == '4,294,967,295'
	assert format_thousands(u64(18446744073709551615), ' ') == '18 446 744 073 709 551 615'
	assert format_thousands(int(-1234567), ',') == '-1,234,567'
	assert format_thousands(uint(1234567), ',') == '1,234,567'
}

fn grouped[T Numeric](x T) string {
	return format_thousands(x, ',')
}

fn test_format_thousands_from_constrained_generic() {
	assert grouped(1234567) == '1,234,567'
	assert grouped(u16(65535)) == '65,535'
	assert grouped(f64(1234.5)) == '1,234.5'
}

fn test_format_thousands_float_types_and_decimal_separator() {
	assert format_thousands(f32(12345.5), ',') == '12,345.5'
	assert format_thousands(f64(-1234567.25), ',') == '-1,234,567.25'
	separator := Separator{
		integer: '.'
		decimal: ','
	}
	assert format_thousands(f32(-12345.5), separator) == '-12.345,5'
	assert format_thousands(f64(1234567.25), separator) == '1.234.567,25'
}

fn test_format_thousands_float_large_magnitude() {
	// This is the case from the review: a float large enough that a naive
	// `.str()` (on either the C or the JS backend) emits scientific
	// notation; format_thousands() must still group the full integer part.
	assert format_thousands(f64(1e21), ',') == '1,000,000,000,000,000,000,000.0'
	assert format_thousands(1234567891.42, '.') == '1.234.567.891.42'
}

fn test_format_thousands_float_non_finite() {
	// Backend-agnostic on purpose: assert the pass-through property (a
	// non-finite value's own `.str()` is never touched by grouping) rather
	// than hard-coding one backend's spelling. On the C backend `.str()`
	// gives '+inf'/'-inf'/'nan'; on the JS backend it gives
	// 'Infinity'/'-Infinity'/'NaN'. Either way, format_thousands() must
	// leave it exactly as `value.str()` produced it.
	for value in [math.inf(1), math.inf(-1), math.nan()]! {
		assert format_thousands(value, ',') == value.str()
	}
}

fn test_issue_20877_ten_pow_table_32_stays_in_u32_range() {
	assert ten_pow_table_32.len == 10
	assert ten_pow_table_32[ten_pow_table_32.len - 1] == u32(1_000_000_000)
}

fn test_issue_16448() {
	float_prec := 1.9999999999999999 + 0.0000000000000000005
	assert float_prec > 1.99
	assert float_prec < 2.01
}

fn test_atof_converter() {
	mut float_prec := 1.9999999999999999 + 0.0000000000000000005
	assert float_prec == 2.0
	float_prec = 3.9999999999999999 + 0.0000000000000000005
	assert float_prec == 4.0
	float_prec = -3.9999999999999999 - 0.0000000000000000005
	assert float_prec == -4.0
	float_prec = -1.9999999999999999 - 0.0000000000000000005
	assert float_prec == -2.0
	float_prec = 0.025 + 0.0000000000000000005
	assert float_prec == 0.025
	float_prec = 0.0625 + 0.0000000000000000005
	assert float_prec == 0.0625
	float_prec = 0.0009765625 + 0.0000000000000000005
	assert float_prec > 0.00097656250 && float_prec < 0.00097656251
	float_prec = -0.025 - 0.0000000000000000005
	assert float_prec == -0.025
	float_prec = -0.0625 - 0.0000000000000000005
	assert float_prec == -0.0625
	float_prec = -0.0009765625 - 0.0000000000000000005
	assert float_prec < -0.00097656250 && float_prec > -0.00097656251
}

// Testing all the numbers between -100E6..100E6 takes over a minute with clang on i3
// while for just -1E5..1E5, it takes less than a second.
// const renormalisation_limit = i64(100_000_001)
// const renormalisation_limit = i64(17_000_001)
const renormalisation_limit = i64(100_001)

fn test_renormalisation_inside_converter() {
	for i in -renormalisation_limit .. renormalisation_limit {
		s := '${i}.9999999999999999999'
		fs := s.f64()
		ifs := i64(fs)
		if i % 10000 == 0 {
			eprintln('>>> s: ${s:30s} | fs: ${fs:20.6f} | ifs: ${ifs:20}')
		}
		if i < 0 && ifs != i - 1 {
			panic('invalid negative  f64 value, i: ${i} | s: ${s} | fs: ${fs} | ifs: ${ifs}')
		}
		if i > 0 && ifs != i + 1 {
			panic('invalid positive  f64 value, i: ${i} | s: ${s} | fs: ${fs} | ifs: ${ifs}')
		}
	}
}

const bool_true_spellings = ['1', 't', 'T', 'true', 'TRUE', 'True']!

fn test_parse_bool_true_values() {
	for s in bool_true_spellings {
		v := parse_bool(s) or {
			assert false, '`${s}` must parse'
			false
		}
		assert v == true, '`${s}` must be true'
	}
}

const bool_false_spellings = ['0', 'f', 'F', 'false', 'FALSE', 'False']!

fn test_parse_bool_false_values() {
	for s in bool_false_spellings {
		v := parse_bool(s) or {
			assert false, '`${s}` must parse'
			false
		}
		assert v == false, '`${s}` must be false'
	}
}

const bool_invalid_spellings = ['', 'yes', 'no', '2', 'TrUe', ' true', 'true ', 'on', 'tRUE']!

fn test_parse_bool_rejects_everything_else() {
	for s in bool_invalid_spellings {
		parse_bool(s) or {
			assert err.msg().contains('invalid syntax')
			continue
		}
		assert false, '`${s}` must not parse'
	}
}

fn test_format_bool() {
	assert format_bool(true) == 'true'
	assert format_bool(false) == 'false'
}

fn test_format_str_centers() {
	p := BF_param{
		len0:   8
		pad_ch: `*`
		align:  .center
	}
	assert format_str('hi', p) == '***hi***'
	odd := BF_param{
		len0:   7
		pad_ch: `.`
		align:  .center
	}
	// An odd difference puts the extra pad character on the right.
	assert format_str('hi', odd) == '..hi...'
	mut sb := strings.new_builder(16)
	format_str_sb('hi', p, mut sb)
	assert sb.str() == format_str('hi', p)
}

fn test_format_dec_sb_centers() {
	mut sb := strings.new_builder(16)
	format_dec_sb(42, BF_param{
		len0:   6
		pad_ch: ` `
		align:  .center
	}, mut sb)
	sb.write_u8(`|`)
	format_dec_sb(42, BF_param{
		len0:     6
		pad_ch:   ` `
		align:    .center
		positive: false
	}, mut sb)
	assert sb.str() == '  42  | -42  '
}

fn test_format_fl_and_es_center() {
	assert format_fl(2.0, BF_param{
		len0:  10
		len1:  1
		align: .center
	}) == '   2.0    '
	assert format_es(2.0, BF_param{
		len0:  12
		len1:  1
		align: .center
	}) == '  2.0e+00   '
	mut sb := strings.new_builder(16)
	format_fl_sb(2.0, BF_param{
		len0:  10
		len1:  1
		align: .center
	}, mut sb)
	assert sb.str() == '   2.0    '
}
