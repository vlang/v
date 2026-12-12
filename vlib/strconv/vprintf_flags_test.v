import strconv
import math

fn test_space_flag_stands_for_the_sign_of_a_non_negative_number() {
	unsafe {
		assert strconv.v_sprintf('% d', 42) == ' 42'
		assert strconv.v_sprintf('% d', 0) == ' 0'
		assert strconv.v_sprintf('% d', -42) == '-42'
		assert strconv.v_sprintf('% i', 42) == ' 42'
		assert strconv.v_sprintf('a% db% dc', 1, -2) == 'a 1b-2c'
		// the flag does not leak into the next specifier
		assert strconv.v_sprintf('% d %d', 1, 2) == ' 1 2'
		// `+` wins over ` `
		assert strconv.v_sprintf('%+ d', 42) == '+42'
		assert strconv.v_sprintf('% +d', 42) == '+42'
		assert strconv.v_sprintf('%+d', 42) == '+42'
		// length modifiers
		assert strconv.v_sprintf('% hhd', i8(3)) == ' 3'
		assert strconv.v_sprintf('% hhd', i8(-3)) == '-3'
		assert strconv.v_sprintf('% hd', i16(3)) == ' 3'
		assert strconv.v_sprintf('% ld', i64(42)) == ' 42'
		assert strconv.v_sprintf('% lld', i64(-42)) == '-42'
	}
}

fn test_space_flag_is_a_part_of_the_width() {
	unsafe {
		assert strconv.v_sprintf('[% 5d]', 42) == '[   42]'
		assert strconv.v_sprintf('[% 5d]', -42) == '[  -42]'
		assert strconv.v_sprintf('[% -5d]', 42) == '[ 42  ]'
		assert strconv.v_sprintf('[%- 5d]', 42) == '[ 42  ]'
		assert strconv.v_sprintf('[% 05d]', 42) == '[ 0042]'
		assert strconv.v_sprintf('[%0 5d]', 42) == '[ 0042]'
		assert strconv.v_sprintf('[% 05d]', -42) == '[-0042]'
		assert strconv.v_sprintf('[% 2d]', 12345) == '[ 12345]'
		// without the flag, nothing changes
		assert strconv.v_sprintf('[%5d]', 42) == '[   42]'
		assert strconv.v_sprintf('[%05d]', 42) == '[00042]'
		assert strconv.v_sprintf('[%-5d]', 42) == '[42   ]'
	}
}

fn test_space_flag_with_floats() {
	unsafe {
		assert strconv.v_sprintf('% f', 1.5) == ' 1.500000'
		assert strconv.v_sprintf('% f', -1.5) == '-1.500000'
		assert strconv.v_sprintf('% F', 1.5) == ' 1.500000'
		assert strconv.v_sprintf('%+ f', 1.5) == '+1.500000'
		assert strconv.v_sprintf('[% 10.2f]', 1.5) == '[      1.50]'
		assert strconv.v_sprintf('[% 010.2f]', 1.5) == '[ 000001.50]'
		assert strconv.v_sprintf('[% -10.2f]', 1.5) == '[ 1.50     ]'
		assert strconv.v_sprintf('% e', 1.5) == ' 1.500000e+00'
		assert strconv.v_sprintf('% E', -1.5) == '-1.500000E+00'
		assert strconv.v_sprintf('[% 14.3e]', 1.5) == '[     1.500e+00]'
		assert strconv.v_sprintf('% g', 1.5) == ' 1.5'
		assert strconv.v_sprintf('% g', -1.5) == '-1.5'
		assert strconv.v_sprintf('% g', 1.5e20) == ' 1.5e+20'
		assert strconv.v_sprintf('[% 8g]', 1.5) == '[     1.5]'
	}
}

fn test_space_flag_only_signs() {
	unsafe {
		// an unsigned number, a string and a character have no sign to stand for
		assert strconv.v_sprintf('% u', 42) == '42'
		assert strconv.v_sprintf('% x', 42) == '2a'
		assert strconv.v_sprintf('% s', 'ab') == 'ab'
		assert strconv.v_sprintf('[% 5s]', 'ab') == '[   ab]'
		assert strconv.v_sprintf('% c', `A`) == 'A'
		// and it is not a padding character, that could undo a `0`
		assert strconv.v_sprintf('[%0 5x]', 42) == '[0002a]'
	}
}

// `%x` shows the two's complement of a negative number, at the width that the length
// field gives, like C does. `v_sprintf` can not show `-1` instead, like Go does for a
// signed operand: all it gets is a pointer, and `u32(0xffff_ffff)` is the same bits.
fn test_hex_of_a_negative_number_has_the_width_of_the_length_field() {
	unsafe {
		assert strconv.v_sprintf('%x', -1) == 'ffffffff'
		assert strconv.v_sprintf('%X', -255) == 'FFFFFF01'
		assert strconv.v_sprintf('%hhx', i8(-1)) == 'ff'
		assert strconv.v_sprintf('%hhx', i8(-128)) == '80'
		assert strconv.v_sprintf('%hhx', -1) == 'ff'
		assert strconv.v_sprintf('%hx', i16(-1)) == 'ffff'
		assert strconv.v_sprintf('%hx', i16(-2)) == 'fffe'
		assert strconv.v_sprintf('%lx', i64(-1)) == 'ffffffffffffffff'
		assert strconv.v_sprintf('%llx', i64(-2)) == 'fffffffffffffffe'
		assert strconv.v_sprintf('%lX', min_i64) == '8000000000000000'
		assert strconv.v_sprintf('[%5x]', -1) == '[ffffffff]'
		assert strconv.v_sprintf('[%-5x]', -1) == '[ffffffff]'
		assert strconv.v_sprintf('[%20lx]', i64(-1)) == '[    ffffffffffffffff]'
		assert strconv.v_sprintf('[%5x]', 255) == '[   ff]'
		assert strconv.v_sprintf('[%-5x]', 255) == '[ff   ]'
	}
}

fn test_hex_keeps_all_64_bits_only_with_a_long_length_field() {
	unsafe {
		assert strconv.v_sprintf('%lx', i64(0x1234567890abcdef)) == '1234567890abcdef'
		assert strconv.v_sprintf('%llx', i64(0x1234567890abcdef)) == '1234567890abcdef'
		assert strconv.v_sprintf('%lX', u64(0xfedcba9876543210)) == 'FEDCBA9876543210'
		assert strconv.v_sprintf('%lx', i64(0x1_0000_0000)) == '100000000'
		// without it, `%x` is the 32 bits of a C `unsigned int`
		assert strconv.v_sprintf('%x', i64(0x1234567890abcdef)) == '90abcdef'
	}
}

fn test_char_is_written_as_utf8() {
	unsafe {
		assert strconv.v_sprintf('%c', rune(233)).bytes() == [u8(0xc3), 0xa9]
		assert strconv.v_sprintf('%c', rune(233)) == 'é'
		assert strconv.v_sprintf('%c', `é`) == 'é'
		assert strconv.v_sprintf('%c', `€`).bytes() == [u8(0xe2), 0x82, 0xac]
		assert strconv.v_sprintf('%c', `€`) == '€'
		assert strconv.v_sprintf('%c', `😀`).bytes() == [u8(0xf0), 0x9f, 0x98, 0x80]
		assert strconv.v_sprintf('%c', `😀`) == '😀'
		assert strconv.v_sprintf('[%c%c%c%c]', `a`, `é`, `€`, `😀`) == '[aé€😀]'
		r := `ñ`
		assert strconv.v_sprintf('%c|%d', r, 7) == 'ñ|7'
	}
}

fn test_char_takes_a_rune_or_a_byte() {
	unsafe {
		assert strconv.v_sprintf('%c', `A`) == 'A'
		assert strconv.v_sprintf('%c', u8(65)) == 'A'
		assert strconv.v_sprintf('%c', 65) == 'A'
		b := u8(`z`)
		assert strconv.v_sprintf('%c', b) == 'z'
		assert strconv.v_sprintf('%c', 'hello'[1]) == 'e'
		assert strconv.v_sprintf('%c%c|%c', u8(97), `b`, 99) == 'ab|c'
		assert strconv.v_sprintf('%c', u8(0)).bytes() == [u8(0)]
		// a byte is a code point too, never a part of an UTF-8 sequence
		assert strconv.v_sprintf('%c', u8(233)) == 'é'
	}
}

fn test_char_that_is_not_a_code_point_is_replaced() {
	unsafe {
		replacement := [u8(0xef), 0xbf, 0xbd] // U+FFFD
		assert strconv.v_sprintf('%c', 0x110000).bytes() == replacement
		assert strconv.v_sprintf('%c', 0xd800).bytes() == replacement
		assert strconv.v_sprintf('%c', 0xdfff).bytes() == replacement
		assert strconv.v_sprintf('%c', -1).bytes() == replacement
		assert strconv.v_sprintf('%c', 0xd7ff).bytes() == [u8(0xed), 0x9f, 0xbf]
		assert strconv.v_sprintf('%c', 0x10ffff).bytes() == [u8(0xf4), 0x8f, 0xbf, 0xbf]
	}
}

fn forward_char_arguments(args ...voidptr) string {
	return unsafe { strconv.v_sprintf('%c|%c|%c', ...args) }
}

fn test_char_uses_promoted_integer_storage() {
	assert forward_char_arguments(u8(65), 66, `€`) == 'A|B|€'
	assert forward_char_arguments(`😀`, u16(233), i32(67)) == '😀|é|C'
	// Narrowing to a rune keeps the low 32 bits of the numeric value on either byte order.
	wide := int(i64(0x1234567800000041))
	assert unsafe { strconv.v_sprintf('%c', wide) } == 'A'
}

fn test_string_precision() {
	unsafe {
		assert strconv.v_sprintf('%.3s', 'abcdef') == 'abc'
		assert strconv.v_sprintf('%.1s', 'abcdef') == 'a'
		assert strconv.v_sprintf('%.6s', 'abcdef') == 'abcdef'
		assert strconv.v_sprintf('%.10s', 'abc') == 'abc'
		assert strconv.v_sprintf('%.12s', 'abcdefghijklmnop') == 'abcdefghijkl'
		assert strconv.v_sprintf('%.0s', 'abcdef') == ''
		assert strconv.v_sprintf('%.3s', '') == ''
		// with a width
		assert strconv.v_sprintf('[%5.3s]', 'abcdef') == '[  abc]'
		assert strconv.v_sprintf('[%-5.3s]', 'abcdef') == '[abc  ]'
		assert strconv.v_sprintf('[%2.3s]', 'abcdef') == '[abc]'
		assert strconv.v_sprintf('[%4.0s]', 'abcdef') == '[    ]'
		// the precision does not leak into the next specifier, and the argument is not changed
		s := 'abcdef'
		assert strconv.v_sprintf('%.2s %s %.4s', s, s, s) == 'ab abcdef abcd'
		assert s == 'abcdef'
		// no precision
		assert strconv.v_sprintf('%s', 'abcdef') == 'abcdef'
		assert strconv.v_sprintf('[%8s]', 'abc') == '[     abc]'
		assert strconv.v_sprintf('[%-8s]', 'abc') == '[abc     ]'
	}
}

fn test_string_precision_counts_runes() {
	unsafe {
		assert strconv.v_sprintf('%.2s', 'héllo') == 'hé'
		assert strconv.v_sprintf('%.2s', 'héllo').bytes() == [u8(`h`), 0xc3, 0xa9]
		assert strconv.v_sprintf('%.3s', '日本語テキスト') == '日本語'
		assert strconv.v_sprintf('%.1s', '😀😀') == '😀'
		assert strconv.v_sprintf('%.9s', 'héllo') == 'héllo'
		assert strconv.v_sprintf('[%5.2s]', 'héllo') == '[   hé]'
		assert strconv.v_sprintf('[%-5.2s]', 'héllo') == '[hé   ]'
		// a sequence that is cut short by the end of the string, is not read past that end
		assert strconv.v_sprintf('%.2s', 'a\xe6').bytes() == [u8(`a`), 0xe6]
	}
}

fn test_string_star_precision_is_the_same() {
	unsafe {
		assert strconv.v_sprintf('%.*s', 3, 'abcdef') == 'abc'
		assert strconv.v_sprintf('%.*s', 0, 'abcdef') == ''
		assert strconv.v_sprintf('%.*s', 2, 'héllo') == 'hé'
		assert strconv.v_sprintf('%.*s', 10, 'abc') == 'abc'
		assert strconv.v_sprintf('%.*s', -1, 'abc') == 'abc'
		assert strconv.v_sprintf('%.*s|%d', 2, 'abcdef', 7) == 'ab|7'
	}
}

fn test_trailing_percent_is_kept() {
	unsafe {
		assert strconv.v_sprintf('100%') == '100%'
		assert strconv.v_sprintf('%') == '%'
		assert strconv.v_sprintf('a%') == 'a%'
		assert strconv.v_sprintf('%d%', 5) == '5%'
		assert strconv.v_sprintf('%s is 100%', 'it') == 'it is 100%'
		assert strconv.v_sprintf('%%%') == '%%'
		// `%%` is still one `%`
		assert strconv.v_sprintf('%%') == '%'
		assert strconv.v_sprintf('100%%') == '100%'
		assert strconv.v_sprintf('%d%%', 5) == '5%'
		assert strconv.v_sprintf('%%%d', 5) == '%5'
	}
}

fn test_format_that_ends_inside_of_a_specifier_keeps_it() {
	unsafe {
		assert strconv.v_sprintf('a%5') == 'a%5'
		assert strconv.v_sprintf('a%-') == 'a%-'
		assert strconv.v_sprintf('a%+08') == 'a%+08'
		assert strconv.v_sprintf('a%.3') == 'a%.3'
		assert strconv.v_sprintf('a%l') == 'a%l'
		assert strconv.v_sprintf('%d%5.2', 1) == '1%5.2'
	}
}

fn test_string_star_precision_combines_with_field_width() {
	unsafe {
		assert strconv.v_sprintf('[%5.*s] [%-5.*s]', 2, 'abcdef', 2, 'abcdef') == '[   ab] [ab   ]'
		assert strconv.v_sprintf('[%5.*s] [%-5.*s]', 0, 'abcdef', 0, 'abcdef') == '[     ] [     ]'
		assert strconv.v_sprintf('[%5.*s]', 10, 'abc') == '[  abc]'
		assert strconv.v_sprintf('[%5.*s]', -1, 'abc') == '[  abc]'
		assert strconv.v_sprintf('[%5.*s]', 2, 'héllo') == '[   hé]'
		assert strconv.v_sprintf('[%-5.*s]', 1, '😀😀') == '[😀   ]'
		assert strconv.v_sprintf('[%2.*s]', 3, 'abcdef') == '[abc]'
		assert strconv.v_sprintf('[%05.*s]', 2, 'abcdef') == '[   ab]'
		assert strconv.v_sprintf('[%5.*s]|%d|%s', 2, 'abcdef', 7, 'whole') == '[   ab]|7|whole'
	}
}

fn test_space_flag_preserves_a_single_negative_zero_sign() {
	unsafe {
		assert strconv.v_sprintf('% f % e % g', -0.0, -0.0, -0.0) == '-0.000000 -0.000000e+00 -0'
		assert strconv.v_sprintf('[% 010.2f]', -0.0) == '[-000000.00]'
		assert strconv.v_sprintf('% f % e % g', 0.0, 0.0, 0.0) == ' 0.000000  0.000000e+00  0'
	}
}

struct SignedZeroCase {
	format string
	pos    string // expected for +0.0
	neg    string // expected for -0.0
}

// The expected strings are the output of C's `printf` for the same format and value.
const signed_zero_cases = [
	SignedZeroCase{'%e', '0.000000e+00', '-0.000000e+00'},
	SignedZeroCase{'%.0e', '0e+00', '-0e+00'},
	SignedZeroCase{'%.2e', '0.00e+00', '-0.00e+00'},
	SignedZeroCase{'%10.2e', '  0.00e+00', ' -0.00e+00'},
	SignedZeroCase{'%-10.2e', '0.00e+00  ', '-0.00e+00 '},
	SignedZeroCase{'%+e', '+0.000000e+00', '-0.000000e+00'},
	SignedZeroCase{'%+.2e', '+0.00e+00', '-0.00e+00'},
	SignedZeroCase{'%010.2e', '000.00e+00', '-00.00e+00'},
	SignedZeroCase{'%E', '0.000000E+00', '-0.000000E+00'},
	SignedZeroCase{'%.0E', '0E+00', '-0E+00'},
	SignedZeroCase{'%.2E', '0.00E+00', '-0.00E+00'},
	SignedZeroCase{'%10.2E', '  0.00E+00', ' -0.00E+00'},
	SignedZeroCase{'%-10.2E', '0.00E+00  ', '-0.00E+00 '},
	SignedZeroCase{'%+E', '+0.000000E+00', '-0.000000E+00'},
	SignedZeroCase{'%+.2E', '+0.00E+00', '-0.00E+00'},
	SignedZeroCase{'%010.2E', '000.00E+00', '-00.00E+00'},
	SignedZeroCase{'%f', '0.000000', '-0.000000'},
	SignedZeroCase{'%.0f', '0', '-0'},
	SignedZeroCase{'%.2f', '0.00', '-0.00'},
	SignedZeroCase{'%10.2f', '      0.00', '     -0.00'},
	SignedZeroCase{'%-10.2f', '0.00      ', '-0.00     '},
	SignedZeroCase{'%+f', '+0.000000', '-0.000000'},
	SignedZeroCase{'%+.2f', '+0.00', '-0.00'},
	SignedZeroCase{'%010.2f', '0000000.00', '-000000.00'},
	SignedZeroCase{'%F', '0.000000', '-0.000000'},
	SignedZeroCase{'%.0F', '0', '-0'},
	SignedZeroCase{'%.2F', '0.00', '-0.00'},
	SignedZeroCase{'%10.2F', '      0.00', '     -0.00'},
	SignedZeroCase{'%-10.2F', '0.00      ', '-0.00     '},
	SignedZeroCase{'%+F', '+0.000000', '-0.000000'},
	SignedZeroCase{'%+.2F', '+0.00', '-0.00'},
	SignedZeroCase{'%010.2F', '0000000.00', '-000000.00'},
	SignedZeroCase{'%g', '0', '-0'},
	SignedZeroCase{'%.0g', '0', '-0'},
	SignedZeroCase{'%.2g', '0', '-0'},
	SignedZeroCase{'%10.2g', '         0', '        -0'},
	SignedZeroCase{'%-10.2g', '0         ', '-0        '},
	SignedZeroCase{'%+g', '+0', '-0'},
	SignedZeroCase{'%+.2g', '+0', '-0'},
	SignedZeroCase{'%010.2g', '0000000000', '-000000000'},
	SignedZeroCase{'%G', '0', '-0'},
	SignedZeroCase{'%.0G', '0', '-0'},
	SignedZeroCase{'%.2G', '0', '-0'},
	SignedZeroCase{'%10.2G', '         0', '        -0'},
	SignedZeroCase{'%-10.2G', '0         ', '-0        '},
	SignedZeroCase{'%+G', '+0', '-0'},
	SignedZeroCase{'%+.2G', '+0', '-0'},
	SignedZeroCase{'%010.2G', '0000000000', '-000000000'},
]

fn test_v_sprintf_signed_zero() {
	pos_zero := 0.0
	neg_zero := -0.0
	assert !math.signbit(pos_zero)
	assert math.signbit(neg_zero)
	for c in signed_zero_cases {
		assert unsafe { strconv.v_sprintf(c.format, pos_zero) } == c.pos, '`${c.format}` of +0.0'
		assert unsafe { strconv.v_sprintf(c.format, neg_zero) } == c.neg, '`${c.format}` of -0.0'
	}
}

// sprintf3 formats `x` three times, for a format with three float verbs.
fn sprintf3(format string, x f64) string {
	return unsafe { strconv.v_sprintf(format, x, x, x) }
}

fn test_v_sprintf_negative_zero_from_other_sources() {
	from_bits := math.f64_from_bits(u64(0x8000_0000_0000_0000))
	assert sprintf3('%f %e %g', from_bits) == '-0.000000 -0.000000e+00 -0'
	assert sprintf3('[%5.1f|%-8.1e|%+g]', from_bits) == '[ -0.0|-0.0e+00|-0]'
	assert sprintf3('%.1f %.1e %g', math.copysign(0.0, -1.0)) == '-0.0 -0.0e+00 -0'
	// a negative product that underflows keeps its sign
	tiny := -1e-200
	underflow := tiny * 1e-200
	assert underflow == 0.0
	assert sprintf3('%f %e %g', underflow) == '-0.000000 -0.000000e+00 -0'
	// an f32 is promoted to f64 with its sign
	single := f32(-0.0)
	assert unsafe { strconv.v_sprintf('%.2f %.2e %g', single, single, single) } == '-0.00 -0.00e+00 -0'
}

fn test_v_sprintf_sign_of_other_values_is_unchanged() {
	assert sprintf3('%f %e %g', 1.5) == '1.500000 1.500000e+00 1.5'
	assert sprintf3('%f %e %g', -1.5) == '-1.500000 -1.500000e+00 -1.5'
	assert sprintf3('%+.1f %+.1e %+g', 1.5) == '+1.5 +1.5e+00 +1.5'
	assert sprintf3('%+.1f %+.1e %+g', -1.5) == '-1.5 -1.5e+00 -1.5'
	assert unsafe { strconv.v_sprintf('[%08.2f] [%010.2e]', -1.5, -1.5) } == '[-0001.50] [-01.50e+00]'
	// a negative value that rounds to zero keeps its sign too
	assert unsafe { strconv.v_sprintf('%.2f', -0.001) } == '-0.00'
	assert unsafe { strconv.v_sprintf('%.2f', 0.001) } == '0.00'
	// `%g` still switches to the scientific notation for small and large values
	assert unsafe { strconv.v_sprintf('%g %g', 1e-7, -1e-7) } == '1e-07 -1e-07'
	assert unsafe { strconv.v_sprintf('%g %g', 1e10, -1e10) } == '1e+10 -1e+10'
}

fn test_v_sprintf_nan_has_the_sign_of_its_sign_bit() {
	nan := math.nan()
	assert !math.signbit(nan)
	assert sprintf3('%f %e %g', nan) == 'nan nan nan'
}

fn test_format_fl_and_format_es_write_the_sign_passed_in_the_params() {
	neg_zero := -0.0
	assert strconv.format_fl(neg_zero, strconv.BF_param{ len1: 2, positive: false }) == '-0.00'
	assert strconv.format_es(neg_zero, strconv.BF_param{ len1: 2, positive: false }) == '-0.00e+00'
	assert strconv.format_fl_old(neg_zero, strconv.BF_param{ len1: 2, positive: false }) == '-0.00'
}

fn test_format_fl_old_does_not_leak_negative_zero_into_unsigned_digits() {
	negative_zero := math.f64_from_bits(u64(0x8000_0000_0000_0000))
	assert strconv.format_fl_old(negative_zero, strconv.BF_param{ len1: 2, positive: true }) == '0.00'
	assert strconv.format_fl_old(negative_zero, strconv.BF_param{ len1: 2, positive: true, sign_flag: true }) == '+0.00'
}

fn test_v_sprintf_negative_nan_keeps_one_sign() {
	negative_nan := math.f64_from_bits(u64(0xfff8_0000_0000_0001))
	assert math.signbit(negative_nan)
	assert sprintf3('%f %e %g', negative_nan) == '-nan -nan -nan'
	assert sprintf3('%+f %+e %+g', negative_nan) == '-nan -nan -nan'
}
