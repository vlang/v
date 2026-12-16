import math
import toml

struct WideIntegerValues {
	unsigned        u64 = 11
	signed          i64 = -7
	machine         int = -9
	optional        ?u64
	optional_signed ?i64
	values          []u64
	signed_values   []i64
	by_name         map[string]u64
	signed_by_name  map[string]i64
}

fn test_wide_integer_values_are_preserved() {
	for literal in ['9223372036854775808', '+9223372036854775808', '18_446_744_073_709_551_615',
		'0xFFFF_FFFF_FFFF_FFFF', '0o1777777777777777777777',
		'0b1111111111111111111111111111111111111111111111111111111111111111'] {
		expected := if literal.contains('9223372036854775808') {
			u64(9223372036854775808)
		} else {
			u64(18446744073709551615)
		}
		doc := toml.parse_text('unsigned = ${literal}\noptional = ${literal}')!
		value := doc.value('unsigned')
		assert value is u64
		assert value.u64() == expected
		decoded := doc.decode[WideIntegerValues]()!
		assert decoded.unsigned == expected
		assert decoded.optional? == expected
	}
	for literal in ['-9223372036854775808', '9223372036854775807'] {
		doc := toml.parse_text('signed = ${literal}')!
		assert doc.value('signed') is i64
		assert doc.value('signed').i64().str() == literal
	}
}

fn test_integer_overflow_is_rejected_before_values_are_converted() {
	for literal in ['18446744073709551616', '+18446744073709551616', '-9223372036854775809',
		'-18446744073709551616', '0x10000000000000000', '0o2000000000000000000000',
		'0b10000000000000000000000000000000000000000000000000000000000000000'] {
		for text in ['value = ${literal}', 'values = [1, ${literal}]',
			'values = { nested = ${literal} }'] {
			if _ := toml.parse_text(text) {
				assert false, 'expected integer overflow to be rejected: ${text}'
			}
		}
	}
}

fn test_wide_integer_fields_and_collections_skip_values_outside_their_range() {
	decoded := toml.decode[WideIntegerValues]('unsigned = -5
signed = 9223372036854775808
machine = 18446744073709551615
optional = -1
optional_signed = 18446744073709551615
values = [0, -1, 18446744073709551615]
signed_values = [-9223372036854775808, 9223372036854775808, 7]
by_name = { valid = 18446744073709551615, negative = -5 }
signed_by_name = { valid = 7, overflow = 18446744073709551615 }
')!
	assert decoded.unsigned == 11
	assert decoded.signed == -7
	assert decoded.machine == -9
	assert decoded.optional == none
	assert decoded.optional_signed == none
	assert decoded.values == [u64(0), u64(18446744073709551615)]
	assert decoded.signed_values == [i64(-9223372036854775807) - 1, i64(7)]
	assert decoded.by_name == {
		'valid': u64(18446744073709551615)
	}
	assert decoded.signed_by_name == {
		'valid': i64(7)
	}
}

fn test_any_wide_integer_conversions_do_not_wrap() {
	doc := toml.parse_text('negative = -5\nlarge = 18446744073709551615')!
	assert doc.value('negative').u64() == 0
	assert doc.value('large').i64() == 0
	assert doc.value('large').int() == 0
	assert doc.value('large').f64() == f64(u64(18446744073709551615))
	assert doc.value('large').f32() == f32(u64(18446744073709551615))
	assert toml.Any(u64(7)).i64() == 7
	assert toml.Any(u64(7)).int() == 7
	if sizeof(int) == 4 {
		assert toml.Any(i64(2147483648)).int() == 0
	}
}

fn test_negative_zero_and_incompatible_wide_integer_values() {
	zero := toml.decode[WideIntegerValues]('unsigned = -0\nsigned = -0\noptional = -0')!
	assert zero.unsigned == 0
	assert zero.signed == 0
	assert zero.optional? == 0
	quoted_zero := toml.decode[WideIntegerValues]('unsigned = "-0"\noptional = "-0"')!
	assert quoted_zero.unsigned == 0
	assert quoted_zero.optional? == 0
	for literal in ['nan', 'inf', '-inf', '1.5', 'true', '"18446744073709551616"'] {
		decoded := toml.decode[WideIntegerValues]('unsigned = ${literal}
signed = ${literal}
optional = ${literal}
values = [7, ${literal}]
signed_values = [7, ${literal}]
by_name = { valid = 7, invalid = ${literal} }
signed_by_name = { valid = 7, invalid = ${literal} }
')!
		assert decoded.unsigned == 11, literal
		assert decoded.signed == -7, literal
		assert decoded.optional == none, literal
		assert decoded.values == [u64(7)], literal
		assert decoded.signed_values == [i64(7)], literal
		assert decoded.by_name == {
			'valid': u64(7)
		}, literal
		assert decoded.signed_by_name == {
			'valid': i64(7)
		}, literal
	}
}

struct SpecialFloatValues {
	value    f64
	narrow   f32
	optional ?f64
	values   []f64
	by_name  map[string]f64
}

fn test_special_floats_remain_floats_in_documents_and_typed_values() {
	for literal in ['nan', '+nan', '-nan', 'inf', '+inf', '-inf'] {
		doc := toml.parse_text('value = ${literal}
narrow = ${literal}
optional = ${literal}
values = [${literal}]
by_name = { value = ${literal} }
')!
		assert doc.value('value') is f64
		decoded := doc.decode[SpecialFloatValues]()!
		values := [doc.value('value').f64(), decoded.value, f64(decoded.narrow), decoded.optional?,
			decoded.values[0], decoded.by_name['value']]
		for value in values {
			if literal.ends_with('nan') {
				assert math.is_nan(value), literal
			} else {
				sign := if literal.starts_with('-') { -1 } else { 1 }
				assert math.is_inf(value, sign), literal
			}
		}
	}
}

struct Narrow {
	a u8
	b u16
	c u32
	d i8
	e i16
	f i32
}

struct Defaults {
	port    u16 = 8080
	retries u8  = 3
	offset  i8  = 7
}

struct NarrowCollections {
	ports   []u16
	by_name map[string]i32
}

const toml_text = 'a = 250
b = 65535
c = 4294967295
d = -128
e = -32768
f = -2147483648
'

fn test_decode_narrow_ints() {
	n := toml.decode[Narrow](toml_text) or { panic(err) }
	assert n.a == u8(250)
	assert n.b == u16(65535)
	assert n.c == u32(4294967295)
	assert n.d == i8(-128)
	assert n.e == i16(-32768)
	assert n.f == i32(-2147483648)
}

fn test_encode_narrow_ints() {
	// Narrow integers must be encoded as TOML integers, not as quoted strings.
	n := Narrow{250, 65535, 4294967295, -128, -32768, -2147483648}
	doc := toml.parse_text(toml.encode[Narrow](n)) or { panic(err) }
	assert doc.value('a').i64() == 250
	assert doc.value('b').i64() == 65535
	assert doc.value('c').i64() == 4294967295
	assert doc.value('d').i64() == -128
	assert !toml.encode[Narrow](n).contains('"')
}

fn test_encode_decode_narrow_ints() {
	n := Narrow{7, 8080, 70000, -1, -300, 123456}
	assert toml.decode[Narrow](toml.encode[Narrow](n))! == n
}

fn test_decode_narrow_int_out_of_range() {
	// Values that the field type cannot represent are skipped, so the declared
	// default value is kept.
	n := toml.decode[Defaults]('port = 99999\nretries = 999\noffset = -999') or {
		panic(err)
	}
	assert n.port == u16(8080)
	assert n.retries == u8(3)
	assert n.offset == i8(7)
}

fn test_decode_narrow_int_negative_into_unsigned() {
	n := toml.decode[Defaults]('port = -1') or { panic(err) }
	assert n.port == u16(8080)
}

fn test_decode_narrow_ints_in_collections() {
	c := toml.decode[NarrowCollections]('ports = [80, 443, 65535]\n\n[by_name]\na = -1\nb = 100000\n') or {
		panic(err)
	}
	assert c.ports == [u16(80), u16(443), u16(65535)]
	assert c.by_name == {
		'a': i32(-1)
		'b': i32(100000)
	}
}

fn test_decode_narrow_ints_in_collections_out_of_range() {
	c := toml.decode[NarrowCollections]('ports = [80, 99999]\n\n[by_name]\na = 1\nb = 9999999999\n') or {
		panic(err)
	}
	// The out of range elements are skipped.
	assert c.ports == [u16(80)]
	assert c.by_name == {
		'a': i32(1)
	}
}

fn test_decode_narrow_int_rejects_non_integers() {
	// `Any.i64()` returns 0 for these; that 0 must not replace the declared default.
	for text in ['port = inf', 'port = -inf', 'port = nan', 'port = 1.5', 'port = true', 'port = "abc"',
		'port = ""', 'port = [1]', 'port = { a = 1 }', 'port = 1979-05-27'] {
		n := toml.decode[Defaults](text) or { panic(err) }
		assert n.port == u16(8080), text
	}
}

fn test_decode_narrow_int_from_numeric_string() {
	// Older versions of `toml.encode` wrote narrow integers as quoted strings.
	n := toml.decode[Defaults]('port = "9090"\nretries = "5"\noffset = "-2"') or { panic(err) }
	assert n.port == u16(9090)
	assert n.retries == u8(5)
	assert n.offset == i8(-2)
	m := toml.decode[Defaults]('port = "99999"\nretries = "-1"\noffset = "1.5"') or {
		panic(err)
	}
	assert m.port == u16(8080)
	assert m.retries == u8(3)
	assert m.offset == i8(7)
}

fn test_decode_narrow_ints_in_collections_rejects_non_integers() {
	c := toml.decode[NarrowCollections]('ports = [80, inf, -inf, nan, 1.5, true, "443", "x"]\n\n[by_name]\na = 1\nb = inf\nc = nan\nd = "-7"\ne = 2.5\n') or {
		panic(err)
	}
	assert c.ports == [u16(80), u16(443)]
	assert c.by_name == {
		'a': i32(1)
		'd': i32(-7)
	}
}

struct OtherInts {
	sizes  []uint         = [uint(7)]
	signed map[string]int = {
		'a': int(5)
	}
	runes  []rune = [`x`]
}

fn test_decode_other_int_collections_keep_current() {
	// Platform int maps are decoded normally; uint and rune collections keep their
	// current value rather than being decoded as narrow integers.
	o := toml.decode[OtherInts]('sizes = [1]\nrunes = [1]\n\n[signed]\nb = 2\n') or {
		panic(err)
	}
	assert o.sizes == [uint(7)]
	assert o.signed == {
		'b': int(2)
	}
	assert o.runes == [`x`]
}

struct WideInts {
	u uint
	r rune
}

fn test_encode_other_ints() {
	w := WideInts{~uint(0), `🚀`}
	encoded := toml.encode[WideInts](w)
	// `uint` is not widened to `i64`, which would wrap its largest values.
	assert encoded.contains('${w.u}')
	// `rune` is still encoded as a string.
	assert encoded.contains('r = "🚀"')
}

struct Listen {
	port u16
}

struct Server {
	Listen
	name string
}

fn test_encode_and_decode_embedded_narrow_ints() {
	s := Server{Listen{8080}, 'web'}
	encoded := toml.encode[Server](s)
	assert encoded == 'port = 8080\nname = "web"'
	assert toml.decode[Server](encoded)! == s
}

// The part of a float before its exponent may only hold digits, underscores and
// at most one decimal point followed by a digit (TOML 1.0, "Float").
fn test_letters_before_the_exponent_are_rejected() {
	for literal in ['1fe0', '9abe7', '7be-1', '12fe3', '-1fe0', '+1ae2', '1_ae2', '1.5fe0'] {
		if _ := toml.parse_text('x = ${literal}') {
			assert false, '`${literal}` should be rejected'
		}
	}
}

fn test_decimal_point_before_an_uppercase_exponent_is_rejected() {
	for literal in ['9.E9', '9.e9', '-1.E2', '+1.E+2'] {
		if _ := toml.parse_text('x = ${literal}') {
			assert false, '`${literal}` should be rejected'
		}
	}
}

fn test_valid_floats_with_an_exponent_still_parse() ! {
	doc := toml.parse_text('a = 1e5\nb = -1E2\nc = +1.5E+3\nd = 1_000e2\ne = 6.626e-34\nf = 5e+22')!
	assert doc.value('a').f64() == 1e5
	assert doc.value('b').f64() == -1e2
	assert doc.value('c').f64() == 1.5e3
	assert doc.value('d').f64() == 1e5
	assert doc.value('e').f64() == 6.626e-34
	assert doc.value('f').f64() == 5e22
}

// A float may have `0` as its integer part followed directly by an exponent, as in
// `0e2`. A leading zero is still rejected when it is followed by more digits, and an
// exponent needs at least one digit.
fn test_zero_with_exponent_is_a_valid_float() {
	for literal in ['0e2', '+0e2', '-0e2', '0E2', '0e-1', '0e+05', '0e1_0', '0.0e2'] {
		doc := toml.parse_text('x = ${literal}') or {
			assert false, '`${literal}` should be a valid float: ${err.msg()}'
			return
		}
		assert doc.value('x').f64() == 0.0, literal
	}
}

fn test_leading_zero_or_invalid_exponent_is_rejected() {
	for literal in ['00e2', '01e2', '+00e2', '-01e2', '0_0e2', '00.5e1', '0e', '1e', '-1e', '1E',
		'0e_1', '0ea', '0eF', '0e1b', '0e0x1', '1ex', '1e+2a', '0e+_1', '0E-', '1e+'] {
		if _ := toml.parse_text('x = ${literal}') {
			assert false, '`${literal}` should be rejected'
		}
	}
}

fn test_hexadecimal_e_is_not_an_exponent() ! {
	doc := toml.parse_text('x = 0x1e\ny = 0xE_a')!
	assert doc.value('x').int() == 30
	assert doc.value('y').int() == 234
}
