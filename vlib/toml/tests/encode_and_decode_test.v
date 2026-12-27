import math
import toml
import json2
import toml.to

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

const wide_unsigned_literals = ['9223372036854775808', '+9223372036854775808',
	'18_446_744_073_709_551_615', '0xFFFF_FFFF_FFFF_FFFF', '0o1777777777777777777777',
	'0b1111111111111111111111111111111111111111111111111111111111111111']!
const signed_boundary_literals = ['-9223372036854775808', '9223372036854775807']!

fn test_wide_integer_values_are_preserved() {
	for literal in wide_unsigned_literals {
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
	for literal in signed_boundary_literals {
		doc := toml.parse_text('signed = ${literal}')!
		assert doc.value('signed') is i64
		assert doc.value('signed').i64().str() == literal
	}
}

const overflowing_integer_literals = ['18446744073709551616', '+18446744073709551616',
	'-9223372036854775809', '-18446744073709551616', '0x10000000000000000', '0o2000000000000000000000',
	'0b10000000000000000000000000000000000000000000000000000000000000000']!

fn test_integer_overflow_is_rejected_before_values_are_converted() {
	for literal in overflowing_integer_literals {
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

const incompatible_integer_literals = ['nan', 'inf', '-inf', '1.5', 'true', '"18446744073709551616"']!

fn test_negative_zero_and_incompatible_wide_integer_values() {
	zero := toml.decode[WideIntegerValues]('unsigned = -0\nsigned = -0\noptional = -0')!
	assert zero.unsigned == 0
	assert zero.signed == 0
	assert zero.optional? == 0
	quoted_zero := toml.decode[WideIntegerValues]('unsigned = "-0"\noptional = "-0"')!
	assert quoted_zero.unsigned == 0
	assert quoted_zero.optional? == 0
	for literal in incompatible_integer_literals {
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

const special_float_literals = ['nan', '+nan', '-nan', 'inf', '+inf', '-inf']!

fn test_special_floats_remain_floats_in_documents_and_typed_values() {
	for literal in special_float_literals {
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

const non_integer_port_inputs = ['port = inf', 'port = -inf', 'port = nan', 'port = 1.5', 'port = true',
	'port = "abc"', 'port = ""', 'port = [1]', 'port = { a = 1 }', 'port = 1979-05-27']!

fn test_decode_narrow_int_rejects_non_integers() {
	// `Any.i64()` returns 0 for these; that 0 must not replace the declared default.
	for text in non_integer_port_inputs {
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

const letters_before_exponent = ['1fe0', '9abe7', '7be-1', '12fe3', '-1fe0', '+1ae2', '1_ae2',
	'1.5fe0']!

// The part of a float before its exponent may only hold digits, underscores and
// at most one decimal point followed by a digit (TOML 1.0, "Float").
fn test_letters_before_the_exponent_are_rejected() {
	for literal in letters_before_exponent {
		if _ := toml.parse_text('x = ${literal}') {
			assert false, '`${literal}` should be rejected'
		}
	}
}

const missing_fraction_digits = ['9.E9', '9.e9', '-1.E2', '+1.E+2']!

fn test_decimal_point_before_an_uppercase_exponent_is_rejected() {
	for literal in missing_fraction_digits {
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

const zero_literals_with_exponents = ['0e2', '+0e2', '-0e2', '0E2', '0e-1', '0e+05', '0e1_0', '0.0e2']!

// A float may have `0` as its integer part followed directly by an exponent, as in
// `0e2`. A leading zero is still rejected when it is followed by more digits, and an
// exponent needs at least one digit.
fn test_zero_with_exponent_is_a_valid_float() {
	for literal in zero_literals_with_exponents {
		doc := toml.parse_text('x = ${literal}') or {
			assert false, '`${literal}` should be a valid float: ${err.msg()}'
			return
		}
		assert doc.value('x').f64() == 0.0, literal
	}
}

const invalid_exponent_forms = ['00e2', '01e2', '+00e2', '-01e2', '0_0e2', '00.5e1', '0e', '1e',
	'-1e', '1E', '0e_1', '0ea', '0eF', '0e1b', '0e0x1', '1ex', '1e+2a', '0e+_1', '0E-', '1e+']!

fn test_leading_zero_or_invalid_exponent_is_rejected() {
	for literal in invalid_exponent_forms {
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

fn test_string() {
	str_value := 'test string'
	toml_txt := 'string = "test string"'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('string')
	assert value == toml.Any(str_value)
	assert value as string == str_value
	assert value.string() == str_value
}

fn test_i64() {
	toml_txt := 'i64 = 120'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('i64')
	assert value == toml.Any(i64(120))
	assert value as i64 == 120
	assert value.i64() == i64(120)
}

fn test_bool() {
	toml_txt := '
bool_true = true
bool_false = false'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value_true := toml_doc.value('bool_true')
	assert value_true == toml.Any(true)
	assert value_true as bool == true
	assert value_true != toml.Any(false)
	assert value_true as bool != false
	assert value_true.bool() == true

	value_false := toml_doc.value('bool_false')
	assert value_false == toml.Any(false)
	assert value_false as bool == false
	assert value_false != toml.Any(true)
	assert value_false as bool != true
	assert value_false.bool() == false
}

fn test_bool_key_is_not_value() {
	toml_txt := 'true = true
false = false'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value_true := toml_doc.value('true')
	assert value_true == toml.Any(true)
	assert value_true as bool == true
	assert value_true != toml.Any(false)
	assert value_true as bool != false

	value_false := toml_doc.value('false')
	assert value_false == toml.Any(false)
	assert value_false as bool == false
	assert value_false != toml.Any(true)
	assert value_false as bool != true
}

fn test_single_letter_key() {
	toml_txt := '[v]
open_sourced = "Jun 22 2019 20:20:28"'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('v.open_sourced').string()
	assert value == 'Jun 22 2019 20:20:28'
}

fn test_hex_values() {
	// Regression test
	// '0xb' is carefully chosen to include the 'b' character that also denotes binary via 0b prefix.
	// '0xbbbbbb' has repeating 'b' characters, which are valid hex digits.
	toml_txt := 'hex = 0xb
hex_repeating = 0xbbbbbb
hex_mixed = 0xb0bb1e'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('hex')
	assert value as i64 == 11
	assert value.i64() == 11

	value_repeating := toml_doc.value('hex_repeating')
	assert value_repeating as i64 == 12303291
	assert value_repeating.i64() == 12303291

	value_mixed := toml_doc.value('hex_mixed')
	assert value_mixed as i64 == 0xb0bb1e
	assert value_mixed.i64() == 0xb0bb1e
}

const invalid_prefixed_integers = ['0bb', '0b10bb', '0xx', '0xbb__bb', '+0xbb', '-0xbb', '0xbb_',
	'0x_bb']!

fn test_repeated_hex_digits_do_not_allow_invalid_numbers() {
	for literal in invalid_prefixed_integers {
		if _ := toml.parse_text('number = ${literal}') {
			assert false, 'expected invalid number `${literal}` to be rejected'
		}
	}
}

fn test_comment_as_last_value() {
	toml_txt := '
test = 42
# this line has comment as last thing'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('test')
	assert value as i64 == 42
	assert value.i64() == 42
}

fn test_nan_and_inf_values() {
	mut toml_doc := toml.parse_text('nan = nan') or { panic(err) }
	mut value := toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('nan = nan#comment') or { panic(err) }
	value = toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('nan = -nan') or { panic(err) }
	value = toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('nan = +nan') or { panic(err) }
	value = toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('inf = inf') or { panic(err) }
	value = toml_doc.value('inf')
	assert value is f64
	assert math.is_inf(value.f64(), 1)

	toml_doc = toml.parse_text('inf = +inf') or { panic(err) }
	value = toml_doc.value('inf')
	assert math.is_inf(value.f64(), 1)

	toml_doc = toml.parse_text('inf = -inf') or { panic(err) }
	value = toml_doc.value('inf')
	assert math.is_inf(value.f64(), -1)
}

const types_text = '
modules = [ "ui", "toml" ]
errors = []

[[themes]]
name = "Dracula"
colors = [ "red", "black", "white" ]

[[themes]]
name = "Lemon"
colors = [
	"green",
	"yellow",
	[ "transparent" ]
]

[[tests]]
id = 1

[[tests]]
id = 2

[values]
nan = nan
inf = inf
test = 2
minus-inf = -inf

[[themes]]
name = "Ice"
colors = [
	"blue",
	"white"
]
'

const toml_text_2 = "
[defaults]
  run.flags = ['-f 1']

  [[defaults.env]]
    'RUN_PATH' = '\$OUT_PATH'
    'RUN_TIME' = 5
    'TEST_PATH' = '/tmp/test'
"

const toml_text_3 = '
[[foo.bar]]
baz = 1
bzz = 1

[[foo.bar]]
baz = 2
bzz = 2
'

fn test_value_query_in_array() {
	toml_doc := toml.parse_text(types_text) or { panic(err) }
	mut value := toml_doc.value('themes[0].colors[1]').string()
	assert value == 'black'
	value = toml_doc.value('themes[1].colors[0]').string()
	assert value == 'green'
	value = toml_doc.value('themes[1].colors[2].[0]').string()
	assert value == 'transparent'
	value = toml_doc.value('modules[1]').string()
	assert value == 'toml'
	value = toml_doc.value('errors[11]').default_to('<none>').string()
	assert value == '<none>'

	value = toml_doc.value('themes[2].colors[0]').string()
	assert value == 'blue'
}

fn test_any_value_query() {
	toml_doc := toml.parse_text(types_text) or { panic(err) }
	themes := toml_doc.value('themes')
	assert themes.value('[0].colors[0]').string() == 'red'

	themes_arr := toml_doc.value('themes') as []toml.Any
	assert themes_arr[0].value('colors[0]').string() == 'red'

	mut any := themes
	assert any.value('[1].name').string() == 'Lemon'
	any = any.value('[1]')
	assert any.value('name').string() == 'Lemon'

	any = toml_doc.value('themes').value('[1].colors').value('[1]')
	assert any.string() == 'yellow'

	any = toml_doc.value('themes[1]').value('colors[1]')
	assert any.string() == 'yellow'

	any = toml_doc.value('themes[1].colors[0]')
	assert any.string() == 'green'

	any = toml_doc.value('values')
	any = any.value('test')
	assert any.int() == 2
}

fn test_inf_and_nan_query() {
	toml_doc := toml.parse_text(types_text) or { panic(err) }

	value := toml_doc.value('values.nan').string()
	assert value == 'nan'

	assert math.is_inf(toml_doc.value('values.inf').f64(), 1)
	assert math.is_inf(toml_doc.value('values.minus-inf').f64(), -1)
}

fn test_any_value_query_2() {
	toml_doc := toml.parse_text(toml_text_2) or { panic(err) }
	defaults := toml_doc.value('defaults')
	assert defaults.value('run.flags[0]').string() == '-f 1'
	assert defaults.value('env[0].RUN_TIME').int() == 5
}

fn test_any_value_query_for_nested_tables_array() {
	toml_doc := toml.parse_text(toml_text_3) or { panic(err) }
	items := toml_doc.value('foo.bar').array()
	assert items.len == 2
	assert items[0].value('baz').int() == 1
	assert items[0].value('bzz').int() == 1
	assert items[1].value('baz').int() == 2
	assert items[1].value('bzz').int() == 2
}

enum JobTitle {
	worker
	executive
	manager
}

struct Pet {
	name           string
	nicknames      []string
	age            u64
	income         int
	height         f32
	has_furr       bool
	title          JobTitle
	address        Address
	meal_frequency map[string]int
}

struct Address {
	street string
	city   string
}

struct AnyStruct {
	val toml.Any
}

struct Employee {
mut:
	name     string
	age      int
	salary   f32
	is_human bool
	title    JobTitle
}

struct Arrs {
	strs  []string
	bools []bool
	ints  []int
	i64s  []i64
	u64s  []u64
	f32s  []f32
	f64s  []f64
	dts   []toml.DateTime
	dates []toml.Date
	times []toml.Time
}

// individual because toml.decode[Foo](str)! == foo is false
struct AnyArr {
	arr []toml.Any
}

struct Item {
	name string
}

struct Doc {
	items []Item
}

struct MapDoc {
	items map[string]Item
}

fn test_encode_and_decode() {
	p := Pet{'Mr. Scratchy McEvilPaws', ['Freddy', 'Fred', 'Charles'], 8, -1, 0.8, true, .manager, Address{'1428 Elm Street', 'Springwood'}, {
		'bones':  2
		'kibble': 5
	}}
	s := 'name = "Mr. Scratchy McEvilPaws"
nicknames = [
  "Freddy",
  "Fred",
  "Charles"
]
age = 8
income = -1
height = 0.8
has_furr = true
title = 2
address = { street = "1428 Elm Street", city = "Springwood" }
meal_frequency = { bones = 2, kibble = 5 }'

	assert toml.encode[Pet](p) == s
	assert toml.decode[Pet](s)! == p
}

fn test_encode_and_decode_any() {
	a := AnyStruct{toml.Any(10)}
	s := 'val = 10'

	assert toml.encode[AnyStruct](a) == s
	assert toml.decode[AnyStruct](s)!.val.int() == 10
}

pub fn (e Employee) to_toml() string {
	mut mp := map[string]toml.Any{}
	mp['name'] = toml.Any(e.name)
	mp['age'] = toml.Any(e.age)
	mp['is_human'] = toml.Any(e.is_human)
	// Change some values to assert that the custom method is used instead of generic encoding.
	mp['salary'] = toml.Any(f32(e.salary) + 5000.0)
	mp['title'] = toml.Any(int(e.title) + 1)
	return mp.to_toml()
}

pub fn (mut e Employee) from_toml(any toml.Any) {
	mp := any.as_map()
	e.name = mp['name'] or { toml.Any('') }.string()
	e.age = mp['age'] or { toml.Any(0) }.int()
	e.is_human = mp['is_human'] or { toml.Any(false) }.bool()
	// Change some values to assert that the custom method is used instead of generic decoding.
	e.salary = mp['salary'] or { toml.Any(0) }.f32() - 15000.0
	e.title = unsafe { JobTitle(mp['title'] or { toml.Any(0) }.int() - 2) }
}

fn test_custom_encode_and_decode() {
	x := Employee{'Peter', 28, 95000.5, true, .executive}
	s := toml.encode[Employee](x)
	eprintln('Employee x: ${s}')
	assert s == r'name = "Peter"
age = 28
is_human = true
salary = 100000.5
title = 2'

	y := toml.decode[Employee](s) or {
		println(err)
		assert false
		return
	}
	eprintln('Employee y: ${y}')
	assert y.name == 'Peter'
	assert y.age == 28
	assert y.salary == 85000.5
	assert y.is_human == true
	assert y.title == .worker
}

struct Example1 {
	arr []Problem
}

struct Example2 {
	arr []Problem
}

struct Problem {
	x int
}

pub fn (example Example1) to_toml() string {
	return '[This is Valid]'
}

pub fn (problem Problem) to_toml() string {
	return 'a problem'
}

fn test_custom_encode_of_complex_struct() {
	assert toml.encode(Example1{}) == '[This is Valid]'
	assert toml.encode(Example2{[Problem{}, Problem{}]}) == 'arr = [
  "a problem",
  "a problem"
]'
}

struct Example3 {
	arr_arr [][]Problem
}

struct Example4 {
	mp map[string]Problem
}

pub fn (example Example3) to_toml() string {
	return '[This is Valid]'
}

pub fn (example Example4) to_toml() string {
	return '[This is Valid]'
}

fn test_custom_encode_of_nested_complex_struct() {
	assert toml.encode(Example3{}) == '[This is Valid]'
	assert toml.encode(Example4{}) == '[This is Valid]'
}

struct Example5 {
	mp map[string]Problem
}

fn test_map_encode_of_complex_struct() {
	mut mp := map[string]Problem{}
	mp['key_one'] = Problem{}
	mp['key_two'] = Problem{}
	assert toml.encode(Example5{ mp: mp }) == 'mp = { key_one = "a problem", key_two = "a problem" }'
}

struct Example6 {
	ptr voidptr
	r   rune
}

fn test_encode_for_exotic_types() {
	assert toml.encode(Example6{ ptr: unsafe { &voidptr(nil) }, r: `🚀` }) == 'ptr = "0x0"\nr = "🚀"'
}

fn test_array_encode_decode() {
	a := Arrs{
		strs:  ['foo', 'bar']
		bools: [true, false]
		ints:  [-1, 2]
		i64s:  [i64(-2)]
		u64s:  [u64(123)]
		f32s:  [f32(1.0), f32(2.5)]
		f64s:  [100000.5, -123.0]
		dts:   [toml.DateTime{'1979-05-27T07:32:00Z'}, toml.DateTime{'1979-05-27T07:32:00Z'}]
		dates: [toml.Date{'1979-05-27'}, toml.Date{'2022-12-31'}]
		times: [toml.Time{'07:32:59'}, toml.Time{'17:32:04'}]
	}

	s := 'strs = [
  "foo",
  "bar"
]
bools = [
  true,
  false
]
ints = [
  -1,
  2
]
i64s = [
  -2
]
u64s = [
  123
]
f32s = [
  1.0,
  2.5
]
f64s = [
  100000.5,
  -123.0
]
dts = [
  1979-05-27T07:32:00Z,
  1979-05-27T07:32:00Z
]
dates = [
  1979-05-27,
  2022-12-31
]
times = [
  07:32:59,
  17:32:04
]'

	assert toml.encode[Arrs](a) == s
	assert toml.decode[Arrs](s)! == a

	any_a := AnyArr{[toml.Any(10), 20, 30]}
	any_s := 'arr = [
  10,
  20,
  30
]'

	assert toml.encode[AnyArr](any_a) == any_s
	assert toml.decode[AnyArr](any_s)!.arr.map(it.int()) == [10, 20, 30]
}

fn test_array_of_struct_decode() {
	doc := Doc{
		items: [
			Item{
				name: 'item #1'
			},
			Item{
				name: 'item #2'
			},
			Item{
				name: 'item #3'
			},
		]
	}

	encoded := toml.encode[Doc](doc)
	assert toml.decode[Doc](encoded)! == doc

	array_of_tables := '[[items]]
name = "item #1"

[[items]]
name = "item #2"

[[items]]
name = "item #3"'
	assert toml.decode[Doc](array_of_tables)! == doc
}

fn test_map_of_struct_decode() {
	doc := MapDoc{
		items: {
			'first':  Item{
				name: 'first one'
			}
			'second': Item{
				name: 'second one'
			}
		}
	}

	encoded := toml.encode[MapDoc](doc)
	assert toml.decode[MapDoc](encoded)! == doc

	table_doc := '[items.first]
name = "first one"

[items.second]
name = "second one"'
	assert toml.decode[MapDoc](table_doc)! == doc
}

fn test_decode_doc() {
	doc := toml.parse_text('name = "Peter"
age = 28
is_human = true
salary = 100000.5
title = 2')!
	// `Employee` has a `from_toml` method, and `Doc.decode` uses it like
	// `toml.decode` does (issue #37478): the method subtracts 15000 from the
	// salary and 2 from the title.
	e := doc.decode[Employee]()!
	assert e.name == 'Peter'
	assert e.age == 28
	assert e.salary == 85000.5
	assert e.is_human == true
	assert e.title == .worker
}

struct FromTomlPoint {
mut:
	x int
}

fn (mut p FromTomlPoint) from_toml(a toml.Any) {
	p.x = a.value('position.x').int()
}

fn test_doc_decode_uses_from_toml() {
	// `Doc.decode[T]` must use a custom `from_toml` method like `toml.decode[T]`
	// does (issue #37478).
	text := '[position]\nx = 3'
	assert toml.decode[FromTomlPoint](text)!.x == 3
	assert toml.parse_text(text)!.decode[FromTomlPoint]()!.x == 3
}

fn test_unsupported_type() {
	s := 'name = "Peter"'
	err_msg := 'toml.decode: expected struct, found '
	if _ := toml.decode[string](s) {
		assert false
	} else {
		assert err.msg() == err_msg + 'string'
	}
	if _ := toml.decode[[]string](s) {
		assert false
	} else {
		assert err.msg() == err_msg + '[]string'
	}
	if _ := toml.decode[int](s) {
		assert false
	} else {
		assert err.msg() == err_msg + 'int'
	}
	if _ := toml.decode[[]f32](s) {
		assert false
	} else {
		assert err.msg() == err_msg + '[]f32'
	}
	// ...

	doc := toml.parse_text('name = "Peter"')!
	assert doc.value('name').string() == 'Peter'
	if _ := doc.decode[string]() {
		assert false
	} else {
		assert err.msg() == 'Doc.decode: expected struct, found string'
	}
}

fn test_date_array_decode_with_spaces() {
	// test space after yyyy-mm-dd is not date-time separator but white to consume. issue # 25279
	s := '
dates = [ 1979-05-27    , 2022-12-31    ]
'
	a := Arrs{
		dates: [toml.Date{'1979-05-27'}, toml.Date{'2022-12-31'}]
	}
	assert toml.decode[Arrs](s)! == a
}

struct EscapedStrings {
	text string
}

const string_escape_inputs = ['plain', 'say "hi"', 'back\\slash', 'tab\there', 'new\nline', 'nul\x00here',
	'esc\x1b!', 'del\x7f!']!

fn test_encode_escapes_special_characters_in_strings() {
	// strings requiring escapes must round-trip: an unescaped quote,
	// backslash or newline produces TOML the decoder rejects.
	for original in string_escape_inputs {
		encoded := toml.encode(EscapedStrings{
			text: original
		})
		decoded := toml.decode[EscapedStrings](encoded)!
		assert decoded.text == original
	}
}

const unicode_and_control_inputs = ['こんにちは 😀', '\r\n\b\f', '\\\\\"']!

fn test_encode_escapes_all_control_bytes_and_preserves_unicode() {
	for c in 0 .. 32 {
		original := [u8(c)].bytestr()
		encoded := toml.encode(EscapedStrings{ text: original })
		assert toml.decode[EscapedStrings](encoded)!.text == original
	}
	for original in unicode_and_control_inputs {
		encoded := toml.encode(EscapedStrings{ text: original })
		assert toml.decode[EscapedStrings](encoded)!.text == original
	}
}

const encode_decode_toml = '# This TOML can reflect to a struct
name = "Tom"
age = 45
height = 1.97

birthday = 1980-04-23

strings = [
  "v matures",
  "like rings",
  "spread in the",
  "water"
]

bools = [true, false, true, true]

bools_br = [
  true,
  false,
  true,
  true
]

floats = [0.0, 1.0, 2.0, 3.0]

floats_br = [
  0.0,
  1.05,
  2.025,
  3.5001
]

int_map = {"a" = 0, "b" = 1, "c" = 2, "d" = 3}

[bio]
text = "Tom has done many great things"
years_of_service = 5

[field_remap]
txt = "I am remapped"
uint64 = 100

[config]
data = [ 1, 2, 3 ]
levels = { "info" = 1, "warn" = 2, "critical" = 3 }
'

struct FieldRemap {
	text string @[toml: 'txt']
	num  u64    @[toml: 'uint64']
}

struct Bio {
	text             string
	years_of_service int
}

struct User {
	name      string
	age       int
	height    f64
	birthday  toml.Date
	strings   []string
	bools     []bool
	bools_br  []bool
	floats    []f32
	floats_br []f32
	int_map   map[string]int

	config toml.Any
mut:
	bio   Bio
	remap FieldRemap
}

fn test_reflect() {
	toml_doc := toml.parse_text(encode_decode_toml) or { panic(err) }

	mut user := toml_doc.reflect[User]()
	user.bio = toml_doc.value('bio').reflect[Bio]()
	user.remap = toml_doc.value('field_remap').reflect[FieldRemap]()

	assert user.name == 'Tom'
	assert user.age == 45
	assert user.height == 1.97
	assert user.birthday.str() == '1980-04-23'
	assert user.strings == ['v matures', 'like rings', 'spread in the', 'water']
	assert user.bools == [true, false, true, true]
	assert user.bools_br == [true, false, true, true]
	assert user.floats == [f32(0.0), 1.0, 2.0, 3.0]
	assert user.floats_br == [f32(0.0), 1.05, 2.025, 3.5001]
	assert user.int_map == {
		'a': 0
		'b': 1
		'c': 2
		'd': 3
	}
	assert user.bio.text == 'Tom has done many great things'
	assert user.bio.years_of_service == 5

	assert user.remap.text == 'I am remapped'
	assert user.remap.num == 100

	assert user.config.value('data[0]').int() == 1
	assert user.config.value('levels.warn').int() == 2
}

struct TestStruct {
	foo int
	bar bool           @[skip]
	baz string = 'def' @[toml: barbaz]
}

fn test_toml_attr_encode() {
	assert toml.encode(TestStruct{}) == 'foo = 0\nbarbaz = "def"'
}

fn test_toml_attr_decode() {
	assert toml.decode[TestStruct]('foo = 0\nbarbaz = "def"')! == TestStruct{}
}

// Nested structs used to be limited to a single level, see
// https://github.com/vlang/v/issues/18110. They now decode at any depth.

struct Leaf {
	z int
}

struct Branch {
	y    int
	leaf Leaf
}

struct Tree {
	x      int
	branch Branch
}

struct Forest {
	trees  []Tree
	by_key map[string]Tree
}

const nested_toml_text = 'x = 1

[branch]
y = 2

[branch.leaf]
z = 3
'

fn test_decode_nested_struct() {
	t := toml.decode[Tree](nested_toml_text) or { panic(err) }
	assert t.x == 1
	assert t.branch.y == 2
	assert t.branch.leaf.z == 3
}

fn test_encode_nested_struct() {
	t := Tree{1, Branch{2, Leaf{3}}}
	assert toml.decode[Tree](toml.encode[Tree](t))! == t
}

fn test_decode_nested_struct_in_array() {
	f := toml.decode[Forest]('trees = [{ x = 1, branch = { y = 2, leaf = { z = 3 } } }]') or {
		panic(err)
	}
	assert f.trees.len == 1
	assert f.trees[0].x == 1
	assert f.trees[0].branch.y == 2
	assert f.trees[0].branch.leaf.z == 3
}

fn test_decode_nested_struct_in_map() {
	f := toml.decode[Forest]('[by_key.main]\nx = 1\n[by_key.main.branch]\ny = 2\n[by_key.main.branch.leaf]\nz = 3\n') or {
		panic(err)
	}
	assert f.by_key['main'].x == 1
	assert f.by_key['main'].branch.y == 2
	assert f.by_key['main'].branch.leaf.z == 3
}

struct Foo {
	foo int
}

struct FooBar {
	Foo
	bar int
	baz int
}

struct Inner {
	Foo
	deep string
}

struct Outer {
	Inner
	tag string
}

struct Skipped {
	Foo  @[skip]
	bar int
}

struct Remapped {
	Foo
	barbaz string @[toml: barbaz]
}

// The embedding struct's own field shadows the same-named embedded field.
struct Shadowed {
	Foo
	foo2 int @[toml: foo]
}

fn test_decode_embedded_flattened() {
	parsed := toml.decode[FooBar]('foo = 1\nbar = 2\nbaz = 3') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.bar == 2
	assert parsed.baz == 3
}

fn test_decode_embedded_table() {
	// Keys placed after a `[Foo]` header belong to that table, so the fields of the
	// embedding struct have to come before it.
	parsed := toml.decode[FooBar]('bar = 2\nbaz = 3\n\n[Foo]\nfoo = 1') or {
		panic(err)
	}
	assert parsed.foo == 1
	assert parsed.bar == 2
	assert parsed.baz == 3
}

fn test_decode_embedded_table_wins() {
	// The `[Foo]` table takes precedence over the flattened `foo` key.
	parsed := toml.decode[FooBar]('foo = 10\nbar = 2\n\n[Foo]\nfoo = 1') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.bar == 2
}

fn test_decode_embedded_nested() {
	parsed := toml.decode[Outer]('foo = 1\ndeep = "x"\ntag = "t"') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.deep == 'x'
	assert parsed.tag == 't'
}

fn test_decode_embedded_skip() {
	parsed := toml.decode[Skipped]('foo = 1\nbar = 2') or { panic(err) }
	assert parsed.foo == 0
	assert parsed.bar == 2
}

fn test_decode_embedded_attr() {
	parsed := toml.decode[Remapped]('foo = 1\nbarbaz = "def"') or { panic(err) }
	assert parsed.foo == 1
	assert parsed.barbaz == 'def'
}

fn test_decode_embedded_keeps_defaults() {
	parsed := toml.decode[FooBar]('bar = 2') or { panic(err) }
	assert parsed.foo == 0
	assert parsed.bar == 2
	assert parsed.baz == 0
}

fn test_encode_embedded_flattened() {
	encoded := toml.encode[FooBar](FooBar{Foo{1}, 2, 3})
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo').int() == 1
	assert doc.value('bar').int() == 2
	assert doc.value('baz').int() == 3
	assert doc.value('Foo') == toml.Any(toml.Null{})
}

fn test_encode_and_decode_embedded() {
	x := FooBar{Foo{1}, 2, 3}
	assert toml.decode[FooBar](toml.encode[FooBar](x))! == x
}

fn test_encode_embedded_nested() {
	x := Outer{Inner{Foo{1}, 'x'}, 't'}
	encoded := toml.encode[Outer](x)
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo').int() == 1
	assert doc.value('deep').string() == 'x'
	assert doc.value('tag').string() == 't'
	assert doc.value('Inner') == toml.Any(toml.Null{})
	assert doc.value('Outer') == toml.Any(toml.Null{})
	assert toml.decode[Outer](encoded)! == x
}

fn test_encode_embedded_skip() {
	encoded := toml.encode[Skipped](Skipped{Foo{1}, 2})
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo') == toml.Any(toml.Null{})
	assert doc.value('bar').int() == 2
}

fn test_encode_embedded_shadowed() {
	encoded := toml.encode[Shadowed](Shadowed{Foo{1}, 42})
	doc := toml.parse_text(encoded) or { panic(err) }
	assert doc.value('foo').int() == 42
}

// `toml.Date`, `toml.Time` and `toml.DateTime` are TOML scalars, so an embedded one
// is kept as a single value under its type name instead of being flattened.
struct DateStamp {
	toml.Date
}

struct TimeStamp {
	toml.Time
	name string
}

struct DateTimeStamp {
	toml.DateTime
}

fn test_encode_and_decode_embedded_date() {
	original := DateStamp{toml.Date{'2026-09-30'}}
	encoded := toml.encode[DateStamp](original)
	assert encoded == 'Date = 2026-09-30'
	restored := toml.decode[DateStamp](encoded)!
	assert restored.date == original.date
}

fn test_encode_and_decode_embedded_time() {
	original := TimeStamp{toml.Time{'07:32:59'}, 'x'}
	encoded := toml.encode[TimeStamp](original)
	assert encoded == 'Time = 07:32:59\nname = "x"'
	restored := toml.decode[TimeStamp](encoded)!
	assert restored.time == original.time
	assert restored.name == original.name
}

fn test_encode_and_decode_embedded_datetime() {
	original := DateTimeStamp{toml.DateTime{'1979-05-27T07:32:00Z'}}
	encoded := toml.encode[DateTimeStamp](original)
	assert encoded == 'DateTime = 1979-05-27T07:32:00Z'
	restored := toml.decode[DateTimeStamp](encoded)!
	assert restored.datetime == original.datetime
}

fn test_decode_embedded_date_keeps_default() {
	parsed := toml.decode[DateStamp]('other = 1') or { panic(err) }
	assert parsed.date == ''
}

struct EmptyTimes {
	title   string
	created toml.DateTime
	day     toml.Date
	clock   toml.Time
}

fn test_encode_skips_empty_date_time_fields() {
	// An unset `DateTime`, `Date` or `Time` holds empty text; encoding it
	// wrote `key = ` with no value, which `decode` rejects (issue #37477).
	encoded := toml.encode(EmptyTimes{ title: 'hi' })
	assert encoded == 'title = "hi"'
	assert toml.decode[EmptyTimes](encoded)! == EmptyTimes{ title: 'hi' }
	full := EmptyTimes{
		title:   'hi'
		created: toml.DateTime{'1979-05-27T07:32:00Z'}
		day:     toml.Date{'1979-05-27'}
		clock:   toml.Time{'07:32:59'}
	}
	assert toml.decode[EmptyTimes](toml.encode(full))! == full
}

// The parser descends recursively into inline tables and arrays, so the
// stack bounds how deeply they can nest. The iarna suite has
// `values/qa-table-inline-nested-1000.toml` and
// `values/qa-array-inline-nested-1000.toml` (1001 levels each), which the
// toml CI job parses on the 8 MB main thread of Linux. Each document is
// parsed in a spawned thread here, because threads get an 8 MB stack on
// every 64-bit target, while the main thread of Windows has only 1 MB.
const levels = 1001

fn nested_tables(n int) string {
	return 'key = ' + '{key = '.repeat(n - 1) + '{}' + '}'.repeat(n - 1) + '\n'
}

fn nested_arrays(n int) string {
	return 'key = ' + '['.repeat(n) + ']'.repeat(n) + '\n'
}

fn nested_tables_with_dotted_key(n int) string {
	return 'key = ' + '{key = '.repeat(n - 1) + '{a.b = 1}' + '}'.repeat(n - 1) + '\n'
}

fn nested_arrays_of_tables(n int) string {
	return 'key = ' + '[{key = '.repeat(n) + '1' + '}]'.repeat(n) + '\n'
}

// parse_and_query parses `source` and returns the TOML text of the value at
// `key`, or `ok` when `key` is empty. Querying is recursive too, so it runs in
// the same thread as the parser.
fn parse_and_query(source string, key string) string {
	doc := toml.parse_text(source) or { return 'parse error: ${err}' }
	if key == '' {
		return 'ok'
	}
	return doc.value(key).to_toml()
}

fn parse_in_thread(source string, key string) string {
	t := spawn parse_and_query(source, key)
	return t.wait()
}

fn test_inline_tables_nested_1001_levels() {
	key := 'key.'.repeat(levels - 1) + 'key'
	assert parse_in_thread(nested_tables(levels), key) == '{ }'
}

fn test_arrays_nested_1001_levels() {
	assert parse_in_thread(nested_arrays(levels), '') == 'ok'
}

fn test_dotted_key_in_inline_tables_nested_1001_levels() {
	key := 'key.'.repeat(levels) + 'a.b'
	assert parse_in_thread(nested_tables_with_dotted_key(levels), key) == '1'
}

fn test_arrays_of_inline_tables_nested_500_levels() {
	key := 'key[0].'.repeat(500) + 'key'
	assert parse_in_thread(nested_arrays_of_tables(500), key) == '1'
}

// The nesting depth limit (max_nesting_depth in vlib/toml/parser/parser.v)
// turns unbounded parser recursion into a bounded parse error, instead of a
// stack-overflow process abort at deeper input (issue #31946). Keep this
// constant in sync with the parser.
const max_nesting_depth = 1024

fn at_limit_nested_arrays() string {
	return 'key = ' + '['.repeat(max_nesting_depth) + ']'.repeat(max_nesting_depth)
}

fn at_limit_nested_inline_tables() string {
	return 'key = ' + '{key = '.repeat(max_nesting_depth) + '0' + '}'.repeat(max_nesting_depth)
}

fn test_nesting_at_max_nesting_depth_still_parses() {
	// deep parse checks run in spawned threads: threads have an 8 MB stack
	// on every 64-bit target, while the main thread of Windows has 1 MB.
	assert parse_in_thread(at_limit_nested_arrays(), '') == 'ok'
	assert parse_in_thread(at_limit_nested_inline_tables(), '') == 'ok'
}

fn test_nesting_over_max_nesting_depth_errors_instead_of_crashing() {
	arr_bad := 'key = ' + '['.repeat(max_nesting_depth + 1) + ']'.repeat(max_nesting_depth + 1)
	if doc := toml.parse_text(arr_bad) {
		// a successful parse here would mean the nesting guard regressed
		// into a potential stack-overflow abort again
		_ = doc
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}

	tbl_bad := 'key = ' + '{key = '.repeat(max_nesting_depth + 1) + '0' + '}'.repeat(max_nesting_depth + 1)
	if doc := toml.parse_text(tbl_bad) {
		_ = doc
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// mixed_nesting alternates array and inline-table containers along one
// chain, so the shared counter counts both forms in a single document.
fn mixed_nesting(n int) string {
	mut opens := []string{cap: n}
	for i in 0 .. n {
		opens << if i % 2 == 0 { '[' } else { '{key = ' }
	}
	mut closing := []string{cap: n}
	for i := n - 1; i >= 0; i-- {
		closing << if opens[i].len == 1 { ']' } else { '}' }
	}
	return 'key = ' + opens.join('') + '0' + closing.join('')
}

fn test_mixed_array_and_inline_table_nesting_at_both_boundaries() {
	assert parse_in_thread(mixed_nesting(max_nesting_depth), '') == 'ok'

	assert parse_in_thread(mixed_nesting(max_nesting_depth + 1), '').contains('maximum nesting depth')
}

// sibling containers each start from zero depth: without the deferred
// decrements, the second sibling would inherit the first one's depth.
fn test_sibling_containers_do_not_accumulate_depth() {
	sub := '['.repeat(max_nesting_depth - 1) + '0' + ']'.repeat(max_nesting_depth - 1)
	doc := 'key = [' + sub + ',' + sub + ',' + sub + ']'
	assert parse_in_thread(doc, '') == 'ok'
}

fn test_path_keys_survive_parser_disposal() {
	document := toml.parse_text('root."nested.key".value = 7\n'.clone())!
	gc_collect()
	expected := '{"root":{"nested.key":{"value":7}}}'
	actual := json2.encode(to.json_any(document.to_any()))
	assert actual == expected
}

fn test_nested_array_paths_preserve_table_values() {
	inputs := [
		'[[a]]\n[[a.b]]\nx=1\n[[a]]\n[a.b]\nx=2\n',
		'a=[{c={d=1}},{c={d=2}}]\n[[c.e]]\nvalue=3\n',
		'[[a]]\nc={d=1}\n[[c.e]]\nvalue=2\n',
		'[[a]]\nc={d=1}\n[[a]]\n[a.c]\ne=2\n',
		'[[a.b]]\nc={d=1}\n[[c.e]]\nvalue=2\n',
		'[[a.b]]\nc={d=1}\n[[a.b]]\n[a.b.c]\ne=2\n',
		'[[a]]\nc={d={e=1}}\n[[a]]\n[[a.c.d]]\ne=2\n',
		'[[a.b.c]]\nx=1\n[[a.b.c]]\nx=2\n',
		'[[a]]\nid=1\n[[a.b.c]]\nx=1\n[[a]]\nid=2\n[[a.b.c]]\nx=2\n',
		'[["a.b".c.d]]\nx=1\n',
		'[[a.b]]\ntrue=1\nfalse=2\n',
		'[[a.b.c]]\nx=1\n[a.b.c.meta]\ny=2\n[[a.b.c]]\nx=3\n',
		'[[a.b]]\nid=1\n[[a.b.c]]\nx=1\n[[a.b]]\nid=2\n[[a.b.c]]\nx=2\n',
	]
	expected := [
		'{"a":[{"b":[{"x":1}]},{"b":{"x":2}}]}',
		'{"a":[{"c":{"d":1}},{"c":{"d":2}}],"c":{"e":[{"value":3}]}}',
		'{"a":[{"c":{"d":1}}],"c":{"e":[{"value":2}]}}',
		'{"a":[{"c":{"d":1}},{"c":{"e":2}}]}',
		'{"a":{"b":[{"c":{"d":1}}]},"c":{"e":[{"value":2}]}}',
		'{"a":{"b":[{"c":{"d":1}},{"c":{"e":2}}]}}',
		'{"a":[{"c":{"d":{"e":1}}},{"c":{"d":[{"e":2}]}}]}',
		'{"a":{"b":{"c":[{"x":1},{"x":2}]}}}',
		'{"a":[{"id":1,"b":{"c":[{"x":1}]}},' +
			'{"id":2,"b":{"c":[{"x":2}]}}]}',
		'{"a.b":{"c":{"d":[{"x":1}]}}}',
		'{"a":{"b":[{"true":1,"false":2}]}}',
		'{"a":{"b":{"c":[{"x":1,"meta":{"y":2}},{"x":3}]}}}',
		'{"a":{"b":[{"id":1,"c":[{"x":1}]},' +
			'{"id":2,"c":[{"x":2}]}]}}',
	]
	for i, input in inputs {
		document := toml.parse_text(input)!
		actual := json2.decode[json2.Any](to.json(document))!
		want := json2.decode[json2.Any](expected[i])!
		assert actual == want, input
	}
}

fn test_nested_array_headers_reject_immutable_parents() {
	inputs := [
		'[[a]]\nc={d=1}\n[[a.c.e]]\nvalue=2\n',
		'[[a.b]]\nc={d=1}\n[[a.b.c.e]]\nvalue=2\n',
		'[[a.b]]\nc={d=1}\n[a.b.c]\ne=2\n',
		'a = {b={}}\n[[a.b.c]]\nx=1\n',
		'a.b = {c=[]}\n[[a.b.c]]\nx=1\n',
		'a = [{x=1}]\n[[a.b]]\ny=2\n',
		'a.b = [{x=1}]\n[a.b.c]\ny=2\n',
	]
	for input in inputs {
		if _ := toml.parse_text(input) {
			assert false, input
		}
	}
}

fn test_array_table_depth_is_not_limited_to_two_components() {
	parts := []string{len: 24, init: 'level${index}'}
	path := parts.join('.')
	document := toml.parse_text('[[${path}]]\nvalue=7\n')!
	entries := document.value(path).array()
	assert entries.len == 1
	value := entries[0].as_map()['value'] or { panic('missing value') }
	assert value.int() == 7
}
