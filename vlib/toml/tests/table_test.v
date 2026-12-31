import toml
import toml.ast
import toml.parser
import toml.scanner

const toml_table_text = 'inline = {a.b = 42}

many.dots.here.dot.dot.dot = {a.b.c = 1, a.b.d = 2}

a = {   a.b  =  1   }
b = {   "a"."b"  =  1   }
c = {   a   .   b  =  1   }
d = {   \'a\'   .   "b"  =  1   }
e = {a.b=1}

[tbl]
a.b.c = {d.e=1}

[tbl.x]
a.b.c = {d.e=1}

[[arr]]
t = {a.b=1}
T = {a.b=1}

[[arr]]
t = {a.b=2}
T = {a.b=2}'

fn test_tables() {
	mut toml_doc := toml.parse_text(toml_table_text) or { panic(err) }

	mut value := toml_doc.value('inline.a.b')
	assert value.int() == 42

	value = toml_doc.value('many.dots.here.dot.dot.dot.a.b.c')
	assert value.int() == 1

	value = toml_doc.value('many.dots.here.dot.dot.dot.a.b.d')
	assert value.int() == 2

	value = toml_doc.value('a.a.b')
	assert value.int() == 1

	value = toml_doc.value('b.a.b')
	assert value.int() == 1

	value = toml_doc.value('c.a.b')
	assert value.int() == 1

	value = toml_doc.value('d.a.b')
	assert value.int() == 1

	value = toml_doc.value('e.a.b')
	assert value.int() == 1

	value = toml_doc.value('tbl.a.b.c.d.e')
	assert value.int() == 1

	value = toml_doc.value('tbl.x.a.b.c.d.e')
	assert value.int() == 1

	mut m := toml_doc.value('tbl') as map[string]toml.Any

	value = m.value('a.b.c.d.e')
	assert value.int() == 1

	value = m.value('x.a.b.c.d.e')
	assert value.int() == 1

	arr := toml_doc.value('arr') as []toml.Any

	for i := 0; i < arr.len; i++ {
		entry := (arr[i] as map[string]toml.Any)
		value = entry.value('t.a.b')
		assert value.int() == i + 1
		value = entry.value('T.a.b')
		assert value.int() == i + 1
	}

	arr0 := arr[0] as map[string]toml.Any
	value = arr0.value('t.a.b')
	assert value.int() == 1
	value = arr0.value('T.a.b')
	assert value.int() == 1

	arr1 := arr[1] as map[string]toml.Any
	value = arr1.value('t.a.b')
	assert value.int() == 2
	value = arr1.value('T.a.b')
	assert value.int() == 2
}

struct Address {
	street string
	city   string
}

fn test_inline() {
	a := Address{'Elm Street', 'Springwood'}

	mut mp := map[string]toml.Any{}
	mp['street'] = toml.Any(a.street)
	mp['city'] = toml.Any(a.city)

	assert mp.to_inline_toml() == '{ street = "Elm Street", city = "Springwood" }'
}

enum JobTitle {
	worker
	executive
}

struct Item {
	name string
}

struct Collections {
	titles     []JobTitle
	by_title   map[string]JobTitle
	tables     []map[string]int
	texts      []map[string]string
	by_table   map[string]map[string]int
	by_list    map[string][]int
	lists      [][]int
	matrix     []map[string][][]int
	structs    []Item
	by_struct  map[string]Item
	timestamps []toml.DateTime
	by_day     map[string]toml.Date
}

// Note that TOML keys written after a `[table]` header belong to that table, so
// the root level keys come first.
const toml_text = 'titles = [0, 1, 0]
lists = [[1, 2], [3]]
timestamps = [2026-01-02T03:04:05Z]

[by_title]
main = 1

[by_table]
main = { x = 7 }

[by_list]
nums = [1, 2, 3]

[by_day]
start = 2026-01-02

[[tables]]
x = 1
[[tables]]
x = 2

[[texts]]
label = "a"

[[structs]]
name = "first"

[by_struct]
one = { name = "second" }
'

fn test_decode_enum_in_array() {
	c := toml.decode[Collections](toml_text) or { panic(err) }
	assert c.titles == [JobTitle.worker, JobTitle.executive, JobTitle.worker]
}

fn test_decode_enum_in_map() {
	c := toml.decode[Collections](toml_text) or { panic(err) }
	assert c.by_title == {
		'main': JobTitle.executive
	}
}

// A non-integer does not fit an enum element. `Any.int()` coerces booleans and
// floats and folds every other value to 0, so before this guard these elements
// were read as `worker` or `executive` instead of being skipped.
fn test_decode_enum_in_array_skips_mismatched() {
	c := toml.decode[Collections]('titles = [0, "skip", true, 1, 1.5, { x = 1 }, [1], 0]') or {
		panic(err)
	}
	assert c.titles == [JobTitle.worker, JobTitle.executive, JobTitle.worker]
}

fn test_decode_enum_in_map_skips_mismatched() {
	c := toml.decode[Collections]('[by_title]
zero = 0
one = 1
text = "skip"
flag = true
fraction = 1.5
table = { x = 1 }
list = [1]
') or {
		panic(err)
	}
	assert c.by_title == {
		'zero': JobTitle.worker
		'one':  JobTitle.executive
	}
}

fn test_decode_enum_map_with_all_mismatched_values_is_empty() {
	c := toml.decode[Collections]('[by_title]
text = "skip"
flag = true
') or {
		panic(err)
	}
	assert c.by_title.len == 0
}

fn test_decode_maps_in_array() {
	c := toml.decode[Collections](toml_text) or { panic(err) }
	assert c.tables == [
		{
			'x': 1
		}
		{
			'x': 2
		}
	]
	assert c.texts == [{
		'label': 'a'
	}]
}

fn test_decode_map_of_maps() {
	c := toml.decode[Collections](toml_text) or { panic(err) }
	assert c.by_table == {
		'main': {
			'x': 7
		}
	}
}

fn test_decode_map_of_arrays() {
	c := toml.decode[Collections](toml_text) or { panic(err) }
	assert c.by_list == {
		'nums': [1, 2, 3]
	}
}

fn test_decode_arrays_of_arrays() {
	c := toml.decode[Collections](toml_text) or { panic(err) }
	assert c.lists == [
		[1, 2]
		[3]
	]
}

fn test_decode_struct_collections_still_work() {
	c := toml.decode[Collections](toml_text) or { panic(err) }
	assert c.structs == [Item{'first'}]
	assert c.by_struct == {
		'one': Item{'second'}
	}
	assert c.timestamps == [toml.DateTime{'2026-01-02T03:04:05Z'}]
	assert c.by_day == {
		'start': toml.Date{'2026-01-02'}
	}
}

fn test_decode_skips_non_table_in_map_array() {
	c := toml.decode[Collections]('tables = [1, { x = 3 }, "y"]') or { panic(err) }
	// The elements that are not tables are skipped.
	assert c.tables == [{
		'x': 3
	}]
}

fn test_decode_map_skips_non_table_value() {
	c := toml.decode[Collections]('[by_table]\nnope = 1\nyes = { x = 2 }\n') or { panic(err) }
	assert c.by_table == {
		'yes': {
			'x': 2
		}
	}
}

// `Any.array()` wraps a scalar in a singleton array and turns a table into its
// values, so a source shape that is not an array must be skipped rather than
// coerced into one.
fn test_decode_skips_non_array_element() {
	c := toml.decode[Collections]('lists = [1, [2, 3], { x = 4 }, "skip", [], [5]]') or {
		panic(err)
	}
	assert c.lists == [
		[2, 3]
		[]
		[5]
	]
}

fn test_decode_map_skips_non_array_value() {
	c := toml.decode[Collections]('[by_list]\nscalar = 1\ntable = { x = 2 }\ntext = "skip"\nempty = []\nvalid = [3, 4]\n') or {
		panic(err)
	}
	assert c.by_list == {
		'empty': []int{}
		'valid': [3, 4]
	}
}

fn test_decode_skips_non_array_element_in_nested_map_array() {
	c := toml.decode[Collections]('matrix = [{ keep = [[1], 2, []], bad = 3 }]') or {
		panic(err)
	}
	assert c.matrix == [{
		'keep': [
			[1]
			[]
		]
	}]
}

fn test_decode_collections_round_trip() {
	original := Collections{
		titles:   [JobTitle.worker, JobTitle.executive]
		tables:   [{
			'x': 1
		}]
		by_table: {
			'main': {
				'x': 7
			}
		}
		by_list:  {
			'nums': [1, 2, 3]
		}
		lists:    [[1, 2], [3]]
		structs:  [Item{'first'}]
	}
	encoded := toml.encode[Collections](original)
	assert toml.decode[Collections](encoded)! == original
}

struct IntegerKeyConfig {
	nums map[int]string
}

struct KeyConfig[K] {
	nums map[K]string
}

fn check_keys[K](text string, expected map[K]string) {
	config := toml.decode[KeyConfig[K]](text)!
	assert config.nums == expected
}

fn test_decode_integer_map_keys() {
	config := toml.decode[IntegerKeyConfig]('nums = { 1 = "a", 2 = "b" }')!
	assert config.nums == {
		1: 'a'
		2: 'b'
	}
}

fn test_signed_integer_key_widths() {
	check_keys[i8]('nums = { "-128" = "min", 127 = "max", 128 = "skip", "-129" = "skip" }', {
		i8(-128): 'min'
		i8(127):  'max'
	})
	check_keys[i16]('nums = { "-32768" = "min", 32767 = "max", 32768 = "skip" }', {
		i16(-32768): 'min'
		i16(32767):  'max'
	})
	check_keys[int]('nums = { "-2147483648" = "min", 2147483647 = "max", 9223372036854775808 = "skip" }', {
		-2147483648: 'min'
		2147483647:  'max'
	})
	check_keys[i32]('nums = { "-2147483648" = "min", 2147483647 = "max", "-2147483649" = "skip" }', {
		i32(-2147483648): 'min'
		i32(2147483647):  'max'
	})
	check_keys[i64]('nums = { "-9223372036854775808" = "min", 9223372036854775807 = "max", 9223372036854775808 = "skip", "-9223372036854775809" = "skip" }', {
		i64(-9223372036854775807) - 1: 'min'
		i64(9223372036854775807):      'max'
	})
	check_keys[int]('nums = { "-1" = "negative", 42 = "positive" }', {
		int(-1): 'negative'
		int(42): 'positive'
	})
}

fn test_unsigned_integer_key_widths() {
	check_keys[u8]('nums = { 0 = "zero", 255 = "max", 256 = "skip", "-1" = "skip" }', {
		u8(0):   'zero'
		u8(255): 'max'
	})
	check_keys[u16]('nums = { 65535 = "max", 65536 = "skip" }', {
		u16(65535): 'max'
	})
	check_keys[u32]('nums = { 4294967295 = "max", 4294967296 = "skip" }', {
		u32(4294967295): 'max'
	})
	check_keys[u64]('nums = { 18446744073709551615 = "max", 18446744073709551616 = "skip" }', {
		u64(18446744073709551615): 'max'
	})
	check_keys[uint]('nums = { 42 = "value", "-1" = "skip" }', {
		uint(42): 'value'
	})
}

fn test_invalid_integer_keys_do_not_overwrite_zero() {
	check_keys[int]('nums = { 0 = "zero", abc = "skip", "" = "skip", "+" = "skip", "-" = "skip", "1.5" = "skip", " 1" = "skip", "0x10" = "skip", "1_0" = "skip", "+7" = "seven" }', {
		0: 'zero'
		7: 'seven'
	})
}

struct MapItem {
	name string
}

struct CollectionKeyConfig {
	labels map[string]string
	flags  map[bool]int
	items  map[i64]MapItem
	counts map[int]u8
	nested map[int]map[u64]string
}

fn test_map_key_controls_and_nested_ownership() {
	config := toml.decode[CollectionKeyConfig]('labels = { one = "a" }
flags = { true = 9, false = 4, other = 2 }
items = { 4294967296 = { name = "wide" } }
counts = { 1 = 255, 2 = 256 }
nested = { 1 = { 18446744073709551615 = "wide" }, 2 = { 7 = "second" } }')!
	assert config.labels == {
		'one': 'a'
	}
	assert config.flags == {
		true:  9
		false: 4
	}
	assert config.items[i64(4294967296)].name == 'wide'
	assert config.counts == {
		1: u8(255)
	}
	assert config.nested[1] == {
		u64(18446744073709551615): 'wide'
	}
	assert config.nested[2] == {
		u64(7): 'second'
	}
}

struct OptionalMapValues {
	values map[int]?string = {
		1: ?string('default')
	}
}

const optional_map_default_inputs = ['values = {}', 'values = { 2 = "ignored" }']!

fn test_unsupported_optional_map_values_keep_defaults() {
	for text in optional_map_default_inputs {
		value := toml.decode[OptionalMapValues](text)!
		assert value.values.len == 1
		assert (value.values[1] or { '' }) == 'default'
	}
}

type WideUnsignedKey = u64

fn test_unsigned_key_alias() {
	check_keys[WideUnsignedKey]('nums = { 18446744073709551615 = "wide" }', {
		WideUnsignedKey(18446744073709551615): 'wide'
	})
}

const nested_toml_text = '
[db]
enabled = true

[servers]
  # Indentation (tabs and/or spaces) is allowed but not required
  [servers.alpha]
  ip = "10.0.0.1"
  dc = "eqdc10"

  [servers.beta]
  ip = "10.0.0.2"
  dc = "eqdc10"

  [servers.alpha.tricky]
  ip = "10.0.0.100"

[firewall.rules]
	block = true

	[firewall.rules.limit]
	ip = "10.0.0.101"
'

fn test_parse() {
	toml_doc := toml.parse_text(nested_toml_text) or { panic(err) }
	// dump(toml_doc.ast)
	// assert false

	assert toml_doc.value('db.enabled').bool()
	// TODO: make this work
	assert toml_doc.value('servers.alpha.ip').string() == '10.0.0.1'
	assert toml_doc.value('servers.alpha.dc').string() == 'eqdc10'

	assert toml_doc.value('servers.beta.ip').string() == '10.0.0.2'
	assert toml_doc.value('servers.beta.dc').string() == 'eqdc10'

	assert toml_doc.value('servers.alpha.tricky.ip').string() == '10.0.0.100'
	assert toml_doc.value('firewall.rules.limit.ip').string() == '10.0.0.101'
	assert toml_doc.value('firewall.rules.block').bool() == true
}

fn test_dates() {
	toml_txt := '
	# Offset Date-Time
	odt1 = 1979-05-27T07:32:00Z
	odt2 = 1979-05-27T00:32:00-07:00
	odt3 = 1979-05-27T00:32:00.999999-07:00
	odt4 = 1979-05-27 07:32:00Z
	# Local Date-Time
	ldt1 = 1979-05-27T07:32:00
	ldt2 = 1979-05-27T00:32:00.999999
	# Local Date
	ld1 = 1979-05-27
	# Local Time
	lt1 = 07:32:00
	lt2 = 00:32:00.999999
'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	// Re-use vars
	mut odt_time := toml.DateTime{'1979-05-27T07:32:00Z'}
	mut odt_str := toml_doc.value('odt1').string()

	// odt1 test section
	assert odt_str == '1979-05-27T07:32:00Z'
	odt1 := toml_doc.value('odt1')
	assert odt1.datetime() == odt_time

	// odt2 test section
	odt_time = toml.DateTime{'1979-05-27T00:32:00-07:00'}
	odt2 := toml_doc.value('odt2')
	assert odt2.datetime() == odt_time

	// odt3 test section
	odt_time = toml.DateTime{'1979-05-27T00:32:00.999999-07:00'}
	odt3 := toml_doc.value('odt3')
	assert odt3.datetime() == odt_time

	// odt4 test section
	odt_time = toml.DateTime{'1979-05-27 07:32:00Z'}
	odt4 := toml_doc.value('odt4')
	assert odt4.datetime() == odt_time

	// ldt1 test section
	odt_time = toml.DateTime{'1979-05-27T07:32:00'}
	ldt1 := toml_doc.value('ldt1')
	assert ldt1.datetime() == odt_time

	// ldt2 test section
	odt_time = toml.DateTime{'1979-05-27T00:32:00.999999'}
	ldt2 := toml_doc.value('ldt2')
	assert ldt2.datetime() == odt_time

	// ld1 test section
	od_time := toml.Date{'1979-05-27'}
	ld1 := toml_doc.value('ld1')
	assert ld1.date() == od_time
	assert ld1.string() == '1979-05-27'

	// lt1 test section
	mut ot_time := toml.Time{'07:32:00'}
	lt1 := toml_doc.value('lt1')
	assert lt1.time() == ot_time
	assert lt1.string() == '07:32:00'

	// lt2 test section
	ot_time = toml.Time{'00:32:00.999999'}
	lt2 := toml_doc.value('lt2')
	assert lt2.time() == ot_time
	assert lt2.string() == '00:32:00.999999'
}

fn test_scanner_lookbehind_preserves_signed_numbers_and_datetime() ! {
	doc := toml.parse_text('negative = -12
positive = +34
float = -1.25
date = 1979-05-27 07:32:00Z
')!
	assert doc.value('negative').int() == -12
	assert doc.value('positive').int() == 34
	assert doc.value('float').f64() == -1.25
	assert doc.value('date').datetime() == toml.DateTime{'1979-05-27 07:32:00Z'}
}

const invalid_local_time_offsets = ['17:45:00+02:00', '17:45:00-05:00', '17:45:00Z', '17:45:00z',
	'17:45:00.5Z', '[17:45:00Z]', '{ t = 17:45:00+01:00 }']!

// A local time has no time zone; an offset is only valid in an offset date-time.
fn test_local_time_with_an_offset_is_rejected() {
	for value in invalid_local_time_offsets {
		if _ := toml.parse_text('x = ${value}') {
			assert false, '`${value}` should be rejected'
		}
	}
}

const valid_time_and_datetime_literals = ['17:45:00', '17:45:00.123', '1979-05-27T07:32:00Z',
	'1979-05-27T07:32:00+02:00', '1979-05-27T07:32:00-05:00', '1979-05-27 07:32:00Z',
	'1979-05-27T07:32:00']!

fn test_local_times_and_offset_date_times_still_parse() {
	for value in valid_time_and_datetime_literals {
		toml.parse_text('x = ${value}') or {
			assert false, '`${value}` should parse: ${err.msg()}'
		}
	}
}

const default_values_toml = '# This TOML can reflect/decode to a struct
val_string = "test"
val_bool = false
val_int = 456
val_i64 = 4567
val_u64 = 45678
val_f32 = 200.2
val_f64 = 2000.2
val_datetime = 2024-10-05 09:10:20.000
val_date = 2099-09-09
val_time = 22:22:22.222
'

const toml_all_default_text = '# This TOML can reflect/decode to a struct all with default values'

struct Test {
	val_string   string        = 'abcd'
	val_bool     bool          = true
	val_int      int           = 123
	val_i64      i64           = 1234
	val_u64      u64           = 12345
	val_f32      f32           = 100.1
	val_f64      f64           = 1000.1
	val_datetime toml.DateTime = toml.DateTime{'1980-07-11 21:23:42.123'}
	val_date     toml.Date     = toml.Date{'1977-07-07'}
	val_time     toml.Time     = toml.Time{'11:11:11.111'}
}

fn test_reflect_default_values() {
	toml_has_values := toml.parse_text(default_values_toml) or { panic(err) }
	test_has_values := toml_has_values.reflect[Test]()

	assert test_has_values.val_string == 'test'
	assert test_has_values.val_bool == false
	assert test_has_values.val_int == 456
	assert test_has_values.val_i64 == 4567
	assert test_has_values.val_u64 == 45678
	assert test_has_values.val_f32 == 200.2
	assert test_has_values.val_f64 == 2000.2
	assert test_has_values.val_datetime == toml.DateTime{'2024-10-05 09:10:20.000'}
	assert test_has_values.val_date == toml.Date{'2099-09-09'}
	assert test_has_values.val_time == toml.Time{'22:22:22.222'}

	toml_all_default_values := toml.parse_text(toml_all_default_text) or { panic(err) }
	test_all_default_values := toml_all_default_values.reflect[Test]()

	assert test_all_default_values.val_string == 'abcd'
	assert test_all_default_values.val_bool == true
	assert test_all_default_values.val_int == 123
	assert test_all_default_values.val_i64 == 1234
	assert test_all_default_values.val_u64 == 12345
	assert test_all_default_values.val_f32 == 100.1
	assert test_all_default_values.val_f64 == 1000.1
	assert test_all_default_values.val_datetime == toml.DateTime{'1980-07-11 21:23:42.123'}
	assert test_all_default_values.val_date == toml.Date{'1977-07-07'}
	assert test_all_default_values.val_time == toml.Time{'11:11:11.111'}
}

fn test_decode_struct_default_values() {
	test_has_values := toml.decode[Test](default_values_toml) or { panic(err) }
	assert test_has_values.val_string == 'test'
	assert test_has_values.val_bool == false
	assert test_has_values.val_int == 456
	assert test_has_values.val_i64 == 4567
	assert test_has_values.val_u64 == 45678
	assert test_has_values.val_f32 == 200.2
	assert test_has_values.val_f64 == 2000.2
	assert test_has_values.val_datetime == toml.DateTime{'2024-10-05 09:10:20.000'}
	assert test_has_values.val_date == toml.Date{'2099-09-09'}
	assert test_has_values.val_time == toml.Time{'22:22:22.222'}

	test_all_default_values := toml.decode[Test](toml_all_default_text) or { panic(err) }
	assert test_all_default_values.val_string == 'abcd'
	assert test_all_default_values.val_bool == true
	assert test_all_default_values.val_int == 123
	assert test_all_default_values.val_i64 == 1234
	assert test_all_default_values.val_u64 == 12345
	assert test_all_default_values.val_f32 == 100.1
	assert test_all_default_values.val_f64 == 1000.1
	assert test_all_default_values.val_datetime == toml.DateTime{'1980-07-11 21:23:42.123'}
	assert test_all_default_values.val_date == toml.Date{'1977-07-07'}
	assert test_all_default_values.val_time == toml.Time{'11:11:11.111'}
}

fn test_default_to() {
	default_value := 4321
	mut toml_txt := 'var = 1234'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }
	value := toml_doc.value('tar').default_to(default_value).int()
	assert value == default_value
}

struct Nested {
	n int
}

struct DefaultNested {
	count int = 11
	text  string
}

struct DefaultNestedOptions {
	plain    DefaultNested  = DefaultNested{42, 'initial'}
	optional ?DefaultNested = DefaultNested{42, 'initial'}
	empty    ?DefaultNested
}

struct Optionals {
	a      ?int
	b      ?string
	c      ?bool
	f      ?f64
	n      ?u16
	role   ?JobTitle
	day    ?toml.Date
	nested ?Nested
	list   ?[]int
}

fn test_decode_option_fills_from_value() {
	o := toml.decode[Optionals]('a = 5\nb = "hi"\nc = true\nf = 1.5\nn = 8080\nrole = 1\nday = 2026-01-02\n\n[nested]\nn = 3\n') or {
		panic(err)
	}
	assert (o.a or { -1 }) == 5
	assert (o.b or { 'unset' }) == 'hi'
	assert (o.c or { false }) == true
	assert (o.f or { 0.0 }) == 1.5
	assert (o.n or { u16(0) }) == u16(8080)
	assert (o.role or { JobTitle.worker }) == JobTitle.executive
	assert (o.day or { toml.Date{} }).str() == '2026-01-02'
	assert (o.nested or { Nested{} }).n == 3
}

// A key that is not in the document leaves the field at `none`, which is the
// point of an Option: absence is distinguishable from a zero value.
fn test_decode_option_stays_none_for_missing_key() {
	o := toml.decode[Optionals]('a = 5') or { panic(err) }
	assert (o.a or { -1 }) == 5
	assert (o.b or { 'unset' }) == 'unset'
	assert (o.c or { false }) == false
	assert (o.f or { 0.0 }) == 0.0
	assert (o.n or { u16(7) }) == u16(7)
	assert (o.role or { JobTitle.worker }) == JobTitle.worker
	assert (o.day or { toml.Date{} }).str() == ''
	assert (o.nested or { Nested{} }).n == 0
}

fn test_encode_option_writes_the_payload() {
	s := toml.encode[Optionals](Optionals{
		a:      5
		b:      'hi'
		n:      u16(8080)
		role:   JobTitle.executive
		day:    toml.Date{'2026-01-02'}
		nested: Nested{3}
	})
	doc := toml.parse_text(s) or { panic(err) }
	assert doc.value('a').int() == 5
	assert doc.value('b').string() == 'hi'
	assert doc.value('n').int() == 8080
	assert doc.value('role').int() == 1
	assert doc.value('day').date().str() == '2026-01-02'
	assert doc.value('nested.n').int() == 3
}

// TOML has no null, so a `none` field must not produce a key at all. It used to
// be written as the string "Option(none)".
fn test_encode_option_omits_none() {
	s := toml.encode[Optionals](Optionals{})
	assert !s.contains('none')
	assert s.trim_space() == ''
	doc := toml.parse_text(toml.encode[Optionals](Optionals{ a: 5 })) or { panic(err) }
	assert doc.value('a').int() == 5
	assert doc.value('b') == toml.Any(toml.Null{})
}

fn test_encode_decode_option_round_trip() {
	original := Optionals{
		a:      5
		b:      'hi'
		c:      true
		f:      1.5
		n:      u16(8080)
		role:   JobTitle.executive
		day:    toml.Date{'2026-01-02'}
		nested: Nested{3}
	}
	back := toml.decode[Optionals](toml.encode[Optionals](original)) or { panic(err) }
	assert back == original
}

struct OptionalMaps {
	labels ?map[string]string
	ports  ?map[int]u16
	nested ?map[string]map[string]int
	items  ?map[string]Nested
	preset ?map[string]int = {
		'old': 1
	}
}

fn test_decode_optional_maps() {
	o := toml.decode[OptionalMaps]('labels = { a = "x", b = "y" }\nports = { 1 = 80, 2 = 70000 }\n[nested.one]\nn = 1\n[items.two]\nn = 2\n[preset]\nnew = 3')!
	assert o.labels? == {
		'a': 'x'
		'b': 'y'
	}
	// A value that does not fit is left out, as for a plain map field.
	assert o.ports? == {
		1: u16(80)
	}
	assert o.nested? == {
		'one': {
			'n': 1
		}
	}
	assert o.items? == {
		'two': Nested{2}
	}
	assert o.preset? == {
		'new': 3
	}
	assert toml.decode[OptionalMaps](toml.encode(o))! == o
}

fn test_decode_optional_maps_empty_and_missing() {
	empty := toml.decode[OptionalMaps]('labels = {}')!
	assert empty.labels? == map[string]string{}
	assert empty.ports == none
	assert empty.preset? == {
		'old': 1
	}
}

// An out of range value for a narrow payload is rejected the same way it is for
// a plain field, so the option stays at its previous value.
fn test_decode_option_rejects_out_of_range() {
	o := toml.decode[Optionals]('n = 99999') or { panic(err) }
	assert (o.n or { u16(7) }) == u16(7)
}

fn test_decode_optional_struct_keeps_initialized_defaults() {
	o := toml.decode[DefaultNestedOptions]('[plain]\ntext = "changed"\n[optional]\ntext = "changed"\n[empty]\ntext = "new"')!
	optional := o.optional or { panic('expected optional struct') }
	assert optional.count == 42
	assert optional.text == 'changed'
	assert optional == o.plain
	empty := o.empty or { panic('expected newly initialized struct') }
	assert empty.count == 11
	assert empty.text == 'new'
}

const default_nested_table_inputs = ['', '[plain]\n[optional]']!

fn test_decode_optional_struct_empty_and_missing_tables_keep_defaults() {
	for input in default_nested_table_inputs {
		o := toml.decode[DefaultNestedOptions](input)!
		optional := o.optional or { panic('expected initialized struct') }
		assert optional.count == 42
		assert optional.text == 'initial'
		assert optional == o.plain
		assert o.empty == none
	}
	updated := toml.decode[DefaultNestedOptions]('[optional]\ncount = 0')!
	assert (updated.optional or { panic('expected updated struct') }).count == 0
	assert (updated.optional or { panic('expected updated struct') }).text == 'initial'
}

fn root_table_reference(mut p parser.Parser) !&map[string]ast.Value {
	return p.find_table()!
}

fn child_table_reference(mut p parser.Parser) !&map[string]ast.Value {
	return p.find_sub_table(['child'])!
}

fn nested_table_reference(mut p parser.Parser, mut table map[string]ast.Value) !&map[string]ast.Value {
	return p.find_in_table(mut table, ['nested'])!
}

fn set_table_reference_value(table &map[string]ast.Value, key string, value ast.Value) {
	// Mutate through the original returned reference, including after its parent rehashes.
	unsafe { (*table)[key] = value }
}

fn table_reference_value(table &map[string]ast.Value, key string) ast.Value {
	return (*table)[key] or { panic('missing table key `${key}`') }
}

fn test_public_parser_table_references_share_mutations_after_parent_rehash() {
	mut source := scanner.new_simple_text('')!
	mut p := parser.new_parser(parser.Config{ scanner: &source })
	p.init()!
	mut root := root_table_reference(mut p)!
	mut child := child_table_reference(mut p)!
	set_table_reference_value(child, 'before', ast.Number{ text: '1' })
	root.reserve(2048)
	for i in 0 .. 1024 {
		set_table_reference_value(root, 'sibling${i}', ast.Number{ text: i.str() })
	}
	child.reserve(512)
	set_table_reference_value(child, 'after', ast.Number{ text: '2' })
	mut again := child_table_reference(mut p)!
	assert table_reference_value(again, 'before').str() == '1'
	assert table_reference_value(again, 'after').str() == '2'
	set_table_reference_value(again, 'from_parent', ast.Number{ text: '3' })
	assert table_reference_value(child, 'from_parent').str() == '3'
	parent_child := table_reference_value(root, 'child') as map[string]ast.Value
	assert (parent_child['after'] or { panic('missing after') }).str() == '2'
	assert (parent_child['from_parent'] or { panic('missing from_parent') }).str() == '3'
	assert root_table_reference(mut p)!.len == 1025
}

fn test_public_find_in_table_reference_survives_outer_and_inner_rehash() {
	mut source := scanner.new_simple_text('')!
	mut p := parser.new_parser(parser.Config{ scanner: &source })
	p.init()!
	mut outer := map[string]ast.Value{}
	mut nested := nested_table_reference(mut p, mut outer)!
	set_table_reference_value(nested, 'before', ast.Number{ text: '11' })
	outer.reserve(2048)
	for i in 0 .. 1024 {
		outer['sibling${i}'] = ast.Number{ text: i.str() }
	}
	nested.reserve(512)
	set_table_reference_value(nested, 'after', ast.Number{ text: '22' })
	mut again := nested_table_reference(mut p, mut outer)!
	set_table_reference_value(again, 'from_parent', ast.Number{ text: '33' })
	assert table_reference_value(nested, 'from_parent').str() == '33'
	assert table_reference_value(again, 'before').str() == '11'
	assert table_reference_value(again, 'after').str() == '22'
	parent_nested := (outer['nested'] or { panic('missing nested') }) as map[string]ast.Value
	assert (parent_nested['after'] or { panic('missing after') }).str() == '22'
}

fn test_public_nested_table_contents_returns_one_table_at_eof() {
	mut source := scanner.new_simple_text('name = "first"\ndetails.weight = 3')!
	mut p := parser.new_parser(parser.Config{ scanner: &source })
	p.init()!
	values := p.double_array_of_tables_contents(['group', 'items'])!
	assert values.len == 1
	entry := values[0] as map[string]ast.Value
	assert (entry['name'] or { panic('missing name') }).str() == '"first"'
	details := (entry['details'] or { panic('missing details') }) as map[string]ast.Value
	assert (details['weight'] or { panic('missing weight') }).str() == '3'
}

const datetime_component_inputs = [
	'1979-05-27T07:32:00Z',
	'1979-05-27t07:32:00z',
	'1979-05-27 07:32:00Z',
	'1979-05-27T00:32:00.999999-07:00',
	'1979-05-27T00:32:00+07:00',
	'1979-05-27T07:32:00',
]!

fn test_datetime_ast_preserves_public_date_and_time_components() {
	for text in datetime_component_inputs {
		mut source := scanner.new_simple_text('value = ${text}')!
		mut p := parser.new_parser(parser.Config{ scanner: &source })
		root := p.parse()!
		table := root.table as map[string]ast.Value
		parsed := table['value'] or { panic('missing datetime') }
		assert parsed is ast.DateTime
		dt := parsed as ast.DateTime
		assert dt.text == text
		assert dt.date.text == text[..10]
		assert dt.time.text == text[11..]
		assert dt.date.pos.pos == dt.pos.pos
		assert dt.time.pos.pos >= dt.date.pos.pos + 10
		assert dt.str().contains("  date:  '${dt.date}'\n")
		assert dt.str().contains("  time:  '${dt.time}'\n")
	}
}

fn test_datetime_ast_accepts_existing_component_initializers() {
	dt := ast.DateTime{
		text: '2000-01-02T03:04:05'
		date: ast.Date{ text: '2000-01-02' }
		time: ast.Time{ text: '03:04:05' }
	}
	assert dt.date.text == '2000-01-02'
	assert dt.time.text == '03:04:05'
}
