import toml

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

fn test_unsupported_optional_map_values_keep_defaults() {
	for text in ['values = {}', 'values = { 2 = "ignored" }'] {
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
