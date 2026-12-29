import toml

struct EmptyDocument {
	value int = 7
}

fn test_empty_document() {
	doc := toml.parse_text('')!
	assert doc.to_any().as_map().len == 0
	assert doc.value('missing') == toml.Any(toml.Null{})
	assert doc.value('') == toml.Any(toml.Null{})
	assert toml.decode[EmptyDocument]('')! == EmptyDocument{}
}

fn test_comments_are_collected() {
	doc := toml.parse_text('# first\na = 1 # trailing\n# last\n')!
	assert doc.ast.comments.map(it.text) == [' first', ' trailing', ' last']
}

fn test_comment_inside_an_array() {
	doc := toml.parse_text('a = [1, # one\n2]')!
	assert doc.ast.comments.len == 1
	assert doc.value('a').array().map(it.int()) == [1, 2]
}

fn test_array_separators_across_comments() ! {
	for input in ['[1 # first\n, 2]', '[1, # first\n2,]', '[1, 2 # last\n]'] {
		doc := toml.parse_text('a = ${input}')!
		assert doc.value('a').array().map(it.int()) == [1, 2]
		assert doc.ast.comments.len == 1
	}
}

fn test_invalid_array_and_inline_table_separators() {
	for input in ['[,1]', '[ ,1]', '[1,\n,2]', '[1, # c\n,2]', '[1 # c\n2]', '[[1] # c\n[2]]',
		'{, a = 1}', '{ , a = 1}'] {
		if _ := toml.parse_text('a = ${input}') {
			assert false, input
		}
	}
}

fn test_comment_with_a_control_character_is_rejected() {
	if _ := toml.parse_text('# bad \x01 comment\n') {
		assert false
	}
}

fn test_date_time_variants() {
	doc := toml.parse_text('local_date = 1979-05-27
local_time = 07:32:00
local_time_ms = 00:32:00.999999
offset_z = 1979-05-27T07:32:00Z
offset_lower = 1979-05-27t07:32:00z
offset_plus = 1979-05-27T00:32:00+07:00
offset_minus = 1979-05-27T00:32:00-07:00
spaced = 1979-05-27 07:32:00Z
leap = 2024-02-29
')!
	assert doc.value('local_date').date() == toml.Date{'1979-05-27'}
	assert doc.value('local_time').time() == toml.Time{'07:32:00'}
	assert doc.value('local_time_ms').time() == toml.Time{'00:32:00.999999'}
	assert doc.value('offset_z').datetime() == toml.DateTime{'1979-05-27T07:32:00Z'}
	assert doc.value('offset_lower').datetime() == toml.DateTime{'1979-05-27t07:32:00z'}
	assert doc.value('offset_plus').datetime() == toml.DateTime{'1979-05-27T00:32:00+07:00'}
	assert doc.value('offset_minus').datetime() == toml.DateTime{'1979-05-27T00:32:00-07:00'}
	assert doc.value('spaced').datetime() == toml.DateTime{'1979-05-27 07:32:00Z'}
	assert doc.value('leap').date() == toml.Date{'2024-02-29'}
}

fn test_single_digit_fraction_is_expanded() {
	doc := toml.parse_text('a = 1979-05-27T00:32:00.5Z\nb = 1979-05-27T00:32:00.5-07:00\n')!
	assert doc.value('a').datetime().str() == '1979-05-27T00:32:00.5000Z'
	assert doc.value('b').datetime().str() == '1979-05-27T00:32:00.5000-07:00'
}

fn test_numbers_and_booleans() {
	doc := toml.parse_text('hex = 0xFF
oct = 0o17
bin = 0b1010
oct_underscored = 0o1_7
bin_underscored = 0b1_0
underscored = 1_000
negative = -42
plus = +42
float = 3.14
exponent = 5e2
neg_exponent = -1.5e-2
bool_array = [true, false]
')!
	assert doc.value('hex').i64() == 255
	assert doc.value('oct').i64() == 15
	assert doc.value('bin').i64() == 10
	assert doc.value('oct_underscored').i64() == 15
	assert doc.value('bin_underscored').i64() == 2
	assert doc.value('underscored').i64() == 1000
	assert doc.value('negative').i64() == -42
	assert doc.value('plus').i64() == 42
	assert doc.value('float').f64() == 3.14
	assert doc.value('exponent').f64() == 500.0
	assert doc.value('neg_exponent').f64() == -0.015
	assert doc.value('bool_array').array().map(it.bool()) == [true, false]
}

fn test_string_escapes_and_multiline() {
	doc := toml.parse_text(r'basic = "a\tb\nc\"d\\e"
escaped_controls = "\b\f\r"
continued = """
one \
two"""
multiline = """line1
line2"""
')!
	assert doc.value('basic').string() == 'a\tb\nc"d\\e'
	assert doc.value('escaped_controls').string() == '\b\f\r'
	assert doc.value('continued').string() == 'one two'
	assert doc.value('multiline').string() == 'line1\nline2'
}

fn test_dotted_and_quoted_keys() {
	doc := toml.parse_text('a.b.c = 1
"quoted.key" = 2
\'single.key\' = 3
[t]
"x.y".z = 4
')!
	assert doc.value('a.b.c').int() == 1
	assert doc.value('"quoted.key"').int() == 2
	assert doc.value("'single.key'").int() == 3
	assert doc.value('t."x.y".z').int() == 4
}

fn test_inline_tables() {
	doc := toml.parse_text('empty = {}
nested = { a = { b = 1 }, c = [1, 2] }
dotted = { a.b = 1, a.c = 2 }
')!
	assert doc.value('empty').as_map().len == 0
	assert doc.value('nested.a.b').int() == 1
	assert doc.value('nested.c').array().map(it.int()) == [1, 2]
	assert doc.value('dotted.a.b').int() == 1
	assert doc.value('dotted.a.c').int() == 2
}

fn test_arrays_of_tables() {
	doc := toml.parse_text('[[items]]
name = "a"
[[items]]
name = "b"
[[items.sub]]
x = 1
')!
	items := doc.value('items').array()
	assert items.len == 2
	assert (items[0].as_map()['name'] or { toml.Any('') }).string() == 'a'
	assert (items[1].as_map()['name'] or { toml.Any('') }).string() == 'b'
	sub := (items[1].as_map()['sub'] or { toml.Any([]toml.Any{}) }) as []toml.Any
	assert (sub[0].as_map()['x'] or { toml.Any(0) }).int() == 1
}

fn test_number_prefixed_keys() {
	doc := toml.parse_text('1key = 1\n1_key = 2\n')!
	assert doc.value('1key').int() == 1
	assert doc.value('1_key').int() == 2
}

fn test_duplicate_keys_are_rejected() {
	duplicates := [
		'a = 1\na = 2',
		'[a]\n[a]',
		'a = { b = 1, b = 2 }',
		'a = { b.c = 1, b.c = 2 }',
		'a = 1\n[a]',
	]
	for text in duplicates {
		if _ := toml.parse_text(text) {
			assert false, 'accepted duplicate: ${text}'
		}
	}
}

fn test_malformed_documents_are_rejected() {
	invalid := [
		'= 1',
		'a =',
		'a = [1,,2]',
		'a = [,]',
		'a = [1 2]',
		'a = [abc]',
		'a = [',
		'a = { b = 1 c = 2 }',
		'a = { b = 1, }',
		'a = { = 1 }',
		'a = {',
		'a = "unterminated',
		'[a',
		'[[a]',
		'[[a]]\n[ ]',
		'a = 01',
		'a = 1__2',
		'a = 1_',
		'a = 0x',
		'a = 0b2',
		'a = 0o8',
		'a = 1.2.3',
		'a = 1e',
		'a = 2023-02-29',
		'a = 07:32:00+01:00',
		'a = 1979-05-27T07:32:00+25:00',
		'a = 07:32:00+00:60',
		'a = 1:00:00',
		'a = 07:32:0',
		'a = 1.5b',
		'a = "\\q"',
	]
	for text in invalid {
		if _ := toml.parse_text(text) {
			assert false, 'accepted invalid: ${text}'
		}
	}
}

fn test_parse_file_missing_is_an_error() {
	if _ := toml.parse_file('does-not-exist.toml') {
		assert false
	}
}

struct OptionalArrayItem {
	x int
}

struct OptionalArray {
	list    ?[]int
	items   ?[]OptionalArrayItem
	nested  ?[][]OptionalArrayItem
	strings ?[]string
}

// An optional array payload survives an encode/decode round trip.
fn test_optional_array_payload() {
	encoded := toml.encode[OptionalArray](OptionalArray{ list: [1, 2] })
	assert toml.parse_text(encoded)!.value('list').array().map(it.int()) == [1, 2]
	decoded := toml.decode[OptionalArray](encoded)!
	assert decoded.list? == [1, 2]
	assert toml.decode[OptionalArray]('list = []')!.list? == []int{}
	assert toml.decode[OptionalArray]('other = 1')!.list == none
	// Optional arrays of structs, of arrays of structs and of strings.
	with_items := toml.decode[OptionalArray]('items = [{x = 1}, {x = 2}]\nnested = [[{x = 3}], []]\nstrings = ["a", "b"]')!
	assert with_items.items? == [OptionalArrayItem{
		x: 1
	}, OptionalArrayItem{
		x: 2
	}]
	assert with_items.nested? == [[OptionalArrayItem{
		x: 3
	}], []OptionalArrayItem{}]
	assert with_items.strings? == ['a', 'b']
	assert with_items.list == none
}

struct UnsignedHolder {
	value u64
}

fn test_unsigned_field_rejects_negative_decimal_strings() {
	assert toml.decode[UnsignedHolder]('value = "-1"')!.value == 0
	assert toml.decode[UnsignedHolder]('value = "-0"')!.value == 0
	assert toml.decode[UnsignedHolder]('value = "+7"')!.value == 7
}
