import os
import toml
import toml.to

fn path_by_extension(ext string) string {
	return os.join_path(os.dir(@VEXE), 'vlib/toml/tests/testdata/key_test.${ext}')
}

fn test_keys() {
	toml_doc := toml.parse_file(path_by_extension('toml'))!

	mut value := toml_doc.value('34-11')
	assert value.int() == 23

	value = toml_doc.value('1.2')
	assert value.int() == 3

	value = toml_doc.value('34-12.2')
	assert value.int() == 42

	toml_json := to.json(toml_doc)
	out_file_json := os.read_file(path_by_extension('out'))!
	println(toml_json)
	assert toml_json == out_file_json

	if _ := toml_doc.value_opt('unknown key') {
		assert false
	} else {
		assert err.msg() == 'no value for key'
	}
	if _ := toml_doc.value_opt("'a") {
		assert false
	} else {
		assert err.msg() == 'invalid dotted key'
	}
}

fn test_parse_dotted_key() {
	assert toml.parse_dotted_key('')! == []
	assert toml.parse_dotted_key('abc')! == ['abc']
	assert toml.parse_dotted_key('tube.test."test.test".h."i.j."."k"')! == ['tube', 'test', 'test.test',
		'h', 'i.j.', 'k']
	if _ := toml.parse_dotted_key("'some unclosed string") {
		assert false
	} else {
		assert err.msg().starts_with('parse_dotted_key: could not parse key, missing closing string delimiter')
	}
}

fn test_quoted_brackets_are_part_of_the_key() ! {
	doc := toml.parse_text('[t]\nlist = [1, 2]\n"list[0]" = 5\n"a.b[1]" = [7, 8]\n"it\'s[0]" = 9')!
	assert doc.value('t.list[0]').int() == 1
	assert doc.value('t."list[0]"').int() == 5
	assert doc.value_opt("t.'a.b[1]'[0]")!.int() == 7
	table := doc.value('t')
	assert table.value("'list[0]'").int() == 5
	assert table.value_opt('"a.b[1]"[1]')!.int() == 8
	assert table.value('"it\'s[0]"').int() == 9
	assert table.value('"list[1]"') is toml.Null
	assert toml.parse_dotted_key('t."a.b[1]"[0]')! == ['t', 'a.b[1]', '[0]']
}

fn test_bare_key_numeric_suffixes() ! {
	for key in ['_1', '_01', '_2024', '_1st', '_1_2', '--1', '--123abc', '_1e-2'] {
		doc := toml.parse_text('${key} = 42')!
		assert doc.value(key).int() == 42, key
	}
	assert toml.parse_text('_1.2 = 3')!.value('_1.2').int() == 3
	for input in ['_+1 = 1', '_1e+2 = 1', 'value = _1'] {
		if _ := toml.parse_text(input) {
			assert false, input
		}
	}
}

fn test_boolean_names_in_tables() ! {
	for space in ['', ' ', '  ', '\t'] {
		doc := toml.parse_text('a = { true${space}=false, false${space}=true }\n[[b]]\nfalse${space}=true\ntrue${space}=false')!
		for table in ['a', 'b[0]'] {
			assert doc.value_opt('${table}.true')! == toml.Any(false)
			assert doc.value_opt('${table}.false')! == toml.Any(true)
		}
	}
}

fn test_spaced_keys() {
	str_value := 'V rocks!'

	toml_txt := '
	  "o"   .   	pq  .  r     =    "Yuk"

[[ a . "b.c" ]]
	d . e = "V rocks!"

[ tube . test . "test.test" ]
	 h  .	"i.j."  .   "k"  =   	 "Cryptic"
'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }
	mut value := toml_doc.value('a."b.c"[0].d.e')
	assert value == toml.Any(str_value)
	assert value as string == str_value
	assert value.string() == str_value

	value = toml_doc.value('"o".pq.r')
	assert value.string() == 'Yuk'

	value = toml_doc.value('tube.test."test.test".h."i.j."."k"')
	assert value.string() == 'Cryptic'
}

const unterminated_number_dash_keys = ['1-b', '1-', '1-2', '1-true', '[1-b', 'a.1-b', 'a = { 1-b }',
	'x = 1\n1-b']!

// A key that starts with digits and a dash is read until its `=`, `.` or `]`.
// Without one, the parser used to read past the end of the text for ever.
fn test_a_number_dash_key_without_its_assign_is_an_error() {
	for text in unterminated_number_dash_keys {
		if doc := toml.parse_text(text) {
			assert false, 'accepted ${text}: ${doc.to_any()}'
		}
	}
}

const invalid_number_dash_keys = ['1-b c = 2', '1-b+c = 2']!

// Like any bare key, it stops at whitespace (`1-b c` is two words, not `1-bc`)
// and holds only letters, digits, `-` and `_`.
fn test_a_number_dash_key_is_a_bare_key() {
	for text in invalid_number_dash_keys {
		if doc := toml.parse_text(text) {
			assert false, 'accepted ${text}: ${doc.to_any()}'
		}
	}
}

fn test_number_dash_keys() {
	doc := toml.parse_text('1-b = 1\n1-2 = 2\n1979-05-27 = 3\n1-b_c-d = 4\n2-x.y = 5\n3-z . w = 6\n7-a	= 7\n1-true = 9\n[8-t]\nk = 8\n')!
	assert doc.value('1-b').int() == 1
	assert doc.value('1-2').int() == 2
	assert doc.value('1979-05-27').int() == 3
	assert doc.value('1-b_c-d').int() == 4
	assert doc.value('2-x.y').int() == 5
	assert doc.value('3-z.w').int() == 6
	assert doc.value('7-a').int() == 7
	assert doc.value('1-true').int() == 9
	assert doc.value('8-t.k').int() == 8
	inline := toml.parse_text('a = { 1-b = 2 }')!
	assert inline.value('a.1-b').int() == 2
}

// Tests that toml.encode and map[string]Any.to_toml quote non-bare keys,
// so that `decode(encode(x)) == x` holds for keys that are not
// `[A-Za-z0-9_-]+` (see vlang/v#31880).
struct Holder {
	nested Embedded
}

struct Embedded {
	inner map[string]toml.Any
}

fn test_encode_quotes_keys_with_special_characters() {
	mp := map[string]toml.Any{
		'x#y':  toml.Any(1)
		'a.b':  toml.Any(2)
		'has"': toml.Any(3)
		'a b':  toml.Any(4)
	}
	text := mp.to_toml()

	// map iteration order is unspecified, so every expected form must be
	// present; the quote key is emitted escaped:
	assert text.contains('"a.b" = 2')
	assert text.contains('"x#y" = 1')
	assert text.contains('"a b" = 4')
	assert text.contains('"has\\"" = 3')
}

fn test_inline_toml_quotes_non_bare_keys() {
	mp := map[string]toml.Any{
		'a.b': toml.Any(7)
	}
	text := mp.to_inline_toml()
	assert text == '{ "a.b" = 7 }'
}

fn test_bare_keys_are_not_quoted() {
	mp := map[string]toml.Any{
		'leaf':   toml.Any(5)
		'-dash':  toml.Any(6)
		'9lives': toml.Any(7)
	}
	text := mp.to_toml()
	assert text.contains('leaf = 5')
	assert text.contains('-dash = 6')
	assert text.contains('9lives = 7')
}

fn test_struct_round_trip_preserves_dotted_keys() {
	src_key := 'a.b'
	h := Holder{
		nested: Embedded{
			inner: map[string]toml.Any{
				src_key: toml.Any(7)
			}
		}
	}
	enc := toml.encode(h)
	assert enc.contains('"a.b" = 7')
	d := toml.decode[Holder](enc) or { panic('redecode failed: ${err.msg()}') }
	inner := d.nested.inner
	assert inner.len == 1
	assert inner.keys() == [src_key]
}

const toml_table_text = '
[[products]]
name = "Hammer"
sku = 738594937

[[products]]  # empty table within the array

[[products]]
name = "Nail"
sku = 284758393

color = "gray"'

fn test_tables() {
	mut toml_doc := toml.parse_text(toml_table_text) or { panic(err) }

	toml_json := to.json(toml_doc)

	assert toml_json == os.read_file(os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_1_level_test')) +
		'.out') or { panic(err) }
}

const toml_text = '[[a]]
    [[a.b]]
        [a.b.c]
            d = "val0"
    [[a.b]]
        [a.b.c]
            d = "val1"
'

fn test_nested_array_of_tables() {
	mut toml_doc := toml.parse_text(toml_text) or { panic(err) }

	toml_json := to.json(toml_doc)

	eprintln(toml_json)
	assert toml_json == os.read_file(os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_array_test')) +
		'.out') or { panic(err) }
}

fn test_array_of_tables_edge_case_1() {
	toml_file :=
		os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_edge_case_1_test')) +
			'.toml'
	toml_doc := toml.parse_file(toml_file) or { panic(err) }

	toml_json := to.json(toml_doc)
	out_file :=
		os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_edge_case_1_test')) +
			'.out'
	out_file_json := os.read_file(out_file) or { panic(err) }
	println(toml_json)
	assert toml_json == out_file_json
}

const fprefix = os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_edge_case_2_test')

fn test_array_of_tables_edge_case_2() {
	toml_doc := toml.parse_file(os.real_path(fprefix + '.toml'))!

	toml_json := to.json(toml_doc)

	out_file_json := os.read_file(os.real_path(fprefix + '.out'))!
	println(toml_json)
	assert toml_json == out_file_json
}

// Table headers (`[a.b]`, `[[a.b]]`) whose leading segments name an array of tables
// descend into its last table. The last segment of a `[a.b]` header must name a table,
// never an array of tables. The dotted keys of key/value pairs (`a.b = 1`) never
// descend: a segment naming an array of tables, or a static array, cannot be extended
// by a dotted key.
const invalid_dotted_keys = [
	// toml-test `invalid/array/extend-defined-aot.toml`
	'[[tab.arr]]\n[tab]\narr.val1=1',
	'[[a.b]]\n[a]\nb.c=1',
	'[[a.b]]\n[a]\nb.c.d=1',
	'[t]\n[[t.a.b]]\n[t.a]\nb.c=1',
	'a=[{}]\na.b=1',
	'[t]\na=[{}]\na.b=1',
	'x={a=[{}], a.b=1}',
	'[[a]]\nb=[{x=1}]\nb.c=1',
	'[[a]]\n[[a.b]]\nc=[{}]\nc.d=1',
	'[[a]]\n[[a.b]]\n[a.b.c]\nd=[{}]\nd.e=1',
]

const invalid_table_headers = [
	// toml-test `invalid/table/duplicate-key-07.toml`
	'[[tbl]]\n[tbl]',
	'[[tbl]]\n[tbl]\nx=1',
	'[[a.b]]\n[a.b]',
	'[[a.b]]\n[a.b]\nx=1',
	'[t]\n[[t.a]]\n[t.a]',
	'[[a]]\n[[a.b]]\n[a.b]',
]

const valid_documents = {
	'[[a]]\nb.c=1':                             '{ "a": [ { "b": { "c": 1 } } ] }'
	'[[arr]]\n[[arr]]\narr.val1=1':             '{ "arr": [ { }, { "arr": { "val1": 1 } } ] }'
	'[[tab.arr]]\n[tab]\nx.y=1':                '{ "tab": { "arr": [ { } ], "x": { "y": 1 } } }'
	'[[fruit]]\n[fruit.physical]\ncolor="red"': '{ "fruit": [ { "physical": { "color": "red" } } ] }'
	'[[a]]\n[a.b]\nc.d=1':                      '{ "a": [ { "b": { "c": { "d": 1 } } } ] }'
	'[[a]]\n[a.b.c]\nd.e=1':                    '{ "a": [ { "b": { "c": { "d": { "e": 1 } } } } ] }'
	'[[a.b]]\n[a.b.c]\nd.e=1':                  '{ "a": { "b": [ { "c": { "d": { "e": 1 } } } ] } }'
	'[[a]]\n[[a.b]]\nc.d=1':                    '{ "a": [ { "b": [ { "c": { "d": 1 } } ] } ] }'
	'[[a]]\n[[a.b]]\n[a.b.c]\nd.e=1':           '{ "a": [ { "b": [ { "c": { "d": { "e": 1 } } } ] } ] }'
	'[[a]]\n[[a]]\nb.c=1\n[a.d]\ne.f=1':        '{ "a": [ { }, { "b": { "c": 1 }, "d": { "e": { "f": 1 } } } ] }'
	'x={a.b=1, a.c={d=2}}':                     '{ "x": { "a": { "b": 1, "c": { "d": 2 } } } }'
	'x={a=[{}]}':                               '{ "x": { "a": [ { } ] } }'
	'[t]\na.b.c=1\n[t.a.d]\ne=1':               '{ "t": { "a": { "b": { "c": 1 }, "d": { "e": 1 } } } }'
}

fn assert_parse_error(source string) {
	if doc := toml.parse_text(source) {
		assert false, 'expected an error for `${source}`, got ${to.json(doc)}'
	}
}

fn test_dotted_keys_do_not_extend_arrays() {
	for source in invalid_dotted_keys {
		assert_parse_error(source)
	}
}

fn test_table_headers_do_not_redeclare_arrays_of_tables() {
	for source in invalid_table_headers {
		assert_parse_error(source)
	}
}

fn test_keys_and_headers_below_arrays_of_tables() {
	for source, expected in valid_documents {
		doc := toml.parse_text(source) or {
			assert false, 'unexpected error for `${source}`: ${err}'
			continue
		}
		assert to.json(doc) == expected, source
	}
}

const nested_tables_text = '[[albums]]
name = "Born to Run"

  [[albums.songs]]
  name = "Jungleland"

  [[albums.songs]]
  name = "Meeting Across the River"

[[albums]]
name = "Born in the USA"

  [[albums.songs]]
  name = "Glory Days"

  [[albums.songs]]
  name = "Dancing in the Dark"'

const nested_tables_fixture = os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_2_level_test')

fn test_two_level_array_of_tables() {
	mut toml_doc := toml.parse_text(nested_tables_text)!

	toml_json := to.json(toml_doc)
	eprintln(toml_json)

	assert toml_json == os.read_file(nested_tables_fixture + '.out')!
}

fn test_nested_array_of_tables_with_comment_before_key() {
	toml_doc := toml.parse_text('[[a]]
n = "x"
[[a.b]]
p = "1"  # comment
q = "2"
[[a.b]]
p = "3"
# comment
q = "4"
')!

	toml_json := to.json(toml_doc)
	assert toml_json == '{ "a": [ { "n": "x", "b": [ { "p": "1", "q": "2" }, { "p": "3", "q": "4" } ] } ] }'
}

fn test_nested_array_of_tables_with_comment_before_parent_subtable() {
	toml_doc := toml.parse_text('[[a]]
n = "x"
[[a.b]]
p = "1"
# comment
[a.c]
q = "2"
')!

	toml_json := to.json(toml_doc)
	assert toml_json == '{ "a": [ { "n": "x", "b": [ { "p": "1" } ], "c": { "q": "2" } } ] }'
}

fn test_nested_array_of_tables_with_comment_before_child_subtable() {
	toml_doc := toml.parse_text('[[a]]
n = "x"
[[a.b]]
p = "1"
# comment
[a.b.c]
q = "2"
')!

	toml_json := to.json(toml_doc)
	assert toml_json == '{ "a": [ { "n": "x", "b": [ { "p": "1", "c": { "q": "2" } } ] } ] }'
}

fn test_nested_array_of_tables_with_numeric_dashed_key_child_subtable() {
	toml_doc := toml.parse_text('[[a]]
n = "x"
[[a.1-2]]
p = "1"
# comment
[a.1-2.c]
q = "2"
')!

	toml_json := to.json(toml_doc)
	assert toml_json == '{ "a": [ { "n": "x", "1-2": [ { "p": "1", "c": { "q": "2" } } ] } ] }'
}

fn test_nested_array_of_tables_with_numeric_boolean_key_child_subtable() {
	toml_doc := toml.parse_text('[[a]]
n = "x"
[[a.1-true]]
p = "1"
# comment
[a.1-true.c]
q = "2"
')!

	toml_json := to.json(toml_doc)
	assert toml_json == '{ "a": [ { "n": "x", "1-true": [ { "p": "1", "c": { "q": "2" } } ] } ] }'
}

fn test_nested_array_of_tables_with_escaped_quoted_key_child_subtable() {
	toml_doc := toml.parse_text('[[a]]
n = "x"
[[a."b\\"c"]]
p = "1"
# comment
[a."b\\"c".d]
q = "2"
')!

	toml_json := to.json(toml_doc)
	assert toml_json == '{ "a": [ { "n": "x", "b\\"c": [ { "p": "1", "d": { "q": "2" } } ] } ] }'
}
