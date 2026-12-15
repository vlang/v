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

// A key that starts with digits and a dash is read until its `=`, `.` or `]`.
// Without one, the parser used to read past the end of the text for ever.
fn test_a_number_dash_key_without_its_assign_is_an_error() {
	for text in ['1-b', '1-', '1-2', '1-true', '[1-b', 'a.1-b', 'a = { 1-b }', 'x = 1\n1-b'] {
		if doc := toml.parse_text(text) {
			assert false, 'accepted ${text}: ${doc.to_any()}'
		}
	}
}

// Like any bare key, it stops at whitespace (`1-b c` is two words, not `1-bc`)
// and holds only letters, digits, `-` and `_`.
fn test_a_number_dash_key_is_a_bare_key() {
	for text in ['1-b c = 2', '1-b+c = 2'] {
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
	mut keys := []string{}
	for k, _ in inner {
		keys << k
	}
	assert keys == [src_key]
}
