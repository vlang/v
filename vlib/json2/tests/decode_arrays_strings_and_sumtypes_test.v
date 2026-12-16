import json2 as json

struct StructType[T] {
mut:
	val T
}

fn test_array_of_strings() {
	assert json.decode[[]int]('[1, 2, 3]')! == [1, 2, 3]

	assert json.decode[[]string]('["a", "b", "c"]')! == ['a', 'b', 'c']

	assert json.decode[[]bool]('[true, false, true]')! == [true, false, true]

	assert json.decode[[]f64]('[1.1, 2.2, 3.3]')! == [1.1, 2.2, 3.3]

	// nested arrays
	assert json.decode[[][]int]('[[1, 22], [333, 4444]]')! == [
		[1, 22],
		[333, 4444],
	]

	assert json.decode[[][]string]('[["a", "b"], ["c", "d"]]')! == [
		['a', 'b'],
		['c', 'd'],
	]

	assert json.decode[[][]bool]('[[true, false], [false, true]]')! == [
		[true, false],
		[false, true],
	]
}

fn test_array_of_struct() {
	assert json.decode[[]StructType[int]]('[{"val": 1}, {"val": 2}, {"val": 3}, {"val": 4}]')! == [
		StructType{
			val: 1
		},
		StructType{
			val: 2
		},
		StructType{
			val: 3
		},
		StructType{
			val: 4
		},
	]
}

struct Data {
	name string
	data [][]f64
}

fn test_nested_float_arrays_in_struct() {
	json_data := '{"name":"test","data":[[1,2,3],[4,5,6]]}'
	info := json.decode[Data](json_data)!
	assert info.name == 'test'
	assert info.data == [[1.0, 2, 3], [4.0, 5, 6]]
}

struct Dataset {
	values [][]string
}

struct Dataset2 {
	values [][]u8
}

fn test_nested_string_array_round_trip() {
	d := Dataset{
		values: [
			['a', 'b', 'c'],
			['d', 'e', 'f'],
		]
	}
	s := json.encode(d)
	d2 := json.decode[Dataset](s)!
	assert d2.values == d.values
}

fn test_nested_u8_array_round_trip() {
	d := Dataset2{
		values: [
			[u8(1), 2, 3, 4, 5],
			[u8(2), 3, 4, 5, 6],
		]
	}
	s := json.encode(d)
	d2 := json.decode[Dataset2](s)!
	assert d2.values == d.values
}

struct FixedElem {
	value int = 7
}

struct FixedFields {
mut:
	nums  [3]int = [1, 2, 3]!
	elems [2]FixedElem
	ptrs  [2]&FixedElem
	grid  [2][2]int
}

fn test_fixed_array() {
	mut expected := [3]int{}
	expected[0] = 1
	expected[1] = 2
	expected[2] = 3
	assert json.decode[[3]int]('[1, 2, 3]')! == expected
}

fn test_fixed_array_to_few() {
	json.decode[[4]int]('[1, 2, 3]', strict: true) or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 8
			assert err.message == 'Data: Fixed size array expected 4 elements but got 3 elements'
		}

		return
	}
	assert false
}

fn test_fixed_array_to_many() {
	json.decode[[2]int]('[1, 2, 3]', strict: true) or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 8
			assert err.message == 'Data: Fixed size array expected 2 elements but got 3 elements'
		}

		return
	}
	assert false
}

fn test_fixed_array_null_in_strict_mode() {
	json.decode[FixedFields]('{"nums":null}', strict: true) or {
		assert err.msg().contains('Expected array, but got null')
		return
	}
	assert false
}

fn test_fixed_array_lenient_lengths() {
	assert json.decode[[4]int]('[1, 2, 3]')! == [1, 2, 3, 0]!
	assert json.decode[[2]int]('[1, 2, 3, {"skipped": [4]}]')! == [1, 2]!

	short := json.decode[FixedFields]('{"nums":[9],"elems":[{"value":4}],"ptrs":[{"value":5}],"grid":[[1],[2,3,4]]}')!
	assert short.nums == [9, 2, 3]!
	assert short.elems[0].value == 4
	assert short.elems[1].value == 7
	assert short.ptrs[0].value == 5
	assert short.ptrs[1] == unsafe { nil }
	assert short.grid == [[1, 0]!, [2, 3]!]!
}

fn test_fixed_array_lenient_null() {
	decoded := json.decode[FixedFields]('{"nums":null,"elems":null,"ptrs":[null,{"value":1}],"grid":[null,[3,4]]}')!
	assert decoded.nums == [1, 2, 3]!
	assert decoded.elems[0].value == 7
	assert decoded.ptrs[0] == unsafe { nil }
	assert decoded.ptrs[1].value == 1
	assert decoded.grid == [[0, 0]!, [3, 4]!]!
}

fn test_fixed_array_rejects_other_values() {
	json.decode[FixedFields]('{"nums":"123"}') or {
		assert err.msg().contains('Expected array, but got string')
		return
	}
	assert false
}

fn test_json_escape_low_chars() {
	assert json.decode[string](r'"\u001b"')! == '\u001b'
	assert json.decode[string](r'"\u000f"')! == '\u000f'
	assert json.decode[string](r'" "')! == '\u0020'
	assert json.decode[string](r'"\u0000"')! == '\u0000'
}

fn test_decode_escaped_string_round_trip() {
	escaped_strings := ['test', 'test\\sd', 'test\nsd', '\ntest', 'test\\"', 'test\\', 'test\u1234ps',
		'test\u1234', '\u1234\\\t"', '', '\uff0f', 'test \uff0f test', '😀', 'text 😀 text']

	json_string := json.encode[[]string](escaped_strings)
	decoded_strings := json.decode[[]string](json_string)!

	assert escaped_strings == decoded_strings
}

fn test_surrogate() {
	assert json.decode[string](r'"\ud83d\ude00"')! == '😀'
	assert json.decode[string](r'"\ud83d\ude00 text"')! == '😀 text'
}

// Lone `\uXXXX` surrogate escapes decode to their WTF-8 3-byte form instead of
// erroring (see https://github.com/vlang/v/issues/32389). RFC 8259 section 7
// allows any `\uXXXX` escape, JavaScript `JSON.parse` accepts lone surrogates,
// and `JSON.stringify` can emit them, so rejecting them made such input
// unreadable. A head surrogate directly followed by a trail surrogate escape
// still decodes as one code point (see test_surrogate).
fn test_lone_surrogate_decodes_as_wtf8() {
	assert json.decode[string](r'"\ud800"')!.hex() == 'eda080'
	assert json.decode[string](r'"\ud83d"')!.hex() == 'eda0bd'
	assert json.decode[string](r'"\udc00"')!.hex() == 'edb080'
	assert json.decode[string](r'"\ude00"')!.hex() == 'edb880'
	assert json.decode[string](r'"a\udc00b"')!.hex() == '61edb08062'
	// A head surrogate only joins a trail surrogate escape directly after it;
	// otherwise each half is kept on its own, like JavaScript engines do.
	assert json.decode[string](r'"\ud83d\ud83d\ude00"')!.hex() == 'eda0bdf09f9880'
	assert json.decode[string](r'"\ud83d\ude00\ude00"')!.hex() == 'f09f9880edb880'
	assert json.decode[string](r'"\ud83d\n\n\n\n"')!.hex() == 'eda0bd0a0a0a0a'
	assert json.decode[string](r'"\ud83dx\ude00"')!.hex() == 'eda0bd78edb880'
	assert json.decode[string](r'"\ud83d\u0041"')!.hex() == 'eda0bd41'
	// The report in #32389, via the generic value type.
	value := json.decode[json.Any]('["\\ud800", "a\\udc00b"]')!
	assert value.as_array().map(it.str().hex()) == ['eda080', '61edb08062']
}

// A preserved WTF-8 surrogate must encode as `\uXXXX` in both default and
// `escape_unicode` modes, so decode/encode/decode round-trips instead of
// emitting invalid UTF-8 (default) or three U+FFFD (escaped).
fn test_lone_surrogate_encode_roundtrip() {
	for escape_unicode in [false, true] {
		// Lone units keep their lowercase escape in both modes.
		for raw in [r'"\ud800"', r'"\udc00"', r'"a\udc00b"'] {
			decoded := json.decode[string](raw)!
			encoded := json.encode(decoded, escape_unicode: escape_unicode)
			assert encoded == raw
			assert json.decode[string](encoded)!.hex() == decoded.hex()
		}
		// A lone head before a valid pair escapes on its own; the pair stays
		// one code point (raw emoji by default, surrogate pair when escaped).
		combo := json.decode[string](r'"\ud83d\ud83d\ude00"')!
		assert combo.hex() == 'eda0bdf09f9880'
		encoded_combo := json.encode(combo, escape_unicode: escape_unicode)
		if escape_unicode {
			assert encoded_combo == r'"\ud83d\uD83D\ude00"'
		} else {
			assert encoded_combo == '"\\ud83d😀"'
		}
		assert json.decode[string](encoded_combo)!.hex() == combo.hex()
		// Valid-pair control: no lone unit, so default keeps raw UTF-8.
		pair := json.decode[string](r'"\ud83d\ude00"')!
		assert pair.hex() == 'f09f9880'
		encoded_pair := json.encode(pair, escape_unicode: escape_unicode)
		if escape_unicode {
			assert encoded_pair == r'"\uD83D\ude00"'
		} else {
			assert encoded_pair == '"😀"'
		}
		assert json.decode[string](encoded_pair)! == pair
		// The generic value type carries the same WTF-8 bytes as strings.
		any_value := json.decode[json.Any](r'"\ud800"')!
		encoded_any := json.encode(any_value, escape_unicode: escape_unicode)
		assert encoded_any == r'"\ud800"'
		assert json.decode[json.Any](encoded_any)!.str().hex() == 'eda080'
		// Map keys go through the same string encoder, so they round-trip too.
		key_map := json.decode[map[string]string](r'{"\ud800":"v","a\udc00b":"w","ok":"x"}')!
		assert key_map.keys().len == 3
		encoded_map := json.encode(key_map, escape_unicode: escape_unicode)
		assert encoded_map.contains(r'\ud800')
		assert encoded_map.contains(r'\udc00')
		assert json.decode[map[string]string](encoded_map)! == key_map
	}
}

struct Inner {
mut:
	ok string
}

struct Outer {
mut:
	strings map[string]string
	inner   Inner
}

struct Base {
mut:
	id int
}

struct WithEmbed {
	Base
mut:
	name string
}

fn test_escaped_struct_and_map_keys() {
	o := json.decode[Outer](r'{"str\u0069ngs":{"o\u006b":"OK"},"\u0069nner":{"ok":"yes"}}')!
	assert o.strings['ok'] == 'OK'
	assert o.inner.ok == 'yes'
}

fn test_escaped_key_with_embed() {
	w := json.decode[WithEmbed](r'{"\u0069d": 7, "nam\u0065": "x"}')!
	assert w.id == 7
	assert w.name == 'x'
}

fn test_escaped_map_keys() {
	m := json.decode[map[string]string](r'{"\u006bey": "value", "a\"b\n": "c"}')!
	assert m['key'] == 'value'
	assert m['a"b\n'] == 'c'
	assert m.len == 2
}

fn test_unescaped_keys_still_match() {
	o := json.decode[Outer]('{"strings":{"ok":"OK"},"inner":{"ok":"yes"}}')!
	assert o.strings['ok'] == 'OK'
	assert o.inner.ok == 'yes'
}

fn test_escaped_key_roundtrip() {
	original := {
		'a"b\n': 1
	}
	assert json.decode[map[string]int](json.encode(original))! == original
}

fn test_json_string() {
	assert json.decode[string](r'"te\u2714st"')! == 'te✔st'
	assert json.decode[string](r'"te✔st"')! == 'te✔st'
	assert json.decode[string]('""')! == ''
}

fn test_json_string_emoji() {
	assert json.decode[string](r'"🐈"')! == '🐈'
	assert json.decode[string](r'"💀"')! == '💀'
	assert json.decode[string](r'"🐈💀"')! == '🐈💀'
}

fn test_json_string_non_ascii() {
	assert json.decode[string](r'"\u3072\u3089\u304c\u306a"')! == 'ひらがな'
	assert json.decode[string]('"a\\u3072b\\u3089c\\u304cd\\u306ae fgh"')! == 'aひbらcがdなe fgh'
	assert json.decode[string]('"\\u3072\\u3089\\u304c\\u306a"')! == 'ひらがな'
}

fn test_utf8_strings_are_not_modified() {
	assert json.decode[string]('"ü"')! == 'ü'
	assert json.decode[string]('"Schilddrüsenerkrankungen"')! == 'Schilddrüsenerkrankungen'
}

fn test_json_string_invalid_escapes() {
	mut has_error := false

	json.decode[string](r'"\x"') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 3
			assert err.message == 'Syntax: unknown escape sequence'
		}
		has_error = true
	} // Invalid escape

	assert has_error, 'Expected error'
	has_error = false

	json.decode[string](r'"\u123"') or {
		if err is json.JsonDecodeError {
			assert err.line == 1
			assert err.character == 3
			assert err.message == 'Syntax: short unicode escape sequence \\u123'
		}
		has_error = true
	} // Incomplete Unicode

	assert has_error, 'Expected error'
}

fn test_json_string_whitespace() {
	// Test strings with whitespace
	assert json.decode[string]('"   "')! == '   '
	assert json.decode[string]('"\t\n\r"')! == '\t\n\r'
}

type Prices = Price | []Price

pub struct ShopResponseData {
	attributes Attributes
}

struct Attributes {
	price ?Prices
}

struct Price {
	net f64
}

pub type Animal = Cat | Dog

pub struct Cat {
	cat_name string
}

pub struct Dog {
	dog_name string
}

type Sum = int | string | bool | []string

type StructSumTypes = Stru | Stru2

type Mixed = Cat | int | map[string]int

type Maybes = ?int | ?string

type MultiArray = []int
	| []bool
	| [][]string
	| []map[string]map[string][]int
	| map[string]json.Any
	| string

type StructLists = Cat | []Cat | map[string]Dog

type SumAlias = Sum

struct AliasWrap {
	val SumAlias
}

struct Empty1 {
	a ?string @[omitempty]
}

type Elem1 = int | Empty1

pub struct Stru {
	val  int
	val2 string
	val3 Stru2
	val4 int
	val5 int
}

pub struct Stru2 {
	a     int
	steak string
}

type NewAny = int | string | bool | []NewAny | map[string]NewAny | ?int

fn test_simple_sum_type() {
	assert json.decode[Sum]('1')! == Sum(1)

	assert json.decode[Sum]('"hello"')! == Sum('hello')

	assert json.decode[Sum]('true')! == Sum(true)
	assert json.decode[Sum]('false')! == Sum(false)

	assert json.decode[Sum]('["1", "2", "3"]')! == Sum(['1', '2', '3'])
}

fn test_any_sum_type() {
	assert json.decode[json.Any]('1')! == json.Any(f64(1))
	assert json.decode[json.Any]('123321')! == json.Any(f64(123321))

	assert json.decode[json.Any]('"hello"')! == json.Any('hello')

	assert json.decode[json.Any]('true')! == json.Any(true)
	assert json.decode[json.Any]('false')! == json.Any(false)

	assert json.decode[json.Any]('1.1')! == json.Any(f64(1.1))

	assert json.decode[[]json.Any]('["1", "2", "3"]')! == [json.Any('1'), json.Any('2'), json.Any('3')]
	assert json.decode[json.Any]('["1", "2", "3"]')! == json.Any([json.Any('1'), json.Any('2'),
		json.Any('3')])

	assert json.decode[[]json.Any]('[true, false, true]')! == [json.Any(true), json.Any(false),
		json.Any(true)]
	assert json.decode[json.Any]('[true, false, true]')! == json.Any([json.Any(true), json.Any(false),
		json.Any(true)])

	assert json.decode[json.Any]('{"hello": "world"}')! == json.Any({
		'hello': json.Any('world')
	})

	assert json.decode[map[string]json.Any]('{"hello": "world"}')! == {
		'hello': json.Any('world')
	}

	assert json.decode[json.Any]('{"hello1": {"hello2": "world"}}')! == json.Any({
		'hello1': json.Any({
			'hello2': json.Any('world')
		})
	})

	assert json.decode[NewAny]('{"name": null, "value": "hi"}')! == NewAny({
		'name':  NewAny(?int(none))
		'value': NewAny('hi')
	})

	assert json.decode[json.Any]('[]')! == json.Any([]json.Any{})
	assert json.decode[json.Any]('{}')! == json.Any(map[string]json.Any{})
}

fn test_sum_type_struct() {
	if _ := json.decode[Animal]('{"cat_name": "Tom"}') {
		assert false
	}
	if _ := json.decode[Animal]('{"dog_name": "Rex"}') {
		assert false
	}
	assert json.decode[Animal]('{"dog_name": "Rex", "_type": "Dog"}')! == Animal(Dog{'Rex'})

	// struct sumtype in random order
	assert json.decode[StructSumTypes]('{"_type": "Stru", "val": 1, "val2": "lala", "val3": {"a": 2, "steak": "leleu"}, "val4": 2147483000, "val5": 2147483000}')! == StructSumTypes(Stru{1, 'lala', Stru2{2, 'leleu'}, 2147483000, 2147483000})
}

fn test_sum_type_array_with_single_struct_variant() {
	assert json.decode[Elem1]('{"a":"b"}')! == Elem1(Empty1{
		a: 'b'
	})

	assert json.decode[[]Elem1]('[0, {"a":"b"}, 2]')! == [Elem1(0), Elem1(Empty1{
		a: 'b'
	}), Elem1(2)]
}

fn test_sum_type_mixed() {
	assert json.decode[Mixed]('{"key":0}')! == Mixed({
		'key': 0
	})
	assert json.decode[Mixed]('10')! == Mixed(10)
}

// to be implemented
fn test_sum_type_options() {
	assert json.decode[Maybes]('null')! == Maybes(?int(none))
	// A value goes to the option variant whose payload takes it, like in the removed
	// `json` module.
	number := json.decode[Maybes]('99')!
	assert number.type_name() == '?int'
	assert json.encode(number) == '99'
	text := json.decode[Maybes]('"hi"')!
	assert text.type_name() == '?string'
	assert json.encode(text) == '"hi"'
	if _ := json.decode[Maybes]('hi') {
		assert false
	}
	if _ := json.decode[Maybes]('true') {
		assert false
	}
}

fn test_sum_type_alias() {
	assert json.decode[SumAlias]('99')! == SumAlias(99)
	assert json.decode[SumAlias]('"hi"')! == SumAlias('hi')
	assert json.decode[SumAlias]('true')! == SumAlias(true)
	assert json.decode[SumAlias]('["hi", "bye"]')! == SumAlias(['hi', 'bye'])

	assert json.decode[AliasWrap]('{"val": 99}')! == AliasWrap{
		val: SumAlias(99)
	}
	assert json.decode[[]SumAlias]('[99, "hi", true, ["bye"]]')! == [SumAlias(99), SumAlias('hi'),
		SumAlias(true), SumAlias(['bye'])]
}
