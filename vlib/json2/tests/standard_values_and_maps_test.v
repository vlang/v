import json2
import math

type RangeFloat = f32

struct RangeFloatField {
	value f64
}

fn test_decode_any_rejects_overflow_in_nested_values() {
	for input in ['1e400', '-1e400', '{"k":1e400}', '[1e400]', '{"k":[-1e400]}'] {
		if result := json2.decode[json2.Any](input) {
			assert false, 'accepted ${input}: ${result}'
		} else {
			assert err.msg().contains('range')
		}
	}
}

fn test_decode_floats_rejects_target_overflow() {
	for input in ['1e400', '-1e400', '"1e400"'] {
		if result := json2.decode[f64](input) {
			assert false, 'accepted ${input}: ${result}'
		} else {
			assert err.msg().contains('range')
		}
	}
	for input in ['1e39', '-1e39', '"1e39"'] {
		if result := json2.decode[RangeFloat](input) {
			assert false, 'accepted ${input}: ${result}'
		} else {
			assert err.msg().contains('range')
		}
	}
	if result := json2.decode[RangeFloatField]('{"value":1e400}') {
		assert false, 'accepted overflowing field: ${result}'
	} else {
		assert err.msg().contains('range')
	}
}

fn test_decode_float_range_keeps_finite_values_and_null() {
	assert json2.decode[f64]('1.7976931348623157e308')! == math.max_f64
	assert json2.decode[f64]('5e-324')! > 0
	assert json2.decode[f64]('1e-400')! == 0
	assert math.f64_bits(json2.decode[f64]('-0')!) == u64(1) << 63
	assert json2.decode[f32]('3.4028234663852886e38')! == f32(math.max_f32)
	assert json2.encode(json2.decode[json2.Any]('{"k":null}')!) == '{"k":null}'
}

fn test_decode_reuse_recovers_after_float_overflow() {
	mut buffer := json2.DecodeBuffer{}
	if result := json2.decode_reuse[json2.Any]('{"k":1e400}', mut buffer) {
		assert false, 'accepted overflowing value: ${result}'
	} else {
		assert err.msg().contains('range')
	}
	assert json2.encode(json2.decode_reuse[json2.Any]('{"k":2}', mut buffer)!) == '{"k":2}'
}

fn test_float_overflow_is_rejected_with_finite_math_optimizations() {
	for input in ['1e400', '-1e400', '[1e400]', '{"value":-1e400}'] {
		if value := json2.decode[json2.Any](input) {
			assert false, 'accepted overflowing value ${input}: ${value}'
		} else {
			assert err.msg().contains('range')
		}
	}
	for input in ['1e400', '-1e400', '"1e400"'] {
		if value := json2.decode[f64](input) {
			assert false, 'accepted overflowing f64 ${input}: ${value}'
		} else {
			assert err.msg().contains('range')
		}
	}
	for input in ['1e39', '-1e39', '"1e39"'] {
		if value := json2.decode[f32](input) {
			assert false, 'accepted overflowing f32 ${input}: ${value}'
		} else {
			assert err.msg().contains('range')
		}
	}
	assert json2.decode[f64]('1.5')! == 1.5
	assert json2.decode[f32]('-2.5')! == f32(-2.5)
}

struct StandardItem {
	name string @[json: 'displayName']
	ids  []int
	meta map[string]string
	note ?string
	port int = 8080
}

fn test_decode_standard_preserves_json_decoding() {
	text := '{"displayName":"V","ids":[1,2],"meta":{"key":"value"},"note":"hello"}'
	got := json2.decode_standard[StandardItem](text)!
	assert got == json2.decode[StandardItem](text)!
	assert got.name == 'V'
	assert got.ids == [1, 2]
	assert got.meta == {
		'key': 'value'
	}
	assert got.note? == 'hello'
	assert got.port == 8080
	assert json2.decode_standard[[]int]('[1,2]')! == [1, 2]
	assert json2.decode_standard[map[string]int]('{"one":1}')! == {
		'one': 1
	}
}

fn test_decode_standard_preserves_lenient_defaults() {
	assert json2.decode_standard[int]('"123"')! == 123
	assert json2.decode_standard[int]('null')! == 0
	assert json2.decode_standard[[2]int]('[1]')! == [1, 0]!
}

fn test_decode_standard_preserves_strict_options() {
	assert json2.decode_standard[int]('123', strict: true)! == 123
	assert json2.decode_standard[[2]int]('[1,2]', strict: true)! == [1, 2]!
	for text in ['"123"', 'null'] {
		json2.decode_standard[int](text, strict: true) or { continue }
		assert false, 'strict decoding should reject ${text}'
	}
	for text in ['[1]', '[1,2,3]'] {
		json2.decode_standard[[2]int](text, strict: true) or { continue }
		assert false, 'strict decoding should reject ${text}'
	}
}

fn test_decode_standard_always_rejects_json5_syntax() {
	for text in ['{name:"V"}', "{'name':'V'}", '{"name":"V",}', '/*comment*/{}', '{"ids":[0x10]}',
		'{"ids":[+1]}', '{"ids":[.5]}'] {
		json2.decode_standard[StandardItem](text) or { continue }
		assert false, 'standard decoding should reject ${text}'
	}
	assert json2.decode_standard[int]('123', json5: true)! == 123
	json2.decode_standard[StandardItem]('{name:"V"}', json5: true) or { return }
	assert false, 'json5 must not enable JSON5 syntax in decode_standard'
}

fn test_decode_standard_preserves_errors() {
	for text in ['', '{', '{"ids":[1}', '{"ids":["invalid"]}'] {
		json2.decode_standard[StandardItem](text) or {
			message := err.msg()
			code := err.code()
			json2.decode[StandardItem](text) or {
				assert err.msg() == message
				assert err.code() == code
				continue
			}
			assert false, 'decode should reject ${text}'
			continue
		}
		assert false, 'decode_standard should reject ${text}'
	}
}

// Test for issue #26503: Decoder incorrectly reads nested object fields
// When a required field appears after unmatched fields with nested objects/arrays,
// the decoder was incorrectly picking up values from nested structures.

struct Foo {
	id    string @[required]
	title string @[required]
}

fn test_decode_with_nested_objects_field_order() {
	// Test case 1: required fields appear before the nested array
	s1 := '{"id":"sss","title":"ttt","thumb":[{ "url":"i1.jpg","id":"000"}]}'
	f1 := json2.decode[Foo](s1)!

	assert f1.id == 'sss', 'f1.id should be "sss" but got "${f1.id}"'
	assert f1.title == 'ttt', 'f1.title should be "ttt" but got "${f1.title}"'

	// Test case 2: required fields appear after the nested array
	s2 := '{"title":"ttt","thumb":[{ "url":"i1.jpg","id":"000"}],"id":"sss"}'
	f2 := json2.decode[Foo](s2)!

	assert f2.id == 'sss', 'f2.id should be "sss" but got "${f2.id}"'
	assert f2.title == 'ttt', 'f2.title should be "ttt" but got "${f2.title}"'

	// Test case 3: nested array appears between required fields
	s3 := '{"id":"sss","thumb":[{ "url":"i1.jpg","id":"000"}],"title":"ttt"}'
	f3 := json2.decode[Foo](s3)!

	assert f3.id == 'sss', 'f3.id should be "sss" but got "${f3.id}"'
	assert f3.title == 'ttt', 'f3.title should be "ttt" but got "${f3.title}"'
}

fn test_decode_with_deeply_nested_objects() {
	// Test with deeply nested structures to ensure complete skipping
	s := '{"id":"outer","data":{"nested":{"deep":{"id":"inner","title":"inner_title"}}},"title":"outer_title"}'
	f := json2.decode[Foo](s)!

	assert f.id == 'outer', 'id should be "outer" but got "${f.id}"'
	assert f.title == 'outer_title', 'title should be "outer_title" but got "${f.title}"'
}

fn test_decode_with_multiple_nested_arrays() {
	// Test with multiple nested arrays to ensure complete skipping
	s := '{"id":"correct","items":[{"id":"a"},{"id":"b"}],"more":[{"id":"c"}],"title":"correct_title"}'
	f := json2.decode[Foo](s)!

	assert f.id == 'correct', 'id should be "correct" but got "${f.id}"'
	assert f.title == 'correct_title', 'title should be "correct_title" but got "${f.title}"'
}

struct BarWithOptional {
	id    string @[required]
	title ?string
	extra string
}

fn test_decode_optional_fields_with_nested() {
	// Test optional fields work correctly with nested structures
	s := '{"id":"main","nested":{"title":"nested_title"},"extra":"extra_value"}'
	b := json2.decode[BarWithOptional](s)!

	assert b.id == 'main', 'id should be "main" but got "${b.id}"'
	assert b.extra == 'extra_value', 'extra should be "extra_value" but got "${b.extra}"'
	if title := b.title {
		assert false, 'title should be none but got "${title}"'
	}
}

struct TestStruct {
	age u16 = 25
}

fn test_u16_in_struct() {
	original := TestStruct{}
	encoded := json2.encode(original)
	println('Encoded: ${encoded}')

	decoded := json2.decode[TestStruct](encoded) or { panic('Failed to decode: ${err}') }
	println('Decoded: ${decoded}')
	println('Age value: ${decoded.age}')

	assert decoded.age == 25, 'Expected age 25, got ${decoded.age}'
}

fn test_u16_direct() {
	decoded := json2.decode[u16]('25') or { panic('Failed: ${err}') }
	println('Direct u16 decode of "25": ${decoded}')
	assert decoded == 25, 'Expected 25, got ${decoded}'
}

fn main() {
	test_u16_direct()
	test_u16_in_struct()
	println('All tests passed!')
}

type Props = map[string]int
type MyInt = int
type Ids = []int

struct AliasFields {
	by_name  map[string]Props
	opt_map  ?Props
	opt_nest ?map[string]Props
	opt_int  ?MyInt
	opt_ids  ?Ids
}

// A map whose values are a map alias was decoded to an empty map, and an option
// of a map alias crashed.
fn test_map_alias_values() {
	top := json2.decode[map[string]Props]('{"a":{"x":1,"y":2},"b":{}}')!
	assert top['a'] == Props({
		'x': 1
		'y': 2
	})
	assert top['b'].len == 0

	fields := json2.decode[AliasFields]('{"by_name":{"n":{"k":1}},"opt_map":{"z":5},"opt_nest":{"p":{"q":3}},"opt_int":7,"opt_ids":[1,2]}')!
	assert fields.by_name['n']['k'] == 1
	opt_map := (fields.opt_map or { panic('opt_map should be set') }).clone()
	assert opt_map['z'] == 5
	opt_nest := (fields.opt_nest or { panic('opt_nest should be set') }).clone()
	assert opt_nest['p']['q'] == 3
	assert fields.opt_int? == MyInt(7)
	opt_ids := fields.opt_ids or { panic('opt_ids should be set') }
	assert opt_ids == Ids([1, 2])
}

// A string, number or boolean decodes into the plain variant rather than an alias
// of the same type, like in the removed `json` module.
type MyString = string
type MyBool = bool
type StrSum = MyString | int | string
type NumSum = MyInt | int
type BoolSum = MyBool | bool
type OnlyAlias = MyString | int

fn test_plain_variant_wins_over_alias() {
	s := json2.decode[StrSum]('"foo"')!
	assert s.type_name() == 'string'
	n := json2.decode[NumSum]('3')!
	assert n.type_name() == 'int'
	b := json2.decode[BoolSum]('true')!
	assert b.type_name() == 'bool'
	a := json2.decode[OnlyAlias]('"x"')!
	assert a.type_name() == 'MyString'
	num := json2.decode[OnlyAlias]('5')!
	assert num.type_name() == 'int'
}

struct Holder {
	field StrSum
}

fn test_struct_field_plain_variant_wins_over_alias() {
	h := json2.decode[Holder]('{"field":"foo"}')!
	assert h.field.type_name() == 'string'
	assert h.field == StrSum('foo')
}

struct MultiPointerBase {
	d &&int
}

// The embedded struct is decoded by a separate path from plain struct fields.
struct MultiPointerFields {
	MultiPointerBase
	e ?&&&string
	n &&int
	m ?&&int
}

fn test_multi_pointer_fields() {
	decoded := json2.decode[MultiPointerFields]('{"d": 7, "e": "x", "n": null, "m": null}')!
	assert **decoded.d == 7
	e := decoded.e or { panic('e should be set') }
	assert ***e == 'x'
	assert decoded.n == unsafe { nil }
	assert decoded.m == none
}

struct MultiPointerElem {
	value int = 7
}

struct MultiPointerContainers {
	list   []&&int
	fixed  [2]&&string
	by_key map[string]&&MultiPointerElem
	triple []&&&int
	opts   []?&&int
}

fn test_multi_pointer_container_elements() {
	decoded := json2.decode[MultiPointerContainers]('{"list":[1,null,2],"fixed":["a","b"],"by_key":{"k":{"value":3}},"triple":[9],"opts":[5,null]}')!
	assert decoded.list.len == 3
	assert **decoded.list[0] == 1
	assert **decoded.list[2] == 2
	assert **decoded.fixed[0] == 'a'
	assert **decoded.fixed[1] == 'b'
	elem := decoded.by_key['k'] or { panic('k should be set') }
	assert (**elem).value == 3
	assert ***decoded.triple[0] == 9
	first := decoded.opts[0] or { panic('the first option should be set') }
	assert **first == 5
	assert decoded.opts[1] == none
	top := json2.decode[[]&&int]('[3]')!
	assert **top[0] == 3
}

struct DeepPointers {
	value &&&&int
	opt   ?&&&&&string
	list  []&&&&int
	by_id map[string]&&&&int
}

fn test_pointers_of_any_depth() {
	assert ****json2.decode[&&&&int]('5')! == 5
	deep := json2.decode[DeepPointers]('{"value":1,"opt":"x","list":[2],"by_id":{"k":3}}')!
	assert ****deep.value == 1
	opt := deep.opt or { panic('opt should be set') }
	assert *****opt == 'x'
	assert ****deep.list[0] == 2
	by_id := deep.by_id['k'] or { panic('k should be set') }
	assert ****by_id == 3
}

struct StringArrayInner {
	inner  string
	deeper []string
}

struct StringArrayDefaultInner {
	deeper []string
	count  int = 7
}

struct StringArrayDefaultOuter {
	inner &StringArrayDefaultInner = unsafe { nil }
}

struct StringArrayPointerOuter {
	inner &StringArrayInner = unsafe { nil }
}

struct StringArrayValueOuter {
	inner StringArrayInner
}

fn test_decode_string_array_through_struct_pointer() {
	document := '{"inner":{"inner":"x","deeper":["a","b","escaped\\nvalue",""]}}'
	pointer := json2.decode[StringArrayPointerOuter](document)!
	value := json2.decode[StringArrayValueOuter](document)!
	assert pointer.inner.inner == 'x'
	assert pointer.inner.deeper == ['a', 'b', 'escaped\nvalue', '']
	assert pointer.inner.deeper == value.inner.deeper
	assert json2.encode(pointer) == document
}

fn test_decode_string_array_through_top_level_and_array_pointers() {
	inner := json2.decode[&StringArrayInner]('{"deeper":["a","b"]}')!
	assert inner.deeper == ['a', 'b']
	values := json2.decode[[]&StringArrayInner]('[{"deeper":["x"]},{"deeper":["y","z"]}]')!
	assert values[0].deeper == ['x']
	assert values[1].deeper == ['y', 'z']
	array := json2.decode[&[]string]('["a","b"]')!
	assert *array == ['a', 'b']
}

fn test_decode_pointer_struct_retains_field_defaults() {
	value := json2.decode[StringArrayDefaultOuter]('{"inner":{"deeper":["a"]}}')!
	assert value.inner.deeper == ['a']
	assert value.inner.count == 7
}

struct SharedDecodeState {
	head    int @[required]
	ignored int @[skip; required]
	f00     int
	f01     int
	f02     int
	f03     int
	f04     int
	f05     int
	f06     int
	f07     int
	f08     int
	f09     int
	f10     int
	f11     int
	f12     int
	f13     int
	f14     int
	f15     int
	f16     int
	f17     int
	f18     int
	f19     int
	f20     int
	f21     int
	f22     int
	f23     int
	f24     int
	f25     int
	f26     int
	f27     int
	f28     int
	f29     int
	f30     int
	f31     int
	f32     int
	f33     int
	f34     int
	f35     int
	f36     int
	f37     int
	f38     int
	f39     int
	f40     int
	f41     int
	f42     int
	f43     int
	f44     int
	f45     int
	f46     int
	f47     int
	f48     int
	f49     int
	f50     int
	f51     int
	f52     int
	f53     int
	f54     int
	f55     int
	f56     int
	f57     int
	f58     int
	f59     int
	f60     int
	f61     int
	f62     int
	f63     int
	tail    int @[json: 'renamed'; required]
}

fn test_shared_struct_decode_state_tracks_fields_beyond_mask_and_skips() {
	text := '{"unknown":{"nested":[1,2]},"head":1,"ignored":false,"renamed":2}'
	value := json2.decode[SharedDecodeState](text)!
	assert value.head == 1
	assert value.ignored == 0
	assert value.tail == 2
	mut buffer := json2.DecodeBuffer{}
	reused := json2.decode_reuse[SharedDecodeState](text, mut buffer)!
	assert reused == value
	for invalid in ['{"head":1,"ignored":0}', '{"head":1,"renamed":2}',
		'{"head":null,"ignored":0,"renamed":2}'] {
		json2.decode[SharedDecodeState](invalid) or {
			assert err.msg().contains('required field')
			continue
		}
		assert false, 'required field should have been rejected'
	}
	json2.decode[SharedDecodeState]('{"head":1,"ignored":0,"renamed":') or {
		return
	}
	assert false, 'truncated input should have been rejected'
}

// `Any` here is a main sum type, distinct from `json2.Any`.
type Any = string | f32 | bool

fn test_main_sum_type_str_does_not_use_the_imported_homonym() {
	values := [Any('hi'), Any(true)]
	assert values.str() == "[Any('hi'), Any(true)]"
	assert '${Any(true)}' == 'Any(true)'
	assert json2.Any('x').str() == 'x'
}

fn test_decode_into_main_sum_type_named_any() {
	assert json2.decode[Any]('"hi"')! == Any('hi')
	assert json2.decode[Any]('true')! == Any(true)
	assert json2.decode[Any]('1.5')! == Any(f32(1.5))
}

fn test_decode_arrays_into_main_sum_type_named_any() {
	assert json2.decode[[]Any]('["hi",true,1.5]')! == [Any('hi'), Any(true), Any(f32(1.5))]
	assert json2.decode[[][]Any]('[["hi"],[true]]')! == [[Any('hi')], [Any(true)]]
	assert json2.decode[[]json2.Any]('["hi",true]')! == [json2.Any('hi'), json2.Any(true)]
}

fn test_decode_nested_fixed_arrays_into_main_sum_type_named_any() {
	decoded := json2.decode[[][2]Any]('[["hi",true],[1.5,"bye"]]')!
	assert decoded.len == 2
	first := decoded[0]
	second := decoded[1]
	assert first[0] == Any('hi')
	assert first[1] == Any(true)
	assert second[0] == Any(f32(1.5))
	assert second[1] == Any('bye')
}

fn test_decode_nested_maps_into_main_sum_type_named_any() {
	decoded := json2.decode[[]map[string]Any]('[{"a":"hi"},{"b":true}]')!
	a := decoded[0]['a'] or { panic('missing a') }
	b := decoded[1]['b'] or { panic('missing b') }
	assert a == Any('hi')
	assert b == Any(true)
	assert json2.decode[map[string][2]Any]('{"a":["hi",true]}')!['a'][1] == Any(true)
}

type NullOrText = json2.Null | string

type NullAlias = json2.Null

type AliasOrText = NullAlias | string

type OptionalNullOrText = ?json2.Null | string

type NullArrayOrText = []json2.Null | string

struct NullablePatch {
	name ?NullOrText
	nick ?NullOrText
	bio  ?NullOrText
}

fn test_sumtype_null_encodes_as_json_null() {
	assert json2.encode(NullOrText(json2.null)) == 'null'
	assert json2.encode(NullOrText('x')) == '"x"'
	assert json2.encode(AliasOrText(NullAlias{})) == 'null'
	assert json2.encode(OptionalNullOrText(?json2.Null(json2.null))) == 'null'
	assert json2.encode(NullArrayOrText([json2.null])) == '[null]'
	assert json2.encode([NullOrText(json2.null), NullOrText('x')]) == '[null,"x"]'
	assert json2.encode({
		'name': NullOrText(json2.null)
	}) == '{"name":null}'
	assert json2.encode(NullablePatch{
		name: NullOrText(json2.null)
		nick: NullOrText('x')
	}) == '{"name":null,"nick":"x"}'
}

fn test_sumtype_null_decodes_into_null_variant() ! {
	assert json2.decode[NullOrText]('null')! is json2.Null
	assert json2.decode[AliasOrText]('null')! is NullAlias
	values := json2.decode[[]NullOrText]('[null,"x"]')!
	assert values[0] is json2.Null
	assert values[1] == NullOrText('x')
	assert json2.encode(values) == '[null,"x"]'
}

const data = '
{
  "comments": {
    "26788945": {
      "id": "26788945",
      "message": "some comment 1"
    },
    "26788946": {
      "id": "26788946",
      "message": "some comment 2"
    },
    "26788947": {
      "id": "26788947",
      "message": "some comment 3"
    }
  },
  "comments2": {
    "26788945": true,
    "26788946": false,
    "26788947": true
  },
  "comments3": {
    "26788945": 1,
    "26788946": 2,
    "26788947": 3
  }
}
'

pub struct Comment {
	id      string
	message string
}

struct Comments {
mut:
	comments  map[string]Comment
	comments2 map[string]bool
	comments3 map[string]int
}

fn test_decode_string_keyed_maps() {
	mut root := json2.decode[Comments](data)!
	assert root.comments.len == 3
	assert root.comments['26788945']!.id == '26788945'
	assert root.comments['26788946']!.id == '26788946'
	assert root.comments['26788947']!.id == '26788947'

	assert root.comments2['26788945']! == true
	assert root.comments2['26788946']! == false
	assert root.comments2['26788947']! == true

	assert root.comments3['26788945']! == 1
	assert root.comments3['26788946']! == 2
	assert root.comments3['26788947']! == 3
}

struct IntegerKeyFields {
	names    map[int]string
	numbers  map[int]int
	nested   map[int]map[int]string
	optional map[int]?int
}

fn test_decode_integer_map_keys() {
	names := json2.decode[map[int]string]('{"1":"a","-2":"b"}')!
	assert names.len == 2
	assert names[1] == 'a'
	assert names[-2] == 'b'
	numbers := json2.decode[map[int]int]('{"7":3}')!
	assert numbers[7] == 3
	fields := json2.decode[IntegerKeyFields]('{"names":{"1":"a"},"numbers":{"7":3},"nested":{"2":{"3":"c"}},"optional":{"4":null,"5":6}}')!
	assert fields.names[1] == 'a'
	assert fields.numbers[7] == 3
	assert fields.nested[2][3] == 'c'
	assert fields.optional.len == 2
	assert 4 in fields.optional
	assert fields.optional[4] == none
	present := fields.optional[5]
	assert present? == 6
}

fn test_decode_wide_integer_map_keys() {
	signed := json2.decode[map[i64]string]('{"-9223372036854775808":"min","9223372036854775807":"max"}')!
	assert signed[i64(-9223372036854775807) - 1] == 'min'
	assert signed[i64(9223372036854775807)] == 'max'
	unsigned := json2.decode[map[u64]string]('{"18446744073709551615":"max"}')!
	assert unsigned[u64(18446744073709551615)] == 'max'
	middle := json2.decode[map[u32]int]('{"4294967295":8}')!
	assert middle[u32(4294967295)] == 8
	small := json2.decode[map[u8]int]('{"255":7}')!
	assert small[u8(255)] == 7
}

fn test_decode_rune_map_keys() {
	runes := json2.decode[map[rune]int]('{"a":2}')!
	assert runes[rune(97)] == 2
}

struct CrossVerifyResult {
	confusion_matrix_map map[string]map[string]f64
}

fn test_main() {
	_ := json2.decode[CrossVerifyResult]('') or {
		assert err.msg().contains('1:1: Invalid json: empty string')
		return
	}
	assert false
}

fn decode_any_issue_24128(j string) !json2.Any {
	return json2.decode[json2.Any](j)
}

fn decode_map_issue_24128(j string) !map[string]json2.Any {
	return json2.decode[map[string]json2.Any](j)
}

fn test_decode_any_and_map_any_in_same_program() {
	for payload in [
		'{}',
		'{"a":"b"}',
		'{"a":1}',
		'{"a":3.14}',
		'{"a":{"b":"c"}}',
		'{"a":true}',
	] {
		decoded_any := decode_any_issue_24128(payload)!
		decoded_map := decode_map_issue_24128(payload)!

		match decoded_any {
			map[string]json2.Any {
				assert decoded_any.str() == decoded_map.str()
			}
			else {
				assert false
			}
		}
	}
}

fn test_decode_map_any_keeps_numeric_values() {
	payload := {
		'sub': json2.Any('453636')
		'aud': json2.Any('Coachonko')
		'iss': json2.Any('Coachonko')
		'nbf': json2.Any(1688229809)
		'iat': json2.Any(1688229809)
		'jti': json2.Any('e0a26a81-9cc0-4f52-b672-4f6f3d3b44a5')
		'exp': json2.Any(1688273009)
	}
	encoded := json2.encode(payload)
	decoded := json2.decode[map[string]json2.Any](encoded)!

	assert decoded.len == payload.len
	assert 'sub' in decoded
	assert 'aud' in decoded
	assert 'iss' in decoded
	assert 'nbf' in decoded
	assert 'iat' in decoded
	assert 'jti' in decoded
	assert 'exp' in decoded

	assert decoded['sub']!.str() == '453636'
	assert decoded['aud']!.str() == 'Coachonko'
	assert decoded['iss']!.str() == 'Coachonko'
	assert decoded['jti']!.str() == 'e0a26a81-9cc0-4f52-b672-4f6f3d3b44a5'
	assert decoded['nbf']!.f64() == f64(1688229809)
	assert decoded['iat']!.f64() == f64(1688229809)
	assert decoded['exp']!.f64() == f64(1688273009)
}

struct PlainStructEncoding {
	name     string @[json: 'display"name']
	optional ?int
	zero     int    @[omitempty]
	hidden   string @[skip]
	ignored  string @[json: '-']
	forced   ?bool  @[required]
}

struct PlainStructEnvelope[T] {
	value T
}

struct PlainStructSibling {
	name string @[json: 'other_name']
}

fn test_plain_struct_encoding_keeps_metadata_and_nested_wrappers() {
	value := PlainStructEncoding{
		name:    'quoted'
		hidden:  'must not appear'
		ignored: 'must not appear either'
		forced:  none
	}
	expected := '{"display\\"name":"quoted","forced":null}'
	assert json2.encode(value) == expected
	assert json2.encode(PlainStructEnvelope[PlainStructEncoding]{ value: value }) == '{"value":${expected}}'
	assert json2.encode(PlainStructEnvelope[PlainStructSibling]{ value: PlainStructSibling{ name: 'sibling' } }) == '{"value":{"other_name":"sibling"}}'
	mut appended := 'prefix:'.bytes()
	json2.encode_append(value, mut appended)
	assert appended.bytestr() == 'prefix:${expected}'
	pretty := json2.encode(value, prettify: true)
	assert pretty == '{\n    "display\\"name": "quoted",\n    "forced": null\n}'
}

struct BuiltinNamedFields {
	i64    i64
	u64    u64
	f32    f32
	f64    f64
	int    int
	i8     i8
	u8     u8
	i16    i16
	bool   bool
	string string
	rest   []string
}

struct SingleBuiltinNamedField {
	i64 i64 @[json: 'number']
}

struct EmbeddedBuiltinNamedFields {
	BuiltinNamedFields
	extra string
}

fn test_encode_fields_named_after_builtin_types() {
	value := BuiltinNamedFields{
		i64:    1
		u64:    2
		f32:    3
		f64:    4
		int:    5
		i8:     6
		u8:     7
		i16:    8
		bool:   true
		string: 'text'
		rest:   ['a']
	}
	expected := '{"i64":1,"u64":2,"f32":3,"f64":4,"int":5,"i8":6,"u8":7,"i16":8,"bool":true,"string":"text","rest":["a"]}'
	assert json2.encode(value) == expected
	assert json2.encode(SingleBuiltinNamedField{ i64: 9 }) == '{"number":9}'
	assert json2.encode(EmbeddedBuiltinNamedFields{
		BuiltinNamedFields: value
		extra:              'z'
	}) == expected[..expected.len - 1] + ',"extra":"z"}'
	$for field in BuiltinNamedFields.fields {
		assert !field.is_embed
	}
}

// The expected strings are the output of `encode_pretty` in the removed cJSON based
// `json` module for the same values.

struct LayoutInner {
	a int
	b []int
}

struct LayoutEmpty {}

struct LayoutOuter {
	name   string
	inner  LayoutInner
	list   []LayoutInner
	empty  LayoutEmpty
	m      map[string]int
	em     map[string]int
	nested [][]int
	objs   map[string]LayoutInner
	strs   []string
	f      f64
}

fn layout_values() LayoutOuter {
	return LayoutOuter{
		name:   'x\ty'
		inner:  LayoutInner{1, [1, 2]}
		list:   [LayoutInner{2, []}, LayoutInner{3, [4]}]
		m:      {
			'k': 1
		}
		nested: [[1, 2], []int{}, [3]]
		objs:   {
			'o': LayoutInner{6, [7]}
		}
		strs:   ['a', 'b']
		f:      1.5
	}
}

fn test_legacy_layout() {
	assert json2.encode(layout_values(), prettify: true, legacy_layout: true) == '{\n\t"name":\t"x\\ty",\n\t"inner":\t{\n\t\t"a":\t1,\n\t\t"b":\t[1, 2]\n\t},\n\t"list":\t[{\n\t\t\t"a":\t2,\n\t\t\t"b":\t[]\n\t\t}, {\n\t\t\t"a":\t3,\n\t\t\t"b":\t[4]\n\t\t}],\n\t"empty":\t{\n\t},\n\t"m":\t{\n\t\t"k":\t1\n\t},\n\t"em":\t{\n\t},\n\t"nested":\t[[1, 2], [], [3]],\n\t"objs":\t{\n\t\t"o":\t{\n\t\t\t"a":\t6,\n\t\t\t"b":\t[7]\n\t\t}\n\t},\n\t"strs":\t["a", "b"],\n\t"f":\t1.5\n}'
	assert json2.encode(LayoutEmpty{}, prettify: true, legacy_layout: true) == '{\n}'
	assert json2.encode([[LayoutInner{}]], prettify: true, legacy_layout: true) == '[[{\n\t\t\t"a":\t0,\n\t\t\t"b":\t[]\n\t\t}]]'
	assert json2.encode([1, 2]!, prettify: true, legacy_layout: true) == '[1, 2]'
}

fn test_legacy_layout_needs_prettify() {
	assert json2.encode(layout_values(), legacy_layout: true) == json2.encode(layout_values())
}

struct JoseHeader {
pub mut:
	cty ?string
	alg string
	typ string = 'JWT'
}

type OptionElem = int | ?int

type OptionName = ?string | int

fn test_encode_omits_absent_optional_string() {
	res := json2.encode(JoseHeader{ alg: 'HS256' })
	assert res == '{"alg":"HS256","typ":"JWT"}'
}

fn test_option_sumtype_variants() {
	empty := ?int(none)
	// Like the removed module, a `none` option variant is written as `{}`.
	assert json2.encode([OptionElem(1), OptionElem(empty), 3]) == '[1,{},3]'
	assert json2.encode([OptionElem(1), OptionElem(?int(5)), 3]) == '[1,5,3]'
	no_name := ?string(none)
	assert json2.encode(OptionName(no_name)) == '{}'
	assert json2.encode(OptionName(?string('x"y'))) == '"x\\"y"'
}

fn test_option_values_outside_struct_fields() {
	none_int := ?int(none)
	assert json2.encode(none_int) == 'null'
	assert json2.encode(?int(7)) == '7'
	assert json2.encode([?int(1), none, 3]) == '[1,null,3]'
	assert json2.encode({
		'a': ?int(1)
		'b': none
	}) == '{"a":1,"b":null}'
}

struct Disk {
	dev  string
	size ?struct {
		value u64
	}
}

fn test_encode_present_anonymous_struct() {
	disk := Disk{
		size: struct {
			value: 123
		}
	}
	disk_str := json2.encode[Disk](disk)
	assert disk_str == '{"dev":"","size":{"value":123}}'
}

fn test_encode_absent_anonymous_struct() {
	disk := Disk{}
	disk_str := json2.encode[Disk](disk)
	assert disk_str == '{"dev":""}'
}

type Enabled = bool

struct BooleanOptions {
	plain          bool
	enabled        bool     @[json: 'isEnabled'; omitempty]
	aliased        Enabled  @[omitempty]
	optional       ?bool    @[omitempty]
	optional_alias ?Enabled @[omitempty]
}

struct EmbeddedBooleanOptions {
	BooleanOptions
	name string
}

fn test_omitempty_false_boolean_fields() {
	assert json2.encode(BooleanOptions{}) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional: false }) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional_alias: Enabled(false) }) == '{"plain":false}'
	assert json2.encode(BooleanOptions{ optional_alias: Enabled(true) }) == '{"plain":false,"optional_alias":true}'
	assert json2.encode(BooleanOptions{
		enabled:  true
		aliased:  Enabled(true)
		optional: true
	}) == '{"plain":false,"isEnabled":true,"aliased":true,"optional":true}'
}

fn test_omitempty_false_booleans_in_embedded_structs() {
	assert json2.encode(EmbeddedBooleanOptions{
		BooleanOptions: BooleanOptions{ optional: false }
		name:           'example'
	}) == '{"plain":false,"name":"example"}'
}

type EncodedInt = int

struct EncodedIntegerWidths {
	value int
	alias EncodedInt
	small i32
}

fn test_encode_int_preserves_its_width() {
	values := if sizeof(int) == 8 {
		[int(i64(2147483648)), int(i64(-2147483649)), int(max_i64), int(min_i64)]
	} else {
		[int(max_i32), int(min_i32)]
	}
	for value in values {
		expected := i64(value).str()
		assert json2.encode(value) == expected
		assert json2.encode(EncodedInt(value)) == expected
		assert json2.encode([value]) == '[${expected}]'
		assert json2.encode(map[string]int{
			'k': value
		}) == '{"k":${expected}}'
		assert json2.encode(EncodedIntegerWidths{value, EncodedInt(value), -3}) ==
			'{"value":${expected},"alias":${expected},"small":-3}'
		mut destination := 'prefix:'.bytes()
		json2.encode_append(value, mut destination)
		assert destination.bytestr() == 'prefix:${expected}'
	}
}

fn test_encode_i32_retains_its_limits() {
	assert json2.encode(max_i32) == '2147483647'
	assert json2.encode(min_i32) == '-2147483648'
}

// Like the removed `json` module, a rune is encoded as a JSON string of its
// character, and decoded from one.

type Letter = rune

struct RuneHolder {
	ch     rune
	chars  []rune
	opt    ?rune
	by_key map[string]rune
	letter Letter
}

struct NumberHolder {
	a u32
	b i32
	c int
}

fn test_encode_rune() {
	assert json2.encode(`a`) == '"a"'
	holder := RuneHolder{
		ch:     `é`
		chars:  [`x`, `😀`]
		opt:    `"`
		by_key: {
			'k': `\n`
		}
		letter: Letter(`z`)
	}
	assert json2.encode(holder) == '{"ch":"é","chars":["x","😀"],"opt":"\\"","by_key":{"k":"\\n"},"letter":"z"}'
	assert json2.encode(RuneHolder{ ch: `é` }, escape_unicode: true) == '{"ch":"\\u00e9","chars":[],"by_key":{},"letter":"\\u0000"}'
}

fn test_decode_rune() {
	holder := json2.decode[RuneHolder]('{"ch":"é","chars":["x","😀"],"opt":"q","by_key":{"k":"\\n"},"letter":"z"}')!
	assert holder.ch == `é`
	assert holder.chars == [`x`, `😀`]
	assert holder.opt? == `q`
	assert holder.by_key['k'] == `\n`
	assert holder.letter == Letter(`z`)
	assert json2.decode[rune]('"z"')! == `z`
	assert json2.decode[rune]('"xyz"')! == `x`
	assert json2.decode[rune]('""')! == rune(0)
	assert json2.decode[rune]('97')! == `a`
	original := RuneHolder{
		ch:    `ü`
		chars: [`1`]
		opt:   `?`
	}
	assert json2.decode[RuneHolder](json2.encode(original, escape_unicode: true))! == original
}

fn test_integers_stay_numbers() {
	numbers := NumberHolder{
		a: 4000000000
		b: -5
		c: 7
	}
	assert json2.encode(numbers) == '{"a":4000000000,"b":-5,"c":7}'
	assert json2.decode[NumberHolder]('{"a":4000000000,"b":-5,"c":7}')! == numbers
}

union NumberOrBytes {
	number u64
	bytes  [8]u8 @[skip]
}

fn test_encode_fixed_array() {
	assert json2.encode([u8(1), 2, 3]!) == '[1,2,3]'
}

fn test_encode_union_with_skipped_fixed_array_field() {
	decoded := json2.decode[NumberOrBytes]('{"number":256}')!

	unsafe {
		assert decoded.bytes == [u8(0), 1, 0, 0, 0, 0, 0, 0]!
	}
	assert json2.encode(decoded) == '{"number":256}'
}

struct RefArrayItem {
	a int
}

fn ref_array_item(value int, is_nil bool) &RefArrayItem {
	return if is_nil {
		unsafe { nil }
	} else {
		&RefArrayItem{
			a: value
		}
	}
}

fn test_json2_encode_array_of_references_with_nil() {
	value := [
		ref_array_item(1, false),
		ref_array_item(0, true),
		ref_array_item(2, false),
	]
	assert json2.encode(value) == '[{"a":1},null,{"a":2}]'
}
