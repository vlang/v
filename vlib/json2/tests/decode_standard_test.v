import json2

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
