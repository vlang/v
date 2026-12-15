module json2

// These tests guard against a regression to the stack-overflow abort of the
// checker pass: before max_nesting_depth, deeply nested input killed the
// whole process (`V panic: stack overflow`) at a few thousand `[`/`{` in a
// row instead of returning an error.

fn assert_parser_accepts_typed_input(text string) {
	if _ := decode[int](text, DecoderOptions{}) {
		assert false, 'container input must not decode as a number'
	} else {
		assert err is JsonDecodeError
		assert !err.msg().contains('maximum nesting depth')
	}
}

fn assert_standard_parser_depth_error(text string, character int) {
	if _ := decode[int](text, DecoderOptions{}) {
		assert false, 'expected standard JSON over the parser limit to return an error'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.line == 1
		assert decode_error.character == character
	}
}

fn test_nesting_at_max_nesting_depth_still_parses() {
	arr := '['.repeat(max_nesting_depth) + ']'.repeat(max_nesting_depth)
	assert_parser_accepts_typed_input(arr)

	obj := '{"a":'.repeat(max_nesting_depth) + '0' + '}'.repeat(max_nesting_depth)
	assert_parser_accepts_typed_input(obj)
}

fn test_nesting_over_max_nesting_depth_errors_instead_of_crashing() {
	arr_bad := '['.repeat(max_nesting_depth + 1) + ']'.repeat(max_nesting_depth + 1)
	assert_standard_parser_depth_error(arr_bad, max_nesting_depth + 1)

	obj_bad := '{"a":'.repeat(max_nesting_depth + 1) + '0' + '}'.repeat(max_nesting_depth + 1)
	if _ := decode[int](obj_bad, DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// nested values inside a document guarded on either side, deepest last
fn test_deeply_nested_value_inside_a_document_is_rejected() {
	prefix := '{"key": [1, 2, '
	suffix := ', 3]}'
	body := '['.repeat(max_nesting_depth + 1) + ']'.repeat(max_nesting_depth + 1)
	doc := prefix + body + suffix
	if _ := decode[int](doc, DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// mixed_nesting_string alternates array and object containers so the shared
// counter counts both forms in one chain.
fn mixed_nesting_string(levels int) string {
	if levels <= 0 {
		return '0'
	}
	mut parts := []string{}
	for i in 0 .. levels {
		parts << if i % 2 == 0 { '[' } else { '{"k":' }
	}
	parts << '0'
	for i := levels - 1; i >= 0; i-- {
		parts << if i % 2 == 0 { ']' } else { '}' }
	}
	return parts.join('')
}

fn test_mixed_array_and_object_nesting_at_both_boundaries() {
	assert_parser_accepts_typed_input(mixed_nesting_string(max_nesting_depth))

	if _ := decode[int](mixed_nesting_string(max_nesting_depth + 1), DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
}

// sibling containers sit at the same level: the deferred decrements must return
// the counter between siblings, or every sibling after the first would be
// rejected. Each of the three reaches exactly max_nesting_depth.
fn test_sibling_containers_do_not_accumulate_depth() {
	sub := '['.repeat(max_nesting_depth - 1) + '0' + ']'.repeat(max_nesting_depth - 1)
	assert_parser_accepts_typed_input('[${sub},${sub},${sub}]')
}

// a bounded nesting error must not poison the reused buffer of decode_reuse
fn test_decode_reuse_recovers_after_a_depth_error() {
	mut buffer := DecodeBuffer{}
	over := mixed_nesting_string(max_nesting_depth + 1)
	if _ := decode_reuse[int](over, mut buffer, DecoderOptions{}) {
		assert false
	} else {
		assert err.msg().contains('maximum nesting depth')
	}
	shallow := '{"a":[1,{"b":[0]}]}'
	norm := decode_reuse[Any](shallow, mut buffer, DecoderOptions{}) or {
		panic('a reused buffer must recover after a bounded error: ${err.msg()}')
	}
	assert norm.str().replace(' ', '') == shallow
}

fn nested_any_array(levels int) string {
	return '['.repeat(levels) + '0' + ']'.repeat(levels)
}

fn nested_any_object(levels int) string {
	return '{"key":'.repeat(levels) + '0' + '}'.repeat(levels)
}

fn mixed_any_nesting(levels int) string {
	mut parts := []string{cap: levels * 2 + 1}
	for i in 0 .. levels {
		parts << if i % 2 == 0 { '[' } else { '{"key":' }
	}
	parts << '0'
	for i := levels - 1; i >= 0; i-- {
		parts << if i % 2 == 0 { ']' } else { '}' }
	}
	return parts.join('')
}

fn commented_any_array(levels int) string {
	mut parts := []string{cap: levels * 2 + 1}
	for _ in 0 .. levels {
		parts << '['
		parts << '/* nested */'
	}
	parts << '0'
	for _ in 0 .. levels {
		parts << ',]'
	}
	return parts.join('')
}

fn assert_any_depth_error[T](text string, options DecoderOptions, character int) {
	if _ := decode[T](text, options) {
		assert false, 'expected dynamic Any nesting over the limit to return an error'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.message.contains('maximum nesting depth for dynamic Any values')
		assert decode_error.line == 1
		assert decode_error.character == character
	}
}

fn assert_any_depth_error_json5[T](text string, character int) {
	if _ := decode_json5[T](text) {
		assert false, 'expected dynamic Any nesting over the limit to return an error'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.message.contains('maximum nesting depth for dynamic Any values')
		assert decode_error.line == 1
		assert decode_error.character == character
	}
}

fn test_dynamic_any_nesting_at_max_depth_is_accepted() {
	arrays := nested_any_array(max_any_nesting_depth)
	assert decode[Any](arrays)! is []Any
	assert decode_json5[Any](arrays)! is []Any
	objects := nested_any_object(max_any_nesting_depth)
	assert decode[Any](objects)! is map[string]Any
	assert decode_json5[Any](objects)! is map[string]Any
	assert decode[Any](mixed_any_nesting(max_any_nesting_depth))! is []Any
	assert decode_json5[Any](mixed_any_nesting(max_any_nesting_depth))! is []Any
}

fn test_dynamic_any_nesting_over_max_depth_returns_positioned_error() {
	depth := max_any_nesting_depth + 1
	assert_any_depth_error[Any](nested_any_array(depth), DecoderOptions{}, depth)
	assert_any_depth_error_json5[Any](nested_any_array(depth), depth)
	object_error_character := max_any_nesting_depth * '{"key":'.len + 1
	assert_any_depth_error[Any](nested_any_object(depth), DecoderOptions{}, object_error_character)
	assert_any_depth_error_json5[Any](nested_any_object(depth), object_error_character)
	mixed_error_character := max_any_nesting_depth / 2 * ('['.len + '{"key":'.len) + 1
	assert_any_depth_error[Any](mixed_any_nesting(depth), DecoderOptions{}, mixed_error_character)
	assert_any_depth_error_json5[Any](mixed_any_nesting(depth), mixed_error_character)
}

fn test_sibling_dynamic_any_containers_do_not_accumulate_depth() {
	sub := nested_any_array(max_any_nesting_depth - 1)
	text := '[${sub}, ${sub}]'
	assert decode[Any](text)! is []Any
	assert decode_json5[Any](text)! is []Any
}

fn test_dynamic_any_depth_is_shared_by_any_elements_and_parser_entrypoints() {
	// The typed outer array is outside the Any subtree; its Any element can contain
	// up to max_any_nesting_depth additional containers.
	decoded := decode_json5[[]Any](nested_any_array(max_any_nesting_depth + 1))!
	assert decoded.len == 1
	assert_any_depth_error_json5[[]Any](nested_any_array(max_any_nesting_depth + 2),
		max_any_nesting_depth + 2)

	max_input := nested_any_array(max_any_nesting_depth)
	assert parse(max_input, json5: true)! is []Any
	assert parse_text(max_input, json5: true)!.root is []Any

	too_deep := nested_any_array(max_any_nesting_depth + 1)
	if _ := parse(too_deep, json5: true) {
		assert false, 'expected parse to reject deep dynamic Any values'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.character == max_any_nesting_depth + 1
	}
	if _ := parse_text(too_deep, json5: true) {
		assert false, 'expected parse_text to reject deep dynamic Any values'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.character == max_any_nesting_depth + 1
	}
}

fn test_dynamic_any_depth_comments_do_not_change_the_container_limit() {
	text := commented_any_array(max_any_nesting_depth)
	assert decode_json5[Any](text)! is []Any

	too_deep := commented_any_array(max_any_nesting_depth + 1)
	if _ := decode_json5[Any](too_deep) {
		assert false, 'expected comments not to bypass the dynamic Any depth limit'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		expected_character := max_any_nesting_depth * ('['.len + '/* nested */'.len) + 1
		assert decode_error.character == expected_character
	}
}

fn test_dynamic_any_depth_error_does_not_poison_reused_buffer() {
	mut buffer := DecodeBuffer{}
	too_deep := nested_any_array(max_any_nesting_depth + 1)
	if _ := decode_reuse[Any](too_deep, mut buffer, json5: true) {
		assert false, 'expected reused decode to reject deep dynamic Any values'
	} else {
		assert err is JsonDecodeError
		decode_error := err as JsonDecodeError
		assert decode_error.character == max_any_nesting_depth + 1
	}
	value := decode_reuse[Any]('{key: [1]}', mut buffer, json5: true)!
	assert value is map[string]Any
}
