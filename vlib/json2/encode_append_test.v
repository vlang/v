module json2

import time

enum AppendKind {
	first
	second
}

struct AppendRecord {
	text     string @[json: 'body']
	number   u64
	items    []int
	optional ?string
	kind     AppendKind
	created  time.Time
	raw      string @[raw]
}

fn append_matches[T](value T, options EncoderOptions) {
	expected := encode(value, options)
	prefix := 'prefix:'
	expected_len := prefix.len + expected.len
	mut output := prefix.bytes()
	encode_append(value, mut output, options)
	retained := output.bytestr()
	assert retained.len == expected_len && retained.starts_with(prefix) && retained.ends_with(expected)
	output.clear()
	encode_append(value, mut output, options)
	assert append_output_matches(output, expected)
	assert retained.len == expected_len && retained.starts_with(prefix) && retained.ends_with(expected)
}

fn test_encode_append_preserves_options_and_values() {
	for text in ['', 'plain ASCII', '"\\\n\r\t\b\f\x00', 'مرحبا é 😀', 'x'.repeat(8193)]! {
		value := AppendRecord{
			text:     text
			number:   u64(18446744073709551615)
			items:    [1, -2, 3]
			optional: 'present'
			kind:     .second
			created:  time.unix(1700000000)
			raw:      '{"nested":[true,null]}'
		}
		append_matches(value, EncoderOptions{})
		append_matches(value, EncoderOptions{ escape_unicode: true, time_as_unix: true })
		append_matches(value, EncoderOptions{ prettify: true, indent_string: '--', newline_string: '\r\n' })
		append_matches(value, EncoderOptions{ prettify: true, legacy_layout: true, enum_as_int: true })
	}
	append_matches([1, 2, 3]!, EncoderOptions{})
	append_matches({
		'empty':   []string{}
		'unicode': ['é', '😀']
	}, EncoderOptions{ escape_unicode: true })
	append_matches(null, EncoderOptions{})
}

fn append_output_matches(output []u8, expected string) bool {
	if output.len != expected.len {
		return false
	}
	// The matching lengths bound the read from both buffers.
	return output.len == 0 || unsafe { vmemcmp(output.data, expected.str, output.len) == 0 }
}

fn append_output_matches_parts(output []u8, parts []string) bool {
	mut offset := 0
	for part in parts {
		if part.len > output.len - offset {
			return false
		}
		// Compare the bounded range without taking a slice of the buffer before appending again.
		if part.len > 0 && unsafe { vmemcmp(&u8(output.data) + offset, part.str, part.len) != 0 } {
			return false
		}
		offset += part.len
	}
	return offset == output.len
}

fn test_encode_append_reuses_capacity_and_grows_without_corrupting_prefix() {
	mut output := []u8{cap: 32768}
	initial := output.data
	for i in 0 .. 100 {
		output.clear()
		encode_append('message ${i}', mut output)
		assert append_output_matches(output, encode('message ${i}'))
		assert output.data == initial
	}
	output.clear()
	prefix := 'kept:'
	output << prefix.bytes()
	block := 'é😀"\\'.repeat(100)
	large := block.repeat(100)
	encode_append(large, mut output, escape_unicode: true)
	expected := encode(large, escape_unicode: true)
	assert append_output_matches_parts(output, [prefix, expected])
	encode_append(42, mut output)
	assert append_output_matches_parts(output, [prefix, expected, '42'])
}
