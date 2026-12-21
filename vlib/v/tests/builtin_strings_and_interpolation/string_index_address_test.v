type IndexedText = string

struct StringIndexAddressCalls {
mut:
	source int
	index  int
}

fn indexed_text_source(mut calls StringIndexAddressCalls) int {
	calls.source++
	return 0
}

fn indexed_text_offset(mut calls StringIndexAddressCalls) u64 {
	calls.index++
	return 1
}

fn indexed_text_offset_128(mut calls StringIndexAddressCalls) u128 {
	calls.index++
	return 1
}

fn test_address_of_string_index_points_to_original_byte() {
	text := 'hello'
	pointer := &text[1]
	assert *pointer == u8(`e`)
	assert pointer == unsafe { text.str + 1 }
	parenthesized := &(text[2])
	assert *parenthesized == u8(`l`)
	unchecked := unsafe { &text[4] }
	assert *unchecked == u8(`o`)
}

fn test_address_of_string_index_evaluates_operands_once() {
	mut calls := StringIndexAddressCalls{}
	texts := ['hello']
	pointer := &texts[indexed_text_source(mut calls)][indexed_text_offset(mut calls)]
	assert *pointer == u8(`e`)
	assert calls.source == 1
	assert calls.index == 1
}

fn test_address_of_string_index_supports_aliases_and_range_loops() {
	text := IndexedText('abc')
	pointer := &text[1]
	assert *pointer == u8(`b`)
	for i in 0 .. text.len {
		byte_pointer := &text[i]
		assert *byte_pointer == text[i]
	}
}

fn test_address_of_string_index_supports_128_bit_indexes() {
	text := 'abc'
	signed := i128(1)
	unsigned := u128(2)
	signed_pointer := &text[signed]
	unsigned_pointer := &text[unsigned]
	assert *signed_pointer == u8(`b`)
	assert *unsigned_pointer == u8(`c`)
	unchecked := unsafe { &text[unsigned] }
	assert unchecked == unsigned_pointer
	end := i128(text.len)
	terminator := unsafe { &text[end] }
	assert *terminator == 0
	mut calls := StringIndexAddressCalls{}
	texts := ['hello']
	pointer := &texts[indexed_text_source(mut calls)][indexed_text_offset_128(mut calls)]
	assert *pointer == u8(`e`)
	assert calls.source == 1
	assert calls.index == 1
}
