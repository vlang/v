import toml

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
