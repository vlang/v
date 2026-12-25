// vtest vflags: -autofree -gc none

fn test_substr_unsafe_full_range_borrows_under_autofree() {
	text := '::'.clone()
	assert unsafe { text.substr_unsafe(0, text.len).str } == text.str
	assert unsafe { text.substr_unsafe(1, text.len).str } == unsafe { text.str + 1 }
	parts := text.split('::')
	assert parts.len == 2
	assert parts[0] == ''
	assert parts[1] == ''
}
