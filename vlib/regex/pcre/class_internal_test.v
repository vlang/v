module pcre

fn test_ascii_class_members_stay_in_bitmap() {
	re_word := compile(r'[\w]') or { panic(err) }
	assert re_word.prog.len > 0
	assert re_word.prog[0].char_class.len == 0

	re_mixed := compile(r'[\wé]') or { panic(err) }
	assert re_mixed.prog.len > 0
	assert re_mixed.prog[0].char_class == [`é`]
}

fn test_read_class_atom_rejects_zero_width_decode() {
	mut node := Node{}
	if _, _, _ := read_class_atom('', 0, mut node) {
		assert false
	}
	bad := [u8(0x80)].bytestr()
	if _, _, _ := read_class_atom(bad, 0, mut node) {
		assert false
	}
	if _, _, _ := read_class_atom('\\${bad}', 0, mut node) {
		assert false
	}
}
