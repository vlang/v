// Tests for the C string to V string conversion helpers in string.v.
module builtin

fn test_vstring_from_byte_pointer() {
	s := 'hello'
	unsafe {
		assert s.str.vstring() == 'hello'
		assert s.str.vstring_with_len(3) == 'hel'
		assert s.str.vstring_with_len(0) == ''
		assert s.str.vstring_literal() == 'hello'
		assert s.str.vstring_literal_with_len(2) == 'he'
	}
}

fn test_vstring_from_char_pointer() {
	s := 'world'
	unsafe {
		cp := &char(s.str)
		assert cp.vstring() == 'world'
		assert cp.vstring_with_len(4) == 'worl'
		assert cp.vstring_literal() == 'world'
		assert cp.vstring_literal_with_len(1) == 'w'
		assert cstring_to_vstring(cp) == 'world'
	}
}

fn test_tos_family() {
	s := 'abcdef'
	unsafe {
		assert tos(s.str, 3) == 'abc'
		assert tos(s.str, 0) == ''
		assert tos_clone(s.str) == 'abcdef'
		assert tos2(s.str) == 'abcdef'
		assert tos3(&char(s.str)) == 'abcdef'
		assert tos4(s.str) == 'abcdef'
		assert tos5(&char(s.str)) == 'abcdef'
	}
}
