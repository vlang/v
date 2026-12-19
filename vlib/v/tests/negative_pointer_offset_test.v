fn test_unsafe_negative_literal_pointer_offset() {
	mut values := [3, 5, 7]!
	// Both offsets stay inside values.
	unsafe {
		p := &values[1]
		assert p[-1] == 3
		offset := -1
		assert p[offset] == p[-1]
		p[-1] = 4
	}
	assert values[0] == 4
}
