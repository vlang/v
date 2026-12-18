import encoding.base64

// encode_in_buffer returns before touching the buffer when there is no data,
// and decode_in_buffer does the same for input shorter than one group.
fn test_buffer_functions_return_zero_before_touching_the_buffer() {
	mut buffer := unsafe { malloc(8) }
	defer {
		unsafe { free(buffer) }
	}
	assert base64.encode_in_buffer([]u8{}, buffer) == 0
	short := 'abc'
	assert base64.decode_in_buffer(short, buffer) == 0
	empty := ''
	assert base64.decode_in_buffer(empty, buffer) == 0
}
