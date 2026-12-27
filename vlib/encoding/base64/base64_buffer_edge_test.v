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

fn test_encode_into_writes_encoded_bytes() {
	src := 'V in base 64'.bytes()
	mut buffer := []u8{len: 16, init: 0}
	n := base64.encode_into(src, mut buffer)!
	assert n == 'ViBpbiBiYXNlIDY0'.len
	assert buffer[..n].bytestr() == 'ViBpbiBiYXNlIDY0'
	assert buffer[n..].all(it == 0)

	mut empty := []u8{}
	assert base64.encode_into([]u8{}, mut empty)! == 0
}

fn test_encode_into_rejects_small_buffer() {
	src := 'abcdef'.bytes()
	mut buffer := []u8{len: 7}
	if _ := base64.encode_into(src, mut buffer) {
		assert false, 'undersized buffer must fail'
	} else {
		assert err.msg().contains('buffer too small')
	}
}

fn test_decode_into_wrappers() {
	encoded := 'ViBpbiBiYXNlIDY0'
	mut buffer := []u8{len: 12}
	n := base64.decode_into(encoded, mut buffer)!
	assert n == 12
	assert buffer[..n].bytestr() == 'V in base 64'

	mut bytes := []u8{len: 12}
	m := base64.decode_bytes_into(encoded.bytes(), mut bytes)!
	assert m == 12
	assert bytes[..m].bytestr() == 'V in base 64'

	mut empty := []u8{}
	assert base64.decode_into('', mut empty)! == 0
	assert base64.decode_bytes_into([]u8{}, mut empty)! == 0
}

fn test_decode_into_rejects_small_buffer_and_invalid_length() {
	mut buffer := []u8{len: 2}
	if _ := base64.decode_into('Zm9v', mut buffer) {
		assert false, 'undersized buffer must fail'
	} else {
		assert err.msg().contains('buffer too small')
	}
	if _ := base64.decode_bytes_into('Zm9v'.bytes(), mut buffer) {
		assert false, 'undersized buffer must fail'
	} else {
		assert err.msg().contains('buffer too small')
	}
	partial := 'Zm9vYQ=='.bytes()[..6]
	if _ := base64.decode_bytes_into(partial, mut buffer) {
		assert false, 'input length not a multiple of 4 must fail'
	} else {
		assert err.msg().contains('multiple of 4')
	}
	if _ := base64.decode_into('Zm9vYQ', mut buffer) {
		assert false, 'input length not a multiple of 4 must fail'
	} else {
		assert err.msg().contains('multiple of 4')
	}
	// Inputs shorter than one 4-byte group decode to nothing without writing.
	assert base64.decode_into('Zm8', mut buffer)! == 0
	assert base64.decode_bytes_into('Zm8'.bytes(), mut buffer)! == 0
}
