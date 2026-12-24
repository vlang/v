// chunked_body_decoding_test.v - the fasthttp backend's chunked body decoder.
//
// echo_chunked_body_test.v (in tests/) covers a valid upload end to end, and
// veb_fasthttp_test.v only feeds one malformed chunk size. The error branches
// below are the ones a client controls, so each is pinned here.
module veb

fn test_decode_chunked_body_decodes_chunks_with_extension_and_trailers() {
	// A chunk extension after `;` is ignored, and the terminal chunk's
	// trailers are skipped up to the empty line.
	data := '4;ext=1\r\nWiki\r\n5\r\npedia\r\n0\r\nX-Trailer: v\r\n\r\n'
	assert decode_chunked_body(data)! == 'Wikipedia'
}

fn test_decode_chunked_body_accepts_uppercase_hex_and_empty_data() {
	assert decode_chunked_body('A\r\n0123456789\r\n0\r\n\r\n')! == '0123456789'
	assert decode_chunked_body('')! == ''
}

fn test_decode_chunked_body_rejects_a_missing_size_line_end() {
	if _ := decode_chunked_body('4') {
		assert false, 'a size line without CRLF must be rejected'
	}
}

fn test_decode_chunked_body_rejects_an_empty_size_line() {
	if _ := decode_chunked_body('\r\nab\r\n') {
		assert false, 'an empty chunk size must be rejected'
	}
}

fn test_decode_chunked_body_rejects_a_non_hex_size() {
	if _ := decode_chunked_body('zz\r\nab\r\n') {
		assert false, 'a non-hex chunk size must be rejected'
	}
}

fn test_decode_chunked_body_rejects_truncated_chunk_data() {
	if _ := decode_chunked_body('5\r\nabc') {
		assert false, 'a chunk shorter than its declared size must be rejected'
	}
}
