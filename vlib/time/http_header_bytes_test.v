import time

fn test_write_http_header_bytes() {
	t := time.unix(784111777) // Sun, 06 Nov 1994 08:49:37 GMT
	mut dst := []u8{len: time.http_date_len}
	t.write_http_header_bytes(dst)!
	assert dst.bytestr() == 'Sun, 06 Nov 1994 08:49:37 GMT'
	assert t.http_header_string() == dst.bytestr()

	mut short := []u8{len: time.http_date_len - 1}
	t.write_http_header_bytes(short) or {
		assert err.msg().contains('dst.len must be >= 29')
		return
	}
	assert false
}

fn test_update_http_header_bytes() {
	last_unix := i64(784111777) // Sun, 06 Nov 1994 08:49:37 GMT
	mut dst := []u8{len: time.http_date_len}
	time.unix(last_unix).write_http_header_bytes(dst)!

	time.update_http_header_bytes(dst, last_unix, last_unix + 5)!
	assert dst.bytestr() == 'Sun, 06 Nov 1994 08:49:42 GMT'

	// Same timestamp is a no-op.
	time.update_http_header_bytes(dst, last_unix + 5, last_unix + 5)!
	assert dst.bytestr() == 'Sun, 06 Nov 1994 08:49:42 GMT'

	// A day rollover falls back to a full write_http_header.
	time.update_http_header_bytes(dst, last_unix, last_unix + 86400)!
	assert dst.bytestr() == 'Mon, 07 Nov 1994 08:49:37 GMT'

	mut short := []u8{len: 5}
	time.update_http_header_bytes(short, last_unix, last_unix + 1) or {
		assert err.msg().contains('dst.len must be >= 29')
		return
	}
	assert false
}
