module http

import io
import strings

struct ClOverflowFixture {
	parts []string
mut:
	index int
}

fn cl_overflow_fixture_cb(con voidptr, buf &u8, bufsize int) !int {
	mut fixture := unsafe { &ClOverflowFixture(con) }
	if fixture.index >= fixture.parts.len {
		return io.Eof{}
	}
	part := fixture.parts[fixture.index]
	fixture.index++
	assert part.len <= bufsize
	mut out := unsafe { buf.vbytes(bufsize) }
	return copy(mut out, part)
}

// RFC 9112 §8.6: Content-Length must be a decimal integer that fits in the
// implementation's range. string.u64() silently returns 0 on overflow, which
// would let a response with an overflowing Content-Length be treated as an
// empty, completely framed response and leave its real body unread on a
// pooled keep-alive connection (response desynchronization).
fn test_receive_all_data_rejects_overflowing_content_length() {
	for cl in ['18446744073709551616', '99999999999999999999999999999999'] {
		mut fixture := ClOverflowFixture{
			parts: [
				'HTTP/1.1 200 OK\r\nContent-Length: ${cl}\r\n\r\n',
				'hello',
			]
		}
		mut req := Request{}
		mut content := strings.new_builder(64)
		info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
			cl_overflow_fixture_cb) or {
			assert err.msg().to_lower().contains('content-length'), 'unexpected error: ${err}'
			continue
		}
		assert !info.reusable, 'overflowing Content-Length ${cl} must not mark the connection reusable'
	}
}

fn test_receive_all_data_does_not_reuse_connection_with_incomplete_body() {
	// Exactly u64 max is syntactically in range, but the body is never complete
	// here: the connection must not be pooled.
	mut fixture := ClOverflowFixture{
		parts: [
			'HTTP/1.1 200 OK\r\nContent-Length: 18446744073709551615\r\n\r\n',
			'hello',
		]
	}
	mut req := Request{}
	mut content := strings.new_builder(64)
	info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
		cl_overflow_fixture_cb) or {
		// Rejecting an unsatisfiable body length is also safe.
		return
	}
	assert !info.reusable
}

fn test_receive_all_data_unconsumed_body_is_not_reusable() {
	mut fixture := ClOverflowFixture{
		parts: [
			'HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n',
			'hello',
		]
	}
	mut req := Request{
		stop_receiving_limit: 42
	}
	mut content := strings.new_builder(64)
	info := req.receive_all_data_from_cb_in_builder(mut content, voidptr(&fixture),
		cl_overflow_fixture_cb)!
	assert info.has_truncated_body
	assert !info.reusable, 'a connection with an unread body must not be reusable'
}
