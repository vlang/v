// Coverage for the guard branches of `veb.sse`, which `sse_test.v` cannot reach:
// it drives a real TCP server, so it always has a connection. Everything here
// runs against a bare `veb.Context` with `conn == nil`, so nothing writes to a
// socket and nothing needs a listener.
//
// Note: `start_connection` prints a warning to stderr on this path, so the test
// log will contain one line of expected noise per call.
import veb
import veb.sse

struct SseNilContext {
	veb.Context
}

fn sse_nil_conn(mut ctx SseNilContext) &sse.SSEConnection {
	return sse.start_connection(mut ctx.Context)
}

@[unsafe]
fn test_start_connection_without_a_tcp_conn_reports_nil() {
	mut ctx := SseNilContext{}
	mut conn := sse_nil_conn(mut ctx)
	assert unsafe { conn.conn } == unsafe { nil }
}

fn test_send_message_without_a_tcp_conn_is_an_error() {
	mut ctx := SseNilContext{}
	mut conn := sse_nil_conn(mut ctx)
	// Every field arrangement reaches the same nil check first.
	conn.send_message() or {
		assert err.msg() == 'SSE connection is not available (no TCP connection)'
		return
	}
	assert false, 'send_message should have failed without a connection'
}

fn test_send_message_with_fields_but_no_tcp_conn_is_an_error() {
	mut ctx := SseNilContext{}
	mut conn := sse_nil_conn(mut ctx)
	conn.send_message(id: '1', event: 'update', data: 'payload', retry: 3000) or {
		assert err.msg() == 'SSE connection is not available (no TCP connection)'
		return
	}
	assert false, 'send_message should have failed without a connection'
}

@[unsafe]
fn test_close_without_a_tcp_conn_is_a_no_op() {
	mut ctx := SseNilContext{}
	mut conn := sse_nil_conn(mut ctx)
	// close() swallows its own errors, so this must simply return.
	conn.close()
	assert unsafe { conn.conn } == unsafe { nil }
}

fn test_close_then_send_message_is_still_the_same_error() {
	mut ctx := SseNilContext{}
	mut conn := sse_nil_conn(mut ctx)
	conn.close()
	conn.send_message(data: 'after-close') or {
		assert err.msg() == 'SSE connection is not available (no TCP connection)'
		return
	}
	assert false, 'send_message should have failed without a connection'
}

fn test_sse_message_defaults_are_all_empty() {
	// The handler only emits a field when it is non-zero, so a zero message
	// serialises to just the terminating blank line.
	m := sse.SSEMessage{}
	assert m.id == ''
	assert m.event == ''
	assert m.data == ''
	assert m.retry == 0
}

fn test_encode_single_line_is_unchanged() {
	m := sse.SSEMessage{
		data: 'ping'
	}
	assert m.encode() == 'data: ping\n\n'
}

fn test_encode_all_fields_single_line() {
	m := sse.SSEMessage{
		id:    '1'
		event: 'update'
		data:  'payload'
		retry: 3000
	}
	assert m.encode() == 'id: 1\nevent: update\ndata: payload\nretry: 3000\n\n'
}

fn test_encode_multiline_data_splits_per_line() {
	m := sse.SSEMessage{
		data: 'line1\nline2\nline3'
	}
	assert m.encode() == 'data: line1\ndata: line2\ndata: line3\n\n'
}

fn test_encode_crlf_and_cr_are_normalized() {
	m := sse.SSEMessage{
		data: 'a\r\nb\rc'
	}
	assert m.encode() == 'data: a\ndata: b\ndata: c\n\n'
}

fn test_encode_empty_message_is_blank_line() {
	m := sse.SSEMessage{}
	assert m.encode() == '\n'
}

fn test_encode_id_and_event_newlines_are_stripped() {
	m := sse.SSEMessage{
		id:    'a\nb'
		event: 'x\ry'
		data:  'ok'
	}
	assert m.encode() == 'id: ab\nevent: xy\ndata: ok\n\n'
}
