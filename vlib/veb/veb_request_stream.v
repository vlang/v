module veb

import io
import net
import net.http

fn select_http_request_stream[A](head []u8, user_data voidptr) bool {
	params := unsafe { &RequestParams(user_data) }
	app := unsafe { &A(params.global_app) }
	req := http.parse_request_head_str(head.bytestr()) or { return false }
	return req.version == .v1_1 && app.wants_stream_request_body(&req)
}

fn handle_http_request_stream[A, X](mut conn net.TcpConn, received []u8, user_data voidptr) {
	params := unsafe { &RequestParams(user_data) }
	prefix := io.new_bytes_reader(received)
	mut reader := io.new_buffered_reader(reader: io.multi_reader([io.Reader(prefix), &conn]))
	defer { reader.free() }
	req := http.parse_request_head(mut reader) or {
		write_request_stream_error(mut conn, err)
		return
	}
	mut body := new_request_body_reader(reader, mut conn, req.header, params.max_request_body_size) or {
		write_request_stream_error(mut conn, err)
		return
	}
	mut app := unsafe { &A(params.global_app) }
	mut ctx := handle_request_and_route[A, X](mut app, req, conn.handle, RequestParams{
		...params
		body_stream:       body
		defer_after_timer: true
	})
	body.active = false
	if failure := body.failure {
		write_request_stream_error(mut conn, failure)
		return
	}
	ctx.res.header.set(.connection, 'close')
	write_context_response(mut conn, ctx) or {}
}
