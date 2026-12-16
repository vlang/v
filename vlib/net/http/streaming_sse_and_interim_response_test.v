import net
import net.http
import time
import strings

struct StreamingHandler {
	first_sent chan bool = chan bool{cap: 1}
	resume     chan bool = chan bool{cap: 1}
}

fn (h StreamingHandler) handle(req http.Request) http.Response {
	if req.url == '/plain' {
		return http.Response{
			body:        'plain'
			status_code: 200
		}
	}
	if req.url.starts_with('/status/') {
		return http.Response{
			status_code: req.url.all_after_last('/').int()
			stream:      fn (mut writer http.StreamWriter) ! {
				writer.write_string('hello')!
			}
		}
	}
	mut header := http.new_header(key: .content_type, value: 'text/event-stream')
	return http.Response{
		status_code: 200
		header:      header
		stream:      fn [h] (mut writer http.StreamWriter) ! {
			writer.write_event(http.SSEEvent{ event: 'first', data: 'one' })!
			// Keep the stream open until the other connection has been answered.
			h.first_sent <- true
			select {
				_ := <-h.resume {
				}
				2 * time.second {
					return error('stream was not released')
				}
			}
			writer.write_event(http.SSEEvent{ event: 'second', data: 'two\nlines' })!
		}
	}
}

const answer_limit = time.second

fn read_all(mut conn net.TcpConn) string {
	mut all := []u8{}
	mut buffer := []u8{len: 1024}
	for {
		n := conn.read(mut buffer) or { break }
		if n <= 0 {
			break
		}
		all << buffer[..n]
	}
	return all.bytestr()
}

fn start_server(handler StreamingHandler) !(&http.Server, thread, string) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	address := listener.addr()!.str()
	ready := chan bool{cap: 1}
	mut server := &http.Server{
		addr:                 address
		listener:             listener
		handler:              handler
		worker_num:           2
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
		on_running:           fn [ready] (mut server http.Server) {
			ready <- true
		}
	}
	serving := spawn server.listen_and_serve()
	select {
		_ := <-ready {
		}
		5 * time.second {
			server.close()
			return error('streaming test server did not start')
		}
	}
	return server, serving, address
}

fn request(address string, raw string) !string {
	mut conn := net.dial_tcp(address)!
	defer {
		conn.close() or {}
	}
	conn.set_read_timeout(5 * time.second)
	conn.write_string(raw)!
	return read_all(mut conn)
}

fn test_a_handler_streams_its_body_on_its_connection() {
	handler := StreamingHandler{}
	mut server, serving, address := start_server(handler)!
	defer {
		server.close()
		serving.wait()
	}
	mut conn := net.dial_tcp(address)!
	defer { conn.close() or {} }
	conn.set_read_timeout(5 * time.second)
	conn.write_string('GET /events HTTP/1.1\r\nHost: test\r\n\r\n')!
	select {
		_ := <-handler.first_sent {
		}
		5 * time.second {
			assert false, 'stream did not send its first event'
			return
		}
	}
	started := time.new_stopwatch()
	plain := http.get('http://${address}/plain')!
	assert plain.body == 'plain'
	assert started.elapsed() < answer_limit, 'another connection was answered while the stream was open'
	handler.resume <- true
	text := read_all(mut conn)
	head := text.all_before('\r\n\r\n').to_lower()
	body := text.all_after('\r\n\r\n')
	assert head.starts_with('http/1.1 200 ok')
	assert head.contains('content-type: text/event-stream')
	assert head.contains('connection: close')
	assert !head.contains('content-length')
	assert body == 'event: first\ndata: one\n\nevent: second\ndata: two\ndata: lines\n\n'
}

fn test_a_response_without_a_body_is_its_head_alone() {
	mut server, serving, address := start_server(StreamingHandler{})!
	defer {
		server.close()
		serving.wait()
	}
	started := time.new_stopwatch()
	head_text := request(address, 'HEAD /events HTTP/1.1\r\nHost: test\r\n\r\n')!
	assert started.elapsed() < answer_limit, 'HEAD started the stream'
	head := head_text.all_before('\r\n\r\n').to_lower()
	assert head.starts_with('http/1.1 200 ok')
	assert head.contains('content-type: text/event-stream')
	assert head.contains('connection: close')
	assert !head.contains('content-length')
	assert head_text.all_after('\r\n\r\n') == ''

	// 100 and 199 cover the whole informational class, not only 101 to 103.
	for code in [100, 199, 204, 304] {
		text := request(address, 'GET /status/${code} HTTP/1.1\r\nHost: test\r\n\r\n')!
		status_head := text.all_before('\r\n\r\n').to_lower()
		assert status_head.starts_with('http/1.1 ${code}'), 'status ${code}'
		assert !status_head.contains('content-length'), 'status ${code}'
		assert text.all_after('\r\n\r\n') == '', 'status ${code} sent a body'
	}
}

// A server may send interim (1xx) responses, such as `100 Continue` or
// `103 Early Hints`, before the final response to a request (RFC 9110 §15.2).
// The HTTP/1.1 client skips them and returns the final response. `101
// Switching Protocols` ends HTTP/1.1 on the connection, so it is final.

const final_response = 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 5\r\nConnection: close\r\n\r\nhello'

// TCP can coalesce writes. request_receive_test.v covers exact read boundaries.
fn serve_once(mut listener net.TcpListener, parts []string) {
	defer { listener.close() or {} }
	mut conn := listener.accept() or { return }
	defer {
		conn.close() or {}
	}
	mut buf := []u8{len: 4096}
	for {
		n := conn.read(mut buf) or { return }
		if n <= 0 {
			return
		}
		if buf[..n].bytestr().contains('\r\n\r\n') {
			break
		}
	}
	for part in parts {
		conn.write_string(part) or { return }
	}
}

fn get_from(parts []string) !http.Response {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	spawn serve_once(mut listener, parts)
	return http.get('http://127.0.0.1:${port}/')
}

fn test_early_hints_are_skipped_for_the_final_response() {
	resp := get_from(['HTTP/1.1 103 Early Hints\r\nLink: </style.css>; rel=preload\r\n\r\n' +
		final_response])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
	assert resp.header.get_custom('Link') or { '' } == '', 'the interim headers leaked into the final response'
}

fn test_continue_is_skipped_for_the_final_response() {
	resp := get_from(['HTTP/1.1 100 Continue\r\n\r\n' + final_response])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
}

fn test_several_interim_responses_are_skipped() {
	resp := get_from(['HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 102 Processing\r\n\r\n',
		'HTTP/1.1 103 Early Hints\r\nLink: </a.js>; rel=preload\r\n\r\n' + final_response])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
}

fn test_an_interim_response_split_across_writes_is_skipped() {
	// The interim head ends mid-write, and the final status line is split.
	resp := get_from(['HTTP/1.1 103 Early', ' Hints\r\n\r\nHTT', final_response[3..]])!
	assert resp.status_code == 200
	assert resp.body == 'hello'
}

fn test_switching_protocols_is_the_final_response() {
	resp := get_from(['HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n\r\n'])!
	assert resp.status_code == 101
	assert resp.body == ''
}

// Pure unit tests for the shared `http.SSEEvent` encoder. No network involved.
fn test_sse_event_single_line_data() {
	e := http.SSEEvent{
		data: 'ping'
	}
	assert e.encode() == 'data: ping\n\n'
}

fn test_sse_event_all_fields_single_line() {
	e := http.SSEEvent{
		id:    '1'
		event: 'update'
		data:  'payload'
		retry: 3000
	}
	assert e.encode() == 'id: 1\nevent: update\ndata: payload\nretry: 3000\n\n'
}

fn test_sse_event_multiline_data_splits_per_line() {
	e := http.SSEEvent{
		data: 'line1\nline2\nline3'
	}
	assert e.encode() == 'data: line1\ndata: line2\ndata: line3\n\n'
}

fn test_sse_event_crlf_and_cr_are_normalized() {
	e := http.SSEEvent{
		data: 'a\r\nb\rc'
	}
	assert e.encode() == 'data: a\ndata: b\ndata: c\n\n'
}

fn test_sse_event_empty_message_is_blank_line() {
	e := http.SSEEvent{}
	assert e.encode() == '\n'
}

fn test_sse_event_id_and_event_newlines_are_stripped() {
	e := http.SSEEvent{
		id:    'a\nb'
		event: 'x\ry'
		data:  'ok'
	}
	assert e.encode() == 'id: ab\nevent: xy\ndata: ok\n\n'
}

fn test_sse_event_encode_into_reuses_one_buffer() {
	mut sb := strings.new_builder(128)
	http.SSEEvent{
		data: 'a'
	}.encode_into(mut sb)
	http.SSEEvent{
		event: 'change'
		data:  'css'
	}.encode_into(mut sb)
	assert sb.str() == 'data: a\n\nevent: change\ndata: css\n\n'
}
