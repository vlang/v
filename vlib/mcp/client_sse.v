module mcp

import io
import net
import net.http
import net.ssl
import net.urllib
import strconv
import strings
import sync
import time

// max_listen_body_copy bounds what the response of a listen request keeps of
// its body. An SSE body is parsed as it comes and never needs it; a JSON one,
// such as an error, is far smaller.
const max_listen_body_copy = 1024 * 1024

// listen_ack_timeout bounds how long `Client.listen` waits over HTTP for the
// acknowledgement of its subscription, as the 30 s read timeout of a plain
// request would. The open stream itself has no read timeout.
const listen_ack_timeout = 30 * time.second

// listen_poll_interval bounds each read of a listen stream, so that its reader
// notices `stop` within it, and drops the connection, even while the server
// sends nothing at all.
const listen_poll_interval = 250 * time.millisecond

// max_listen_head bounds the status line and the headers of a listen response.
const max_listen_head = 64 * 1024

// SseParser splits an SSE body into the JSON-RPC messages of its `data`
// fields, chunk by chunk. Comments and other fields are skipped.
struct SseParser {
mut:
	// pending is the start of a line the last chunk did not end.
	pending    string
	data_lines []string
	// after_cr is set when the last chunk ended with CR, whose LF may start
	// the next one.
	after_cr bool
}

// feed parses `chunk` and appends the messages it completes to `messages`.
fn (mut p SseParser) feed(chunk string, mut messages []string) ! {
	mut start := 0
	for i in 0 .. chunk.len {
		c := chunk[i]
		if c == `\n` && p.after_cr {
			// The LF of a CRLF line ending.
			p.after_cr = false
			start = i + 1
			continue
		}
		p.after_cr = false
		if c != `\n` && c != `\r` {
			continue
		}
		if p.pending.len == 0 {
			p.line(chunk[start..i], mut messages)!
		} else {
			line := p.pending + chunk[start..i]
			p.pending = ''
			p.line(line, mut messages)!
		}
		p.after_cr = c == `\r`
		start = i + 1
	}
	if start < chunk.len {
		p.pending += chunk[start..]
	}
}

// finish parses what is left once the body ended.
fn (mut p SseParser) finish(mut messages []string) ! {
	if p.pending.len != 0 {
		line := p.pending
		p.pending = ''
		p.line(line, mut messages)!
	}
	p.line('', mut messages)!
}

fn (mut p SseParser) line(line string, mut messages []string) ! {
	if line.len == 0 {
		if p.data_lines.len != 0 {
			payload := if p.data_lines.len == 1 { p.data_lines[0] } else { p.data_lines.join('\n') }
			p.data_lines.clear()
			append_sse_payload(mut messages, payload)!
		}
		return
	}
	if line.starts_with('data:') {
		mut payload := line[5..]
		if payload.len != 0 && payload[0] == ` ` {
			payload = payload[1..]
		}
		p.data_lines << payload
	}
}

// HttpListenStream reads the response of one HTTP `subscriptions/listen`
// request on a thread of its own, so that the stream stays open while the
// client goes on. Its messages wait in `messages` until the client takes them.
@[heap]
struct HttpListenStream {
mut:
	mutex  &sync.Mutex     = sync.new_mutex()
	signal &sync.Semaphore = sync.new_semaphore()
	// request_id is the raw JSON id of the listen request.
	request_id string
	messages   []string
	ended      bool
	failure    ?IError
	// stopped asks the reader to drop the connection, which it does within
	// `listen_poll_interval`.
	stopped bool
	// The reader thread alone uses the fields below.
	parser SseParser
	// sse is set once the body is known to be an SSE stream, json once it is
	// known to be a JSON body, which is parsed when it is complete.
	sse  bool
	json bool
	// body keeps up to `max_listen_body_copy` bytes of a JSON body.
	body []u8
}

// start_listen_stream sends the listen request `message` and reads its
// response on a new thread.
fn start_listen_stream(url string, header http.Header, message string, request_id string) &HttpListenStream {
	mut stream := &HttpListenStream{
		request_id: request_id
	}
	spawn stream.read(url, header, message)
	return stream
}

// read sends the listen request and hands its messages over until the stream
// ends, or the client stops it.
fn (mut stream HttpListenStream) read(url string, header http.Header, message string) {
	status, response_header := stream.exchange(url, header, message) or {
		if stream.is_stopped() {
			stream.end([], none)
		} else {
			stream.end([], err)
		}
		return
	}
	mut messages := []string{}
	mut failure := ''
	if stream.sse {
		stream.parser.finish(mut messages) or { failure = err.msg() }
	} else {
		response := http.Response{
			status_code: status
			header:      response_header
			body:        stream.body.bytestr()
		}
		messages = parse_http_response_messages(response) or {
			failure = err.msg()
			[]string{}
		}
	}
	if status >= 400 && (status == 401 || status == 403 || messages.len == 0) {
		// As on a plain POST: an authorization failure keeps its challenge
		// rather than being filed as the answer of the listen request.
		stream.end([], HttpStatusError{
			status:           status
			www_authenticate: response_header.get(.www_authenticate) or { '' }
			rpc_error:        first_response_error(messages)
		})
		return
	}
	if failure != '' {
		stream.end(messages, error(failure))
		return
	}
	stream.end(messages, none)
}

// exchange sends the listen request over a connection of its own and feeds
// the body of the response as it comes. The connection is this thread's
// alone: it is closed here once the response ends or the client stops the
// stream, never from another thread.
fn (mut stream HttpListenStream) exchange(url string, header http.Header, message string) !(int, http.Header) {
	target := urllib.parse(url)!
	mut conn := dial_listen_conn(target)!
	defer {
		conn.close() or {}
	}
	conn.write(listen_request_bytes(target, header, message))!
	mut reader := ListenReader{
		conn:   conn
		stream: &stream
		chunk:  []u8{len: 16384}
	}
	status, response_header := reader.head()!
	if status != 204 && status != 304 {
		reader.body(response_header)!
	}
	return status, response_header
}

// ListenConn is the connection of one listen stream, plain TCP or TLS.
interface ListenConn {
mut:
	read(mut buf []u8) !int
	write(buf []u8) !int
	close() !
}

// dial_listen_conn connects to the endpoint of a listen stream. Its reads
// time out after `listen_poll_interval`, and the reader retries them.
fn dial_listen_conn(target urllib.URL) !ListenConn {
	host := target.hostname()
	port := target.port()
	if target.scheme == 'https' {
		mut conn := ssl.new_ssl_conn(validate: true)!
		conn.dial(host, if port == '' { 443 } else { port.int() })!
		conn.set_read_timeout(listen_poll_interval)
		return conn
	}
	host_part := if host.contains(':') { '[${host}]' } else { host }
	mut conn := net.dial_tcp('${host_part}:${if port == '' { '80' } else { port }}')!
	conn.set_read_timeout(listen_poll_interval)
	return conn
}

// listen_request_bytes builds the HTTP/1.1 POST of a listen request. The
// connection serves this request alone.
fn listen_request_bytes(target urllib.URL, header http.Header, message string) []u8 {
	path := target.request_uri()
	mut sb := strings.new_builder(512 + message.len)
	sb.write_string('POST ')
	sb.write_string(if path == '' { '/' } else { path })
	sb.write_string(' HTTP/1.1\r\nHost: ')
	sb.write_string(target.host)
	sb.write_string('\r\n')
	header.render_into_sb(mut sb, version: .v1_1)
	sb.write_string('Content-Length: ${message.len}\r\nConnection: close\r\n\r\n')
	sb.write_string(message)
	return sb
}

// ListenReader reads the response of a listen request. Every read is bounded
// by `listen_poll_interval` and retried until the client stops the stream.
struct ListenReader {
mut:
	conn   ListenConn
	stream &HttpListenStream
	// buf holds what was read but not consumed yet, from `pos` on.
	buf   []u8
	pos   int
	chunk []u8
}

// fill reads more bytes into `buf`. It returns false at the end of the
// response, and fails once the client stopped the stream.
fn (mut r ListenReader) fill() !bool {
	for {
		if r.stream.is_stopped() {
			return error('mcp.Client: listen stream closed')
		}
		n := r.conn.read(mut r.chunk) or {
			if err.code() == net.err_timed_out_code {
				continue
			}
			if err is io.Eof {
				return false
			}
			return err
		}
		if n <= 0 {
			return false
		}
		if r.pos == r.buf.len {
			r.buf.clear()
			r.pos = 0
		} else if r.pos > 0 {
			r.buf.delete_many(0, r.pos)
			r.pos = 0
		}
		r.buf << r.chunk[..n]
		return true
	}
	return false
}

// line reads one CRLF or LF terminated line, without its terminator.
fn (mut r ListenReader) line(limit int) !string {
	mut scanned := r.pos
	for {
		for i in scanned .. r.buf.len {
			if r.buf[i] == `\n` {
				start := r.pos
				end := if i > start && r.buf[i - 1] == `\r` { i - 1 } else { i }
				r.pos = i + 1
				return r.buf[start..end].bytestr()
			}
		}
		if r.buf.len - r.pos > limit {
			return error('mcp.http: a line of the listen response is too long')
		}
		scanned = r.buf.len - r.pos
		if !r.fill()! {
			return error('mcp.http: the listen response ended early')
		}
		// `fill` moved the unread bytes to the start of `buf`.
		scanned += r.pos
	}
	return ''
}

// feed_some feeds up to `max` bytes of the body to the stream, all that is
// buffered when `max` is negative. It returns how many, 0 at the end of the
// response.
fn (mut r ListenReader) feed_some(max i64) !int {
	if r.pos == r.buf.len && !r.fill()! {
		return 0
	}
	available := r.buf.len - r.pos
	n := if max >= 0 && i64(available) > max { int(max) } else { available }
	start := r.pos
	r.pos += n
	r.stream.feed(r.buf[start..start + n])!
	return n
}

// head reads the status line and the headers of the response, past any
// interim 1xx response.
fn (mut r ListenReader) head() !(int, http.Header) {
	for {
		status_line := r.line(max_listen_head)!
		fields := status_line.split_nth(' ', 3)
		if fields.len < 2 || !fields[0].starts_with('HTTP/') {
			return error('mcp.http: malformed status line in the listen response')
		}
		status := fields[1].int()
		mut header := http.new_header()
		mut size := status_line.len
		for {
			line := r.line(max_listen_head)!
			if line.len == 0 {
				break
			}
			size += line.len
			colon := line.index_u8(`:`)
			if colon <= 0 || size > max_listen_head {
				return error('mcp.http: malformed headers in the listen response')
			}
			header.add_custom(line[..colon].trim_space(), line[colon + 1..].trim_space())!
		}
		if status >= 100 && status < 200 {
			continue
		}
		return status, header
	}
	return error('mcp.http: no listen response')
}

// body feeds the body of the response to the stream, chunk by chunk.
fn (mut r ListenReader) body(header http.Header) ! {
	encoding := header.get(.transfer_encoding) or { '' }
	if encoding.to_lower().contains('chunked') {
		for {
			size_line := r.line(4096)!
			size := strconv.parse_uint(size_line.all_before(';').trim_space(), 16, 63) or {
				return error('mcp.http: malformed chunk size in the listen response')
			}
			if size == 0 {
				// Skip the trailers.
				for r.line(max_listen_head)!.len != 0 {
				}
				return
			}
			r.feed_exactly(i64(size))!
			if r.line(16)!.len != 0 {
				return error('mcp.http: malformed chunk in the listen response')
			}
		}
	}
	if length := header.get(.content_length) {
		r.feed_exactly(strconv.parse_int(length.trim_space(), 10, 64) or {
			return error('mcp.http: malformed Content-Length in the listen response')
		})!
		return
	}
	for r.feed_some(-1)! != 0 {
	}
}

// feed_exactly feeds the next `size` bytes of the body to the stream.
fn (mut r ListenReader) feed_exactly(size i64) ! {
	mut remaining := size
	for remaining > 0 {
		n := r.feed_some(remaining)!
		if n == 0 {
			return error('mcp.http: the listen response ended early')
		}
		remaining -= n
	}
}

// feed parses a chunk of the response body, unless the client stopped the
// stream: the error then drops the connection.
fn (mut stream HttpListenStream) feed(chunk []u8) ! {
	if stream.is_stopped() {
		return error('mcp.Client: listen stream closed')
	}
	if stream.json {
		stream.keep_body(chunk)
		return
	}
	if !stream.sse {
		text := chunk.bytestr().trim_space()
		if text.len == 0 {
			return
		}
		// An SSE body never starts with a JSON value.
		if is_json_payload(text) {
			stream.json = true
			stream.keep_body(chunk)
			return
		}
		stream.sse = true
	}
	mut messages := []string{}
	stream.parser.feed(chunk.bytestr(), mut messages)!
	if messages.len != 0 {
		stream.mutex.lock()
		stream.messages << messages
		stream.mutex.unlock()
		stream.signal.post()
	}
}

// keep_body keeps a chunk of a JSON body, up to `max_listen_body_copy` bytes.
fn (mut stream HttpListenStream) keep_body(chunk []u8) {
	room := max_listen_body_copy - stream.body.len
	if room > 0 {
		stream.body << if chunk.len > room { chunk[..room] } else { chunk }
	}
}

// end hands the last messages over and marks the stream ended.
fn (mut stream HttpListenStream) end(messages []string, failure ?IError) {
	stream.mutex.lock()
	stream.messages << messages
	stream.failure = failure
	stream.ended = true
	stream.mutex.unlock()
	stream.signal.post()
}

// next waits for the next message of the stream. It fails once the stream
// ended with none left, or once `deadline` passed, even while messages keep
// coming: the stream is then given up and stopped.
fn (mut stream HttpListenStream) next(deadline time.Time) !string {
	for {
		stream.mutex.lock()
		if stream.messages.len != 0 && time.now() < deadline {
			message := stream.messages[0]
			stream.messages.delete(0)
			stream.mutex.unlock()
			return message
		}
		if stream.ended {
			failure := stream.failure
			stream.mutex.unlock()
			if cause := failure {
				return cause
			}
			return error('mcp.http: the listen stream ended')
		}
		stream.mutex.unlock()
		remaining := deadline - time.now()
		if remaining <= 0 || !stream.signal.timed_wait(remaining) {
			stream.give_up()
			return error('mcp.http: the server did not acknowledge the subscription in time')
		}
	}
	return error('mcp.http: the listen stream ended')
}

// give_up ends a stream whose acknowledgement never came. Its reader drops the
// connection within `listen_poll_interval`; `take_listen_messages` forgets it.
fn (mut stream HttpListenStream) give_up() {
	stream.mutex.lock()
	stream.stopped = true
	stream.ended = true
	stream.mutex.unlock()
}

// take returns the messages received so far, and whether the stream ended.
fn (mut stream HttpListenStream) take() ([]string, bool) {
	stream.mutex.lock()
	defer {
		stream.mutex.unlock()
	}
	messages := stream.messages
	stream.messages = []string{}
	return messages, stream.ended
}

// stop asks the reader to drop the connection, which it does within
// `listen_poll_interval`.
fn (mut stream HttpListenStream) stop() {
	stream.mutex.lock()
	stream.stopped = true
	stream.mutex.unlock()
}

fn (mut stream HttpListenStream) is_stopped() bool {
	stream.mutex.lock()
	defer {
		stream.mutex.unlock()
	}
	return stream.stopped
}
