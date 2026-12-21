module mcp

import net.http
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
	failure    string
	// stopped asks the reader to drop the connection at the next chunk.
	stopped bool
	// The reader thread alone uses the fields below.
	parser SseParser
	// sse is set once the body is known to be an SSE stream, json once it is
	// known to be a JSON body, which is parsed when it is complete.
	sse  bool
	json bool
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
	reader := &stream
	response := http.fetch(
		method:                   .post
		url:                      url
		data:                     message
		header:                   header
		read_timeout:             i64(time.infinite)
		max_retries:              0
		disable_connection_reuse: true
		stop_copying_limit:       max_listen_body_copy
		on_progress_body:         fn [reader] (_ &http.Request, chunk []u8, _ u64, _ u64, _ int) ! {
			mut listen_stream := unsafe { reader }
			listen_stream.feed(chunk)!
		}
	) or {
		stream.end([], if stream.is_stopped() { '' } else { err.msg() })
		return
	}
	mut messages := []string{}
	if stream.sse {
		stream.parser.finish(mut messages) or {
			stream.end(messages, err.msg())
			return
		}
	} else {
		messages = parse_http_response_messages(response) or {
			stream.end([], err.msg())
			return
		}
	}
	if messages.len == 0 && !stream.sse && response.status_code >= 400 {
		stream.end([], 'mcp.http: server returned HTTP ${response.status_code} without an MCP payload')
		return
	}
	stream.end(messages, '')
}

// feed parses a chunk of the response body, unless the client stopped the
// stream: the error then drops the connection.
fn (mut stream HttpListenStream) feed(chunk []u8) ! {
	if stream.is_stopped() {
		return error('mcp.Client: listen stream closed')
	}
	if stream.json {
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

// end hands the last messages over and marks the stream ended.
fn (mut stream HttpListenStream) end(messages []string, failure string) {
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
			if failure != '' {
				return error(failure)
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
// connection at the next chunk; `take_listen_messages` forgets it.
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

// stop asks the reader to drop the connection.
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
