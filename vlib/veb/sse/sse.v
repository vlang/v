module sse

import veb
import net
import net.http
import strings

// This module implements the server side of `Server Sent Events`.
// See https://developer.mozilla.org/en-US/docs/Web/API/Server-sent_events/Using_server-sent_events#event_stream_format
// as well as https://html.spec.whatwg.org/multipage/server-sent-events.html#server-sent-events
// for detailed description of the protocol, and a simple web browser client example.
//
// > Event stream format
// > The event stream is a simple stream of text data which must be encoded using UTF-8.
// > Messages in the event stream are separated by a pair of newline characters.
// > A colon as the first character of a line is in essence a comment, and is ignored.
// > Note: The comment line can be used to prevent connections from timing out;
// > a server can send a comment periodically to keep the connection alive.
// >
// > Each message consists of one or more lines of text listing the fields for that message.
// > Each field is represented by the field name, followed by a colon, followed by the text
// > data for that field's value.

@[params]
pub struct SSEMessage {
pub mut:
	id    string
	event string
	data  string
	retry int
}

@[heap]
pub struct SSEConnection {
pub mut:
	conn &net.TcpConn @[required]
}

// start_connection starts an SSE connection by sending the status 200 with the
// headers and cookies that were set on the response when `ctx.takeover_conn()`
// was first called. Later changes are not sent. Content-Type, Connection and
// Server are replaced, Content-Length and Transfer-Encoding are left out, and
// `Cache-Control: no-cache` is added if the response has no Cache-Control.
pub fn start_connection(mut ctx veb.Context) &SSEConnection {
	if ctx.conn == nil {
		eprintln('[veb.sse] WARNING: SSE requires a direct TCP connection (ctx.conn) which is not available. Use `ctx.takeover_conn()` before starting an SSE connection.')
		return &SSEConnection{
			conn: unsafe { nil }
		}
	}
	// Build and send HTTP response headers directly.
	// SSE responses must NOT include Content-Length since data is streamed.
	mut header := ctx.takeover_header()
	for key in [http.CommonHeader.content_type, .connection, .server, .content_length,
		.transfer_encoding] {
		header.delete(key)
	}
	// These fields are not added to `header`, because it may have no room for them.
	mut sb := strings.new_builder(256)
	sb.write_string('HTTP/1.1 200 OK\r\n')
	sb.write_string('Content-Type: text/event-stream\r\n')
	sb.write_string('Connection: keep-alive\r\n')
	if !header.contains(.cache_control) {
		sb.write_string('Cache-Control: no-cache\r\n')
	}
	sb.write_string('Server: veb\r\n')
	header.render_into_sb(mut sb)
	sb.write_string('\r\n')
	ctx.conn.write(sb) or {}

	return &SSEConnection{
		conn: ctx.conn
	}
}

// encode serializes the message to the SSE wire format. It delegates to the
// shared `http.SSEEvent` encoder, so `veb.sse` frames events exactly like
// every other SSE producer in vlib.
pub fn (m SSEMessage) encode() string {
	return http.SSEEvent{
		id:    m.id
		event: m.event
		data:  m.data
		retry: m.retry
	}.encode()
}

// send_message sends a single message to the http client that listens for SSE.
// It does not close the connection, so you can use it many times in a loop.
pub fn (mut sse SSEConnection) send_message(message SSEMessage) ! {
	if sse.conn == nil {
		return error('SSE connection is not available (no TCP connection)')
	}
	sse.conn.write(message.encode().bytes())!
}

// close sends a 'close' event without a retry interval and closes the TCP connection.
pub fn (mut sse SSEConnection) close() {
	if sse.conn == nil {
		return
	}
	sse.send_message(event: 'close', data: 'Closing the connection') or {}
	sse.conn.close() or {}
}
