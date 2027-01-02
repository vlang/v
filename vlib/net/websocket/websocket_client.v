// websocket module implements websocket client and a websocket server
// attribution: @thecoderr the author of original websocket client
@[manualfree]
module websocket

import net
import net.conv
import net.http
import net.ssl
import net.urllib
import time
import log

const empty_bytearr = []u8{}

pub struct ClientState {
mut:
	transport_closed bool
	listener_active  bool
	close_event_sent bool
	close_code       int
	close_reason     string
pub mut:
	state State = .closed // current state of connection
}

struct WriteLock {
	reserved bool
}

// ServerTransport owns the stream for a server-side WebSocket upgrade.
pub interface ServerTransport {
mut:
	read(mut buf []u8) !int
	write(buf []u8) !int
	close() !
}

// Client represents websocket client
pub struct Client {
	is_server bool
mut:
	transport         ?ServerTransport
	read_buffer       [8192]u8
	read_start        int
	read_end          int
	ssl_conn          &ssl.SSLConn = unsafe { nil } // secure connection used when wss is used
	ssl_config        ssl.SSLConnectConfig // TLS policy retained across reconnects
	proxy_url         string
	flags             []Flag     // flags used in handshake
	fragments         []Fragment // current fragments
	max_message_bytes int = default_max_message_bytes
	message_callbacks []MessageEventHandler // all callbacks on_message
	error_callbacks   []ErrorEventHandler   // all callbacks on_error
	open_callbacks    []OpenEventHandler    // all callbacks on_open
	close_callbacks   []CloseEventHandler   // all callbacks on_close
	write_lock        shared WriteLock
	close_lock        shared WriteLock
pub:
	is_ssl        bool   // true if secure socket is used
	uri           Uri    // uri of current connection
	id            string // unique id of client
	read_timeout  i64
	write_timeout i64
pub mut:
	header            http.Header // headers that will be passed when connecting
	conn              &net.TcpConn = unsafe { nil } // underlying TCP socket connection
	nonce_size        int          = 16           // size of nounce used for masking
	panic_on_callback bool               // set to true of callbacks can panic
	client_state      shared ClientState // current state of connection
	// logger used to log messages
	logger        &log.Logger = default_logger
	resource_name string // name of current resource
	last_pong_ut  i64    // last time in unix time we got a pong message
}

// Flag represents different types of headers in websocket handshake
enum Flag {
	has_accept // Webs
	has_connection
	has_upgrade
}

// State represents the state of the websocket connection.
pub enum State {
	connecting = 0
	open
	closing
	closed
}

// Message represents a whole message combined from 1 to n frames
pub struct Message {
pub:
	opcode  OPCode // websocket frame type of this message
	payload []u8   // payload of the message
}

// OPCode represents the supported websocket frame types
pub enum OPCode {
	continuation = 0x00
	text_frame   = 0x01
	binary_frame = 0x02
	close        = 0x08
	ping         = 0x09
	pong         = 0x0A
}

@[params]
pub struct ClientOpt {
pub:
	read_timeout  i64         = net.infinite_timeout
	write_timeout i64         = 30 * time.second
	logger        &log.Logger = default_logger
	// Maximum incoming message size in bytes, including all fragments.
	max_message_bytes int = default_max_message_bytes
	proxy_url         string // optional proxy URL used to open the websocket TCP tunnel
	// verify is the path to a PEM file containing trusted CA certificates for
	// wss:// connections. When empty, the platform's default trust store is used.
	verify string
	// insecure_skip_verify disables TLS certificate verification for wss://.
	// INSECURE: only use for tests or controlled environments where the peer
	// cannot be authenticated against a trusted CA.
	insecure_skip_verify bool
}

fn (opt ClientOpt) ssl_connect_config() ssl.SSLConnectConfig {
	return ssl.SSLConnectConfig{
		verify:   opt.verify
		validate: !opt.insecure_skip_verify
	}
}

// new_client creates a client and selects TLS for the case-insensitive wss scheme.
pub fn new_client(address string, opt ClientOpt) !&Client {
	uri := parse_uri(address)!
	is_ssl := uri.scheme == 'wss' || uri.scheme == 'WSS'
	ssl_config := opt.ssl_connect_config()
	return &Client{
		conn:              unsafe { nil }
		is_server:         false
		max_message_bytes: opt.max_message_bytes
		ssl_config:        ssl_config
		ssl_conn:          if is_ssl { ssl.new_ssl_conn(ssl_config)! } else { nil }
		is_ssl:            is_ssl
		logger:            opt.logger
		uri:               uri
		proxy_url:         opt.proxy_url
		client_state:      ClientState{
			state: .closed
		}
		id:                new_uuid_v4()!
		header:            http.new_header()
		read_timeout:      opt.read_timeout
		write_timeout:     opt.write_timeout
	}
}

fn (mut ws Client) begin_connect() {
	// A previous attempt may have left a closed TCP handle. Only the new
	// socket belongs to this attempt, and dialing may fail before assignment.
	ws.conn = unsafe { nil }
	ws.read_start = 0
	ws.read_end = 0
	ws.set_state(.connecting)
}

// connect connects to a remote WebSocket server. A failed attempt can be retried.
pub fn (mut ws Client) connect() ! {
	ws.assert_not_connected()!
	ws.begin_connect()
	defer {
		if ws.get_state() == .connecting {
			ws.release_closed_socket()
		}
	}
	ws.logger.info('connecting to host ${ws.uri}')
	ws.conn = ws.dial_socket()!
	ws.handshake()!
	ws.set_state(.open)
	ws.logger.info('successfully connected to host ${ws.uri}')
	ws.send_open_event()
}

// connect_with_dialer uses an owned TCP connection supplied by the caller.
// The dialer must return a connected socket and owns failed candidates. Once
// returned, this client owns cleanup. TLS and HTTP upgrade use the usual path.
// Custom dialers provide their own proxy tunneling; ClientOpt.proxy_url is not
// accepted here to avoid silently bypassing configured proxy behavior.
pub fn (mut ws Client) connect_with_dialer(dialer fn (string) !&net.TcpConn) ! {
	ws.assert_not_connected()!
	if ws.proxy_url != '' { return error('custom websocket dialer cannot use proxy_url') }
	ws.begin_connect()
	defer {
		if ws.get_state() == .connecting {
			ws.release_closed_socket()
		}
	}
	mut tcp := dialer(ws.uri.authority())!
	ws.conn = ws.configure_socket(mut tcp)!
	ws.handshake()!
	ws.set_state(.open)
	ws.send_open_event()
}

// dispose ends a client generation after its reader and writers have joined.
// Unlike close (which supports reconnect), it also releases the freshly reset
// TLS context, or the initial context when dialing never produced Client.conn.
// It is idempotent; this client must not be reconnected after disposal.
pub fn (mut ws Client) dispose() {
	if ws.get_state() != .closed && ws.has_socket() {
		ws.close(1000, 'connection owner ended') or {}
	}
	if !isnil(ws.ssl_conn) {
		ws.ssl_conn.shutdown() or {}
	}
	ws.set_state(.closed)
}

// listen listens and processes incoming messages
pub fn (mut ws Client) listen() ! {
	lock ws.client_state {
		if ws.client_state.listener_active {
			return error('websocket listener is already running')
		}
		if ws.client_state.state != .open {
			return
		}
		ws.client_state.listener_active = true
	}
	mut log_msg := 'Starting client listener, server(${ws.is_server})...'
	ws.logger.info(log_msg)
	unsafe { log_msg.free() }
	defer {
		ws.logger.info('Quit client listener, server(${ws.is_server})...')
		ws.finish_close()
	}
	for ws.get_state() == .open {
		msg := ws.read_next_message() or {
			if err.code() == net.error_eintr { // Check for EINTR and retry
				continue
			} else if ws.get_state() in [.closed, .closing] {
				return
			} else {
				ws.debug_log('failed to read next message: ${err}')
				ws.send_error_event('failed to read next message: ${err}')
				return err
			}
		}
		if ws.get_state() in [.closed, .closing] {
			msg.free()
			return
		}
		ws.debug_log('got message: ${msg.opcode}')
		match msg.opcode {
			.text_frame {
				ws.debug_log('read: text')
				ws.send_message_event(msg)
				msg.free()
			}
			.binary_frame {
				ws.debug_log('read: binary')
				ws.send_message_event(msg)
				msg.free()
			}
			.ping {
				ws.debug_log('read: ping, sending pong')
				ws.send_control_frame(.pong, 'PONG', msg.payload) or {
					ws.logger.error('error in message callback sending PONG: ${err}')
					ws.send_error_event('error in message callback sending PONG: ${err}')
					if ws.panic_on_callback {
						panic(err)
					}
					continue
				}
				if msg.payload.len > 0 {
					msg.free()
				}
			}
			.pong {
				ws.debug_log('read: pong')
				ws.last_pong_ut = time.now().unix()
				ws.send_message_event(msg)
				if msg.payload.len > 0 {
					msg.free()
				}
			}
			.close {
				ws.debug_log('read: close')
				defer { msg.free() }
				if msg.payload.len > 0 {
					if msg.payload.len == 1 {
						ws.close(1002, 'close payload cannot be 1 byte')!
						return error('close payload cannot be 1 byte')
					}
					code := (int(msg.payload[0]) << 8) | int(msg.payload[1])
					if !frame_close_code_valid(code) {
						ws.close(1002, 'invalid close code: ${code}')!
						return error('invalid close code: ${code}')
					}
					reason := if msg.payload.len > 2 { msg.payload[2..] } else { []u8{} }
					if reason.len > 0 {
						ws.validate_utf_8(.close, reason)!
					}
					if ws.get_state() !in [.closing, .closed] {
						// sending close back according to spec
						ws.debug_log('close with reason, code: ${code}, reason: ${reason}')
						r := reason.bytestr()
						ws.close(code, r)!
					}
				} else {
					if ws.get_state() !in [.closing, .closed] {
						ws.debug_log('close with reason, no code')
						// sending close back according to spec
						ws.close(1000, 'normal')!
					}
				}
				return
			}
			.continuation {
				ws.logger.error('unexpected opcode continuation, nothing to continue')
				ws.send_error_event('unexpected opcode continuation, nothing to continue')
				ws.close(1002, 'nothing to continue')!
				return error('unexpected opcode continuation, nothing to continue')
			}
		}
	}
}

// ping sends ping message to server
pub fn (mut ws Client) ping() ! {
	ws.send_control_frame(.ping, 'PING', [])!
}

// pong sends pong message to server,
pub fn (mut ws Client) pong() ! {
	ws.send_control_frame(.pong, 'PONG', [])!
}

// write_ptr writes payload_len bytes from a pointer with a websocket message type.
// Control frame payloads larger than 125 bytes are rejected before socket access.
pub fn (mut ws Client) write_ptr(bytes &u8, payload_len int, code OPCode) !int {
	if is_control_frame(code) && payload_len > 125 {
		return error('control frame payload exceeds 125 bytes')
	}
	// ws.debug_log('write_ptr code: ${code}')
	if ws.get_state() != .open || !ws.has_socket() {
		// todo: send error here later
		return error('trying to write on a closed socket!')
	}
	mut header_len := 2 + if payload_len > 125 { 2 } else { 0 } +
		if payload_len > 0xffff { 6 } else { 0 }
	if !ws.is_server {
		header_len += 4
	}
	mut header := [14]u8{}
	header[0] = u8(int(code)) | 0x80
	masking_key := if ws.is_server { []u8{} } else { create_masking_key()! }
	if ws.is_server {
		if payload_len <= 125 {
			header[1] = u8(payload_len)
		} else if payload_len > 125 && payload_len <= 0xffff {
			len16 := conv.hton16(u16(payload_len))
			header[1] = 126
			unsafe { vmemcpy(&header[2], &len16, 2) }
		} else if payload_len > 0xffff && payload_len <= 0x7fffffff {
			len_bytes := htonl64(u64(payload_len))
			header[1] = 127
			unsafe { vmemcpy(&header[2], len_bytes.data, 8) }
		}
	} else {
		if payload_len <= 125 {
			header[1] = u8(payload_len | 0x80)
			header[2] = masking_key[0]
			header[3] = masking_key[1]
			header[4] = masking_key[2]
			header[5] = masking_key[3]
		} else if payload_len > 125 && payload_len <= 0xffff {
			len16 := conv.hton16(u16(payload_len))
			header[1] = (126 | 0x80)
			unsafe { vmemcpy(&header[2], &len16, 2) }
			header[4] = masking_key[0]
			header[5] = masking_key[1]
			header[6] = masking_key[2]
			header[7] = masking_key[3]
		} else if payload_len > 0xffff && payload_len <= 0x7fffffff {
			len64 := htonl64(u64(payload_len))
			header[1] = (127 | 0x80)
			unsafe { vmemcpy(&header[2], len64.data, 8) }
			header[10] = masking_key[0]
			header[11] = masking_key[1]
			header[12] = masking_key[2]
			header[13] = masking_key[3]
		} else {
			ws.close(1009, 'frame too large')!
			return error('frame too large')
		}
	}
	len := header_len + payload_len
	mut frame_buf := []u8{len: len}
	unsafe {
		vmemcpy(&frame_buf[0], &header[0], header_len)
		if payload_len > 0 {
			vmemcpy(&frame_buf[header_len], bytes, payload_len)
		}
	}
	if !ws.is_server {
		for i in 0 .. payload_len {
			frame_buf[header_len + i] ^= masking_key[i % 4] & 0xff
		}
	}
	written_len := ws.socket_write(frame_buf)!
	unsafe {
		frame_buf.free()
		masking_key.free()
	}
	return written_len
}

// write writes a byte array with a websocket message type to the socket.
// Control frame payloads may contain at most 125 bytes.
pub fn (mut ws Client) write(bytes []u8, code OPCode) !int {
	return ws.write_ptr(&u8(bytes.data), bytes.len, code)
}

// write_str, writes a string with a websocket texttype to socket
pub fn (mut ws Client) write_string(str string) !int {
	return ws.write_ptr(str.str, str.len, .text_frame)
}

// close closes the websocket connection. A positive code leaves at most 123 bytes for the reason.
// With an active listener, close wakes it; the listener releases the socket and frame state.
// Join the listener before reconnecting or disposing the client.
// An oversized reason returns an error and still requests shutdown and a close event.
pub fn (mut ws Client) close(code int, message string) ! {
	ws.debug_log('sending close, ${code}, ${message}')
	mut finish_here := false
	defer {
		if finish_here {
			ws.finish_close()
		}
	}
	// A listener that exits during the closing write waits until shutdown has
	// been requested before releasing the descriptor or TLS context.
	lock ws.close_lock {
		ws_state := ws.get_state()
		if ws_state in [.closed, .closing] || !ws.has_socket() {
			return error('Socket already closed: ${code}')
		}
		finish_here = ws.record_close_request(code, message)
		ws.send_close_frame(code, message) or {
			ws.interrupt_read()
			return err
		}
		ws.interrupt_read()
	}
}

fn (mut ws Client) record_close_request(code int, message string) bool {
	reason := message.clone()
	lock ws.client_state {
		ws.client_state.state = .closing
		ws.client_state.close_code = code
		unsafe { ws.client_state.close_reason.free() }
		ws.client_state.close_reason = reason
		return !ws.client_state.listener_active
	}
}

fn (mut ws Client) send_close_frame(code int, message string) ! {
	if code > 0 {
		code_ := conv.hton16(u16(code))
		message_len := message.len + 2
		mut close_frame := []u8{len: message_len}
		defer {
			unsafe { close_frame.free() }
		}
		close_frame[0] = u8(code_ & 0xFF)
		close_frame[1] = u8(code_ >> 8)
		for i in 0 .. message.len {
			close_frame[i + 2] = message[i]
		}
		ws.send_control_frame(.close, 'CLOSE', close_frame)!
	} else {
		ws.send_control_frame(.close, 'CLOSE', [])!
	}
}

// finish_close runs after the sole reader has stopped touching the connection.
// Without a listener, the close caller performs the same cleanup synchronously.
fn (mut ws Client) finish_close() {
	mut code := 0
	mut reason := ''
	lock ws.close_lock {
		close_code, close_reason, notify := ws.listener_close_details()
		if !notify {
			return
		}
		code = close_code
		reason = close_reason
		ws.release_closed_socket()
	}
	ws.send_close_event(code, reason)
}

fn (mut ws Client) listener_close_details() (int, string, bool) {
	lock ws.client_state {
		ws.client_state.listener_active = false
		if ws.client_state.close_event_sent {
			return 0, '', false
		}
		if ws.client_state.state == .open {
			ws.client_state.state = .closing
			ws.client_state.close_code = 1006
			unsafe { ws.client_state.close_reason.free() }
			ws.client_state.close_reason = 'connection closed without a close frame'
		}
		return ws.client_state.close_code, ws.client_state.close_reason, true
	}
}

fn (mut ws Client) release_closed_socket() {
	// A pending writer must also finish before the descriptor can be reused.
	lock ws.write_lock {
		ws.shutdown_socket() or {}
		ws.reset_state() or {}
	}
}

// send_control_frame sends a control frame to the server
fn (mut ws Client) send_control_frame(code OPCode, frame_typ string, payload []u8) ! {
	ws.debug_log('send control frame ${code}, frame_type: ${frame_typ}')
	// RFC 6455 section 5.5 caps control frames at 125 bytes of payload.
	// Longer payloads would truncate the 7-bit length byte and desynchronise
	// the peer's frame parser, so reject them before touching the socket.
	if payload.len > 125 {
		return error('control frame payload exceeds 125 bytes')
	}
	if ws.get_state() !in [.open, .closing] && ws.has_socket() {
		return error('socket is not connected')
	}
	header_len := if ws.is_server { 2 } else { 6 }
	frame_len := header_len + payload.len
	mut control_frame := []u8{len: frame_len}
	mut masking_key := if !ws.is_server { create_masking_key()! } else { empty_bytearr }
	defer {
		unsafe {
			control_frame.free()
			if masking_key.len > 0 {
				masking_key.free()
			}
		}
	}
	control_frame[0] = u8(int(code) | 0x80)
	if !ws.is_server {
		control_frame[1] = u8(payload.len | 0x80)
		control_frame[2] = masking_key[0]
		control_frame[3] = masking_key[1]
		control_frame[4] = masking_key[2]
		control_frame[5] = masking_key[3]
	} else {
		control_frame[1] = u8(payload.len)
	}
	if code == .close {
		if payload.len >= 2 {
			if !ws.is_server {
				mut parsed_payload := []u8{len: payload.len + 1}
				unsafe { vmemcpy(parsed_payload.data, &payload[0], payload.len) }
				parsed_payload[payload.len] = `\0`
				for i in 0 .. payload.len {
					control_frame[6 + i] = (parsed_payload[i] ^ masking_key[i % 4]) & 0xff
				}
				unsafe { parsed_payload.free() }
			} else {
				unsafe { vmemcpy(&control_frame[2], &payload[0], payload.len) }
			}
		}
	} else {
		if !ws.is_server {
			if payload.len > 0 {
				for i in 0 .. payload.len {
					control_frame[header_len + i] = (payload[i] ^ masking_key[i % 4]) & 0xff
				}
			}
		} else {
			if payload.len > 0 {
				unsafe { vmemcpy(&control_frame[2], &payload[0], payload.len) }
			}
		}
	}
	ws.socket_write(control_frame) or {
		return error('send_control_frame: error sending ${frame_typ} control frame.')
	}
}

// parse_uri parses the url to a Uri
fn parse_uri(url string) !&Uri {
	u := urllib.parse(url)!
	request_uri := u.request_uri()
	v := request_uri.split_nth('?', 2)
	mut port := u.port()
	if port == '' {
		port = match u.scheme {
			'ws' { '80' }
			'wss' { '443' }
			else { port }
		}
	}
	querystring := if v.len > 1 { '?' + v[1] } else { '' }
	return &Uri{
		scheme:      u.scheme
		url:         url
		hostname:    u.hostname()
		port:        port
		resource:    v[0]
		querystring: querystring
	}
}

// set_state sets current state of the websocket connection
pub fn (mut ws Client) set_state(state State) {
	lock ws.client_state {
		if state == .connecting || (state == .open && ws.client_state.state != .open) {
			ws.client_state.transport_closed = false
			ws.client_state.close_event_sent = false
		}
		ws.client_state.state = state
	}
}

// get_state return the current state of the websocket connection
pub fn (ws &Client) get_state() State {
	return rlock ws.client_state {
		ws.client_state.state
	}
}

// assert_not_connected returns error if the connection is not connected
fn (ws &Client) assert_not_connected() ! {
	match ws.get_state() {
		.connecting { return error('connect: websocket is connecting') }
		.open { return error('connect: websocket already open') }
		.closing {
			return error('connect: reconnect on closing websocket not supported, please use new client')
		}
		else {}
	}
}

// reset_state resets the websocket and initialize default settings
pub fn (mut ws Client) reset_state() ! {
	lock ws.client_state {
		ws.client_state.state = .closed
		if ws.is_ssl && ws.transport == none {
			ws.ssl_conn = ssl.new_ssl_conn(ws.ssl_config)!
		}
		ws.flags = []
		ws.clear_fragments()
		ws.read_start = 0
		ws.read_end = 0
	}
}

// debug_log handles debug logging output for client and server
fn (mut ws Client) debug_log(text string) {
	if ws.is_server {
		ws.logger.debug('server-> ${text}')
	} else {
		ws.logger.debug('client-> ${text}')
	}
}

// free handles manual free memory of Message struct
pub fn (m &Message) free() {
	unsafe { m.payload.free() }
}

// free handles manual free memory of Client struct
pub fn (c &Client) free() {
	unsafe {
		rlock c.client_state {
			c.client_state.close_reason.free()
		}
		for fragment in c.fragments {
			if fragment.data.len > 0 {
				fragment.data.free()
			}
		}
		c.flags.free()
		c.fragments.free()
		c.message_callbacks.free()
		c.error_callbacks.free()
		c.open_callbacks.free()
		c.close_callbacks.free()
		c.header.free()
	}
}
