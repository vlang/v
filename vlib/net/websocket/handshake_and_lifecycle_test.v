module websocket

import net
import time

// test_parse_client_handshake_rejects_colon_less_header checks that a header
// line without a colon is rejected with an error instead of panicking on
// keys[1]. Such bytes arrive straight off the socket, so indexing without a
// length check is a remote denial of service.
// See https://github.com/vlang/v/issues/30168
fn test_parse_client_handshake_rejects_colon_less_header() {
	mut s := new_server(.ip, 0, '')
	mut c := Client{}
	bad := 'GET / HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key\r\n\r\n'
	if _, _ := s.parse_client_handshake(bad, mut c) {
		assert false, 'server must reject a colon-less header line'
	}
	// a well-formed handshake still parses
	good := 'GET / HTTP/1.1\r\nHost: x\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n\r\n'
	_, _ := s.parse_client_handshake(good, mut c) or {
		assert false, 'server must accept a well-formed handshake: ${err}'
		return
	}
}

fn test_handshake_empty_and_malformed_unknown_headers_return_errors() {
	mut s := new_server(.ip, 0, '')
	mut c := Client{}
	if _, _ := s.parse_client_handshake('', mut c) {
		assert false
	}
	mut ws := Client{}
	if _ := ws.check_handshake_response('', 'key') {
		assert false
	}
	for header in ['X-Unknown', ': unnamed'] {
		request := 'GET / HTTP/1.1\r\n${header}\r\n\r\n'
		if _, _ := s.parse_client_handshake(request, mut c) {
			assert false
		} else {
			assert err.code() == 9
		}
		response := 'HTTP/1.1 101 Switching Protocols\r\n${header}\r\n\r\n'
		if _ := ws.check_handshake_response(response, 'key') {
			assert false
		} else {
			assert err.code() == 9
		}
	}
}

fn test_handshake_preserves_colons_in_values() ! {
	mut s := new_server(.ip, 0, '')
	mut c := Client{}
	key := 'dGhlIHNhbXBsZSBub25jZQ=='
	challenge := create_key_challenge_response(key)!
	request := 'GET / HTTP/1.1\r\nHost: localhost:8080\r\nX-URL: https://example.com:443/path\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: ${key}\r\n\r\n'
	_, client := s.parse_client_handshake(request, mut c)!
	assert client.client_key == key
	mut ws := Client{}
	response := 'HTTP/1.1 101 Switching Protocols\r\nX-URL: https://example.com:443/path\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ${challenge}\r\n\r\n'
	ws.check_handshake_response(response, key)!
}

// test_check_handshake_response_rejects_colon_less_header is the client-side
// mirror: a response line without a colon must error, not panic on keys[1].
fn test_check_handshake_response_rejects_colon_less_header() {
	seckey := 'dGhlIHNhbXBsZSBub25jZQ=='
	challenge := create_key_challenge_response(seckey)!
	mut ws := Client{}
	bad := 'HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept\r\n\r\n'
	if _ := ws.check_handshake_response(bad, seckey) {
		assert false, 'client must reject a colon-less header line'
	}
	// a well-formed response still validates
	mut ws2 := Client{}
	good := 'HTTP/1.1 101 Switching Protocols\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Accept: ${challenge}\r\n\r\n'
	ws2.check_handshake_response(good, seckey) or {
		assert false, 'client must accept a well-formed response: ${err}'
		return
	}
}

fn handshake_test_pair() !(&Client, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut sender := net.dial_tcp(listener.addr()!.str())!
	mut receiver := listener.accept()!
	receiver.set_read_timeout(2 * time.second)
	sender.set_write_timeout(2 * time.second)
	client := &Client{
		is_server:    true
		conn:         receiver
		client_state: ClientState{
			state: .open
		}
	}
	return client, sender
}

fn handshake_test_write(mut sender net.TcpConn, wire []u8) ! {
	mut offset := 0
	for offset < wire.len {
		offset += sender.write(wire[offset..])!
	}
}

// Browsers behind proxies such as Cloudflare and nginx send upgrade requests
// over 1 KiB. Reading must not stop early and leave header bytes to the frame
// parser, which would reject them as a frame with reserved bits set.
fn test_read_handshake_str_reads_requests_longer_than_1_kib() ! {
	line_value := 'a'.repeat(60)
	mut lines := []string{cap: 30}
	for i in 0 .. 30 {
		lines << 'X-Padding-${i}: ${line_value}\r\n'
	}
	padding := lines.join('')
	request := 'GET /?token=abc HTTP/1.1\r\nHost: localhost\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\n${padding}\r\n'
	assert request.len > 2048
	payload := 'hello'.bytes()
	key := [u8(0x37), 0xfa, 0x21, 0x80]
	mut wire := request.bytes()
	wire << [u8(0x81), u8(0x80 | payload.len)]
	wire << key
	for i, b in payload {
		wire << b ^ key[i % 4]
	}
	mut client, mut sender := handshake_test_pair()!
	defer {
		sender.close() or {}
		client.conn.close() or {}
	}
	handshake_test_write(mut sender, wire)!
	handshake := client.read_handshake_str()!
	assert handshake == request
	mut s := new_server(.ip, 0, '')
	_, server_client := s.parse_client_handshake(handshake, mut client)!
	assert server_client.resource_name == '/?token=abc'
	message := client.read_next_message()!
	assert message.opcode == .text_frame
	assert message.payload == payload
}

fn test_read_handshake_str_rejects_unterminated_oversized_handshake() ! {
	mut client, mut sender := handshake_test_pair()!
	defer {
		sender.close() or {}
		client.conn.close() or {}
	}
	spawn handshake_test_write(mut sender, ('GET / HTTP/1.1\r\n' +
		'X-Padding: a\r\n'.repeat(max_handshake_len / 14 + 1)).bytes())
	if _ := client.read_handshake_str() {
		assert false, 'an unterminated handshake over the limit must be rejected'
	} else {
		assert err.code() == 10
	}
}

// See https://github.com/vlang/v/issues/32371

// start_listening starts `s` on its own thread and returns the port that it listens on.
fn start_listening(mut s Server) !int {
	spawn fn [mut s] () {
		s.listen() or { panic('websocket server could not listen, err: ${err}') }
	}()
	timer := time.new_stopwatch()
	mut delay := time.millisecond
	for s.get_state() != .open {
		if timer.elapsed() >= 3 * time.second {
			return error('websocket server did not start on ${s.listen_address()}')
		}
		time.sleep(delay)
		delay = 10 * time.millisecond
	}
	addr := s.ls.addr()!
	return int(addr.port()!)
}

fn answers(address string) bool {
	mut conn := net.dial_tcp(address) or { return false }
	conn.close() or {}
	return true
}

// has_address reports whether `ip` is an address of this machine, by binding it:
// the bind fails at once where it is not.
fn has_address(ip string) bool {
	mut l := net.listen_tcp(.ip, '${ip}:0') or { return false }
	l.close() or {}
	return true
}

fn test_listen_address() {
	assert new_server(.ip, 30000, '').listen_address() == ':30000'
	assert new_server(.ip, 30000, '', host: '127.0.0.1').listen_address() == '127.0.0.1:30000'
	assert new_server(.ip, 30000, '', host: 'localhost').listen_address() == 'localhost:30000'
	assert new_server(.ip6, 30000, '', host: '::1').listen_address() == '[::1]:30000'
	assert new_server(.ip6, 30000, '', host: '[::1]').listen_address() == '[::1]:30000'
}

// test_host_limits_the_server_to_that_address starts one server without `host` and one with
// `host: '127.0.0.1'`. Both must answer on 127.0.0.1. Where 127.0.0.2 is also an address of
// this machine (the whole 127.0.0.0/8 block is the loopback on Linux and Windows), the server
// without `host` must answer there too, and the one limited to 127.0.0.1 must not.
// Where 127.0.0.2 is not an address of this machine (macOS and the BSDs configure 127.0.0.1
// alone), there is no second address to ask on, and that half is not judged.
fn test_host_limits_the_server_to_that_address() ! {
	mut everywhere := new_server(.ip, 0, '')
	everywhere_port := start_listening(mut everywhere)!
	mut local_only := new_server(.ip, 0, '', host: '127.0.0.1')
	local_port := start_listening(mut local_only)!
	assert answers('127.0.0.1:${everywhere_port}')
	assert answers('127.0.0.1:${local_port}')
	if !has_address('127.0.0.2') {
		eprintln('> 127.0.0.2 is not an address of this machine: the other-address half is not judged')
		return
	}
	assert answers('127.0.0.2:${everywhere_port}'), 'a server without host did not answer on 127.0.0.2'
	assert !answers('127.0.0.2:${local_port}'), 'a server with host: 127.0.0.1 answered on 127.0.0.2'
}

struct LifecycleClose {
	code   int
	reason string
	state  State
}

fn lifecycle_pair() !(&Client, &net.TcpConn) {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { listener.close() or {} }
	mut peer := net.dial_tcp(listener.addr()!.str())!
	mut socket := listener.accept()!
	peer.set_read_timeout(2 * time.second)
	peer.set_write_timeout(2 * time.second)
	socket.set_read_timeout(net.infinite_timeout)
	socket.set_write_timeout(2 * time.second)
	return &Client{
		conn:         socket
		client_state: ClientState{ state: .open }
	}, peer
}

fn lifecycle_events(mut ws Client) chan LifecycleClose {
	events := chan LifecycleClose{cap: 4}
	ws.on_close(fn [events] (mut client Client, code int, reason string) ! {
		events <- LifecycleClose{ code: code, reason: reason.clone(), state: client.get_state() }
	})
	return events
}

fn lifecycle_event(events chan LifecycleClose) !LifecycleClose {
	select {
		event := <-events {
			return event
		}
		3 * time.second {
			return error('timed out waiting for close event')
		}
	}
	return error('missing close event')
}

fn lifecycle_wait(events chan bool) ! {
	select {
		_ := <-events {
		}
		3 * time.second {
			return error('timed out waiting for listener')
		}
	}
}

fn lifecycle_listen(mut ws Client) chan bool {
	done := chan bool{cap: 1}
	spawn fn [mut ws, done] () {
		ws.listen() or {}
		done <- true
	}()
	return done
}

fn lifecycle_assert_no_more_events(events chan LifecycleClose) {
	select {
		event := <-events {
			assert false, 'duplicate close: ${event.code}'
		}
		else {
		}
	}
}

fn test_peer_close_preserves_code_and_reason_once() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	peer.write([u8(0x88), 5, 0x0f, 0xa0, `b`, `y`, `e`])!
	ws.listen()!
	event := lifecycle_event(events)!
	assert event.code == 4000
	assert event.reason == 'bye'
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_peer_disconnect_without_close_frame_is_abnormal() ! {
	mut ws, mut peer := lifecycle_pair()!
	events := lifecycle_events(mut ws)
	peer.close()!
	ws.listen() or {}
	event := lifecycle_event(events)!
	assert event.code == 1006
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_close_wakes_listener_while_peer_stays_open() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	ws.on_message(fn [ready] (mut client Client, message &Message) ! {
		ready <- true
	})
	done := lifecycle_listen(mut ws)
	peer.write([u8(0x81), 1, `x`])!
	lifecycle_wait(ready)!
	ws.close(4001, 'local close')!
	lifecycle_wait(done)!
	event := lifecycle_event(events)!
	assert event.code == 4001
	assert event.reason == 'local close'
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_close_preserves_reader_fragments_until_callback_returns() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	release := chan bool{cap: 1}
	ws.on_message(fn [ready, release] (mut client Client, message &Message) ! {
		assert message.opcode == .pong
		assert client.fragments.len == 1
		ready <- true
		lifecycle_wait(release)!
		assert client.fragments.len == 1
		assert client.fragments[0].data.bytestr() == 'part'
	})
	done := lifecycle_listen(mut ws)
	// A control frame interrupts reassembly without consuming its fragments.
	peer.write([u8(0x01), 4, `p`, `a`, `r`, `t`, 0x8a, 1, `x`])!
	lifecycle_wait(ready)!
	ws.close(1000, 'stop reader')!
	still_owned := rlock ws.client_state {
		!ws.client_state.transport_closed
	}
	assert still_owned
	assert ws.get_state() == .closing
	// The descriptor is shut down but remains open until the reader leaves.
	ws.conn.addr()!
	release <- true
	lifecycle_wait(done)!
	assert ws.fragments.len == 0
	assert !ws.has_socket()
	assert lifecycle_event(events)!.code == 1000
	lifecycle_assert_no_more_events(events)
}

fn test_concurrent_close_requests_emit_one_event() ! {
	mut ws, mut peer := lifecycle_pair()!
	defer { peer.close() or {} }
	events := lifecycle_events(mut ws)
	ready := chan bool{cap: 1}
	ws.on_message(fn [ready] (mut client Client, message &Message) ! { ready <- true })
	done := lifecycle_listen(mut ws)
	peer.write([u8(0x81), 1, `x`])!
	lifecycle_wait(ready)!
	mut closers := []thread{}
	for code in [4001, 4002] {
		closers << spawn fn [mut ws, code] () { ws.close(code, 'racing close') or {} }()
	}
	closers.wait()
	lifecycle_wait(done)!
	event := lifecycle_event(events)!
	assert event.code in [4001, 4002]
	assert event.state == .closed
	lifecycle_assert_no_more_events(events)
}

fn test_plain_client_reset_keeps_tls_uninitialized() ! {
	mut client := new_client('ws://127.0.0.1:1')!
	defer { client.dispose() }
	assert !client.is_ssl
	assert isnil(client.ssl_conn)
	client.reset_state()!
	assert isnil(client.ssl_conn)
}

fn test_accepted_plain_client_close_keeps_tls_uninitialized() ! {
	mut server := new_server(.ip, 0, '')
	server.ls = net.listen_tcp(.ip, '127.0.0.1:0')!
	defer { server.ls.close() or {} }
	mut peer := net.dial_tcp(server.ls.addr()!.str())!
	defer { peer.close() or {} }
	mut client := server.accept_new_client()!
	defer { client.dispose() }
	assert client.is_server
	assert !client.is_ssl
	assert isnil(client.ssl_conn)
	client.close(1000, 'done')!
	assert client.get_state() == .closed
	assert isnil(client.ssl_conn)
}

fn test_tls_client_reset_initializes_reconnect_context() ! {
	mut client := new_client('wss://127.0.0.1:1')!
	defer { client.dispose() }
	assert client.is_ssl
	assert !isnil(client.ssl_conn)
	previous := client.ssl_conn
	client.ssl_conn.shutdown() or {}
	client.reset_state()!
	assert !isnil(client.ssl_conn)
	assert client.ssl_conn != previous
}
