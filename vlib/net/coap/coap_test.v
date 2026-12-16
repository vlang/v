module coap

import net
import time

fn test_encode_golden_get() {
	m := Message{
		msg_type:   .con
		code:       code_get
		message_id: 0x1234
		token:      [u8(0x01), 0x02]
		options:    uri_path_options('/sensors/temp')
	}
	got := m.encode() or { panic(err) }
	expected := [u8(0x42), 0x01, 0x12, 0x34, 0x01, 0x02, 0xb7, `s`, `e`, `n`, `s`, `o`, `r`, `s`,
		0x04, `t`, `e`, `m`, `p`]
	assert got == expected
	decoded := decode(got) or { panic(err) }
	assert decoded.msg_type == .con
	assert decoded.code == code_get
	assert decoded.message_id == 0x1234
	assert decoded.token == [u8(0x01), 0x02]
	assert decoded.uri_path() == '/sensors/temp'
}

fn test_roundtrip_with_payload() {
	m := Message{
		msg_type:   .non
		code:       make_code(2, 5)
		message_id: 7
		token:      [u8(0xaa), 0xbb, 0xcc, 0xdd]
		options:    [uint_option(opt_content_format, u32(format_application_json))]
		payload:    '{"t":21.5}'.bytes()
	}
	decoded := decode(m.encode() or { panic(err) }) or { panic(err) }
	assert decoded.msg_type == .non
	assert decoded.code == code_content
	assert decoded.token == m.token
	assert decoded.payload == m.payload
	assert decoded.content_format() or { 0 } == format_application_json
}

fn test_option_extensions() {
	// Option number 300 and a 300 byte value both need the two-byte extension.
	large := 'x'.repeat(300)
	m := Message{
		code:    code_get
		options: [string_option(300, large)]
	}
	decoded := decode(m.encode() or { panic(err) }) or { panic(err) }
	assert decoded.options.len == 1
	assert decoded.options[0].number == 300
	assert decoded.options[0].value.len == 300

	// Number 13 and length 13 use the one-byte extension.
	m2 := Message{
		code:    code_get
		options: [string_option(13, 'y'.repeat(13))]
	}
	d2 := decode(m2.encode() or { panic(err) }) or { panic(err) }
	assert d2.options[0].number == 13
	assert d2.options[0].value.len == 13
}

fn test_uint_option_minimal() {
	assert uint_option(opt_content_format, 0).value.len == 0
	assert uint_option(opt_content_format, 50).value == [u8(50)]
	assert uint_option(opt_content_format, 300).value == [u8(1), 44]
	assert option_uint(uint_option(opt_max_age, 60)) == 60
}

fn test_code_string() {
	assert code_string(code_get) == '0.01'
	assert code_string(code_content) == '2.05'
	assert code_string(code_not_found) == '4.04'
	assert is_request(code_get)
	assert !is_request(code_content)
	assert is_response(code_content)
}

fn test_decode_rejects_malformed() {
	// Too short.
	if _ := decode([u8(0x40), 0x01]) {
		assert false
	}
	// Version 2.
	if _ := decode([u8(0x80), 0x01, 0x00, 0x01]) {
		assert false
	}
	// Token length 9 (the header's low nibble).
	if _ := decode([u8(0x49), 0x01, 0x00, 0x01]) {
		assert false
	}
	// Payload marker with no payload.
	if _ := decode([u8(0x40), 0x01, 0x00, 0x01, 0xff]) {
		assert false
	}
	// Reserved option nibble.
	if _ := decode([u8(0x40), 0x01, 0x00, 0x01, 0xf0]) {
		assert false
	}
}

fn handle(request Message, _addr net.Addr) Message {
	return match request.uri_path() {
		'/hello' { response(code_content, 'world'.bytes(), ?u16(format_text_plain)) }
		'/echo' {
			match request.code {
				code_post { response(code_changed, request.payload, request.content_format()) }
				else { response(code_method_not_allowed, []u8{}, none) }
			}
		}
		else { response(code_not_found, []u8{}, none) }
	}
}

fn serve_server(mut server Server) {
	server.serve() or {}
}

fn test_client_server_loopback() ! {
	mut server := new_server('127.0.0.1:0', handle)!
	port := server.local_addr()!.str().all_after_last(':').int()
	spawn serve_server(mut server)
	// A quiet period longer than the UDP polling timeout must not end serve().
	time.sleep(200 * time.millisecond)
	mut client := new_client('127.0.0.1:${port}', ClientOptions{
		timeout: 1 * time.second
	})!
	defer {
		client.close() or {}
	}
	hello := client.get('/hello')!
	assert hello.code == code_content
	assert hello.payload == 'world'.bytes()
	assert hello.content_format() or { 0 } == format_text_plain

	echoed := client.post('/echo', 'ping'.bytes(), ?u16(format_text_plain))!
	assert echoed.code == code_changed
	assert echoed.payload == 'ping'.bytes()

	missing := client.get('/missing')!
	assert missing.code == code_not_found

	wrong_method := client.get('/echo')!
	assert wrong_method.code == code_method_not_allowed
	server.stop()
}

fn test_empty_message_and_option_bounds() {
	for data in [[u8(0x61), 0, 0, 1, 1], [u8(0x40), 1, 0, 1, 0xe0, 0xff, 0xff]] {
		if _ := decode(data) {
			assert false, 'accepted malformed message'
		}
	}
	msg := Message{
		code:    code_get
		options: [string_option(1, 'x'.repeat(65805))]
	}
	if _ := msg.encode() {
		assert false, 'encoded oversized option'
	}
}

fn send_control_messages(mut socket net.UdpConn, reset bool) ! {
	defer { socket.close() or {} }
	mut buf := []u8{len: 1500}
	n, addr := socket.read(mut buf)!
	req := decode(buf[..n])!
	wrong := Message{
		msg_type:   .ack
		code:       code_content
		message_id: req.message_id + 1
		token:      req.token
	}
	socket.write_to(addr, wrong.encode()!)!
	control := Message{
		msg_type:   if reset { MessageType.rst } else { MessageType.ack }
		message_id: req.message_id
	}
	socket.write_to(addr, control.encode()!)!
	if reset {
		return
	}
	// After an empty ACK, only a separate response can complete the request.
	late := Message{ ...wrong, message_id: req.message_id }
	socket.write_to(addr, late.encode()!)!
	separate := Message{ ...wrong, msg_type: .con }
	socket.write_to(addr, separate.encode()!)!
	count, _ := socket.read(mut buf)!
	ack := decode(buf[..count])!
	assert ack.msg_type == .ack
	assert ack.code == code_empty
	assert ack.message_id == separate.message_id
}

fn test_empty_ack_and_reset_match_by_message_id() ! {
	for reset in [false, true] {
		mut socket := net.listen_udp('127.0.0.1:0')!
		socket.set_read_timeout(3 * time.second)
		mut client := new_client(socket.sock.address()!.str(),
			timeout:        time.second
			max_retransmit: 0
		)!
		t := spawn send_control_messages(mut socket, reset)
		if reply := client.get('/') {
			assert !reset
			assert reply.msg_type == .con
		} else {
			assert reset
			assert err.msg() == err_reset.msg()
		}
		t.wait()!
		client.close()!
	}
}

fn observe_handler(request Message, _addr net.Addr) Message {
	match request.uri_path() {
		'/temp' {
			return response(code_content, '21.5'.bytes(), ?u16(format_text_plain))
		}
		else {
			return response(code_not_found, []u8{}, none)
		}
	}
}

fn serve_observe(mut server Server) {
	server.serve() or {}
}

struct Notification {
	seq     u32
	payload string
}

struct ObserveServer {
mut:
	server &Server = unsafe { nil }
	port   int
}

fn start_observe_server() !ObserveServer {
	mut server := new_server('127.0.0.1:0', observe_handler, ServerOptions{})!
	server.set_observable('/temp')
	port := server.local_addr()!.str().all_after_last(':').int()
	spawn serve_observe(mut server)
	return ObserveServer{
		server: server
		port:   port
	}
}

fn test_observe_notifications_and_cancel() ! {
	mut ts := start_observe_server()!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
	}
	notifications := chan Notification{cap: 8}
	mut handle := client.observe('/temp', fn [notifications] (msg Message) {
		seq := msg.option(opt_observe) or { Option{} }
		notifications <- Notification{
			seq:     option_uint(seq)
			payload: msg.payload.bytestr()
		}
	})!
	assert ts.server.observer_count('/temp') == 1
	assert ts.server.notify('/temp', '22.0'.bytes(), ?u16(format_text_plain))! == 1
	assert ts.server.notify('/temp', '23.0'.bytes(), ?u16(format_text_plain))! == 1
	first := <-notifications
	second := <-notifications
	assert first.payload == '22.0'
	assert second.payload == '23.0'
	assert second.seq > first.seq
	large := 'x'.repeat(2048)
	assert ts.server.notify('/temp', large.bytes(), none)! == 1
	select {
		third := <-notifications {
			assert third.payload == large
		}
		2 * time.second {
			assert false, 'missing notification'
		}
	}
	handle.cancel()!
	assert ts.server.observer_count('/temp') == 0
	assert ts.server.notify('/temp', '24.0'.bytes(), none)! == 0
	select {
		late := <-notifications {
			_ = late
			assert false
		}
		200 * time.millisecond {
			assert true
		}
	}
}

fn test_observe_requires_observable_resource() ! {
	mut ts := start_observe_server()!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
	}
	if _ := client.observe('/missing', fn (msg Message) {
		_ = msg
	}) {
		assert false
	} else {
		assert err.msg() == err_no_observe.msg()
	}
}
