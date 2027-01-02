module coap

import net
import time

fn literal_payload(text string) []u8 {
	// Only borrow static literals. Messages retain the view until encoding copies it.
	return unsafe { text.str.vbytes(text.len) }
}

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
		payload:    literal_payload('{"t":21.5}')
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
		'/hello' { response(code_content, literal_payload('world'), ?u16(format_text_plain)) }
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
	address := server.local_addr()!.str()
	worker := spawn serve_server(mut server)
	defer {
		server.stop()
		worker.wait()
	}
	mut client := new_client(address, ClientOptions{
		timeout: 1 * time.second
	})!
	defer {
		client.close() or {}
	}
	hello := client.get('/hello')!
	assert hello.code == code_content
	assert hello.payload == literal_payload('world')
	assert hello.content_format() or { 0 } == format_text_plain

	// After the first response, serve must survive an idle poll before the next request.
	time.sleep(serve_poll_interval + 50 * time.millisecond)
	ping := literal_payload('ping')
	echoed := client.post('/echo', ping, ?u16(format_text_plain))!
	assert echoed.code == code_changed
	assert echoed.payload == ping

	missing := client.get('/missing')!
	assert missing.code == code_not_found

	wrong_method := client.get('/echo')!
	assert wrong_method.code == code_method_not_allowed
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
	mut buf := [1500]u8{}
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
	for reset in [false, true]! {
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
			return response(code_content, literal_payload('21.5'), ?u16(format_text_plain))
		}
		else {
			return response(code_not_found, []u8{}, none)
		}
	}
}

struct Notification {
	seq     u32
	payload string
}

struct TestServer {
mut:
	server  &Server = unsafe { nil }
	address string
	worker  thread
}

fn (mut ts TestServer) stop() {
	ts.server.stop()
	// A pending UDP read can otherwise resume on a descriptor reused by the next test.
	ts.worker.wait()
}

fn start_observe_server() !TestServer {
	mut server := new_server('127.0.0.1:0', observe_handler, ServerOptions{})!
	server.set_observable('/temp')
	address := server.local_addr()!.str()
	worker := spawn serve_server(mut server)
	return TestServer{
		worker:  worker
		server:  server
		address: address
	}
}

fn test_observe_notifications_and_cancel() ! {
	mut ts := start_observe_server()!
	mut client := new_client(ts.address, ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.stop()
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
	assert ts.server.notify('/temp', literal_payload('22.0'), ?u16(format_text_plain))! == 1
	assert ts.server.notify('/temp', literal_payload('23.0'), ?u16(format_text_plain))! == 1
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
	assert ts.server.notify('/temp', literal_payload('24.0'), none)! == 0
	// cancel waits for the only sender to finish, so no more notifications can arrive.
	assert notifications.len == 0
}

fn test_observe_requires_observable_resource() ! {
	mut ts := start_observe_server()!
	mut client := new_client(ts.address, ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.stop()
	}
	if _ := client.observe('/missing', fn (msg Message) {
		_ = msg
	}) {
		assert false
	} else {
		assert err.msg() == err_no_observe.msg()
	}
}

fn large_body() []u8 {
	return []u8{len: 3000, init: u8(index % 251)}
}

fn block_handler(request Message, _addr net.Addr) Message {
	match request.uri_path() {
		'/large' {
			return response(code_content, large_body(), ?u16(format_application_octet_stream))
		}
		'/upload' {
			return response(code_changed, request.payload.len.str().bytes(), none)
		}
		'/echo' {
			return response(code_changed, request.payload, request.content_format())
		}
		else {
			return response(code_not_found, []u8{}, none)
		}
	}
}

fn start_block_server(options ServerOptions) !TestServer {
	mut server := new_server('127.0.0.1:0', block_handler, options)!
	address := server.local_addr()!.str()
	worker := spawn serve_server(mut server)
	return TestServer{
		worker:  worker
		server:  server
		address: address
	}
}

fn test_block_option_roundtrip() {
	for szx in 0 .. 7 {
		original := Block{
			num:  0x1234
			more: true
			szx:  u8(szx)
		}
		decoded := Block{}.decode(original.encode())
		assert decoded.num == original.num
		assert decoded.more
		assert decoded.szx == original.szx
		assert decoded.size() == 16 << szx
		assert decoded.is_valid()
	}
	assert Block{
		num:  1
		more: false
		szx:  2
	}.encode() == (u32(1) << 4) | 2
	assert block_szx(16) == 0
	assert block_szx(100) == 2
	assert block_szx(1024) == 6
	// NUM is 20 bits wide.
	assert Block{
		num: 0x100001
		szx: 0
	}.encode() == (u32(1) << 4)
	// The reserved size exponent is rejected by is_valid.
	assert !Block{ szx: 7 }.is_valid()
}

fn test_server_slices_block2() ! {
	mut ts := start_block_server(ServerOptions{})!
	defer {
		ts.stop()
	}
	mut conn := net.dial_udp(ts.address)!
	defer {
		conn.close() or {}
	}
	request := Message{
		msg_type:   .con
		code:       code_get
		message_id: 1
		token:      [u8(9), 8]
		options:    uri_path_options('/large')
	}
	resp := exchange_on(mut conn, request, time.second, 2, true)!
	assert resp.code == code_content
	assert resp.payload.len == 1024
	block := resp.block(opt_block2) or { panic('missing option') }
	assert block.num == 0
	assert block.more
	assert block.szx == 6
	assert option_uint(resp.option(opt_size2) or { panic('missing option') }) == 3000
}

fn test_block2_download_large_payload() ! {
	mut ts := start_block_server(ServerOptions{})!
	mut client := new_client(ts.address, ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.stop()
	}
	resp := client.get('/large')!
	assert resp.code == code_content
	assert resp.payload == large_body()
	block := resp.block(opt_block2) or { panic('missing option') }
	assert !block.more
}

fn test_block1_upload() ! {
	mut ts := start_block_server(ServerOptions{})!
	mut client := new_client(ts.address, ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.stop()
	}
	body := large_body()
	resp := client.post('/upload', body, ?u16(format_application_octet_stream))!
	assert resp.code == code_changed
	assert resp.payload.bytestr().int() == body.len
	last := resp.block(opt_block1) or { return error('missing final Block1 acknowledgement') }
	assert last.num == 2 && !last.more && last.szx == 6
}

fn test_blockwise_roundtrip_echo() ! {
	mut ts := start_block_server(ServerOptions{})!
	mut client := new_client(ts.address, ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.stop()
	}
	resp := client.post('/echo', large_body(), ?u16(format_application_octet_stream))!
	assert resp.code == code_changed
	assert resp.payload == large_body()
}

fn test_block2_reassembly_cap() ! {
	mut ts := start_block_server(ServerOptions{})!
	mut client := new_client(ts.address, ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.stop()
	}
	if _ := client.get_with('/large', RequestOptions{ max_payload_size: 512 }) {
		assert false
	} else {
		assert err.msg() == err_block_oversize.msg()
	}
}

fn test_mismatched_block1_rejected() ! {
	mut ts := start_block_server(ServerOptions{})!
	defer {
		ts.stop()
	}
	mut conn := net.dial_udp(ts.address)!
	defer {
		conn.close() or {}
	}
	mut options := uri_path_options('/upload')
	options << Block{
		num:  3
		more: false
		szx:  2
	}.option(opt_block1)
	request := Message{
		msg_type:   .con
		code:       code_post
		message_id: 2
		token:      [u8(1)]
		options:    options
		payload:    literal_payload('abc')
	}
	resp := exchange_on(mut conn, request, time.second, 2, true)!
	assert resp.code == code_request_entity_incomplete
}

fn test_block1_reassembly_cap() ! {
	mut ts := start_block_server(ServerOptions{ max_block_payload: 256 })!
	mut client := new_client(ts.address, ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.stop()
	}
	resp := client.request(code_post, '/upload', RequestOptions{
		payload:    [u8(1)].repeat(1024)
		block_size: 256
	})!
	assert resp.code == code_request_entity_too_large
}

fn test_block2_out_of_range_rejected() ! {
	mut ts := start_block_server(ServerOptions{})!
	defer {
		ts.stop()
	}
	mut conn := net.dial_udp(ts.address)!
	defer {
		conn.close() or {}
	}
	mut options := uri_path_options('/large')
	options << Block{
		num:  99
		more: false
		szx:  6
	}.option(opt_block2)
	request := Message{
		msg_type:   .con
		code:       code_get
		message_id: 3
		token:      [u8(2)]
		options:    options
	}
	resp := exchange_on(mut conn, request, time.second, 2, true)!
	assert resp.code == code_bad_option
}

fn test_block2_payload_must_fit_advertised_range() {
	assert !valid_block_payload(Block{ more: true, szx: 1 }, 31)
	assert valid_block_payload(Block{ more: true, szx: 1 }, 32)
	assert !valid_block_payload(Block{ szx: 1 }, 33)
	assert valid_block_payload(Block{ szx: 1 }, 4)
}

fn test_server_rejects_invalid_block_ranges() ! {
	mut server := new_server('127.0.0.1:0', block_handler)!
	defer { server.stop() }
	addr := server.local_addr()!
	mut options := uri_path_options('/echo')
	options << Block{ more: true }.option(opt_block1)
	short := server.process(Message{
		code:    code_post
		options: options
		payload: [u8(1)]
	}, addr)
	assert short.code == code_bad_option
	assert server.block1.len == 0
	for option in [Block{ num: 1 }.option(opt_block2),
		Option{ number: opt_block2, value: [u8(0), 0, 0, 0] }] {
		mut query := uri_path_options('/echo')
		query << option
		reply := server.process(Message{ code: code_post, options: query }, addr)
		assert reply.code == code_bad_option
	}
}

fn test_block2_followups_do_not_repeat_writes_or_mix_methods() ! {
	mut server := new_server('127.0.0.1:0', block_handler)!
	defer { server.stop() }
	addr := server.local_addr()!
	mut req := Message{
		code:    code_post
		options: uri_path_options('/large')
		token:   [u8(8)]
	}
	assert server.process(req, addr).code == code_content
	req.set_option(Block{ num: 1, szx: 6 }.option(opt_block2))
	expected := large_body()[1024..2048]
	assert server.process(req, addr).payload == expected
	req.code = code_put
	assert server.process(req, addr).code == code_bad_option
	server.block2.clear()
	req.code = code_post
	assert server.process(req, addr).code == code_bad_option
	req.code = code_get
	assert server.process(req, addr).payload == expected
}

fn test_block1_rejects_unmatched_continue() ! {
	mut socket := net.listen_udp('127.0.0.1:0')!
	mut client := new_client(socket.sock.address()!.str(), timeout: time.second, max_retransmit: 0)!
	defer {
		client.close() or {}
		socket.close() or {}
	}
	payload := []u8{len: 17}
	for path in ['/missing', '/wrong_number', '/wrong_size', '/no_more']! {
		t := spawn send_invalid_continue(mut socket)
		if _ := client.request(code_post, path, payload: payload, block_size: 16) {
			assert false
		} else {
			assert err.msg() == err_block_mismatch.msg(), path
		}
		t.wait()!
	}
}

fn send_invalid_continue(mut socket net.UdpConn) ! {
	mut buf := [1500]u8{}
	n, addr := socket.read(mut buf)!
	request := decode(buf[..n])!
	mut reply := response(code_continue, []u8{}, none)
	match request.uri_path() {
		'/wrong_number' { reply.set_option(Block{ num: 1, more: true }.option(opt_block1)) }
		'/wrong_size' { reply.set_option(Block{ szx: 1, more: true }.option(opt_block1)) }
		'/no_more' { reply.set_option(Block{}.option(opt_block1)) }
		else {}
	}
	reply.msg_type = .ack
	reply.message_id = request.message_id
	reply.token = request.token
	body := reply.encode()!
	socket.write_to(addr, body)!
}

fn test_server_resets_empty_confirmable_ping() ! {
	mut ts := start_observe_server()!
	defer { ts.stop() }
	mut socket := net.dial_udp(ts.address)!
	defer { socket.close() or {} }
	socket.set_read_deadline(time.now().add(time.second))
	socket.write([u8(0x40), 0, 0x12, 0x34])!
	mut buf := []u8{len: 16}
	n, _ := socket.read(mut buf) or {
		assert false, err.msg()
		return
	}
	assert buf[..n] == [u8(0x70), 0, 0x12, 0x34]
}

fn test_failed_observe_request_does_not_register_peer() ! {
	mut server := new_server('127.0.0.1:0', observe_handler)!
	defer { server.stop() }
	server.set_observable('/missing')
	mut req := Message{
		code:    code_get
		options: uri_path_options('/missing')
		token:   [u8(7)]
	}
	req.set_option(uint_option(opt_observe, 0))
	reply := server.process(req, server.local_addr()!)
	assert reply.code == code_not_found
	assert reply.option(opt_observe) == none
	assert server.observer_count('/missing') == 0
	assert server.notify('/missing', 'test'.bytes(), none)! == 0
}

fn test_failed_observe_refresh_removes_matching_registration() ! {
	mut server := new_server('127.0.0.1:0', observe_handler)!
	defer { server.stop() }
	server.set_observable('/temp')
	addr := server.local_addr()!
	mut req := Message{
		code:    code_get
		options: uri_path_options('/temp')
		token:   [u8(8)]
	}
	req.set_option(uint_option(opt_observe, 0))
	assert server.process(req, addr).code == code_content
	assert server.observer_count('/temp') == 1
	server.handler = fn (_ Message, _ net.Addr) Message {
		mut reply := response(code_not_found, []u8{}, none)
		reply.set_option(uint_option(opt_observe, 1))
		return reply
	}
	reply := server.process(req, addr)
	assert reply.option(opt_observe) == none
	assert server.observer_count('/temp') == 0
}

fn test_block_errors_remove_only_the_failed_observe_refresh() ! {
	mut server := new_server('127.0.0.1:0', observe_handler)!
	defer { server.stop() }
	server.set_observable('/temp')
	addr := server.local_addr()!
	mut req := Message{
		code:    code_get
		options: uri_path_options('/temp')
		token:   [u8(9)]
	}
	req.set_option(uint_option(opt_observe, 0))
	assert server.process(req, addr).code == code_content
	req.token = [u8(10)]
	for opt in [Block{ num: 1, szx: 0 }.option(opt_block2), Block{ more: true }.option(opt_block2),
		Block{ more: true }.option(opt_block1)] {
		assert server.process(req, addr).code == code_content
		assert server.observer_count('/temp') == 2
		mut refresh := req
		refresh.set_option(opt)
		reply := server.process(refresh, addr)
		assert reply.code == code_bad_option
		assert reply.option(opt_observe) == none
		assert server.observer_count('/temp') == 1
	}
}

fn test_block1_upload_negotiates_smaller_size() ! {
	mut socket := net.listen_udp('127.0.0.1:0')!
	mut client := new_client(socket.sock.address()!.str(), timeout: time.second, max_retransmit: 0)!
	defer {
		client.close() or {}
		socket.close() or {}
	}
	payload := []u8{len: 81, init: u8(index)}
	t := spawn acknowledge_smaller_blocks(mut socket)
	resp := client.request(code_post, '/upload', payload: payload, block_size: 64)!
	assert resp.code == code_changed
	received := t.wait()!
	assert received == payload
}

fn acknowledge_smaller_blocks(mut socket net.UdpConn) ![]u8 {
	mut buf := [1500]u8{}
	mut payload := []u8{}
	for num in [u32(0), 4, 5] {
		socket.set_read_deadline(time.now().add(2 * time.second))
		n, addr := socket.read(mut buf)!
		req := decode(buf[..n])!
		block := req.block(opt_block1) or { return error('missing Block1') }
		assert block.num == num
		assert block.size() == if num == 0 { 64 } else { 16 }
		assert block.more == (num != 5)
		payload << req.payload
		mut reply := response(if block.more { code_continue } else { code_changed }, []u8{}, none)
		reply.set_option(Block{ num: num, more: block.more }.option(opt_block1))
		reply.msg_type = .ack
		reply.message_id = req.message_id
		reply.token = req.token
		socket.write_to(addr, reply.encode()!)!
	}
	return payload
}

fn test_observe_sequence_freshness() {
	assert newer_notification(0xffffff, 0, time.second)
	assert !newer_notification(0, 0xffffff, time.second)
	assert !newer_notification(4, 4, time.second)
	assert !newer_notification(4, 3, 128 * time.second)
	assert newer_notification(4, 3, 129 * time.second)
	assert !newer_notification(0, 0x800000, time.second)
}

fn test_observe_filters_stale_replies_and_delivers_terminal_response() ! {
	mut socket := net.listen_udp('127.0.0.1:0')!
	mut client := new_client(socket.sock.address()!.str(), timeout: time.second)!
	defer {
		client.close() or {}
		socket.close() or {}
	}
	events := chan string{cap: 8}
	t := spawn send_observe_replies(mut socket)
	mut handle := client.observe('/resource', fn [events] (msg Message) {
		events <- msg.payload.bytestr()
	})!
	t.wait()!
	for expected in ['11', 'done'] {
		select {
			event := <-events {
				assert event == expected
			}
			2 * time.second {
				assert false, 'missing notification'
			}
		}
	}
	handle.state.done.wait()
	assert handle.state.stopped
	handle.cancel()!
}

fn send_observe_replies(mut socket net.UdpConn) ! {
	mut buf := [1500]u8{}
	n, addr := socket.read(mut buf)!
	req := decode(buf[..n])!
	for i, seq in [10, 9, 11, 11, 10, -1] {
		mut reply := response(code_content, if seq == -1 {
			'done'.bytes()
		} else {
			seq.str().bytes()
		}, none)
		reply.msg_type = if i == 0 { .ack } else { .non }
		reply.token = req.token
		reply.message_id = req.message_id + u16(i)
		if seq >= 0 { reply.set_option(uint_option(opt_observe, u32(seq))) }
		socket.write_to(addr, reply.encode()!)!
	}
}

fn test_failed_deregistration_finishes_observation() ! {
	mut ts := start_observe_server()!
	mut client := new_client(ts.address, timeout: time.second)!
	defer {
		client.close() or {}
		ts.stop()
	}
	handle := client.observe('/temp', fn (_ Message) {})!
	// An invalid token forces encoding to fail before a datagram can be sent.
	mut invalid := ObserveHandle{
		...handle
		token: []u8{len: 9}
	}
	invalid.cancel() or {
		assert invalid.state.stopped
		assert invalid.state.conn.sock.address() == none
		invalid.cancel()!
		return
	}
	assert false
}

fn test_server_keeps_recent_replies_when_full() ! {
	mut server := new_server('127.0.0.1:0', handle)!
	defer { server.stop() }
	for i in 0 .. 1025 {
		server.cache_reply(i.str(), [u8(i)])
	}
	assert server.seen.len == 1024
	assert '0' !in server.seen
	assert '1' in server.seen && '1023' in server.seen && '1024' in server.seen
}

fn test_server_survives_unencodable_observe_reply() ! {
	mut server := new_server('127.0.0.1:0', fn (request Message, addr net.Addr) Message {
		if request.uri_path() == '/bad' {
			return Message{
				code:    code_content
				options: [string_option(1, 'x'.repeat(65805))]
			}
		}
		return handle(request, addr)
	})!
	server.set_observable('/bad')
	address := server.local_addr()!.str()
	worker := spawn serve_server(mut server)
	defer {
		server.stop()
		worker.wait()
	}
	mut socket := net.dial_udp(address)!
	defer { socket.close() or {} }
	mut request := Message{
		msg_type:   .con
		message_id: 123
		code:       code_get
		token:      [u8(7)]
		options:    uri_path_options('/bad')
	}
	request.set_option(uint_option(opt_observe, 0))
	mut buf := []u8{len: 100}
	socket.set_read_deadline(time.now().add(time.second))
	for _ in 0 .. 2 {
		socket.write(request.encode()!)!
		n, _ := socket.read(mut buf)!
		reply := decode(buf[..n])!
		assert reply.code == code_internal_server_error
		assert reply.msg_type == .ack && reply.message_id == request.message_id
		assert reply.token == request.token
		assert server.observer_count('/bad') == 0
	}
	request.message_id++
	request.options = uri_path_options('/hello')
	socket.write(request.encode()!)!
	n, _ := socket.read(mut buf)!
	assert decode(buf[..n])!.code == code_content
}

fn test_notification_first_block_and_retry_schedule() ! {
	mut server := new_server('127.0.0.1:0', observe_handler, block_size: 32)!
	defer { server.stop() }
	server.set_observable('/temp')
	mut socket := net.dial_udp(server.local_addr()!.str())!
	defer { socket.close() or {} }
	mut request := Message{
		code:    code_get
		token:   [u8(5)]
		options: uri_path_options('/temp')
	}
	request.set_option(uint_option(opt_observe, 0))
	// The socket is bound to 0.0.0.0 on Windows, which can not be a destination there.
	peer := net.resolve_addrs('127.0.0.1:${socket.sock.address()!.port()!}', .ip, .udp)![0]
	assert server.process(request, peer).code == code_content
	payload := large_body()
	assert server.notify('/temp', payload, none)! == 1
	socket.set_read_deadline(time.now().add(time.second))
	mut buf := []u8{len: 256}
	n, _ := socket.read(mut buf)!
	msg := decode(buf[..n])!
	assert msg.payload == payload[..32]
	block := msg.block(opt_block2) or { panic('expected Block2') }
	assert block.num == 0 && block.size() == 32 && block.more
	request.remove_option(opt_observe)
	request.set_option(Block{ szx: block.szx, num: 1 }.option(opt_block2))
	next := server.process(request, peer)
	assert next.payload == payload[32..64]
	assert next.option(opt_observe) == none
	assert next.option(opt_etag) == msg.option(opt_etag)
	for attempt in 0 .. 4 {
		pending := server.notify_ids[msg.message_id] or { panic('missing retry') }
		assert pending.retries == attempt
		server.retry_notifications(pending.due)
		assert server.notify_ids[msg.message_id].delay == 2 * pending.delay
		count, _ := socket.read(mut buf)!
		assert decode(buf[..count])! == msg
	}
	server.retry_notifications(server.notify_ids[msg.message_id].due)
	assert server.notify_ids.len == 0
	assert server.observer_count('/temp') == 0
}

fn test_observe_refresh_supersedes_old_notification() ! {
	mut server := new_server('127.0.0.1:0', fn (_ Message, _ net.Addr) Message {
		return response(code_content, 'b'.repeat(64).bytes(), none)
	}, block_size: 32)!
	defer { server.stop() }
	server.set_observable('/value')
	peer := server.local_addr()!
	mut request := Message{ code: code_get, token: [u8(2)], options: uri_path_options('/value') }
	request.set_option(uint_option(opt_observe, 0))
	server.process(request, peer)
	assert server.notify('/value', 'a'.repeat(64).bytes(), none)! == 1
	assert server.notify_ids.len == 1
	assert server.process(request, peer).payload == 'b'.repeat(32).bytes()
	assert server.notify_ids.len == 0
	request.remove_option(opt_observe)
	request.set_option(Block{ num: 1, szx: 1 }.option(opt_block2))
	assert server.process(request, peer).payload == 'b'.repeat(32).bytes()
}

fn test_separate_observe_block_response() ! {
	mut socket := net.listen_udp('127.0.0.1:0')!
	mut client := new_client(socket.sock.address()!.str(), timeout: time.second)!
	defer {
		client.close() or {}
		socket.close() or {}
	}
	events := chan string{cap: 4}
	t := spawn send_separate_block(mut socket)
	mut handle := client.observe('/resource', fn [events] (msg Message) {
		events <- msg.payload.bytestr()
	})!
	t.wait()!
	defer { handle.cancel() or {} }
	for expected in ['c'.repeat(16) + 'b', 'next'] {
		select {
			event := <-events {
				assert event == expected
			}
			2 * time.second {
				assert false, 'missing notification'
			}
		}
	}
}

fn send_separate_block(mut socket net.UdpConn) ! {
	socket.set_read_deadline(time.now().add(3 * time.second))
	mut buf := [512]u8{}
	n, peer := socket.read(mut buf)!
	req := decode(buf[..n])!
	mut msg := Message{ msg_type: .ack, code: code_content, token: req.token, message_id: req.message_id }
	msg.set_option(uint_option(opt_observe, 0))
	socket.write_to(peer, msg.encode()!)!
	msg.msg_type = .non
	msg.message_id = 23
	msg.set_option(uint_option(opt_observe, 1))
	msg.set_option(Block{ more: true }.option(opt_block2))
	msg.payload = 'a'.repeat(16).bytes()
	socket.write_to(peer, msg.encode()!)!
	count, _ := socket.read(mut buf)!
	old := decode(buf[..count])!
	msg.message_id = 26
	msg.set_option(uint_option(opt_observe, 2))
	msg.payload = 'c'.repeat(16).bytes()
	socket.write_to(peer, msg.encode()!)!
	second, _ := socket.read(mut buf)!
	follow := decode(buf[..second])!
	assert old.token != follow.token
	ack := Message{ msg_type: .ack, message_id: follow.message_id }
	socket.write_to(peer, ack.encode()!)!
	msg.remove_option(opt_observe)
	msg.set_option(Block{ num: 1 }.option(opt_block2))
	msg.token = old.token
	msg.payload = 'old'.bytes()
	msg.message_id = 27
	socket.write_to(peer, msg.encode()!)!
	msg.token = follow.token
	msg.payload = 'b'.bytes()
	msg.msg_type = .con
	msg.message_id = 24
	socket.write_to(peer, msg.encode()!)!
	size, _ := socket.read(mut buf)!
	assert decode(buf[..size])!.message_id == 24
	msg.remove_option(opt_block2)
	msg.set_option(uint_option(opt_observe, 3))
	msg.token = req.token
	msg.message_id = 25
	msg.payload = 'next'.bytes()
	socket.write_to(peer, msg.encode()!)!
}
