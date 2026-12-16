module coap

import net
import time

fn large_body() []u8 {
	mut body := []u8{cap: 3000}
	for i in 0 .. 3000 {
		body << u8(i % 251)
	}
	return body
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

fn serve_block(mut server Server) {
	server.serve() or {}
}

struct BlockServer {
mut:
	server &Server = unsafe { nil }
	port   int
}

fn start_block_server(options ServerOptions) !BlockServer {
	mut server := new_server('127.0.0.1:0', block_handler, options)!
	port := server.local_addr()!.str().all_after_last(':').int()
	spawn serve_block(mut server)
	return BlockServer{
		server: server
		port:   port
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
		ts.server.stop()
	}
	mut conn := net.dial_udp('127.0.0.1:${ts.port}')!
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
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
	}
	resp := client.get('/large')!
	assert resp.code == code_content
	assert resp.payload == large_body()
	block := resp.block(opt_block2) or { panic('missing option') }
	assert !block.more
}

fn test_block1_upload() ! {
	mut ts := start_block_server(ServerOptions{})!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
	}
	resp := client.post('/upload', large_body(), ?u16(format_application_octet_stream))!
	assert resp.code == code_changed
	assert resp.payload.bytestr().int() == large_body().len
}

fn test_blockwise_roundtrip_echo() ! {
	mut ts := start_block_server(ServerOptions{})!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
	}
	resp := client.post('/echo', large_body(), ?u16(format_application_octet_stream))!
	assert resp.code == code_changed
	assert resp.payload == large_body()
}

fn test_block2_reassembly_cap() ! {
	mut ts := start_block_server(ServerOptions{})!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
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
		ts.server.stop()
	}
	mut conn := net.dial_udp('127.0.0.1:${ts.port}')!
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
		payload:    'abc'.bytes()
	}
	resp := exchange_on(mut conn, request, time.second, 2, true)!
	assert resp.code == code_request_entity_incomplete
}

fn test_block1_reassembly_cap() ! {
	mut ts := start_block_server(ServerOptions{ max_block_payload: 256 })!
	mut client := new_client('127.0.0.1:${ts.port}', ClientOptions{
		timeout: time.second
	})!
	defer {
		client.close() or {}
		ts.server.stop()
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
		ts.server.stop()
	}
	mut conn := net.dial_udp('127.0.0.1:${ts.port}')!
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
	assert server.process(req, addr).payload == large_body()[1024..2048]
	req.code = code_put
	assert server.process(req, addr).code == code_bad_option
	server.block2.clear()
	req.code = code_post
	assert server.process(req, addr).code == code_bad_option
	req.code = code_get
	assert server.process(req, addr).payload == large_body()[1024..2048]
}

fn test_block1_rejects_unmatched_continue() ! {
	mut socket := net.listen_udp('127.0.0.1:0')!
	mut client := new_client(socket.sock.address()!.str(), timeout: time.second, max_retransmit: 0)!
	defer {
		client.close() or {}
		socket.close() or {}
	}
	for path in ['/missing', '/wrong_number', '/wrong_size', '/no_more'] {
		t := spawn send_invalid_continue(mut socket)
		if _ := client.request(code_post, path, payload: []u8{len: 17}, block_size: 16) {
			assert false
		} else {
			assert err.msg() == err_block_mismatch.msg(), path
		}
		t.wait()!
	}
}

fn send_invalid_continue(mut socket net.UdpConn) ! {
	mut buf := []u8{len: 1500}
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
