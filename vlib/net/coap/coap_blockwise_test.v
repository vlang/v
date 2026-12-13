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
