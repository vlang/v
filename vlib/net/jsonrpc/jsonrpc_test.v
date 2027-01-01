module jsonrpc

import json2 as json

fn test_internal_error_code() {
	assert internal_error.code() == -32603
}

fn test_string_params_and_results_are_escaped() {
	id := 'str'
	method := 'echo'
	params := 'a"b\\c'
	req := new_request(method, params, id)
	dec_req := decode_request(req.encode())!
	assert dec_req.decode_params[string]()! == params

	resp := new_response(params, ResponseError{}, id)
	dec_resp := decode_response(resp.encode())!
	assert dec_resp.decode_result[string]()! == params
}

fn test_try_decode_encode() {
	obj_data := {
		'key': 'value'
	}
	mut enc_data := try_encode[map[string]string](obj_data)
	assert enc_data == json.encode(obj_data)
	assert try_decode[map[string]string](enc_data)! == obj_data

	str_data := 'string'
	enc_data = try_encode[string](str_data)
	assert enc_data == '"${str_data}"'
	assert try_decode[string](enc_data)! == str_data

	bool_data := true
	enc_data = try_encode[bool](bool_data)
	assert enc_data == bool_data.str()
	assert try_decode[bool](enc_data)! == bool_data

	int_data := 123
	enc_data = try_encode[int](int_data)
	assert enc_data == int_data.str()
	assert try_decode[int](enc_data)! == int_data

	null_data := null
	enc_data = try_encode[Null](null_data)
	assert enc_data == null_data.str()
	assert try_decode[Null](enc_data)! == null_data

	empty_data := empty
	enc_data = try_encode[Empty](empty)
	assert enc_data == empty_data.str()
	assert try_decode[Empty](enc_data)! == empty_data
}

fn test_request_obj_params() {
	id := 'obj'
	method := 'params.' + id
	params := {
		'key': 'value'
	}
	mut req := new_request(method, params, id)
	assert req.jsonrpc == version
	assert req.method == method
	assert req.params == json.encode(params)
	assert req.id == id

	enc_req := req.encode()
	assert enc_req == '{"jsonrpc":"${version}","method":"${method}","params":${json.encode(params)},"id":"${id}"}'

	assert req.decode_params[map[string]string]()! == params

	dec_req := decode_request(enc_req)!
	assert req.jsonrpc == dec_req.jsonrpc
	assert req.method == dec_req.method
	assert req.params == dec_req.params
	assert req.id == dec_req.id
}

fn test_request_notification() {
	id := ''
	method := 'req.notif'
	params := 'notif'
	mut req := new_request(method, params, id)
	assert req.jsonrpc == version
	assert req.method == method
	assert req.params == '"${params}"'
	assert req.id == id

	assert req.encode() == '{"jsonrpc":"${version}","method":"${method}","params":"${params}"}'
	assert req.decode_params[string]()! == params
}

fn test_request_empty_params() {
	id := ''
	method := 'req.empty'
	params := empty
	mut req := new_request(method, params, id)
	assert req.jsonrpc == version
	assert req.method == method
	assert req.params == params.str()
	assert req.id == id

	assert req.encode() == '{"jsonrpc":"${version}","method":"${method}"}'
	assert req.decode_params[Empty]()! == params
}

fn test_request_batch() {
	n_id := ''
	n_method := 'req.notif'
	n_params := 'notif'
	mut notif := new_request(n_method, n_params, n_id)

	r_id := 'obj'
	r_method := 'params.obj'
	r_params := {
		'key': 'value'
	}
	mut req := new_request(r_method, r_params, r_id)

	batch := [notif, req]
	enc_batch := batch.encode_batch()
	assert enc_batch == '[{"jsonrpc":"${version}","method":"${n_method}","params":"${n_params}"},{"jsonrpc":"${version}","method":"${r_method}","params":${json.encode(r_params)},"id":"${r_id}"}]'

	assert decode_batch_request(enc_batch)! == batch
}

fn test_response_obj_result() {
	id := 'obj'
	result := {
		'key': 'value'
	}
	mut resp := new_response(result, ResponseError{}, id)
	assert resp.jsonrpc == version
	assert resp.result == json.encode(result)
	assert resp.error == ResponseError{}
	assert resp.id == id

	enc_resp := resp.encode()
	assert enc_resp == '{"jsonrpc":"${version}","result":${json.encode(result)},"id":"${id}"}'

	assert resp.decode_result[map[string]string]()! == result

	dec_resp := decode_response(enc_resp)!
	assert resp.jsonrpc == dec_resp.jsonrpc
	assert resp.result == dec_resp.result
	assert resp.error == dec_resp.error
	assert resp.id == dec_resp.id
}

fn test_response_error() {
	id := 'error'
	result := 'should be null'
	err := parse_error
	mut resp := new_response(result, err, id)
	assert resp.jsonrpc == version
	assert resp.result == ''
	assert resp.error == parse_error
	assert resp.id == id

	enc_resp := resp.encode()
	assert enc_resp == '{"jsonrpc":"${version}","error":${json.encode(err)},"id":"${id}"}'

	assert resp.decode_result[Empty]()! == empty

	dec_resp := decode_response(enc_resp)!
	assert resp.jsonrpc == dec_resp.jsonrpc
	assert resp.result == dec_resp.result
	assert resp.error == dec_resp.error
	assert resp.id == dec_resp.id
}

fn test_response_null_id() {
	id := ''
	result := 'should be null'
	err := parse_error
	mut resp := new_response(result, err, id)
	assert resp.jsonrpc == version
	assert resp.result == ''
	assert resp.error == parse_error
	assert resp.id == id

	enc_resp := resp.encode()
	assert enc_resp == '{"jsonrpc":"${version}","error":${json.encode(err)},"id":${null.str()}}'

	assert resp.decode_result[Empty]()! == empty

	dec_resp := decode_response(enc_resp)!
	assert resp.jsonrpc == dec_resp.jsonrpc
	assert resp.result == dec_resp.result
	assert resp.error == dec_resp.error
	assert resp.id == dec_resp.id
}

fn test_response_batch() {
	r_id := 'obj'
	r_err := ResponseError{}
	r_result := {
		'key': 'value'
	}
	mut r_resp := new_response(r_result, r_err, r_id)

	e_id := ''
	e_result := 'should be null'
	e_err := parse_error
	mut e_resp := new_response(e_result, e_err, e_id)

	batch := [r_resp, e_resp]
	enc_batch := batch.encode_batch()
	assert enc_batch == '[{"jsonrpc":"${version}","result":${json.encode(r_result)},"id":"${r_id}"},{"jsonrpc":"${version}","error":${json.encode(e_err)},"id":${null.str()}}]'

	assert decode_batch_response(enc_batch)! == batch
}

struct StringRW {
mut:
	buf []u8 = []u8{cap: 4096}
}

fn (mut s StringRW) read(mut buf []u8) !int {
	n := copy(mut buf, s.buf)
	s.buf.clear()
	return n
}

fn (mut s StringRW) write(buf []u8) !int {
	s.buf << buf
	return buf.len
}

fn write_test_request(mut srv Server, req Request) ! {
	encoded := req.encode()
	// StringRW.write copies the bytes before the encoded string goes out of scope.
	data := unsafe { encoded.str.vbytes(encoded.len) }
	srv.stream.write(data)!
}

struct KVItem {
	key   string
	value string
}

fn handle_test(req &Request, mut wr ResponseWriter) {
	p := req.decode_params[KVItem]() or {
		wr.write_error(invalid_params)
		return
	}

	wr.write(p)
}

fn test_server_request_response() {
	mut stream := StringRW{}
	mut srv := new_server(ServerConfig{
		stream:  stream
		handler: handle_test
	})

	id := 'req'
	method := 'kv.item'
	params := KVItem{
		key:   'foo'
		value: 'bar'
	}
	write_test_request(mut srv, new_request(method, params, id))!

	srv.respond()!

	mut enc_resp := []u8{len: 4096}
	srv.stream.read(mut enc_resp)!
	resp := decode_response(enc_resp.bytestr())!

	assert resp.jsonrpc == version
	assert resp.decode_result[KVItem]()! == params
	assert resp.error == ResponseError{}
	assert resp.id == id
}

fn test_server_router_request_response() {
	mut r := Router{}
	method := 'kv.item'
	r.register(method, handle_test)
	mut stream := StringRW{}
	mut srv := new_server(ServerConfig{
		stream:  stream
		handler: r.handle_jsonrpc
	})

	id := 'req'
	params := KVItem{
		key:   'foo'
		value: 'bar'
	}
	write_test_request(mut srv, new_request(method, params, id))!

	srv.respond()!

	mut enc_resp := []u8{len: 4096}
	srv.stream.read(mut enc_resp)!
	mut resp := decode_response(enc_resp.bytestr())!

	assert resp.jsonrpc == version
	assert resp.decode_result[KVItem]()! == params
	assert resp.error == ResponseError{}
	assert resp.id == id

	write_test_request(mut srv, new_request('unknown', params, id))!

	srv.respond()!

	enc_resp = []u8{len: 4096}
	srv.stream.read(mut enc_resp)!
	resp = decode_response(enc_resp.bytestr())!

	assert resp.jsonrpc == version
	assert resp.decode_result[Empty]()! == empty
	assert resp.error == method_not_found
	assert resp.id == id
}

struct ChunkStream {
mut:
	input  []u8
	output []u8
	chunk  int
}

fn (mut s ChunkStream) read(mut buf []u8) !int {
	n := if s.input.len < s.chunk { s.input.len } else { s.chunk }
	count := copy(mut buf, s.input[..n])
	s.input.delete_many(0, count)
	return count
}

fn (mut s ChunkStream) write(buf []u8) !int {
	s.output << buf
	return buf.len
}

fn test_fragmented_and_coalesced_rpc_messages() ! {
	item := KVItem{ key: 'k', value: 'a'.repeat(5000) + '"}][{' }
	response := new_response(item, ResponseError{}, '1').encode()
	mut client := new_client(
		stream: &ChunkStream{ input: (response + '\n[' + response + ']').bytes(), chunk: 257 }
	)
	assert client.request('get', item, '1')!.decode_result[KVItem]()! == item
	assert client.batch([new_request('get', item, '1')])![0].decode_result[KVItem]()! == item
	request := new_request('get', item, '1').encode()
	mut stream := &ChunkStream{ input: ('  ' + request + request).bytes(), chunk: 251 }
	mut server := new_server(stream: stream, handler: handle_test)
	for _ in 0 .. 2 {
		server.respond()!
		assert decode_response(stream.output.bytestr())!.decode_result[KVItem]()! == item
		stream.output.clear()
	}
}

fn test_framed_rpc_messages() ! {
	item := KVItem{ key: 'k', value: 'text' }
	response := new_response(item, ResponseError{}, '1').encode()
	input := 'Content-Length: ${response.len}\r\n\r\n${response}Content-Length: ${response.len + 2}\r\n\r\n[${response}]'
	for chunk in [1, 4096] {
		mut client := new_client(stream: &ChunkStream{ input: input.bytes(), chunk: chunk })
		assert client.request('get', item, '1')!.decode_result[KVItem]()! == item
		assert client.batch([new_request('get', item, '1')])![0].decode_result[KVItem]()! == item
	}
}

fn test_rejected_headers_do_not_repeat() ! {
	item := KVItem{ key: 'k', value: 'v' }
	request := '  ' + new_request('get', item, '1').encode()
	input := 'Content-Length: no\r\n\r\nContent-Type: json\r\n\r\nContent-Length: ${request.len}\r\n\r\n${request}'
	mut stream := &ChunkStream{ input: input.bytes(), chunk: 4096 }
	mut server := new_server(stream: stream, handler: handle_test)
	for reason in ['invalid', 'missing'] {
		server.respond() or {
			assert err.msg().contains(reason)
			continue
		}
		assert false
	}
	server.respond()!
	assert decode_response(stream.output.bytestr())!.decode_result[KVItem]()! == item
}

fn test_internal_error_code() {
	assert internal_error.code() == -32603
}

fn test_request_string_params_escaped() {
	req := new_request('m', 'say "hi"\n', '1')
	enc := req.encode()
	assert enc.contains('"params":"say \\"hi\\"\\n"')
	dec := decode_request(enc)!
	assert dec.decode_params[string]()! == 'say "hi"\n'
}

fn test_response_string_result_unescaped() {
	resp := new_response('a\n"b"', ResponseError{}, '1')
	enc := resp.encode()
	dec := decode_response(enc)!
	assert dec.decode_result[string]()! == 'a\n"b"'
}

fn handle_echo(req &Request, mut wr ResponseWriter) {
	p := req.decode_params[string]() or {
		wr.write_error(invalid_params)
		return
	}
	wr.write(p)
}

fn test_server_single_item_batch() {
	mut stream := StringRW{}
	batch := '[{"jsonrpc":"2.0","method":"m","params":"hi","id":"1"}]'
	stream.write(batch.bytes())!
	mut srv := new_server(ServerConfig{
		stream:  stream
		handler: handle_echo
	})
	srv.respond()!
	mut enc_resp := []u8{len: 4096}
	srv.stream.read(mut enc_resp)!
	resp_str := enc_resp.bytestr().trim_right('\0')
	assert resp_str.starts_with('[')
	assert resp_str.ends_with(']')
	resps := decode_batch_response(resp_str)!
	assert resps.len == 1
	assert resps[0].id == '1'
	assert resps[0].decode_result[string]()! == 'hi'
}

fn test_server_empty_batch_returns_invalid_request() {
	mut stream := StringRW{}
	stream.write('[]'.bytes())!
	mut srv := new_server(ServerConfig{
		stream:  stream
		handler: handle_echo
	})
	srv.respond() or {}
	mut enc_resp := []u8{len: 4096}
	srv.stream.read(mut enc_resp)!
	resp := decode_response(enc_resp.bytestr())!
	assert resp.error.code == invalid_request.code
	assert resp.id == ''
}

fn test_server_notification_batch_no_response() {
	mut stream := StringRW{}
	batch := '[{"jsonrpc":"2.0","method":"m","params":"a"},{"jsonrpc":"2.0","method":"m","params":"b"}]'
	stream.write(batch.bytes())!
	mut srv := new_server(ServerConfig{
		stream:  stream
		handler: handle_echo
	})
	srv.respond()!
	mut enc_resp := []u8{len: 4096}
	n := srv.stream.read(mut enc_resp)!
	assert n == 0
}

fn handle_error(_ &Request, mut wr ResponseWriter) {
	wr.write_error(method_not_found)
}

fn test_server_notification_error_no_response() {
	mut stream := StringRW{}
	req := '{"jsonrpc":"2.0","method":"missing","params":"x"}'
	stream.write(req.bytes())!
	mut srv := new_server(ServerConfig{
		stream:  stream
		handler: handle_error
	})
	srv.respond()!
	mut enc_resp := []u8{len: 4096}
	n := srv.stream.read(mut enc_resp)!
	assert n == 0
}

fn test_mixed_batch_omits_notification_errors() ! {
	mut stream := &ChunkStream{
		input: '[{"jsonrpc":"2.0","method":"m","params":"a","id":"1"},{"jsonrpc":"2.0","method":"m"},{"jsonrpc":"2.0","method":"m","params":"b","id":"2"}]'.bytes()
		chunk: 64
	}
	mut server := new_server(stream: stream, handler: handle_echo)
	server.respond()!
	responses := decode_batch_response(stream.output.bytestr())!
	assert responses.map(it.id) == ['1', '2']
}

fn reject_second_request(req &Request) ! {
	if req.id == '2' { return invalid_params }
}

fn test_interceptor_error_flushes_batch() ! {
	mut stream := &ChunkStream{
		input: '[{"jsonrpc":"2.0","method":"m","params":"a","id":"1"},{"jsonrpc":"2.0","method":"m","id":"2"},{"jsonrpc":"2.0","method":"m","params":"c","id":"3"}]'.bytes()
		chunk: 64
	}
	mut server := new_server(
		stream:       stream
		handler:      handle_echo
		interceptors: Interceptors{ request: [RequestInterceptor(reject_second_request)] }
	)
	server.respond() or {
		responses := decode_batch_response(stream.output.bytestr())!
		assert responses.map(it.id) == ['1', '2', '3']
		assert responses[1].error.code == invalid_params.code
		assert responses[2].decode_result[string]()! == 'c'
		return
	}
	assert false
}

struct UnknownInterceptor {}

fn test_server_is_interceptor_enabled() ! {
	server := new_server(
		stream:       &ChunkStream{}
		handler:      handle_echo
		interceptors: Interceptors{ request: [RequestInterceptor(reject_second_request)] }
	)
	assert server.is_interceptor_enabled[RequestInterceptor]()
	assert !server.is_interceptor_enabled[EventInterceptor]()
	assert !server.is_interceptor_enabled[EncodedRequestInterceptor]()
	assert !server.is_interceptor_enabled[ResponseInterceptor]()
	assert !server.is_interceptor_enabled[EncodedResponseInterceptor]()
	assert !server.is_interceptor_enabled[UnknownInterceptor]()
	callback := server.interceptors.get_interceptor[RequestInterceptor]() or {
		return error('missing request interceptor')
	}
	req := new_request('m', Empty{}, '2')
	(*callback)(&req) or {
		assert err.msg() == invalid_params.msg()
		return
	}
	assert false
}
