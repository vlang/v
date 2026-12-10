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
