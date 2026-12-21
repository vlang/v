module mcp

import net.http
import time

fn test_encode_header_value_follows_the_spec_examples() {
	assert encode_header_value('us-west1') == 'us-west1'
	assert encode_header_value('us west 1') == 'us west 1'
	assert encode_header_value('') == ''
	assert encode_header_value('Hello, 世界') == '=?base64?SGVsbG8sIOS4lueVjA==?='
	assert encode_header_value(' padded ') == '=?base64?IHBhZGRlZCA=?='
	assert encode_header_value(' us-west1') == '=?base64?IHVzLXdlc3Qx?='
	assert encode_header_value('us-west1 ') == '=?base64?dXMtd2VzdDEg?='
	assert encode_header_value('line1\nline2') == '=?base64?bGluZTEKbGluZTI=?='
	assert encode_header_value('line1\r\nline2') == '=?base64?bGluZTENCmxpbmUy?='
	assert encode_header_value('\tindented') == '=?base64?CWluZGVudGVk?='
	assert encode_header_value('日本語') == '=?base64?5pel5pys6Kqe?='
	// A plain value shaped like the sentinel is encoded too.
	assert encode_header_value('=?base64?literal?=') == '=?base64?PT9iYXNlNjQ/bGl0ZXJhbD89?='
	// Even when its markers overlap.
	assert encode_header_value('=?base64?=') == '=?base64?PT9iYXNlNjQ/PQ==?='
}

fn test_decode_header_value_reads_the_sentinel_strictly() {
	assert decode_header_value('=?base64?SGVsbG8=?=')! == 'Hello'
	assert decode_header_value('=?base64?SGVsbG8sIOS4lueVjA==?=')! == 'Hello, 世界'
	assert decode_header_value('=?base64??=')! == ''
	// Without both markers, or with other markers, a value is literal.
	assert decode_header_value('SGVsbG8=')! == 'SGVsbG8='
	assert decode_header_value('=?base64?SGVsbG8=')! == '=?base64?SGVsbG8='
	assert decode_header_value('=?BASE64?SGVsbG8=?=')! == '=?BASE64?SGVsbG8=?='
	assert decode_header_value('a\tb')! == 'a\tb'
	// Overlapping markers wrap no payload: the value is literal.
	assert decode_header_value('=?base64?=')! == '=?base64?='
	for invalid in ['=?base64?SGVsbG8?=', '=?base64?SGVs!!!bG8=?=', '=?base64?SGVsbG9=?=', 'café',
		'a\x00b', 'a\x7fb'] {
		if value := decode_header_value(invalid) {
			assert false, 'accepted ${invalid} as ${value}'
		}
	}
	for value in ['us-west1', 'Hello, 世界', ' padded ', 'line1\r\nline2', '=?base64?literal?=',
		'=?base64?='] {
		assert decode_header_value(encode_header_value(value))! == value
	}
}

fn new_header_test_server() !&Server {
	mut server_value := new_server(name: 'headers', version: '1.0.0')
	mut server := &server_value
	server.add_resource(Resource{
		uri:  'file:///café.txt'
		name: 'cafe'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [ResourceContents{
				uri:  uri
				text: 'ok'
			}]
		}
	})!
	return server
}

// header_test_post sends a 2026-07-28 POST of `method` with `params`, the
// given `Mcp-Name` header and any `extra` headers.
fn header_test_post(mut server Server, method string, params string, mcp_name string, extra map[string]string) http.Response {
	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	header.set_custom(mcp_protocol_version_header, protocol_version_2026_07_28) or {}
	header.set_custom(mcp_method_header, method) or {}
	if mcp_name != '' {
		header.add_custom(mcp_name_header, mcp_name) or {}
	}
	for key, value in extra {
		header.add_custom(key, value) or {}
	}
	meta := '"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":{}}'
	body := Request{
		id:     encode_id(1)
		method: method
		params: merge_params(params, meta)
	}.encode()
	return server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   body
		header: header
	})
}

fn test_server_decodes_a_base64_mcp_name() {
	mut server := new_header_test_server()!
	params := '{"uri":"file:///café.txt"}'
	mut response := header_test_post(mut server, 'resources/read', params, encode_header_value('file:///café.txt'),
		{})
	assert response.status_code == 200, response.body
	assert decode_response(response.body)!.result.contains('"text":"ok"')
	// The raw UTF-8 name is not a valid header value.
	response = header_test_post(mut server, 'resources/read', params, 'file:///café.txt', {})
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code
	// Neither is a sentinel that is not canonical Base64.
	response = header_test_post(mut server, 'resources/read', params, '=?base64?ZmlsZTovLy9jYWbDqS50eHQ?=',
		{})
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code
	// A sentinel-shaped body value only matches its encoded form.
	response = header_test_post(mut server, 'prompts/get', '{"name":"=?base64?abc?="}', '=?base64?abc?=',
		{})
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code
}

fn test_server_rejects_a_repeated_mcp_name_or_mcp_method() {
	mut server := new_header_test_server()!
	params := '{"uri":"file:///café.txt"}'
	name := encode_header_value('file:///café.txt')
	// A second field line, whatever the case of its name, makes the combined
	// value `<first>, <second>`, which no longer matches the body.
	for extra in [{
		'mcp-name': 'file:///other.txt'
	}, {
		'Mcp-Name': name
	}, {
		'mcp-method': 'tools/call'
	}, {
		'Mcp-Method': 'resources/read'
	}] {
		response := header_test_post(mut server, 'resources/read', params, name, extra)
		assert response.status_code == 400, '${extra}'
		decoded := decode_response(response.body)!
		assert decoded.error.code == header_mismatch.code
		assert decoded.error.message.contains('more than once'), decoded.error.message
	}
	response := header_test_post(mut server, 'resources/read', params, name, {})
	assert response.status_code == 200, response.body
}

// HeaderRecorder answers every 2026-07-28 request with an empty result and
// records the `Mcp-Name` header each one carried.
struct HeaderRecorder {
mut:
	names chan string
}

fn (mut h HeaderRecorder) handle(req http.Request) http.Response {
	envelope := decode_envelope(req.data) or { MessageEnvelope{} }
	if envelope.method != 'server/discover' {
		h.names <- req.header.get_custom(mcp_name_header) or { '<missing>' }
	}
	mut resp := http.new_response(
		body: '{"jsonrpc":"2.0","id":${envelope.id},"result":{"supportedVersions":["2026-07-28"],"capabilities":{}}}'
	)
	resp.header.set(.content_type, 'application/json')
	return resp
}

fn test_client_encodes_an_mcp_name_that_is_not_plain_ascii() {
	names := chan string{cap: 8}
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              HeaderRecorder{
			names: names
		}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	mut client := connect_2026('http://${host.addr}/mcp')!
	client.request_message('resources/read', {
		'uri': 'file:///café.txt'
	})!
	client.request_message('prompts/get', {
		'name': '=?base64?abc?='
	})!
	client.request_message('prompts/get', {
		'name': 'line1\nline2'
	})!
	client.request_message('prompts/get', {
		'name': 'plain'
	})!
	mut received := []string{}
	for _ in 0 .. 4 {
		received << <-names
	}
	assert received == ['=?base64?ZmlsZTovLy9jYWbDqS50eHQ=?=', '=?base64?PT9iYXNlNjQ/YWJjPz0=?=',
		'=?base64?bGluZTEKbGluZTI=?=', 'plain']
	client.close()
	host.close()
}

fn test_client_and_server_agree_on_an_encoded_mcp_name() {
	mut server := new_header_test_server()!
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	mut client := connect_2026('http://${server.http_server.addr}/mcp')!
	result := client.request[map[string]string, ReadResourceResult]('resources/read', {
		'uri': 'file:///café.txt'
	})!
	assert result.contents[0].text == 'ok'
	client.close()
	server.close()
}
