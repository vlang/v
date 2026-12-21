module mcp

import json2 as json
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

const region_tool_schema = '{"type":"object","properties":{"region":{"type":"string","x-mcp-header":"Region"},"priority":{"type":"integer","x-mcp-header":"Priority"},"verbose":{"type":"boolean","x-mcp-header":"Verbose"},"target":{"type":"object","properties":{"zone":{"type":"string","x-mcp-header":"Zone"}}},"query":{"type":"string"}},"required":["region"]}'

fn noop_tool(_ Context, _ string) !ToolResult {
	return tool_text_result('ok')
}

fn test_add_tool_rejects_invalid_x_mcp_header_annotations() {
	mut server := new_server(name: 'headers', version: '1.0.0')
	for name, schema in {
		'empty':          '{"type":"object","properties":{"v":{"type":"string","x-mcp-header":""}}}'
		'not_a_string':   '{"type":"object","properties":{"v":{"type":"string","x-mcp-header":7}}}'
		'object':         '{"type":"object","properties":{"v":{"type":"object","x-mcp-header":"Data"}}}'
		'array':          '{"type":"object","properties":{"v":{"type":"array","items":{"type":"string"},"x-mcp-header":"Items"}}}'
		'null':           '{"type":"object","properties":{"v":{"type":"null","x-mcp-header":"Nil"}}}'
		'number':         '{"type":"object","properties":{"v":{"type":"number","x-mcp-header":"Score"}}}'
		'untyped':        '{"type":"object","properties":{"v":{"enum":["a"],"x-mcp-header":"Pick"}}}'
		'same_case':      '{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"Region"},"b":{"type":"string","x-mcp-header":"Region"}}}'
		'other_case':     '{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"MyField"},"b":{"type":"string","x-mcp-header":"myfield"}}}'
		'space':          '{"type":"object","properties":{"v":{"type":"string","x-mcp-header":"My Region"}}}'
		'colon':          '{"type":"object","properties":{"v":{"type":"string","x-mcp-header":"Region:Primary"}}}'
		'non_ascii':      '{"type":"object","properties":{"v":{"type":"string","x-mcp-header":"Région"}}}'
		'control':        '{"type":"object","properties":{"v":{"type":"string","x-mcp-header":"Region\\t1"}}}'
		'root':           '{"type":"object","x-mcp-header":"Root"}'
		'items':          '{"type":"object","properties":{"v":{"type":"array","items":{"type":"string","x-mcp-header":"Item"}}}}'
		'any_of':         '{"type":"object","properties":{"v":{"anyOf":[{"type":"string","x-mcp-header":"Choice"}]}}}'
		'defs':           '{"type":"object","\$defs":{"r":{"type":"string","x-mcp-header":"Ref"}},"properties":{"v":{"\$ref":"#/\$defs/r"}}}'
		'condition':      '{"type":"object","if":{"properties":{"v":{"type":"string","x-mcp-header":"If"}}}}'
		'pattern':        '{"type":"object","patternProperties":{"^v":{"type":"string","x-mcp-header":"Pattern"}}}'
		'under_unusable': '{"type":"object","properties":{"v":{"type":"array","items":{"type":"object","properties":{"w":{"type":"string","x-mcp-header":"Deep"}}}}}}'
		'dependencies':   '{"type":"object","properties":{"a":{"type":"string"}},"dependencies":{"a":{"properties":{"b":{"type":"string","x-mcp-header":"B"}}}}}'
	} {
		if _ := server.add_tool(Tool{ name: name, input_schema: schema }, noop_tool) {
			assert false, 'accepted tool `${name}`'
		} else {
			assert err.msg().contains('x-mcp-header'), err.msg()
			assert err.msg().contains('tool `${name}`'), err.msg()
		}
	}
	// A name shared with a standard header, nested `properties`, and data
	// that merely holds an `x-mcp-header` key are all valid.
	server.add_tool(Tool{
		name:         'valid'
		input_schema: '{"type":"object","properties":{"m":{"type":"string","x-mcp-header":"Method"},"o":{"type":"object","properties":{"z":{"type":"boolean","x-mcp-header":"Z"}},"default":{"x-mcp-header":"Data"}},"x-mcp-header":{"type":"string","const":"x"}}}'
	}, noop_tool)!
	// So is a property named `x-mcp-header` in the keywords that map property
	// names to other property names or to subschemas.
	for name, schema in {
		'dependent_required':  '{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"A"}},"dependentRequired":{"x-mcp-header":["a"]}}'
		'dependencies_names':  '{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"A"}},"dependencies":{"x-mcp-header":["a"]}}'
		'dependencies_schema': '{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"A"}},"dependencies":{"x-mcp-header":{"required":["a"]}}}'
		'dependent_schemas':   '{"type":"object","properties":{"a":{"type":"string","x-mcp-header":"A"}},"dependentSchemas":{"x-mcp-header":{"required":["a"]}}}'
	} {
		server.add_tool(Tool{ name: name, input_schema: schema }, noop_tool)!
		assert parse_param_headers(schema)!.map(it.header()) == ['Mcp-Param-A'], name
	}
	server.add_tool(Tool{ name: 'region', input_schema: region_tool_schema }, noop_tool)!
	headers := parse_param_headers(region_tool_schema)!
	assert headers.map(it.header()) == ['Mcp-Param-Region', 'Mcp-Param-Priority', 'Mcp-Param-Verbose',
		'Mcp-Param-Zone']
	assert headers[3].path == ['target', 'zone']
}

// call_region sends a 2026-07-28 `tools/call` of the `region` tool with the
// given arguments and `Mcp-Param-*` headers, and returns the HTTP status and
// the JSON-RPC error code of the answer.
fn call_region(mut server Server, arguments string, headers map[string]string) (int, int) {
	response := header_test_post(mut server, 'tools/call', '{"name":"region","arguments":${arguments}}',
		'region', headers)
	decoded := decode_response(response.body) or { return response.status_code, -1 }
	return response.status_code, decoded.error.code
}

fn test_server_rejects_a_repeated_mcp_param_header() {
	mut server := new_header_test_server()!
	server.add_tool(Tool{ name: 'region', input_schema: region_tool_schema }, noop_tool)!
	// Two field lines combine into `us, evil` (RFC 9110), whatever the case of
	// their names and even when the first one matches the body.
	for second in ['evil', 'us'] {
		status, code := call_region(mut server, '{"region":"us"}', {
			'Mcp-Param-Region': 'us'
			'mcp-param-region': second
		})
		assert [status, code] == [400, header_mismatch.code], second
	}
	// A single line holding a list is one value, compared as is.
	status, code := call_region(mut server, '{"region":"us, evil"}', {
		'Mcp-Param-Region': 'us, evil'
	})
	assert [status, code] == [200, 0]
}

fn test_is_json_number_follows_rfc_8259() {
	for valid in ['0', '-0', '42', '-7', '42.0', '4.2e1', '4.2E+1', '1e-3', '9007199254740991'] {
		assert is_json_number(valid), valid
	}
	for invalid in ['', '-', '+42', '042', '4_2', '1_000', '42.', '.5', '0x2a', '1e', '1e+', 'inf',
		'nan', ' 42', '42 ', '4 2'] {
		assert !is_json_number(invalid), invalid
	}
}

fn test_server_checks_mcp_param_headers_against_the_arguments() {
	mut server := new_header_test_server()!
	server.add_tool(Tool{ name: 'region', input_schema: region_tool_schema }, noop_tool)!
	ok := [200, 0]
	mismatch := [400, header_mismatch.code]
	for arguments, headers_and_status in {
		// Plain, encoded and literal values.
		'{"region":"us-west1"}':                      {
			'Mcp-Param-Region: us-west1': ok
		}
		'{"region":"Hello"}':                         {
			'Mcp-Param-Region: =?base64?SGVsbG8=?=':    ok
			'Mcp-Param-Region: =?base64?SGVsbG8?=':     mismatch
			'Mcp-Param-Region: =?base64?SGVs!!!bG8=?=': mismatch
			'Mcp-Param-Region: Hello2':                 mismatch
		}
		'{"region":"SGVsbG8="}':                      {
			'Mcp-Param-Region: SGVsbG8=': ok
		}
		'{"region":"=?base64?SGVsbG8="}':             {
			'Mcp-Param-Region: =?base64?SGVsbG8=': ok
		}
		'{"region":"café"}':                          {
			'Mcp-Param-Region: =?base64?Y2Fmw6k=?=': ok
			'Mcp-Param-Region: café':                mismatch
		}
		'{"region":""}':                              {
			'Mcp-Param-Region: ': ok
		}
		// Header names are case-insensitive.
		'{"region":"eu"}':                            {
			'mcp-param-region: eu': ok
		}
		// A value in the body needs its header, and a header needs a value.
		'{"region":"us-west1","query":"SELECT 1"}':   {
			'': mismatch
		}
		'{"query":"SELECT 1"}':                       {
			'':                     ok
			'Mcp-Param-Region: eu': mismatch
		}
		'{"region":null}':                            {
			'': ok
		}
		// Null arguments run the handler with `{}`, so they hold no value.
		'null':                                       {
			'':                     ok
			'Mcp-Param-Region: us': mismatch
		}
		// Integers compare numerically, booleans as `true` and `false`.
		'{"region":"r","priority":42}':               {
			'Mcp-Param-Region: r|Mcp-Param-Priority: 42':    ok
			'Mcp-Param-Region: r|Mcp-Param-Priority: 42.0':  ok
			'Mcp-Param-Region: r|Mcp-Param-Priority: 43':    mismatch
			'Mcp-Param-Region: r|Mcp-Param-Priority: x':     mismatch
			// Only JSON number syntax counts, not V literals or other forms.
			'Mcp-Param-Region: r|Mcp-Param-Priority: 4.2e1': ok
			'Mcp-Param-Region: r|Mcp-Param-Priority: 4_2':   mismatch
			'Mcp-Param-Region: r|Mcp-Param-Priority: 042':   mismatch
			'Mcp-Param-Region: r|Mcp-Param-Priority: +42':   mismatch
			'Mcp-Param-Region: r|Mcp-Param-Priority: 42.':   mismatch
			'Mcp-Param-Region: r|Mcp-Param-Priority: 0x2a':  mismatch
		}
		'{"region":"r","priority":9007199254740993}': {
			'Mcp-Param-Region: r|Mcp-Param-Priority: 9007199254740993': mismatch
		}
		'{"region":"r","verbose":false}':             {
			'Mcp-Param-Region: r|Mcp-Param-Verbose: false': ok
			'Mcp-Param-Region: r|Mcp-Param-Verbose: False': mismatch
		}
		// A nested property is read at its exact path.
		'{"region":"r","target":{"zone":"z1"}}':      {
			'Mcp-Param-Region: r|Mcp-Param-Zone: z1': ok
			'Mcp-Param-Region: r':                    mismatch
		}
		'{"region":"r","target":{}}':                 {
			'Mcp-Param-Region: r': ok
		}
	} {
		for spec, expected in headers_and_status {
			mut headers := map[string]string{}
			for line in spec.split('|') {
				if line != '' {
					headers[line.all_before(':')] = line.all_after(': ')
				}
			}
			status, code := call_region(mut server, arguments, headers)
			assert [status, code] == expected, '${arguments} with ${spec}'
		}
	}
}

fn test_param_header_text_renders_primitives() {
	assert param_header_text(json.Any('us-west1'))? == 'us-west1'
	assert param_header_text(json.Any(true))? == 'true'
	assert param_header_text(json.Any(false))? == 'false'
	assert param_header_text(json.Any(f64(42)))? == '42'
	assert param_header_text(json.Any(f64(-7)))? == '-7'
	if text := param_header_text(json.Any(map[string]json.Any{})) {
		assert false, 'rendered an object as ${text}'
	}
}

fn test_split_json_array_keeps_nested_values_whole() {
	assert split_json_array('[]')? == []string{}
	assert split_json_array(' [ 1 , "a,]" , {"b":[2,3]} ] ')? == ['1', '"a,]"', '{"b":[2,3]}']
	if elements := split_json_array('{"a":1}') {
		assert false, 'split an object into ${elements}'
	}
}

const listed_tools = '[{"name":"valid_tool","inputSchema":{"type":"object","properties":{"region":{"type":"string","x-mcp-header":"Region"}}}},{"name":"plain"},{"name":"invalid_number_header","inputSchema":{"type":"object","properties":{"score":{"type":"number","x-mcp-header":"Score"}}}},{"name":"invalid_space_in_name","inputSchema":{"type":"object","properties":{"v":{"type":"string","x-mcp-header":"My Region"}}}}]'

fn test_http_transport_drops_tools_with_invalid_annotations() {
	dropped := chan string{cap: 4}
	mut transport := new_http_transport('http://127.0.0.1:1/mcp', ClientConfig{
		on_invalid_tool: fn [dropped] (name string, reason string) {
			dropped <- '${name}: ${reason}'
		}
	})!
	result := '{"resultType":"complete","tools":${listed_tools},"nextCursor":"2"}'
	screened := transport.screen_tools_result(result)
	page := json.decode_standard[ListedToolsPage](screened)!
	names := split_json_array(page.tools)?.map(json.decode_standard[ListedTool](it)!.name)
	assert names == ['valid_tool', 'plain']
	assert page.next_cursor == '2'
	assert screened.contains('"resultType":"complete"')
	mut reasons := []string{}
	for _ in 0 .. 2 {
		reasons << <-dropped
	}
	assert reasons[0].starts_with('invalid_number_header: '), reasons[0]
	assert reasons[1].starts_with('invalid_space_in_name: '), reasons[1]
	assert transport.tool_headers['valid_tool'].map(it.header()) == ['Mcp-Param-Region']
	assert transport.tool_headers['plain'].len == 0
	assert 'invalid_number_header' !in transport.tool_headers
	// A result whose tools are all valid is passed through untouched.
	valid := '{"tools":[{"name":"plain"}],"resultType":"complete"}'
	assert transport.screen_tools_result(valid) == valid
}

// ParamRecorder serves a fixed `tools/list` and records the `Mcp-Param-*`
// headers of each `tools/call`, one `name=value` list per call.
struct ParamRecorder {
mut:
	calls chan []string
}

fn (mut h ParamRecorder) handle(req http.Request) http.Response {
	envelope := decode_envelope(req.data) or { MessageEnvelope{} }
	result := match envelope.method {
		'tools/list' {
			'{"resultType":"complete","tools":[{"name":"mirror","inputSchema":${mirror_schema}}]}'
		}
		'tools/call' {
			mut params := []string{}
			for key in req.header.keys() {
				if key.to_lower().starts_with('mcp-param-') {
					params << '${key.to_lower()}=${req.header.get_custom(key) or { '' }}'
				}
			}
			params.sort()
			h.calls <- params
			'{"resultType":"complete","content":[]}'
		}
		else {
			'{"supportedVersions":["2026-07-28"],"capabilities":{}}'
		}
	}
	mut resp := http.new_response(body: '{"jsonrpc":"2.0","id":${envelope.id},"result":${result}}')
	resp.header.set(.content_type, 'application/json')
	return resp
}

const mirror_schema = '{"type":"object","properties":{"region":{"type":"string","x-mcp-header":"Region"},"priority":{"type":"integer","x-mcp-header":"Priority"},"verbose":{"type":"boolean","x-mcp-header":"Verbose"},"empty_val":{"type":"string","x-mcp-header":"EmptyVal"},"method_val":{"type":"string","x-mcp-header":"Method"},"non_ascii_val":{"type":"string","x-mcp-header":"NonAscii"},"crlf_val":{"type":"string","x-mcp-header":"CrLf"},"internal_space_val":{"type":"string","x-mcp-header":"InternalSpace"},"target":{"type":"object","properties":{"zone":{"type":"string","x-mcp-header":"Zone"}}},"float_val":{"type":"number"},"query":{"type":"string"}}}'

fn test_client_mirrors_annotated_arguments_into_mcp_param_headers() {
	calls := chan []string{cap: 4}
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              ParamRecorder{
			calls: calls
		}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	mut client := connect_2026('http://${host.addr}/mcp')!
	// Before `tools/list`, the client knows no annotation to mirror.
	client.send_request(Request{
		id:     '1'
		method: 'tools/call'
		params: '{"name":"mirror","arguments":{"region":"us-west1"}}'
	})!
	before := <-calls
	assert before == []string{}
	client.request_message('tools/list', empty)!
	client.send_request(Request{
		id:     '2'
		method: 'tools/call'
		params: '{"name":"mirror","arguments":{"region":"us-west1","priority":42,"verbose":false,"empty_val":"","method_val":"m","non_ascii_val":"Hello, 世界","crlf_val":"line1\\r\\nline2","internal_space_val":"us west 1","target":{"zone":"z1"},"float_val":3.14,"query":"SELECT 1"}}'
	})!
	mirrored := <-calls
	assert mirrored == ['mcp-param-crlf==?base64?bGluZTENCmxpbmUy?=', 'mcp-param-emptyval=',
		'mcp-param-internalspace=us west 1', 'mcp-param-method=m',
		'mcp-param-nonascii==?base64?SGVsbG8sIOS4lueVjA==?=', 'mcp-param-priority=42',
		'mcp-param-region=us-west1', 'mcp-param-verbose=false', 'mcp-param-zone=z1']
	// Null and absent arguments get no header.
	client.send_request(Request{
		id:     '3'
		method: 'tools/call'
		params: '{"name":"mirror","arguments":{"region":"us-east1","verbose":null}}'
	})!
	omitted := <-calls
	assert omitted == ['mcp-param-region=us-east1']
	client.close()
	host.close()
}

fn test_client_relists_a_tool_after_a_header_mismatch() {
	mut server := new_header_test_server()!
	server.add_tool(Tool{ name: 'region', input_schema: region_tool_schema }, fn (_ Context, arguments string) !ToolResult {
		return tool_text_result('called with ${arguments}')
	})!
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	mut client := connect_2026('http://${server.http_server.addr}/mcp')!
	// The first call carries no `Mcp-Param-Region`: the server rejects it,
	// and the client lists the tools and calls again with the header.
	call := '{"name":"region","arguments":{"region":"Hello, 世界","priority":7,"target":{"zone":"z"}}}'
	mut response := client.send_request(Request{ id: '1', method: 'tools/call', params: call })!
	assert response.error.code == 0, response.error.msg()
	assert response.result.contains('called with')
	assert response.id != '1'
	// Now that the schema is known, a call goes through at once.
	response = client.send_request(Request{ id: '9', method: 'tools/call', params: call })!
	assert response.error.code == 0, response.error.msg()
	assert response.id == '9'
	client.close()
	server.close()
}

fn test_client_refuses_an_integer_outside_the_safe_range() {
	calls := chan []string{cap: 4}
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              ParamRecorder{
			calls: calls
		}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	mut client := connect_2026('http://${host.addr}/mcp')!
	client.request_message('tools/list', empty)!
	// No header may carry the value, so the call fails before it is sent.
	for priority in ['9007199254740992', '-9007199254740992', '1e300'] {
		if response := client.send_request(Request{
			id:     '1'
			method: 'tools/call'
			params: '{"name":"mirror","arguments":{"region":"r","priority":${priority}}}'
		})
		{
			assert false, 'sent ${priority}: ${response}'
		} else {
			assert err.msg().contains('safe integer range'), err.msg()
		}
	}
	assert calls.len == 0
	// The bounds themselves go through.
	for priority in ['9007199254740991', '-9007199254740991'] {
		client.send_request(Request{
			id:     '2'
			method: 'tools/call'
			params: '{"name":"mirror","arguments":{"region":"r","priority":${priority}}}'
		})!
		received := <-calls
		assert received == ['mcp-param-priority=${priority}', 'mcp-param-region=r']
	}
	client.close()
	host.close()
}
