// Spec-compliance tests for MCP 2025-11-25 wire shapes.
// These tests intentionally check the JSON shape of responses and notifications
// produced by the server against the published schema:
//   https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/schema/2025-11-25/schema.json
// Add new cases here whenever a schema field is touched.
module mcp

import json2 as json
import net.http

fn build_initialized_session(mut server Server) {
	server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{"roots":{"listChanged":true}}'
			client_info:      Implementation{
				name:    'compliance'
				version: '0'
			}
		})
	}.encode(), stdio_session_id, .stdio) or { panic(err) }
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio) or { panic(err) }
}

fn test_initialize_result_shape_matches_spec() {
	mut server := new_server(name: 's', version: '0', enable_logging: true)
	server.add_tool(Tool{ name: 't' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	dispatch := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'c'
				version: '0'
			}
		})
	}.encode(), stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == 0
	result := response.decode_result[InitializeResult]()!
	assert result.protocol_version == protocol_version
	assert result.server_info.name == 's'
	assert result.server_info.version == '0'
	assert result.capabilities.contains('"tools":{"listChanged":true}')
	assert result.capabilities.contains('"logging":{}')
}

fn test_jsonrpc_envelope_includes_required_fields() {
	mut server := new_server(name: 's', version: '0')
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'ping', empty).encode(), stdio_session_id,
		.stdio)!
	envelope := json.decode[MessageEnvelope](dispatch.response)!
	assert envelope.jsonrpc == '2.0'
	assert envelope.id == '2'
	assert envelope.result == '{}'
	assert envelope.method == ''
	assert envelope.error.code == 0
}

fn test_tools_list_response_uses_input_schema_field() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{
		name:         'test'
		description:  'd'
		input_schema: '{"type":"object","properties":{"x":{"type":"string"}}}'
	}, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"inputSchema":{"type":"object","properties":{"x":{"type":"string"}}}')
	assert body.contains('"name":"test"')
}

fn test_tool_call_result_has_is_error_and_content_array() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{ name: 'fails' }, fn (_ Context, _ string) !ToolResult {
		return error('boom')
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"fails","arguments":{}}}',
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"isError":true')
	assert body.contains('"content":[')
	assert body.contains('"type":"text"')
}

fn test_resources_list_uses_camel_case_mime_type() {
	mut server := new_server(name: 's', version: '0')
	server.add_resource(Resource{
		uri:       'res://a'
		name:      'a'
		mime_type: 'text/plain'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [
				ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'hi'
				},
			]
		}
	})!
	build_initialized_session(mut server)

	list_dispatch := server.dispatch_message(new_request(2, 'resources/list', empty).encode(),
		stdio_session_id, .stdio)!
	list_body := decode_response(list_dispatch.response)!.result
	assert list_body.contains('"mimeType":"text/plain"')
	assert !list_body.contains('"mime_type"')

	read_dispatch := server.dispatch_message(new_request(3, 'resources/read', ReadResourceParams{
		uri: 'res://a'
	}).encode(), stdio_session_id, .stdio)!
	read_body := decode_response(read_dispatch.response)!.result
	assert read_body.contains('"mimeType":"text/plain"')
}

fn test_resource_templates_list_uses_camel_case_uri_template() {
	mut server := new_server(name: 's', version: '0')
	server.add_resource_template(ResourceTemplate{
		uri_template: 'res://a/{x}'
		name:         'a'
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'resources/templates/list', empty).encode(),
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"resourceTemplates"')
	assert body.contains('"uriTemplate":"res://a/{x}"')
}

fn test_progress_notification_uses_camel_case_progress_token() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{ name: 'work' }, fn (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(0.5, 1.0, 'half')
		return tool_text_result('done')
	})!
	build_initialized_session(mut server)

	server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"work","arguments":{},"_meta":{"progressToken":"abc"}}}',
		stdio_session_id, .stdio)!
	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 1
	notif := decode_notification(queue[0])!
	assert notif.method == 'notifications/progress'
	assert notif.params.contains('"progressToken":"abc"')
}

fn test_logging_message_uses_rfc5424_levels() {
	levels := [
		LogLevel.debug,
		LogLevel.info,
		LogLevel.notice,
		LogLevel.warning,
		LogLevel.error,
		LogLevel.critical,
		LogLevel.alert,
		LogLevel.emergency,
	]
	expected := ['debug', 'info', 'notice', 'warning', 'error', 'critical', 'alert', 'emergency']
	for i, level in levels {
		assert level.str() == expected[i]
		parsed := parse_log_level(expected[i]) or { panic('failed to parse ${expected[i]}') }
		assert parsed == level
	}
}

fn test_error_codes_match_jsonrpc_specification() {
	assert parse_error.code == -32700
	assert invalid_request.code == -32600
	assert method_not_found.code == -32601
	assert invalid_params.code == -32602
	assert internal_error.code == -32603
	assert server_not_initialized.code == -32002
}

fn test_pagination_emits_next_cursor_when_more_pages_exist() {
	mut server := new_server(name: 's', version: '0')
	for i in 0 .. default_list_page_size + 5 {
		server.add_tool(Tool{ name: 'tool_${i}' }, fn (_ Context, _ string) !ToolResult {
			return tool_text_result('ok')
		})!
	}
	build_initialized_session(mut server)

	first_dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	first := decode_response(first_dispatch.response)!.decode_result[ListToolsResult]()!
	assert first.tools.len == default_list_page_size
	assert first.next_cursor == default_list_page_size.str()

	second_dispatch := server.dispatch_message(Request{
		id:     encode_id(3)
		method: 'tools/list'
		params: '{"cursor":"${first.next_cursor}"}'
	}.encode(), stdio_session_id, .stdio)!
	second := decode_response(second_dispatch.response)!.decode_result[ListToolsResult]()!
	assert second.tools.len == 5
	assert second.next_cursor == ''
}

fn test_completion_result_matches_spec_shape() {
	mut server := new_server(name: 's', version: '0')
	server.add_completion(CompletionRef{ ref_type: 'ref/prompt', name: 'p' }, 'arg', fn (_ Context, _ string, _ string) !CompletionResult {
		return CompletionResult{
			values:   ['a', 'b']
			total:    2
			has_more: false
		}
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"p"},"argument":{"name":"arg","value":""}}}',
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	// The result MUST be wrapped in a `completion` object per spec.
	assert body.starts_with('{"completion":{')
	assert body.contains('"values":["a","b"]')
	assert body.contains('"total":2')
	assert body.contains('"hasMore":false')
}

fn test_initialize_blocks_other_methods_until_notifications_initialized_received() {
	mut server := new_server(name: 's', version: '0')
	server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'c'
				version: '0'
			}
		})
	}.encode(), stdio_session_id, .stdio)!
	dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == server_not_initialized.code
}

fn test_implementation_carries_2025_11_25_metadata_extensions() {
	icon := Icon{
		src:       'https://example.com/icon.svg'
		mime_type: 'image/svg+xml'
		sizes:     ['48x48', '96x96']
		theme:     'light'
	}
	mut server := new_server(
		name:        's'
		version:     '0'
		title:       'Server Title'
		description: 'Showcase'
		website_url: 'https://example.com'
		icons:       [icon]
	)
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'ping', empty).encode(), stdio_session_id,
		.stdio)!
	// The server's Implementation is folded into the cached InitializeResult; round-trip
	// it through json.encode to verify the wire shape.
	encoded := json.encode(server.server_info)
	assert encoded.contains('"name":"s"')
	assert encoded.contains('"version":"0"')
	assert encoded.contains('"title":"Server Title"')
	assert encoded.contains('"description":"Showcase"')
	assert encoded.contains('"websiteUrl":"https://example.com"')
	assert encoded.contains('"icons":[')
	assert encoded.contains('"src":"https://example.com/icon.svg"')
	assert encoded.contains('"mimeType":"image/svg+xml"')
	assert encoded.contains('"sizes":["48x48","96x96"]')
	assert encoded.contains('"theme":"light"')
	assert dispatch.response.contains('"jsonrpc":"2.0"')
}

fn test_implementation_omits_optional_metadata_when_empty() {
	encoded := json.encode(Implementation{ name: 'c', version: '0' })
	assert encoded == '{"name":"c","version":"0"}'
}

fn test_tool_emits_icons_and_execution_task_support() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{
		name:      'launch'
		icons:     [
			Icon{
				src:       'https://example.com/launch.png'
				mime_type: 'image/png'
			},
		]
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"icons":[{"src":"https://example.com/launch.png","mimeType":"image/png"}]')
	assert body.contains('"execution":{"taskSupport":"optional"}')
}

fn test_tool_omits_icons_and_execution_when_unset() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{ name: 'plain' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert !body.contains('"icons"')
	assert !body.contains('"execution"')
}

fn test_resource_emits_icons_size_and_annotations() {
	mut server := new_server(name: 's', version: '0')
	server.add_resource(Resource{
		uri:         'res://big'
		name:        'big'
		size:        4096
		icons:       [Icon{
			src: 'https://example.com/file.svg'
		}]
		annotations: Annotations{
			audience:      ['user']
			priority:      0.8
			last_modified: '2026-04-29T00:00:00Z'
		}
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [ResourceContents{
				uri:  uri
				text: ''
			}]
		}
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'resources/list', empty).encode(),
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"size":4096')
	assert body.contains('"icons":[{"src":"https://example.com/file.svg"}]')
	assert body.contains('"audience":["user"]')
	assert body.contains('"priority":0.8')
	assert body.contains('"lastModified":"2026-04-29T00:00:00Z"')
}

fn test_resource_template_emits_icons_and_annotations() {
	mut server := new_server(name: 's', version: '0')
	server.add_resource_template(ResourceTemplate{
		uri_template: 'res://greet/{name}'
		name:         'greet'
		icons:        [Icon{
			src: 'https://example.com/wave.svg'
		}]
		annotations:  Annotations{
			audience: ['assistant']
		}
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'resources/templates/list', empty).encode(),
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"icons":[{"src":"https://example.com/wave.svg"}]')
	assert body.contains('"audience":["assistant"]')
}

fn test_prompt_emits_icons() {
	mut server := new_server(name: 's', version: '0')
	server.add_prompt(Prompt{
		name:  'review'
		icons: [Icon{
			src: 'https://example.com/review.svg'
		}]
	}, fn (_ Context, _ string) !GetPromptResult {
		return GetPromptResult{
			messages: [prompt_text_message('user', 'hi')]
		}
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'prompts/list', empty).encode(),
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"icons":[{"src":"https://example.com/review.svg"}]')
}

fn test_content_helpers_match_spec_shapes() {
	assert text_content('hi') == '{"type":"text","text":"hi"}'
	assert image_content('AAA=', 'image/png') == '{"type":"image","data":"AAA=","mimeType":"image/png"}'
	assert audio_content('BBB=', 'audio/wav') == '{"type":"audio","data":"BBB=","mimeType":"audio/wav"}'
	assert embedded_text_resource('res://a', 'text/plain', 'hi') == '{"type":"resource","resource":{"uri":"res://a","mimeType":"text/plain","text":"hi"}}'
	assert embedded_blob_resource('res://b', 'image/png', 'AAA=') == '{"type":"resource","resource":{"uri":"res://b","mimeType":"image/png","blob":"AAA="}}'
	link := resource_link_content(Resource{ uri: 'res://l', name: 'l' })
	assert link.starts_with('{"type":"resource_link",')
	assert link.contains('"uri":"res://l"')
	assert link.contains('"name":"l"')
}

fn test_content_helpers_attach_annotations() {
	annot := Annotations{
		audience:      ['user', 'assistant']
		priority:      0.7
		last_modified: '2026-04-29T00:00:00Z'
	}
	text := text_content_with_annotations('hi', annot)
	assert text.contains('"type":"text"')
	assert text.contains('"text":"hi"')
	assert text.contains('"annotations":{')
	assert text.contains('"audience":["user","assistant"]')
	assert text.contains('"priority":0.7')
	assert text.contains('"lastModified":"2026-04-29T00:00:00Z"')

	image := image_content_with_annotations('AAA=', 'image/png', annot)
	assert image.contains('"type":"image"')
	assert image.contains('"data":"AAA="')
	assert image.contains('"mimeType":"image/png"')
	assert image.contains('"annotations":{')

	audio := audio_content_with_annotations('BBB=', 'audio/wav', annot)
	assert audio.contains('"type":"audio"')
	assert audio.contains('"annotations":{')

	embedded := embedded_text_resource_with_annotations('res://x', 'text/plain', 'hi', annot)
	assert embedded.starts_with('{"type":"resource"')
	assert embedded.contains('"resource":{"uri":"res://x"')
	assert embedded.contains('"annotations":{')
}

fn test_progress_notifications_must_strictly_increase() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{ name: 'work' }, fn (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(0.3, 1.0, 'a')
		ctx.notify_progress(0.3, 1.0, 'b') // should be dropped (equal)
		ctx.notify_progress(0.1, 1.0, 'c') // should be dropped (lower)
		ctx.notify_progress(0.6, 1.0, 'd') // accepted
		return tool_text_result('done')
	})!
	build_initialized_session(mut server)

	server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"work","arguments":{},"_meta":{"progressToken":"p1"}}}',
		stdio_session_id, .stdio)!
	queue := server.drain_session_notifications(stdio_session_id)
	progress_notifications := queue.filter(it.contains('notifications/progress'))
	assert progress_notifications.len == 2
	assert progress_notifications[0].contains('"progress":0.3')
	assert progress_notifications[1].contains('"progress":0.6')
}

fn test_completion_clamps_values_to_one_hundred() {
	mut server := new_server(name: 's', version: '0')
	server.add_completion(CompletionRef{ ref_type: 'ref/prompt', name: 'p' }, 'arg', fn (_ Context, _ string, _ string) !CompletionResult {
		mut values := []string{cap: 150}
		for i in 0 .. 150 {
			values << 'item_${i}'
		}
		return CompletionResult{
			values: values
		}
	})!
	build_initialized_session(mut server)

	dispatch := server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"p"},"argument":{"name":"arg","value":""}}}',
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"hasMore":true')
	// 100 commas inside the values array (one between every consecutive pair).
	values_section := body.all_after('"values":[').all_before(']')
	assert values_section.split(',').len == 100
	assert values_section.contains('"item_99"')
	assert !values_section.contains('"item_100"')
}

fn test_url_elicitation_emits_mode_url_and_elicitation_id() {
	encoded := encode_elicit_params(ElicitParams{
		mode:           'url'
		message:        'Connect your GitHub account'
		url:            'https://example.com/connect/abc'
		elicitation_id: '550e8400-e29b-41d4-a716-446655440000'
	})
	assert encoded.contains('"mode":"url"')
	assert encoded.contains('"message":"Connect your GitHub account"')
	assert encoded.contains('"url":"https://example.com/connect/abc"')
	assert encoded.contains('"elicitationId":"550e8400-e29b-41d4-a716-446655440000"')
	assert !encoded.contains('"requestedSchema"')
}

fn test_form_elicitation_omits_url_fields() {
	encoded := encode_elicit_params(ElicitParams{
		message:          'Pick a color'
		requested_schema: ElicitSchema{
			properties: '{"color":{"type":"string"}}'
			required:   ['color']
		}
	})
	assert encoded.contains('"message":"Pick a color"')
	assert encoded.contains('"requestedSchema":{"type":"object","properties":{"color":{"type":"string"}},"required":["color"]}')
	assert !encoded.contains('"mode"')
	assert !encoded.contains('"url"')
	assert !encoded.contains('"elicitationId"')
}

fn test_resources_read_returns_resource_not_found_with_uri() {
	mut server := new_server(name: 's', version: '0')
	build_initialized_session(mut server)

	dispatch := server.dispatch_message(new_request(2, 'resources/read', ReadResourceParams{
		uri: 'res://missing'
	}).encode(), stdio_session_id, .stdio)!
	assert dispatch.response.contains('"code":-32002')
	assert dispatch.response.contains('"data":{"uri":"res://missing"}')
}

fn test_elicitation_completion_notification_has_id() {
	mut server := new_server(name: 's', version: '0')
	build_initialized_session(mut server)

	server.notify_elicitation_complete(stdio_session_id, '550e8400-e29b-41d4-a716-446655440000')
	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 1
	notif := decode_notification(queue[0])!
	assert notif.method == 'notifications/elicitation/complete'
	assert notif.params.contains('"elicitationId":"550e8400-e29b-41d4-a716-446655440000"')
}

fn test_url_elicitation_required_error_code_matches_spec() {
	assert url_elicitation_required.code == -32042
}

fn test_sampling_create_message_carries_tools_and_tool_choice() {
	encoded := json.encode(CreateMessageParams{
		messages:        [
			SamplingMessage{
				role:    'user'
				content: text_content('hello')
			},
		]
		max_tokens:      100
		tools:           [
			Tool{
				name:         'lookup'
				input_schema: '{"type":"object","properties":{"q":{"type":"string"}}}'
			},
		]
		tool_choice:     ToolChoice{
			mode: 'auto'
		}
		include_context: 'thisServer'
	})
	assert encoded.contains('"tools":[')
	assert encoded.contains('"name":"lookup"')
	assert encoded.contains('"toolChoice":{"mode":"auto"}')
	assert encoded.contains('"includeContext":"thisServer"')
}

// Spec-compliance tests for MCP 2026-07-28 wire shapes.
// These tests intentionally check the JSON shape of results, errors and
// notifications produced by the server against the published schema:
//   https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/schema/2026-07-28/schema.json
// 2026-07-28 is sessionless: there is no `initialize` handshake, so a request
// declares its revision in `params._meta` and carries its own client state.
// Add new cases here whenever a schema field is touched.

// meta_params builds a 2026-07-28 `_meta` object. The schema requires
// `io.modelcontextprotocol/protocolVersion` and
// `io.modelcontextprotocol/clientCapabilities` on every request.
fn meta_params() string {
	return '{"io.modelcontextprotocol/protocolVersion":"${protocol_version_2026_07_28}",' +
		'"io.modelcontextprotocol/clientCapabilities":{}}'
}

// request_2026 builds a 2026-07-28 request whose params carry the reserved
// `_meta` alongside the method's own fields.
fn request_2026(id int, method string, fields string) string {
	mut members := []string{}
	if fields != '' {
		members << fields
	}
	members << '"_meta":${meta_params()}'
	return Request{
		id:     encode_id(id)
		method: method
		params: '{${members.join(',')}}'
	}.encode()
}

// post_2026_header builds the request headers a 2026-07-28 Streamable HTTP POST
// must carry.
fn post_2026_header(method string) http.Header {
	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	header.set_custom(mcp_protocol_version_header, protocol_version_2026_07_28) or {}
	header.set_custom(mcp_method_header, method) or {}
	return header
}

fn dispatch_2026(mut server Server, id int, method string, fields string) Response {
	dispatch := server.dispatch_message(request_2026(id, method, fields), stdio_session_id,
		.stdio) or { panic(err) }
	return decode_response(dispatch.response) or { panic(err) }
}

fn result_2026(mut server Server, id int, method string, fields string) string {
	return dispatch_2026(mut server, id, method, fields).result
}

// build_2026_server returns a server offering one of every cacheable kind.
fn build_2026_server() !Server {
	mut server := new_server(name: 's', version: '0', enable_logging: true)
	server.add_tool(Tool{
		name:         'test'
		description:  'd'
		input_schema: '{"type":"object"}'
	}, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	server.add_resource(Resource{
		uri:       'res://a'
		name:      'a'
		mime_type: 'text/plain'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [
				ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'hi'
				},
			]
		}
	})!
	server.add_resource_template(ResourceTemplate{
		uri_template: 'res://t/{slug}'
		name:         't'
	})!
	server.add_prompt(Prompt{ name: 'p' }, fn (_ Context, _ string) !GetPromptResult {
		return GetPromptResult{
			messages: [
				prompt_text_message('user', 'hi'),
			]
		}
	})!
	return server
}

fn test_2026_tools_list_result_is_complete_and_cacheable() {
	mut server := build_2026_server()!

	response := dispatch_2026(mut server, 1, 'tools/list', '')
	assert response.error.code == 0
	result := response.result
	// `ListToolsResult` requires tools, resultType, ttlMs and cacheScope.
	assert result.contains('"tools":[')
	assert result.contains('"resultType":"complete"')
	assert result.contains('"ttlMs":300000')
	assert result.contains('"cacheScope":"private"')
	// `ResultMetaObject` carries the server identity on every response.
	assert result.contains('"${meta_server_info_key}":{"name":"s","version":"0"}')
	// Exactly one `_meta` object, even though the result already had members.
	assert result.count('"_meta"') == 1
}

fn test_2026_cacheable_results_all_carry_ttl_and_scope() {
	mut server := build_2026_server()!

	tools := result_2026(mut server, 1, 'tools/list', '')
	prompts := result_2026(mut server, 2, 'prompts/list', '')
	resources := result_2026(mut server, 3, 'resources/list', '')
	templates := result_2026(mut server, 4, 'resources/templates/list', '')
	read_result := result_2026(mut server, 5, 'resources/read', '"uri":"res://a"')

	for result in [tools, prompts, resources, templates, read_result] {
		assert result.contains('"resultType":"complete"')
		assert result.contains('"ttlMs":300000')
		assert result.contains('"cacheScope":"private"')
	}
	// The payloads themselves keep their spec field names.
	assert prompts.contains('"prompts":[')
	assert resources.contains('"resources":[')
	assert templates.contains('"resourceTemplates":[')
	assert read_result.contains('"contents":[')
}

fn test_2026_non_cacheable_result_omits_cache_hints() {
	mut server := build_2026_server()!

	// `CallToolResult` requires content and resultType, but no cache hints.
	result := result_2026(mut server, 1, 'tools/call', '"name":"test","arguments":{}')
	assert result.contains('"resultType":"complete"')
	assert result.contains('"content":[')
	assert !result.contains('"ttlMs"')
	assert !result.contains('"cacheScope"')
}

fn test_2026_discover_result_shape() {
	mut server := build_2026_server()!

	response := dispatch_2026(mut server, 1, 'server/discover', '')
	assert response.error.code == 0
	result := response.result
	assert result.contains('"supportedVersions":["2025-11-25","2026-07-28"]')
	assert result.contains('"capabilities":{')
	assert result.contains('"resultType":"complete"')
	assert result.contains('"ttlMs":300000')
	assert result.contains('"cacheScope":"private"')
	// The key spelling is part of the contract, not just its contents.
	assert result.contains('"supportedVersions"')
	// With no handshake, the result `_meta` is the only place a client can
	// learn which server answered.
	assert result.contains('"_meta"')
	assert result.contains('"${meta_server_info_key}"')
	assert result.contains('"name":"s"')
	assert result.contains('"version":"0"')
}

fn test_2026_unsupported_version_error_shape() {
	mut server := build_2026_server()!

	// A request that declares a revision the server does not speak is
	// rejected with UnsupportedProtocolVersionError.
	request := Request{
		id:     encode_id(1)
		method: 'tools/list'
		params: '{"_meta":{"io.modelcontextprotocol/protocolVersion":"1999-01-01"}}'
	}.encode()
	dispatch := server.dispatch_message(request, stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == unsupported_protocol_version.code
	assert response.error.code == -32022
	// `data` requires both `supported` and `requested`.
	assert response.error.data.contains('"supported":[')
	assert response.error.data.contains('"2025-11-25"')
	assert response.error.data.contains('"2026-07-28"')
	assert response.error.data.contains('"requested":"1999-01-01"')
}

fn test_2026_header_mismatch_error_shape() {
	mut server := new_server(name: 's', version: '0')

	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	// The header names one revision while `_meta` names another.
	header.set_custom(mcp_protocol_version_header, protocol_version_2025_11_25)!
	header.set_custom(mcp_method_header, 'tools/list')!
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   request_2026(1, 'tools/list', '')
		header: header
	})
	assert response.status_code == 400
	body := decode_response(response.body)!
	assert body.error.code == header_mismatch.code
	assert body.error.code == -32020
	assert body.jsonrpc == '2.0'
}

fn test_2026_missing_client_capabilities_is_invalid_request() {
	mut server := new_server(name: 's', version: '0')

	// `RequestMetaObject` requires the protocol version AND the client
	// capabilities; a request naming only the version is malformed.
	body := Request{
		id:     encode_id(1)
		method: 'tools/list'
		params: '{"_meta":{"io.modelcontextprotocol/protocolVersion":"2026-07-28"}}'
	}.encode()
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   body
		header: post_2026_header('tools/list')
	})
	assert response.status_code == 400
	// A malformed request, not a header/body contradiction.
	assert decode_response(response.body)!.error.code == -32600
}

fn test_2026_listen_acknowledgement_is_tagged_with_subscription_id() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{ name: 'test' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!

	request := Request{
		id:     encode_id(7)
		method: 'subscriptions/listen'
		params: '{"notifications":{"toolsListChanged":true,"promptsListChanged":true},"_meta":${meta_params()}}'
	}.encode()
	dispatch := server.dispatch_message(request, stdio_session_id, .stdio) or { panic(err) }
	// The stream stays open, so the listen request itself is not answered.
	assert !dispatch.has_response

	out := server.drain_session_notifications(stdio_session_id)
	assert out.len == 1
	ack := decode_notification(out[0]) or { panic(err) }
	assert ack.method == 'notifications/subscriptions/acknowledged'
	// `notifications` is required and names the honored subset. This server has
	// a tool but no prompts, so the prompts kind is omitted from the ack even
	// though the client asked for it.
	assert ack.params.contains('"notifications":{')
	assert ack.params.contains('"toolsListChanged":true')
	assert !ack.params.contains('"promptsListChanged"')
	// `_meta` binds the stream to the listen request id.
	assert ack.params.contains('"${meta_subscription_id_key}":7')
	assert subscription_id_of(ack) or { '' } == '7'

	// A fanned-out change rides the same stream with the same subscription id.
	server.add_tool(Tool{ name: 'other' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	events := server.drain_session_notifications(stdio_session_id)
	assert events.len == 1
	changed := decode_notification(events[0]) or { panic(err) }
	assert changed.method == 'notifications/tools/list_changed'
	assert changed.params.contains('"${meta_subscription_id_key}":7')
}

fn test_2026_listen_result_shape() {
	// `SubscriptionsListenResult` requires `_meta` carrying the subscription id.
	body := encode_listen_result('7')
	// The schema requires both members on a SubscriptionsListenResult.
	assert body.contains('"resultType":"complete"')
	assert body.contains('"_meta"')
	assert body.contains('"${meta_subscription_id_key}":7')
}

fn test_2026_input_required_result_shape() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{ name: 'confirm' }, fn (ctx Context, _ string) !ToolResult {
		answer := ctx.take_elicit_result('ok') or {
			return ctx.require_elicit('ok', ElicitParams{
				message: 'May I?'
			})
		}
		return tool_text_result('said ${answer.action}')
	})!

	ask := result_2026(mut server, 1, 'tools/call', '"name":"confirm","arguments":{}')
	// The ask is a successful result, not an error.
	assert ask.contains('"resultType":"input_required"')
	// Exactly one resultType: it is not also stamped "complete".
	assert ask.count('"resultType"') == 1
	// `inputRequests.<key>` holds a full request object.
	assert ask.contains('"inputRequests":{')
	assert ask.contains('"ok":{')
	assert ask.contains('"method":"elicitation/create"')
	assert ask.contains('"params":{')
	assert ask.contains('"${meta_server_info_key}"')

	retry_params := '"name":"confirm","arguments":{},"inputResponses":{"ok":{"action":"accept",' +
		'"content":{}}},"requestState":"rs-1"'
	done := result_2026(mut server, 2, 'tools/call', retry_params)
	assert done.contains('"resultType":"complete"')
	assert done.count('"resultType"') == 1
	assert done.contains('said accept')
}

fn test_2025_tools_list_result_has_no_2026_fields() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{ name: 'test' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	// The 2025-11-25 handshake still owns the session.
	server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'c'
				version: '0'
			}
		})
	}.encode(), stdio_session_id, .stdio) or { panic(err) }
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio) or { panic(err) }

	dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio) or { panic(err) }
	result := decode_response(dispatch.response) or { panic(err) }.result
	assert result.contains('"tools":[')
	// Neither revision's 2026-only fields may leak into the 2025 wire shape.
	assert !result.contains('resultType')
	assert !result.contains('ttlMs')
	assert !result.contains('cacheScope')
}

// uri_matches_template is the gate between an arbitrary read URI and a
// template's handler, so its segment rules are tested directly.
fn test_uri_matches_template() {
	assert uri_matches_template('file://{+path}', 'file:///tmp/a/b.txt')
	assert uri_matches_template('v://help/{topic}', 'v://help/test')
	assert !uri_matches_template('v://help/{topic}', 'v://help/a/b')
	assert !uri_matches_template('v://help/{topic}', 'v://help/')
	assert !uri_matches_template('file://{+path}', 'other://x')
	assert uri_matches_template('no expressions', 'no expressions')
	assert !uri_matches_template('no expressions', 'no expression')
}

// A resource created after registration is not in `resources/list`, but the
// template handler still serves it.
fn test_template_handler_serves_unlisted_resources() {
	mut server := new_server(name: 'template-server', version: '1.0.0')
	server.add_resource_template_handler(ResourceTemplate{
		uri_template: 'file://{+path}'
		name:         'files'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [
				ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'read ${uri}'
				},
			]
		}
	})!
	init := Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'template-test'
				version: '0.0.1'
			}
		})
	}
	server.dispatch_message(init.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	dispatch := server.dispatch_message(new_request(2, 'resources/read', ReadResourceParams{
		uri: 'file:///tmp/created-after-registration.txt'
	}).encode(), stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == 0
	result := response.decode_result[ReadResourceResult]()!
	assert result.contents[0].text == 'read file:///tmp/created-after-registration.txt'
}

fn test_adjacent_template_variables() {
	assert uri_matches_template('{a}{b}.txt', 'ab.txt')
	assert !uri_matches_template('{a}{b}.txt', 'a.txt')
	assert !uri_matches_template('{a}{b}.txt', 'a/b.txt')
	assert !uri_matches_template('{x}'.repeat(24) + '!', 'a'.repeat(128))
}
