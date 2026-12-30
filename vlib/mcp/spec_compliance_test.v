// Spec-compliance tests for MCP 2025-11-25 wire shapes.
// These tests intentionally check the JSON shape of responses and notifications
// produced by the server against the published schema:
//   https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/schema/2025-11-25/schema.json
// Add new cases here whenever a schema field is touched.
module mcp

import json2 as json
import net.http
import crypto.sha256
import os
import io
import strings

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

	for id in [2, 3, 2] {
		server.dispatch_message('{"jsonrpc":"2.0","id":${id},"method":"tools/call","params":{"name":"work","arguments":{},"_meta":{"progressToken":"p1"}}}',
			stdio_session_id, .stdio)!
		queue := server.drain_session_notifications(stdio_session_id)
		progress_notifications := queue.filter(it.contains('notifications/progress'))
		assert progress_notifications.len == 2
		assert progress_notifications[0].contains('"progress":0.3')
		assert progress_notifications[1].contains('"progress":0.6')
	}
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

fn test_fieldless_form_elicitation_includes_empty_object_schema() {
	for mode in ['', 'form'] {
		request := Context{}.require_elicit('confirm', ElicitParams{
			mode:    mode
			message: 'Continue?'
		})
		assert request.input_requests['confirm'].contains('"requestedSchema":{"type":"object","properties":{}}')
	}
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

// 2026-07-28 renumbered resource-not-found from -32002 to -32602; the legacy
// revision keeps the old code, which the test above pins.
fn test_resources_read_not_found_uses_32602_on_2026_07_28() {
	mut server := new_server(name: 's', version: '0')
	params := '{"uri":"res://missing","_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}",' +
		'"${meta_client_capabilities_key}":{}}}'
	dispatch := server.dispatch_message(Request{
		id:     encode_id(2)
		method: 'resources/read'
		params: params
	}.encode(), stdio_session_id, .stdio)!
	assert dispatch.response.contains('"code":-32602')
	assert dispatch.response.contains('"data":{"uri":"res://missing"}')
}

fn test_trace_context_meta_is_injected_and_extracted() {
	mut client := Client{
		transport: unsafe { nil }
		config:    ClientConfig{
			protocol_version: protocol_version_2026_07_28
			traceparent:      '00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01'
			tracestate:       'congo=t61rcWkgMzE'
			baggage:          'userId=alice'
		}
	}
	request := client.inject_stateless_meta(new_request(1, 'tools/list', empty))
	assert request.params.contains('"traceparent":"00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01"')
	assert request.params.contains('"tracestate":"congo=t61rcWkgMzE"')
	assert request.params.contains('"baggage":"userId=alice"')
	traceparent, tracestate, baggage := extract_trace_meta(request.params)
	assert traceparent == '00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01'
	assert tracestate == 'congo=t61rcWkgMzE'
	assert baggage == 'userId=alice'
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

fn test_sampling_distinguishes_zero_temperature_from_unset() {
	assert !json.encode(CreateMessageParams{ max_tokens: 100 }).contains('"temperature"')
	request := Context{}.require_sampling('sample', CreateMessageParams{
		max_tokens:  100
		temperature: 0
	})
	assert request.input_requests['sample'].contains('"temperature":0')
	assert json.encode(CreateMessageParams{ temperature: 0.5 }).contains('"temperature":0.5')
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
	return meta_params_with('{}')
}

// meta_params_with is `meta_params` with the given client capabilities.
fn meta_params_with(capabilities string) string {
	return '{"io.modelcontextprotocol/protocolVersion":"${protocol_version_2026_07_28}",' +
		'"io.modelcontextprotocol/clientCapabilities":${capabilities}}'
}

// request_2026 builds a 2026-07-28 request whose params carry the reserved
// `_meta` alongside the method's own fields.
fn request_2026(id int, method string, fields string) string {
	return request_2026_with(id, method, fields, '{}')
}

// request_2026_with is `request_2026` with the given client capabilities.
fn request_2026_with(id int, method string, fields string, capabilities string) string {
	mut members := []string{}
	if fields != '' {
		members << fields
	}
	members << '"_meta":${meta_params_with(capabilities)}'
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

fn test_2026_missing_client_capabilities_is_invalid_params() {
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
	// A malformed request, not a header/body contradiction: the spec asks for
	// -32602 (Invalid params).
	assert decode_response(response.body)!.error.code == -32602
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

	// The client must declare elicitation to be asked for it.
	ask_dispatch := server.dispatch_message(request_2026_with(1, 'tools/call', '"name":"confirm","arguments":{}',
		'{"elicitation":{}}'), stdio_session_id, .stdio) or { panic(err) }
	ask := decode_response(ask_dispatch.response) or { panic(err) }.result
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

// skills_test_skill_md is the SKILL.md of the fixture skill. Its frontmatter
// exercises string fields and a nested mapping.
const skills_test_skill_md = '---
name: pdf-processing
description: Extract, fill, and assemble PDF documents
license: Apache-2.0
metadata:
  owner: docs-team
---

# PDF processing

Choose the matching template from `references/`.
'

// skills_test_files is the fixture's file tree, keyed by path relative to the
// skill directory.
const skills_test_files = {
	'SKILL.md':                   skills_test_skill_md
	'references/FORMS.md':        '# Forms\n\nUse the invoice template.\n'
	'references/nested/deep.txt': 'deep\n'
	'scripts/extract.py':         "print('extract')\n"
}

// skills_test_handler serves a skill resource from memory.
fn skills_test_handler(_ Context, uri string) !ReadResourceResult {
	return ReadResourceResult{
		contents: [
			ResourceContents{
				uri:       uri
				mime_type: 'text/markdown'
				text:      'served ${uri}'
			},
		]
	}
}

// skills_create_fixture writes the fixture skill directory and returns it.
fn skills_create_fixture() !string {
	dir := os.join_path(os.temp_dir(), 'mcp_skills_fixture_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(os.join_path(dir, 'references', 'nested'))!
	os.mkdir_all(os.join_path(dir, 'scripts'))!
	for relative, content in skills_test_files {
		os.write_file(os.join_path(dir, relative), content)!
	}
	return dir
}

// skills_initialize performs the 2025-11-25 handshake and returns the
// InitializeResult.
fn skills_initialize(mut server Server) !InitializeResult {
	init_request := Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'skills-test'
				version: '0.0.1'
			}
		})
	}
	dispatch := server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!.decode_result[InitializeResult]()!
}

// skills_request_2026 builds a 2026-07-28 request with the required `_meta`.
fn skills_request_2026(id int, method string, fields string) string {
	mut members := []string{}
	if fields != '' {
		members << fields
	}
	members << '"_meta":{"io.modelcontextprotocol/protocolVersion":"${protocol_version_2026_07_28}",' +
		'"io.modelcontextprotocol/clientCapabilities":{}}'
	return Request{
		id:     encode_id(id)
		method: method
		params: '{${members.join(',')}}'
	}.encode()
}

// skills_dispatch_2026 sends a 2026-07-28 request over the stdio session.
fn skills_dispatch_2026(mut server Server, id int, method string, fields string) !Response {
	dispatch := server.dispatch_message(skills_request_2026(id, method, fields),
		stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!
}

// skills_register_demo registers one dynamic skill served by the in-memory
// handler.
fn skills_register_demo(mut server Server) ! {
	server.add_skill(Skill{
		uri:         'skill://demo/SKILL.md'
		frontmatter: '{"name":"demo","description":"A demo skill"}'
		resources:   '"dynamic"'
	}, skills_test_handler)!
}

fn test_skills_capabilities_are_advertised_for_2026_only() {
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	skills_register_demo(mut server)!
	init_result := skills_initialize(mut server)!
	assert init_result.capabilities.contains('"resources":')
	// `extensions` was only added to the capabilities schema in 2026-07-28,
	// and the Skills extension is specified against that revision.
	assert !init_result.capabilities.contains('extensions')

	mut stateless := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	skills_register_demo(mut stateless)!
	discover := skills_dispatch_2026(mut stateless, 2, 'server/discover', '')!
	assert discover.error.code == 0
	assert discover.result.contains('"extensions":{"io.modelcontextprotocol/skills":{"directoryRead":true}}')
	assert discover.result.contains('"resources":')
}

fn test_skills_capabilities_absent_when_disabled() {
	mut server := new_server(name: 'plain', version: '1.0.0')
	init_result := skills_initialize(mut server)!
	assert !init_result.capabilities.contains('extensions')
	assert !init_result.capabilities.contains('skills')

	mut no_directory := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	skills_register_demo(mut no_directory)!
	no_directory_init := skills_initialize(mut no_directory)!
	// The extension is only advertised on the 2026-07-28 revision.
	assert !no_directory_init.capabilities.contains('extensions')
	no_directory_discover := skills_dispatch_2026(mut no_directory, 2, 'server/discover', '')!
	assert no_directory_discover.result.contains('"extensions":{"io.modelcontextprotocol/skills":{}}')
	assert !no_directory_discover.result.contains('directoryRead')
}

fn test_add_skill_dir_registers_nested_files_with_digests() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('acme', dir)!
	skills_initialize(mut server)!

	get_dispatch := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://acme/pdf-processing/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	get_result := decode_response(get_dispatch.response)!.decode_result[GetSkillResult]()!
	skill := get_result.skill
	assert skill.uri == 'skill://acme/pdf-processing/SKILL.md'
	assert !skill.is_dynamic()
	assert skill.frontmatter.contains('"name":"pdf-processing"')
	assert skill.frontmatter.contains('"license":"Apache-2.0"')
	assert skill.frontmatter.contains('"owner":"docs-team"')
	resources := skill.resources_array() or { panic('resources must be the array form') }
	assert resources.len == skills_test_files.len
	for resource in resources {
		relative := resource.uri.all_after('skill://acme/pdf-processing/')
		assert relative in skills_test_files
		content := skills_test_files[relative]
		assert resource.size == content.len
		assert resource.digest == 'sha256:${sha256.hexhash(content)}'
		assert resource.digest.len == 'sha256:'.len + 64
	}

	read_dispatch := server.dispatch_message(new_request(3, 'resources/read', ReadResourceParams{
		uri: 'skill://acme/pdf-processing/references/FORMS.md'
	}).encode(), stdio_session_id, .stdio)!
	read_result := decode_response(read_dispatch.response)!.decode_result[ReadResourceResult]()!
	assert read_result.contents.len == 1
	assert read_result.contents[0].text == skills_test_files['references/FORMS.md']
	assert read_result.contents[0].mime_type == 'text/markdown'

	// Skill files are ordinary resources too.
	list_dispatch := server.dispatch_message(new_request(4, 'resources/list', empty).encode(),
		stdio_session_id, .stdio)!
	list_result := decode_response(list_dispatch.response)!.decode_result[ListResourcesResult]()!
	assert list_result.resources.len == skills_test_files.len
	for resource in list_result.resources {
		assert resource.uri.starts_with('skill://acme/pdf-processing/')
	}
}

fn test_skills_directory_read_lists_children_and_directories() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('', dir)!
	skills_initialize(mut server)!

	root_dispatch := server.dispatch_message(new_request(2, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing'
		}).encode(), stdio_session_id, .stdio)!
	root := decode_response(root_dispatch.response)!.decode_result[ReadResourceDirectoryResult]()!
	mut root_uris := root.resources.map(it.uri)
	assert root_uris == [
		'skill://pdf-processing/SKILL.md',
		'skill://pdf-processing/references',
		'skill://pdf-processing/scripts',
	]
	for resource in root.resources {
		if resource.uri.ends_with('/references') || resource.uri.ends_with('/scripts') {
			assert resource.mime_type == directory_mime_type
		}
	}
	assert root.next_cursor == ''

	refs_dispatch := server.dispatch_message(new_request(3, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing/references'
		}).encode(), stdio_session_id, .stdio)!
	refs := decode_response(refs_dispatch.response)!.decode_result[ReadResourceDirectoryResult]()!
	mut refs_uris := refs.resources.map(it.uri)
	assert refs_uris == [
		'skill://pdf-processing/references/FORMS.md',
		'skill://pdf-processing/references/nested',
	]
	nested := refs.resources[1]
	assert nested.mime_type == directory_mime_type

	not_a_directory := server.dispatch_message(new_request(4, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing/SKILL.md'
		}).encode(), stdio_session_id, .stdio)!
	assert decode_response(not_a_directory.response)!.error.code == invalid_params.code
}

fn test_skills_list_paginates() {
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	for i in 0 .. 51 {
		server.add_skill(Skill{
			uri:         'skill://page-skill-${i}/SKILL.md'
			frontmatter: '{"name":"page-skill-${i}","description":"d"}'
			resources:   '"dynamic"'
		}, skills_test_handler)!
	}
	skills_initialize(mut server)!

	first_dispatch := server.dispatch_message(new_request(2, 'skills/list', empty).encode(),
		stdio_session_id, .stdio)!
	first := decode_response(first_dispatch.response)!.decode_result[ListSkillsResult]()!
	assert first.skills.len == default_list_page_size
	assert first.next_cursor == default_list_page_size.str()

	second_dispatch := server.dispatch_message(new_request(3, 'skills/list', ListSkillsParams{
		cursor: first.next_cursor
	}).encode(), stdio_session_id, .stdio)!
	second := decode_response(second_dispatch.response)!.decode_result[ListSkillsResult]()!
	assert second.skills.len == 51 - default_list_page_size
	assert second.next_cursor == ''
	assert second.skills[0].uri == 'skill://page-skill-50/SKILL.md'
}

fn test_skills_get_unknown_uri_is_invalid_params() {
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	skills_register_demo(mut server)!
	skills_initialize(mut server)!

	unknown_dispatch := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://missing/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	unknown := decode_response(unknown_dispatch.response)!
	assert unknown.error.code == invalid_params.code
	assert unknown.error.code == -32602
	assert unknown.error.message.contains('skill://missing/SKILL.md')
}

fn test_skills_dynamic_resources_and_handler_reads() {
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	skills_register_demo(mut server)!
	skills_initialize(mut server)!

	get_dispatch := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://demo/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	get_result := decode_response(get_dispatch.response)!.decode_result[GetSkillResult]()!
	assert get_result.skill.is_dynamic()
	assert get_result.skill.resources_array() == none

	read_dispatch := server.dispatch_message(new_request(3, 'resources/read', ReadResourceParams{
		uri: 'skill://demo/anything.md'
	}).encode(), stdio_session_id, .stdio)!
	read_result := decode_response(read_dispatch.response)!.decode_result[ReadResourceResult]()!
	assert read_result.contents[0].text == 'served skill://demo/anything.md'
}

fn test_skills_2026_results_carry_result_type_and_cache_fields() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('acme', dir)!

	list := skills_dispatch_2026(mut server, 1, 'skills/list', '')!
	assert list.error.code == 0
	assert list.result.contains('"skills":[')
	assert list.result.contains('"resultType":"complete"')
	assert list.result.contains('"ttlMs":300000')
	assert list.result.contains('"cacheScope":"private"')

	get := skills_dispatch_2026(mut server, 2, 'skills/get',
		'"uri":"skill://acme/pdf-processing/SKILL.md"')!
	assert get.error.code == 0
	assert get.result.contains('"skill":{')
	assert get.result.contains('"resultType":"complete"')
	assert get.result.contains('"ttlMs":300000')
	assert get.result.contains('"cacheScope":"private"')

	directory := skills_dispatch_2026(mut server, 3, 'resources/directory/read',
		'"uri":"skill://acme/pdf-processing"')!
	assert directory.error.code == 0
	assert directory.result.contains('"resources":[')
	assert directory.result.contains('"resultType":"complete"')
	assert directory.result.contains('"ttlMs":300000')
	assert directory.result.contains('"cacheScope":"private"')
}

fn test_skills_methods_require_enabling() {
	mut server := new_server(name: 'plain', version: '1.0.0')
	skills_initialize(mut server)!

	list := server.dispatch_message(new_request(2, 'skills/list', empty).encode(),
		stdio_session_id, .stdio)!
	assert decode_response(list.response)!.error.code == method_not_found.code

	directory := server.dispatch_message(new_request(3, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://demo'
		}).encode(), stdio_session_id, .stdio)!
	assert decode_response(directory.response)!.error.code == method_not_found.code
}

fn test_skill_resource_limits_are_enforced() {
	mut server := new_server(name: 'skills-server', version: '1.0.0', enable_skills: true)
	mut entries := []string{}
	for i in 0 .. max_skill_resources + 1 {
		entries << '{"uri":"skill://big/f${i}.txt","digest":"sha256:${'0'.repeat(64)}","size":1}'
	}
	mut rejected := false
	server.add_skill(Skill{
		uri:         'skill://big/SKILL.md'
		frontmatter: '{"name":"big","description":"d"}'
		resources:   '[${entries.join(',')}]'
	}, skills_test_handler) or { rejected = true }
	assert rejected

	mut oversized := false
	server.add_skill(Skill{
		uri:         'skill://huge/SKILL.md'
		frontmatter: '{"name":"huge","description":"d"}'
		resources:   '[{"uri":"skill://huge/big.bin","digest":"sha256:${'0'.repeat(64)}","size":${max_skill_bytes + 1}}]'
	}, skills_test_handler) or { oversized = true }
	assert oversized
}

// SkillsMockTransport is a scripted transport for client-side tests.
struct SkillsMockTransport {
mut:
	incoming []string
	sent     []string
}

fn (mut transport SkillsMockTransport) send(message string) ! {
	transport.sent << message
}

fn (mut transport SkillsMockTransport) receive() !string {
	if transport.incoming.len == 0 {
		return error('no messages queued in SkillsMockTransport')
	}
	message := transport.incoming[0]
	transport.incoming = transport.incoming[1..].clone()
	return message
}

fn (mut transport SkillsMockTransport) close() {}

fn skills_test_skill() Skill {
	return Skill{
		uri:         'skill://demo/SKILL.md'
		frontmatter: '{"name":"demo","description":"A demo skill"}'
		resources:   '"dynamic"'
	}
}

fn test_client_skill_helpers() {
	mut transport := &SkillsMockTransport{
		incoming: [
			// Capabilities are raw JSON on the wire, and json2 does not honor
			// `@[raw]` when encoding a struct, so the handshake frame is written
			// by hand the way a server writes it.
			'{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":"${protocol_version}","capabilities":{"extensions":{"io.modelcontextprotocol/skills":{"directoryRead":true}}},"serverInfo":{"name":"mock-server","version":"1.0.0"}}}',
			new_response(2, ListSkillsResult{
				skills: [skills_test_skill()]
			}, ResponseError{}).encode(),
			new_response(3, GetSkillResult{
				skill: skills_test_skill()
			}, ResponseError{}).encode(),
			new_response(4, ReadResourceDirectoryResult{
				resources: [
					Resource{
						uri:       'skill://demo/references'
						name:      'references'
						mime_type: directory_mime_type
					},
				]
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{})
	client.initialize()!

	declared := client.extension(skills_extension) or { 'MISSING' }
	assert declared == '{"directoryRead":true}', 'unexpected extension capability: ${declared}'
	missing := client.extension('io.example/unknown')
	if _ := missing {
		assert false
	}

	list := client.list_skills()!
	assert list.skills.len == 1
	assert list.skills[0].uri == 'skill://demo/SKILL.md'
	assert decode_request(transport.sent[2])!.method == 'skills/list'

	get := client.get_skill('skill://demo/SKILL.md')!
	assert get.skill.uri == 'skill://demo/SKILL.md'
	assert decode_request(transport.sent[3])!.method == 'skills/get'

	directory := client.read_resource_directory('skill://demo')!
	assert directory.resources.len == 1
	assert directory.resources[0].mime_type == directory_mime_type
	assert decode_request(transport.sent[4])!.method == 'resources/directory/read'

	// 2026-07-28 discovery fills the same capabilities field as a handshake.
	mut stateless_transport := &SkillsMockTransport{
		incoming: [
			'{"jsonrpc":"2.0","id":1,"result":{"supportedVersions":["${protocol_version_2026_07_28}"],"capabilities":{"extensions":{"io.modelcontextprotocol/skills":{}}}}}',
		]
	}
	mut stateless_client := new_client(stateless_transport, ClientConfig{
		stateless_2026:   true
		protocol_version: protocol_version_2026_07_28
	})
	stateless_client.initialize()!
	stateless_declared := stateless_client.extension(skills_extension) or { 'MISSING' }
	assert stateless_declared == '{}', 'unexpected discovery extension: ${stateless_declared}'
}

fn test_nested_skill_registrations_may_share_files() {
	parent := os.join_path(os.vtmp_dir(), 'mcp_nested_skill_${os.getpid()}')
	os.rmdir_all(parent) or {}
	defer {
		os.rmdir_all(parent) or {}
	}
	child := os.join_path(parent, 'child')
	os.mkdir_all(child)!
	os.write_file(os.join_path(parent, 'SKILL.md'),
		'---\nname: parent\ndescription: parent skill\n---\n')!
	os.write_file(os.join_path(parent, 'shared.txt'), 'shared\n')!
	os.write_file(os.join_path(child, 'SKILL.md'),
		'---\nname: child\ndescription: child skill\n---\n')!
	os.write_file(os.join_path(child, 'shared.txt'), 'shared\n')!
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	server.add_skill_dir('', parent)!
	// The prefix puts the child's files at the paths the parent already
	// projected; equal digests allow the overlap.
	server.add_skill_dir('parent', child)!
	skills_initialize(mut server)!
	list := server.dispatch_message(new_request(2, 'skills/list', empty).encode(),
		stdio_session_id, .stdio)!
	result := decode_response(list.response)!.decode_result[ListSkillsResult]()!
	assert result.skills.len == 2
}

fn test_empty_skill_directories_are_addressable() {
	dir := os.join_path(os.vtmp_dir(), 'mcp_empty_skill_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer {
		os.rmdir_all(dir) or {}
	}
	os.mkdir_all(os.join_path(dir, 'empty'))!
	os.write_file(os.join_path(dir, 'SKILL.md'),
		'---\nname: empty-skill\ndescription: has an empty directory\n---\n')!
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('', dir)!
	skills_initialize(mut server)!
	read := server.dispatch_message(new_request(2, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://empty-skill/empty'
		}).encode(), stdio_session_id, .stdio)!
	response := decode_response(read.response)!
	assert response.error.code == 0, 'an empty directory must be a directory resource'
	result := response.decode_result[ReadResourceDirectoryResult]()!
	assert result.resources.len == 0
}

fn test_skill_manifest_refreshes_after_disk_edit() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:                  'skills-server'
		version:               '1.0.0'
		enable_skills:         true
		enable_directory_read: true
	)
	server.add_skill_dir('', dir)!
	skills_initialize(mut server)!
	os.rmdir_all(os.join_path(dir, 'references', 'nested'))!
	os.write_file(os.join_path(dir, 'references', 'FORMS.md'), '# Changed\n')!
	os.write_file(os.join_path(dir, 'references', 'new.md'), '# New\n')!
	get := server.dispatch_message(new_request(2, 'skills/get', GetSkillParams{
		uri: 'skill://pdf-processing/SKILL.md'
	}).encode(), stdio_session_id, .stdio)!
	result := decode_response(get.response)!.decode_result[GetSkillResult]()!
	resources := result.skill.resources_array() or { panic('resources must be the array form') }
	mut changed := false
	mut added := false
	for resource in resources {
		if resource.uri == 'skill://pdf-processing/references/FORMS.md' {
			changed = resource.digest == 'sha256:${sha256.hexhash('# Changed\n')}'
		}
		if resource.uri == 'skill://pdf-processing/references/new.md' {
			added = true
		}
	}
	assert changed, 'an edited file kept its old digest'
	assert added, 'a new file was not discovered'
	read := server.dispatch_message(new_request(3, 'resources/read', ReadResourceParams{
		uri: 'skill://pdf-processing/references/FORMS.md'
	}).encode(), stdio_session_id, .stdio)!
	read_result := decode_response(read.response)!.decode_result[ReadResourceResult]()!
	assert read_result.contents[0].text == '# Changed\n'
	removed := server.dispatch_message(new_request(4, 'resources/directory/read',
		ReadResourceDirectoryParams{
			uri: 'skill://pdf-processing/references/nested'
		}).encode(), stdio_session_id, .stdio)!
	assert decode_response(removed.response)!.error.code == invalid_params.code
	assert 'skill://pdf-processing/references' in server.skill_dirs
}

// A digest mismatch must not fall back to stale bytes when the manifest
// refresh fails: resources/read reports a protocol error instead.
fn test_read_skill_resource_refuses_stale_bytes_when_refresh_fails() {
	dir := skills_create_fixture()!
	defer {
		os.rmdir_all(dir) or {}
	}
	mut server := new_server(
		name:          'skills-server'
		version:       '1.0.0'
		enable_skills: true
	)
	server.add_skill_dir('', dir)!
	skills_initialize(mut server)!
	skill_uri := 'skill://pdf-processing/SKILL.md'
	uri := 'skill://pdf-processing/references/FORMS.md'
	// Force a digest mismatch while keeping the file readable on disk.
	mut entry := server.skills[skill_uri]
	entry.digests[uri] = 'sha256:${'0'.repeat(64)}'
	// Make refresh_skill_dir fail deterministically.
	entry.dir = os.join_path(dir, 'removed-skill-root')
	server.skills[skill_uri] = entry
	assert server.skills[skill_uri].digests[uri] == 'sha256:${'0'.repeat(64)}'
	read := server.dispatch_message(new_request(2, 'resources/read', ReadResourceParams{
		uri: uri
	}).encode(), stdio_session_id, .stdio)!
	resp := decode_response(read.response)!
	assert resp.error.code == internal_error.code, 'expected a protocol error on refresh failure, got: ${read.response}'
}

fn test_extension_is_not_advertised_for_directory_reads_alone() {
	mut server := new_server(
		name:                  'directory-only'
		version:               '1.0.0'
		enable_directory_read: true
	)
	discover := skills_dispatch_2026(mut server, 2, 'server/discover', '')!
	assert !discover.result.contains('io.modelcontextprotocol/skills'), discover.result
}

// ClosedStdin is an input that is already at end of file.
struct ClosedStdin {}

fn (mut r ClosedStdin) read(mut _buf []u8) !int {
	return io.Eof{}
}

// test_serve_stdio_transport_compiles_after_monomorphize serves an empty input through
// the transport serve_stdio uses. The regression is a compile-time crash in the scoped
// monomorphize pass, reached from this function's callees.
fn test_serve_stdio_transport_compiles_after_monomorphize() {
	mut server := new_server(
		name:    'graphify'
		version: '0.0.1'
	)
	mut reader := ClosedStdin{}
	mut writer := strings.new_builder(0)
	server.serve_stdio_transport(mut reader, mut writer, stdio_session_id, .stdio) or {
		assert false, 'serve_stdio_transport failed: ${err}'
		return
	}
	assert writer.len == 0
}

// post_2026_raw posts a raw body with the 2026-07-28 headers of `method`.
fn post_2026_raw(mut server Server, method string, body string) http.Response {
	return server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   body
		header: post_2026_header(method)
	})
}

// error_of decodes the error and the raw id of a JSON-RPC error body.
fn error_of(body string) (int, string) {
	response := decode_response(body) or { panic('${err}: ${body}') }
	return response.error.code, response.id
}

fn test_is_request_id_accepts_only_strings_and_integers() {
	for id in ['1', '-7', '0', '"a"', '""', '12345678901234567890'] {
		assert is_request_id(id), id
	}
	for id in ['', 'null', 'true', '1.5', '1e3', '-', '{"a":1}', '[1]'] {
		assert !is_request_id(id), id
	}
}

fn test_stdio_rejects_invalid_jsonrpc_envelopes() {
	mut server := new_server(name: 's', version: '0')
	cases := {
		'{"jsonrpc":"2.0","id":null,"method":"ping"}':    'null'
		'{"jsonrpc":"2.0","id":true,"method":"ping"}':    'null'
		'{"jsonrpc":"2.0","id":{"a":1},"method":"ping"}': 'null'
		'{"jsonrpc":"2.0","id":1.5,"method":"ping"}':     'null'
		'{"jsonrpc":"1.0","id":5,"method":"ping"}':       '5'
		'{"id":6,"method":"ping"}':                       '6'
		'{"jsonrpc":"2.0","id":"s","result":{},"x":1}':   ''
		'{"jsonrpc":"2.0"}':                              'null'
		// Without a method, a message must carry `result` or `error`.
		'{"jsonrpc":"2.0","id":2,"params":{}}':           '2'
		'{"jsonrpc":"2.0","id":3,"method":""}':           '3'
		'{"jsonrpc":"2.0","id":1}':                       '1'
		'{"jsonrpc":"2.0","id":null}':                    'null'
		'{"jsonrpc":"2.0","id":"t","result":null}':       ''
	}
	for line, id in cases {
		dispatch := server.dispatch_message(line, stdio_session_id, .stdio)!
		if id == '' {
			// A well-formed response is delivered, not answered.
			assert !dispatch.has_response, line
			continue
		}
		assert dispatch.has_response, line
		code, got_id := error_of(dispatch.response)
		assert code == invalid_request.code, line
		assert got_id == id, line
	}
	// An error response whose id is null stays valid and is not answered.
	dispatch := server.dispatch_message('{"jsonrpc":"2.0","id":null,"error":{"code":-32700,"message":"x"}}',
		stdio_session_id, .stdio)!
	assert !dispatch.has_response
}

fn test_http_rejects_invalid_jsonrpc_envelopes() {
	mut server := new_server(name: 's', version: '0')
	meta := '"params":{"_meta":${meta_params()}}'
	for body in ['{"jsonrpc":"2.0","id":null,"method":"tools/list",${meta}}',
		'{"jsonrpc":"2.0","id":true,"method":"tools/list",${meta}}',
		'{"jsonrpc":"1.0","id":3,"method":"tools/list",${meta}}'] {
		response := post_2026_raw(mut server, 'tools/list', body)
		assert response.status_code == 400, body
		code, id := error_of(response.body)
		assert code == invalid_request.code, body
		assert id == if body.contains('"id":3') { '3' } else { 'null' }, body
	}
	// The 2025-11-25 path goes through the same check.
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","id":null,"method":"initialize","params":{}}'
	})
	assert response.status_code == 400
	code, _ := error_of(response.body)
	assert code == invalid_request.code
	// A 2025-11-25 message without a method, a `result` or an `error` is not a
	// response: it is rejected, not delivered to nobody with a 202.
	header := http.new_header(http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	for body, want in {
		'{"jsonrpc":"2.0","id":2,"params":{}}': '2'
		'{"jsonrpc":"2.0","id":3,"method":""}': '3'
		'{"jsonrpc":"2.0","id":1}':             '1'
	} {
		got := server.handle_http_request(http.Request{
			method: .post
			url:    '/mcp'
			data:   body
			header: header
		})
		assert got.status_code == 400, body
		got_code, got_id := error_of(got.body)
		assert got_code == invalid_request.code, body
		assert got_id == want, body
	}
}

fn test_http_pre_dispatch_errors_echo_the_request_id() {
	mut server := new_server(name: 's', version: '0')
	// A missing `Mcp-Method` header.
	mut header := post_2026_header('tools/list')
	header.delete_custom(mcp_method_header)
	mut response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   request_2026(5, 'tools/list', '')
		header: header
	})
	assert response.status_code == 400
	mut code, mut id := error_of(response.body)
	assert code == header_mismatch.code
	assert id == '5'
	// A 2025-11-25 request without a session.
	response = server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   new_request(8, 'tools/list', empty).encode()
	})
	code, id = error_of(response.body)
	assert code == server_not_initialized.code
	assert id == '8'
	// A 2026-07-28 request to a server that only speaks 2025-11-25.
	mut legacy := new_server(
		name:               's'
		version:            '0'
		supported_versions: [protocol_version_2025_11_25]
	)
	response = post_2026_raw(mut legacy, 'tools/list', request_2026(14, 'tools/list', ''))
	assert response.status_code == 400
	code, id = error_of(response.body)
	assert code == unsupported_protocol_version.code
	assert id == '14'
	// The request id is a string here.
	response = post_2026_raw(mut legacy, 'tools/list', Request{
		id:     '"req-1"'
		method: 'tools/list'
		params: '{"_meta":${meta_params()}}'
	}.encode())
	_, id = error_of(response.body)
	assert id == '"req-1"'
}

fn test_http_2026_maps_errors_to_http_statuses() {
	mut server := new_server(name: 's', version: '0')
	server.add_tool(Tool{
		name:         'needs_sampling'
		input_schema: '{"type":"object"}'
	}, fn (_ Context, _ string) !ToolResult {
		return missing_required_client_capability.err()
	})!
	for method in ['foo/bar', 'ping', 'initialize', 'logging/setLevel', 'resources/unsubscribe'] {
		response := post_2026_raw(mut server, method, request_2026(1, method, ''))
		assert response.status_code == 404, method
		assert (response.header.get(.content_type) or { '' }) == 'application/json'
		code, id := error_of(response.body)
		assert code == method_not_found.code, method
		assert id == '1'
	}
	mut header := post_2026_header('tools/call')
	header.set_custom(mcp_name_header, 'needs_sampling')!
	mut response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   request_2026(2, 'tools/call', '"name":"needs_sampling","arguments":{}')
		header: header
	})
	assert response.status_code == 400
	code, id := error_of(response.body)
	assert code == missing_required_client_capability.code
	assert id == '2'
	// Other errors and results keep 200.
	response = post_2026_raw(mut server, 'tools/list', request_2026(3, 'tools/list', ''))
	assert response.status_code == 200
	// An SSE-only client gets the status on its stream.
	header = post_2026_header('foo/bar')
	header.set(.accept, 'text/event-stream')
	response = server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   request_2026(4, 'foo/bar', '')
		header: header
	})
	assert response.status_code == 404
	assert response.body.contains('-32601')
}

fn test_http_2026_malformed_requests_get_the_spec_error_codes() {
	mut server := new_server(name: 's', version: '0')
	pv := '"${meta_protocol_version_key}":"${protocol_version_2026_07_28}"'
	cc := '"${meta_client_capabilities_key}":{}'
	invalid_params_cases := [
		'{}',
		'{"_meta":{${cc}}}',
		'{"_meta":{${pv}}}',
		'{"_meta":{${pv},"${meta_client_capabilities_key}":null}}',
		'{"_meta":{${pv},"${meta_client_capabilities_key}":"x"}}',
		'{"_meta":{${pv},${cc},"${meta_log_level_key}":"verbose"}}',
		'{"_meta":{${pv},${cc},"${meta_log_level_key}":5}}',
		'{"_meta":{"${meta_protocol_version_key}":5,${cc}}}',
		'{"_meta":{${pv},${cc},"${meta_client_info_key}":42}}',
	]
	for i, params in invalid_params_cases {
		body := '{"jsonrpc":"2.0","id":${i + 1},"method":"tools/list","params":${params}}'
		response := post_2026_raw(mut server, 'tools/list', body)
		assert response.status_code == 400, params
		code, id := error_of(response.body)
		assert code == invalid_params.code, params
		assert id == '${i + 1}', params
	}
	mut response := post_2026_raw(mut server, 'tools/list', '{"jsonrpc":"2.0","id":7,')
	assert response.status_code == 400
	mut code, mut id := error_of(response.body)
	assert code == parse_error.code
	assert id == 'null'
	response = post_2026_raw(mut server, 'tools/list', '[${request_2026(8, 'tools/list', '')}]')
	code, _ = error_of(response.body)
	assert code == invalid_request.code
	// A response body is not a 2026-07-28 request.
	response = post_2026_raw(mut server, 'tools/list', '{"jsonrpc":"2.0","id":20,"result":{}}')
	assert response.status_code == 400
	code, id = error_of(response.body)
	assert code == invalid_request.code
	assert id == '20'
	// An unsupported header version, with or without `_meta`, is -32022.
	mut header := post_2026_header('tools/list')
	header.set_custom(mcp_protocol_version_header, '2099-01-01')!
	response = server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","id":9,"method":"tools/list","params":{}}'
		header: header
	})
	assert response.status_code == 400
	code, id = error_of(response.body)
	assert code == unsupported_protocol_version.code
	assert id == '9'
	assert decode_response(response.body)!.error.data.contains('"supported":')
	// A header and a `_meta` version that differ stay a header mismatch.
	response = server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   request_2026(10, 'tools/list', '')
		header: header
	})
	code, _ = error_of(response.body)
	assert code == header_mismatch.code
	// A valid logLevel is still accepted.
	response = post_2026_raw(mut server, 'tools/list', '{"jsonrpc":"2.0","id":11,"method":"tools/list","params":{"_meta":{${pv},${cc},"${meta_log_level_key}":"debug"}}}')
	assert response.status_code == 200
}

fn test_stdio_2026_malformed_meta_is_invalid_params() {
	mut server := new_server(name: 's', version: '0')
	pv := '"${meta_protocol_version_key}":"${protocol_version_2026_07_28}"'
	cc := '"${meta_client_capabilities_key}":{}'
	for params in ['{"_meta":{${pv},${cc},"${meta_log_level_key}":5}}',
		'{"_meta":{${pv},${cc},"${meta_log_level_key}":"verbose"}}', '{"_meta":{${cc}}}'] {
		dispatch := server.dispatch_message('{"jsonrpc":"2.0","id":6,"method":"tools/list","params":${params}}',
			stdio_session_id, .stdio)!
		code, id := error_of(dispatch.response)
		assert code == invalid_params.code, params
		assert id == '6'
	}
}

// legacy_initialize_with_meta is a 2025-11-25 `initialize` whose `_meta` holds a
// reserved 2026-07-28 key but no protocol version.
const legacy_initialize_with_meta = '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-11-25","capabilities":{},"clientInfo":{"name":"c","version":"1"},"_meta":{"io.modelcontextprotocol/clientInfo":{"name":"c","version":"1"}}}}'

fn test_legacy_initialize_with_reserved_meta_is_not_a_2026_request() {
	mut server := new_server(name: 's', version: '0')
	dispatch := server.dispatch_message(legacy_initialize_with_meta, stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == 0, dispatch.response
	assert response.result.contains('"protocolVersion":"2025-11-25"'), dispatch.response
}

fn test_http_reserved_meta_without_header_stays_legacy() {
	mut server := new_server(name: 's', version: '0')
	header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   legacy_initialize_with_meta
		header: header
	})
	assert response.status_code == 200, response.body
	session_id := response.header.get_custom(mcp_session_id_header) or { '' }
	assert session_id != ''
	assert decode_response(response.body)!.result.contains('"protocolVersion":"2025-11-25"')
	// Without a 2026-07-28 header or `_meta` version, an HTTP request carrying
	// reserved keys keeps the 2025-11-25 session rules.
	mut list_header := header
	list_header.set_custom(mcp_session_id_header, session_id)!
	list_header.set_custom(mcp_protocol_version_header, protocol_version_2025_11_25)!
	server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","method":"notifications/initialized"}'
		header: list_header
	})
	list := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   '{"jsonrpc":"2.0","id":2,"method":"tools/list","params":{"_meta":{"${meta_client_capabilities_key}":{}}}}'
		header: list_header
	})
	assert list.status_code == 200, list.body
	assert decode_response(list.body)!.error.code == 0, list.body
}

// cancelled_with_meta is a `notifications/cancelled` line whose `_meta` holds `meta`.
fn cancelled_with_meta(meta string) string {
	return '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":3,"_meta":{${meta}}}}'
}

fn test_stdio_notifications_with_odd_meta_get_no_reply() {
	mut server := new_server(name: 's', version: '0')
	pv := '"${meta_protocol_version_key}":"${protocol_version_2026_07_28}"'
	cc := '"${meta_client_capabilities_key}":{}'
	for meta in [cc, '"${meta_client_info_key}":42', '${pv},${cc},"${meta_log_level_key}":"bogus"',
		pv, '"${meta_protocol_version_key}":"1999-01-01"'] {
		line := cancelled_with_meta(meta)
		dispatch := server.dispatch_message(line, stdio_session_id, .stdio)!
		assert !dispatch.has_response, line
	}
}

fn test_http_2026_notification_is_not_held_to_request_meta() {
	mut server := new_server(name: 's', version: '0')
	pv := '"${meta_protocol_version_key}":"${protocol_version_2026_07_28}"'
	cc := '"${meta_client_capabilities_key}":{}'
	for meta in [pv, '${pv},${cc},"${meta_log_level_key}":"bogus"'] {
		response := post_2026_raw(mut server, 'notifications/cancelled', cancelled_with_meta(meta))
		assert response.status_code == 202, '${meta}: ${response.body}'
	}
}

fn test_wrongly_typed_envelope_members_are_invalid_requests() {
	mut server := new_server(name: 's', version: '0')
	cases := {
		'{"jsonrpc":2.0,"id":1,"method":"ping"}':     '1'
		'{"jsonrpc":"2.0","id":2,"method":5}':        '2'
		'{"jsonrpc":"2.0","id":"a","method":["x"]}':  '"a"'
		'{"jsonrpc":"2.0","id":1.5,"method":true}':   'null'
		'{"jsonrpc":"2.0","method":{},"id":{"a":3}}': 'null'
	}
	for line, want in cases {
		dispatch := server.dispatch_message(line, stdio_session_id, .stdio)!
		assert dispatch.has_response, line
		code, id := error_of(dispatch.response)
		assert code == invalid_request.code, line
		assert id == want, line
		response := post_2026_raw(mut server, 'ping', line)
		assert response.status_code == 400, line
		http_code, http_id := error_of(response.body)
		assert http_code == invalid_request.code, line
		assert http_id == want, line
	}
	// Only a body that is not JSON at all is a parse error.
	for line in ['{"jsonrpc":"2.0","id":1,', 'nope', '{"a":1}}'] {
		server.dispatch_message(line, stdio_session_id, .stdio) or {
			assert err.code() == parse_error.code, line
			continue
		}
		assert false, line
	}
}

fn test_http_2026_notification_without_meta_takes_the_header_version() {
	seen := chan string{cap: 4}
	mut server := new_server(
		name:                 's'
		version:              '0'
		notification_handler: fn [seen] (ctx Context, method string, _ string) {
			seen <- '${method} ${ctx.protocol_version}'
		}
	)
	// 2026-07-28 removed the handshake, and its implementations never emit
	// -32002: a removed notification without `_meta` is unknown, not early.
	response := post_2026_raw(mut server, 'notifications/initialized', '{"jsonrpc":"2.0","method":"notifications/initialized"}')
	code, _ := error_of(response.body)
	assert code == method_not_found.code, response.body
	// Any other notification reaches the handler with a 2026-07-28 context.
	accepted := post_2026_raw(mut server, 'notifications/roots/list_changed', '{"jsonrpc":"2.0","method":"notifications/roots/list_changed"}')
	assert accepted.status_code == 202, accepted.body
	mut got := ''
	assert seen.try_pop(mut got) == .success
	assert got == 'notifications/roots/list_changed ${protocol_version_2026_07_28}'
}

fn test_unstructured_params_are_invalid_requests() {
	mut server := new_server(name: 's', version: '0')
	for line, want in {
		'{"jsonrpc":"2.0","id":6,"method":"ping","params":5}':      '6'
		'{"jsonrpc":"2.0","id":"s","method":"ping","params":"x"}':  '"s"'
		'{"jsonrpc":"2.0","id":8,"method":"ping","params":true}':   '8'
		'{"jsonrpc":"2.0","id":9,"method":"ping","params":-1.5e3}': '9'
	} {
		dispatch := server.dispatch_message(line, stdio_session_id, .stdio)!
		assert dispatch.has_response, line
		code, id := error_of(dispatch.response)
		assert code == invalid_request.code, line
		assert id == want, line
		response := post_2026_raw(mut server, 'ping', line)
		assert response.status_code == 400, line
		http_code, http_id := error_of(response.body)
		assert http_code == invalid_request.code, line
		assert http_id == want, line
	}
	// An object, an array or a null `params` passes the envelope check.
	for line in ['{"jsonrpc":"2.0","id":1,"method":"ping","params":{}}',
		'{"jsonrpc":"2.0","id":1,"method":"ping","params":[]}',
		'{"jsonrpc":"2.0","id":1,"method":"ping","params":null}'] {
		dispatch := server.dispatch_message(line, stdio_session_id, .stdio)!
		assert dispatch.has_response, line
		assert !dispatch.response.contains('"error"'), dispatch.response
	}
	// Every path names an invalid message the same way.
	for line in ['{"jsonrpc":"2.0","id":2,"method":5}', '{"jsonrpc":"2.0","id":2,"method":null}'] {
		dispatch := server.dispatch_message(line, stdio_session_id, .stdio)!
		assert dispatch.response.contains(invalid_message_text), dispatch.response
	}
}
