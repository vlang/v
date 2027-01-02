module mcp

import io
import json2 as json
import net.http
import sync
import time

fn test_server_routes_initialize_and_registered_features() {
	mut server := new_server(
		name:         'test-server'
		version:      '1.2.3'
		instructions: 'Be precise.'
	)
	server.add_tool(Tool{
		name:        'say_hello'
		description: 'Returns a greeting'
	}, fn (ctx Context, arguments string) !ToolResult {
		assert ctx.session_id == stdio_session_id
		assert ctx.transport == .stdio
		assert arguments == '{"name":"V"}'
		return tool_text_result('Hello, V!')
	})!
	server.add_resource(Resource{
		uri:       'resource://guide'
		name:      'guide'
		mime_type: 'text/plain'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [
				ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'guide contents'
				},
			]
		}
	})!
	server.add_resource_template(ResourceTemplate{
		uri_template: 'resource://docs/{slug}'
		name:         'docs'
	})!
	server.add_prompt(Prompt{
		name:        'review'
		description: 'Review some code'
		arguments:   [
			PromptArgument{
				name:     'code'
				required: true
			},
		]
	}, fn (_ Context, arguments string) !GetPromptResult {
		assert arguments == '{"code":"fn main() {}"}'
		return GetPromptResult{
			description: 'Review prompt'
			messages:    [
				prompt_text_message('user', 'Review this code'),
			]
		}
	})!

	init_request := Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{"roots":{}}'
			client_info:      Implementation{
				name:    'test-client'
				version: '0.1.0'
			}
		})
	}
	init_dispatch := server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	assert init_dispatch.has_response
	init_response := decode_response(init_dispatch.response)!
	init_result := init_response.decode_result[InitializeResult]()!
	assert init_result.server_info.name == 'test-server'
	assert init_result.instructions == 'Be precise.'
	assert init_result.capabilities == '{"tools":{"listChanged":true},"resources":{"listChanged":true,"subscribe":true},"prompts":{"listChanged":true}}'

	blocked_dispatch := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	blocked_response := decode_response(blocked_dispatch.response)!
	assert blocked_response.error.code == server_not_initialized.code

	initialized := server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!
	assert !initialized.has_response

	tools_list := server.dispatch_message(new_request(3, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	tools_result := decode_response(tools_list.response)!.decode_result[ListToolsResult]()!
	assert tools_result.tools.len == 1
	assert tools_result.tools[0].name == 'say_hello'

	tool_call := server.dispatch_message(Request{
		id:     encode_id(4)
		method: 'tools/call'
		params: '{"name":"say_hello","arguments":{"name":"V"}}'
	}.encode(), stdio_session_id, .stdio)!
	tool_result := decode_response(tool_call.response)!.decode_result[ToolResult]()!
	assert tool_result.content.contains('Hello, V!')
	assert !tool_result.is_error

	resource_list := server.dispatch_message(new_request(5, 'resources/list', empty).encode(),
		stdio_session_id, .stdio)!
	resource_list_result :=
		decode_response(resource_list.response)!.decode_result[ListResourcesResult]()!
	assert resource_list_result.resources.len == 1
	assert resource_list_result.resources[0].uri == 'resource://guide'

	resource_templates := server.dispatch_message(new_request(6, 'resources/templates/list', empty).encode(),
		stdio_session_id, .stdio)!
	resource_template_result :=
		decode_response(resource_templates.response)!.decode_result[ListResourceTemplatesResult]()!
	assert resource_template_result.resource_templates.len == 1
	assert resource_template_result.resource_templates[0].uri_template == 'resource://docs/{slug}'

	resource_read := server.dispatch_message(new_request(7, 'resources/read', ReadResourceParams{
		uri: 'resource://guide'
	}).encode(), stdio_session_id, .stdio)!
	resource_read_result :=
		decode_response(resource_read.response)!.decode_result[ReadResourceResult]()!
	assert resource_read_result.contents.len == 1
	assert resource_read_result.contents[0].text == 'guide contents'

	prompts_list := server.dispatch_message(new_request(8, 'prompts/list', empty).encode(),
		stdio_session_id, .stdio)!
	prompts_list_result :=
		decode_response(prompts_list.response)!.decode_result[ListPromptsResult]()!
	assert prompts_list_result.prompts.len == 1
	assert prompts_list_result.prompts[0].name == 'review'

	prompt_get := server.dispatch_message(Request{
		id:     encode_id(9)
		method: 'prompts/get'
		params: '{"name":"review","arguments":{"code":"fn main() {}"}}'
	}.encode(), stdio_session_id, .stdio)!
	prompt_result := decode_response(prompt_get.response)!.decode_result[GetPromptResult]()!
	assert prompt_result.messages.len == 1
	assert prompt_result.messages[0].role == 'user'

	ping := server.dispatch_message(new_request(10, 'ping', empty).encode(), stdio_session_id,
		.stdio)!
	ping_result := decode_response(ping.response)!.decode_result[EmptyObject]()!
	assert ping_result == empty_object
}

// Poll local servers every millisecond while keeping the two-second startup budget.
const http_test_startup = http.WaitTillRunningParams{
	max_retries:     2000
	retry_period_ms: 1
}

fn test_server_http_sessions_and_delete() {
	mut server_value := new_server(
		name:    'http-server'
		version: '0.0.1'
	)
	mut server := &server_value
	server.add_tool(Tool{
		name: 'ping_tool'
	}, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('pong')
	})!

	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	addr := server.http_server.addr
	url := 'http://${addr}/mcp'

	mut init_header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json'
	})
	init_response := http.fetch(
		method: .post
		url:    url
		data:   Request{
			id:     encode_id(1)
			method: 'initialize'
			params: encode_initialize_params(InitializeParams{
				protocol_version: protocol_version
				capabilities:     '{}'
				client_info:      Implementation{
					name:    'http-client'
					version: '0.1.0'
				}
			})
		}.encode()
		header: init_header
	)!
	assert init_response.status_code == 200
	session_id := init_response.header.get_custom(mcp_session_id_header) or {
		assert false
		return
	}
	assert session_id != ''

	mut notification_header := init_header
	notification_header.set_custom(mcp_session_id_header, session_id)!
	notification_response := http.fetch(
		method: .post
		url:    url
		data:   new_notification('notifications/initialized', empty).encode()
		header: notification_header
	)!
	assert notification_response.status_code == 202

	mut list_header := notification_header
	list_header.set(.accept, 'text/event-stream')
	list_response := http.fetch(
		method: .post
		url:    url
		data:   new_request(2, 'tools/list', empty).encode()
		header: list_header
	)!
	assert list_response.status_code == 200
	assert list_response.header.get(.content_type)?.starts_with(event_stream_content_type)
	list_messages := parse_sse_messages(list_response.body)!
	assert list_messages.len == 1
	list_result := decode_response(list_messages[0])!.decode_result[ListToolsResult]()!
	assert list_result.tools.len == 1
	assert list_result.tools[0].name == 'ping_tool'

	mut delete_header := http.new_header()
	delete_header.set_custom(mcp_session_id_header, session_id)!
	delete_response := http.fetch(
		method: .delete
		url:    url
		header: delete_header
	)!
	assert delete_response.status_code == 200

	mut stale_header := init_header
	stale_header.set_custom(mcp_session_id_header, session_id)!
	stale_response := http.fetch(
		method: .post
		url:    url
		data:   new_request(3, 'tools/list', empty).encode()
		header: stale_header
	)!
	assert stale_response.status_code == 404
	server.close()
	server_thread.wait() or {}
}

// Session ids are generated from a thread-safe source and the existence check
// and insert share one lock section, so concurrent requests never collide.
fn session_ids_worker(n int) []string {
	mut server := new_server(
		name:    'race-server'
		version: '0.0.1'
	)
	mut ids := []string{}
	for _ in 0 .. n {
		session := server.create_http_session() or { panic(err) }
		ids << session.id
	}
	return ids
}

fn test_concurrent_http_session_ids_are_unique() {
	mut threads := []thread []string{}
	for _ in 0 .. 4 {
		threads << spawn session_ids_worker(250)
	}
	mut seen := map[string]bool{}
	mut total := 0
	for ids in threads.wait() {
		for id in ids {
			total++
			assert id !in seen, 'duplicate session id ${id}'
			seen[id] = true
		}
	}
	assert total == 1000
}

fn http_initialize(url string) !(string, http.Header) {
	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	response := http.fetch(
		method: .post
		url:    url
		data:   Request{
			id:     encode_id(1)
			method: 'initialize'
			params: encode_initialize_params(InitializeParams{
				protocol_version: protocol_version
				capabilities:     '{}'
				client_info:      Implementation{
					name:    'spec-test'
					version: '0.0.1'
				}
			})
		}.encode()
		header: header
	)!
	if response.status_code != 200 {
		return error('initialize failed: ${response.status_code}')
	}
	session_id := response.header.get_custom(mcp_session_id_header) or {
		return error('missing session id')
	}
	return session_id, header
}

fn test_http_rejects_disallowed_origin() {
	mut server_value := new_server(
		name:            'origin-server'
		version:         '0.0.1'
		allowed_origins: ['https://allowed.example']
	)
	mut server := &server_value
	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'

	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	header.set_custom('Origin', 'https://attacker.example')!
	response := http.fetch(
		method: .post
		url:    url
		data:   Request{
			id:     encode_id(1)
			method: 'initialize'
			params: encode_initialize_params(InitializeParams{
				protocol_version: protocol_version
				capabilities:     '{}'
				client_info:      Implementation{
					name:    'attacker'
					version: '0.0.1'
				}
			})
		}.encode()
		header: header
	)!
	assert response.status_code == 403

	server.close()
	server_thread.wait() or {}
}

fn test_http_rejects_unsupported_protocol_version_header() {
	mut server_value := new_server(
		name:    'version-server'
		version: '0.0.1'
	)
	mut server := &server_value
	server.add_tool(Tool{ name: 'noop' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!

	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'

	session_id, mut header := http_initialize(url)!
	header.set_custom(mcp_session_id_header, session_id)!
	header.set_custom(mcp_protocol_version_header, '1999-01-01')!
	response := http.fetch(
		method: .post
		url:    url
		data:   new_notification('notifications/initialized', empty).encode()
		header: header
	)!
	assert response.status_code == 400

	server.close()
	server_thread.wait() or {}
}

fn test_http_rejects_unacceptable_accept_header() {
	mut server_value := new_server(
		name:    'accept-server'
		version: '0.0.1'
	)
	mut server := &server_value
	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'

	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'image/png'
	})
	response := http.fetch(
		method: .post
		url:    url
		data:   new_request(1, 'ping', empty).encode()
		header: header
	)!
	assert response.status_code == 406

	server.close()
	server_thread.wait() or {}
}

fn test_tool_annotations_are_serialized() {
	mut server := new_server(name: 'annot', version: '0')
	server.add_tool(Tool{
		name:        'annotated'
		description: 'demo'
		annotations: ToolAnnotations{
			title:           'Read-only fetcher'
			read_only_hint:  true
			open_world_hint: false
		}
	}, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!

	encoded := encode_tool(server.tools['annotated'].tool)
	assert encoded.contains('"annotations":{"title":"Read-only fetcher","readOnlyHint":true,"openWorldHint":false}')
}

fn test_list_changed_notifications_are_queued_after_initialize() {
	mut server := new_server(name: 'listchanged', version: '0')
	init_request := Request{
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
	}
	server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	server.add_tool(Tool{ name: 'late' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	server.add_resource(Resource{ uri: 'res://x', name: 'x' }, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [ResourceContents{
				uri:  uri
				text: 'x'
			}]
		}
	})!
	server.add_prompt(Prompt{ name: 'late_prompt' }, fn (_ Context, _ string) !GetPromptResult {
		return GetPromptResult{}
	})!

	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 3
	assert decode_notification(queue[0])!.method == 'notifications/tools/list_changed'
	assert decode_notification(queue[1])!.method == 'notifications/resources/list_changed'
	assert decode_notification(queue[2])!.method == 'notifications/prompts/list_changed'
}

fn test_resources_subscribe_then_updated_notifies_only_subscribers() {
	mut server := new_server(name: 'sub', version: '0')
	server.add_resource(Resource{ uri: 'res://x', name: 'x' }, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [ResourceContents{
				uri:  uri
				text: 'x'
			}]
		}
	})!
	init_request := Request{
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
	}
	server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	subscribe := server.dispatch_message(new_request(2, 'resources/subscribe', SubscribeParams{
		uri: 'res://x'
	}).encode(), stdio_session_id, .stdio)!
	assert decode_response(subscribe.response)!.error.code == 0

	server.notify_resource_updated('res://x')
	server.notify_resource_updated('res://other')

	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 1
	notif := decode_notification(queue[0])!
	assert notif.method == 'notifications/resources/updated'
	assert notif.params.contains('"uri":"res://x"')

	unsubscribe := server.dispatch_message(new_request(3, 'resources/unsubscribe', SubscribeParams{
		uri: 'res://x'
	}).encode(), stdio_session_id, .stdio)!
	assert decode_response(unsubscribe.response)!.error.code == 0
	server.notify_resource_updated('res://x')
	assert server.drain_session_notifications(stdio_session_id).len == 0
}

fn test_logging_set_level_filters_messages_below_threshold() {
	mut server := new_server(name: 'log', version: '0', enable_logging: true)
	init_request := Request{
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
	}
	init_dispatch := server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	init_response := decode_response(init_dispatch.response)!
	init_result := init_response.decode_result[InitializeResult]()!
	assert init_result.capabilities.contains('"logging":{}')
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	set_level := server.dispatch_message(new_request(2, 'logging/setLevel', SetLevelParams{
		level: 'warning'
	}).encode(), stdio_session_id, .stdio)!
	assert decode_response(set_level.response)!.error.code == 0

	server.notify_log(.debug, 'svc', '"low"')
	server.notify_log(.warning, 'svc', '"hi"')
	server.notify_log(.error, 'svc', '{"k":1}')

	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 2
	first := decode_notification(queue[0])!
	assert first.method == 'notifications/message'
	assert first.params.contains('"level":"warning"')
	assert first.params.contains('"logger":"svc"')
	second := decode_notification(queue[1])!
	assert second.params.contains('"level":"error"')
	assert second.params.contains('"data":{"k":1}')
}

fn test_logging_set_level_unknown_returns_invalid_params() {
	mut server := new_server(name: 'log', version: '0', enable_logging: true)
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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	dispatch := server.dispatch_message(new_request(2, 'logging/setLevel', SetLevelParams{
		level: 'fatal'
	}).encode(), stdio_session_id, .stdio)!
	assert decode_response(dispatch.response)!.error.code == invalid_params.code
}

fn test_logging_disabled_rejects_set_level() {
	mut server := new_server(name: 'log', version: '0')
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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	dispatch := server.dispatch_message(new_request(2, 'logging/setLevel', SetLevelParams{
		level: 'info'
	}).encode(), stdio_session_id, .stdio)!
	assert decode_response(dispatch.response)!.error.code == method_not_found.code
}

fn test_progress_token_is_extracted_and_notification_is_sent() {
	mut server := new_server(name: 'p', version: '0')
	server.add_tool(Tool{ name: 'work' }, fn (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(0.25, 1.0, 'starting')
		ctx.notify_progress(1.0, 1.0, 'done')
		return tool_text_result('done')
	})!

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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"work","arguments":{},"_meta":{"progressToken":"abc"}}}',
		stdio_session_id, .stdio)!

	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 2
	first := decode_notification(queue[0])!
	assert first.method == 'notifications/progress'
	assert first.params.contains('"progressToken":"abc"')
	assert first.params.contains('"progress":0.25')
	assert first.params.contains('"total":1')
	assert first.params.contains('"message":"starting"')
}

fn test_cancellation_marks_request_until_cleared() {
	mut server := new_server(name: 'c', version: '0')
	server.add_tool(Tool{ name: 'check' }, fn (ctx Context, _ string) !ToolResult {
		assert ctx.is_cancelled()
		return tool_text_result('seen')
	})!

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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	// Request ids carry their JSON form unchanged (string vs number) so the
	// cancellation must use the exact same form per spec.
	server.dispatch_message('{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":7,"reason":"user"}}',
		stdio_session_id, .stdio)!
	assert server.is_request_cancelled(stdio_session_id, '7')

	server.dispatch_message('{"jsonrpc":"2.0","id":7,"method":"tools/call","params":{"name":"check","arguments":{}}}',
		stdio_session_id, .stdio)!
	assert !server.is_request_cancelled(stdio_session_id, '7')
}

fn test_completion_complete_routes_to_registered_handler() {
	mut server := new_server(name: 'cplt', version: '0')
	server.add_prompt(Prompt{
		name:      'review'
		arguments: [PromptArgument{
			name: 'lang'
		}]
	}, fn (_ Context, _ string) !GetPromptResult {
		return GetPromptResult{}
	})!
	server.add_completion(CompletionRef{ ref_type: 'ref/prompt', name: 'review' }, 'lang', fn (_ Context, current_value string, _ string) !CompletionResult {
		candidates := ['rust', 'python', 'go', 'v']
		matches := candidates.filter(it.starts_with(current_value))
		return CompletionResult{
			values:   matches
			total:    matches.len
			has_more: false
		}
	})!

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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	dispatch := server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"completion/complete","params":{"ref":{"type":"ref/prompt","name":"review"},"argument":{"name":"lang","value":"r"}}}',
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body.contains('"values":["rust"]')
	assert body.contains('"total":1')
	assert body.contains('"hasMore":false')
}

fn test_completion_unknown_handler_returns_empty_values() {
	mut server := new_server(name: 'cplt', version: '0')
	server.add_completion(CompletionRef{ ref_type: 'ref/resource', uri: 'res://a' }, 'k', fn (_ Context, _ string, _ string) !CompletionResult {
		return CompletionResult{
			values: ['x']
		}
	})!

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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	dispatch := server.dispatch_message('{"jsonrpc":"2.0","id":2,"method":"completion/complete","params":{"ref":{"type":"ref/resource","uri":"res://other"},"argument":{"name":"k","value":""}}}',
		stdio_session_id, .stdio)!
	body := decode_response(dispatch.response)!.result
	assert body == '{"completion":{"values":[]}}'
}

fn test_http_get_streams_queued_notifications_with_event_ids() {
	mut server_value := new_server(name: 'sse', version: '0', enable_logging: true)
	mut server := &server_value
	server.add_resource(Resource{ uri: 'res://x', name: 'x' }, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [ResourceContents{
				uri:  uri
				text: 'x'
			}]
		}
	})!

	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'

	session_id, mut header := http_initialize(url)!
	header.set_custom(mcp_session_id_header, session_id)!
	notification_response := http.fetch(
		method: .post
		url:    url
		data:   new_notification('notifications/initialized', empty).encode()
		header: header
	)!
	assert notification_response.status_code == 202

	server.notify_log(.info, 'svc', '"hello"')
	server.notify_log(.warning, 'svc', '"world"')

	mut get_header := http.new_header()
	get_header.set(.accept, 'text/event-stream')
	get_header.set_custom(mcp_session_id_header, session_id)!
	stream := http.fetch(
		method: .get
		url:    url
		header: get_header
	)!
	assert stream.status_code == 200
	assert stream.header.get(.content_type)?.starts_with(event_stream_content_type)
	assert stream.body.contains('id: 1')
	assert stream.body.contains('id: 2')
	first_messages := parse_sse_messages(stream.body)!
	assert first_messages.len == 2
	assert decode_notification(first_messages[0])!.method == 'notifications/message'

	mut resume_header := get_header
	resume_header.set_custom(last_event_id_header, '1')!
	resume := http.fetch(
		method: .get
		url:    url
		header: resume_header
	)!
	assert resume.body.contains('id: 2')
	assert !resume.body.contains('id: 1\n')

	server.close()
	server_thread.wait() or {}
}

fn test_server_initiated_list_roots_round_trip() {
	mut server := new_server(name: 'roots', version: '0')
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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	mut request_thread := spawn fn [mut server] () !ListRootsResult {
		return server.list_roots(stdio_session_id, 1 * time.second)
	}()

	// Drain the queued request and respond as a client would.
	mut server_request_id := ''
	deadline := time.now().add(1 * time.second)
	for time.now() < deadline {
		queued := server.drain_session_notifications(stdio_session_id)
		if queued.len != 0 {
			req := decode_request(queued[0])!
			assert req.method == 'roots/list'
			server_request_id = req.id
			break
		}
		time.sleep(2 * time.millisecond)
	}
	assert server_request_id != ''

	server.dispatch_message('{"jsonrpc":"2.0","id":${server_request_id},"result":{"roots":[{"uri":"file:///tmp","name":"tmp"}]}}',
		stdio_session_id, .stdio)!
	roots := request_thread.wait()!
	assert roots.roots.len == 1
	assert roots.roots[0].uri == 'file:///tmp'
}

fn test_server_initiated_request_returns_on_timeout() {
	mut server := new_server(name: 'roots', version: '0')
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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	watch := time.new_stopwatch()
	server.list_roots(stdio_session_id, 20 * time.millisecond) or {
		// Keep the allowance for CI scheduler jitter.
		elapsed := watch.elapsed()
		assert elapsed < 500 * time.millisecond
		assert err.msg().contains('timeout')
		return
	}
	assert false, 'list_roots should have timed out'
}

fn test_late_response_after_timeout_does_not_leak_pending() {
	mut server := new_server(name: 'late', version: '0')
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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	server.list_roots(stdio_session_id, 20 * time.millisecond) or {
		assert err.msg().contains('timeout')
	}

	// The waiter has cleaned up its semaphore; a late reply must be dropped
	// rather than parked in `pending_responses` forever.
	mut server_request_id := ''
	rlock server.state {
		session := server.state.sessions[stdio_session_id]
		server_request_id = '"server-${session.next_request_seq - 1}"'
	}
	server.dispatch_message('{"jsonrpc":"2.0","id":${server_request_id},"result":{"roots":[]}}',
		stdio_session_id, .stdio)!

	rlock server.state {
		session := server.state.sessions[stdio_session_id]
		assert session.pending_responses.len == 0
	}
}

fn test_http_get_resume_drains_queue_before_replay() {
	mut server_value := new_server(name: 'resume', version: '0', enable_logging: true)
	mut server := &server_value
	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'

	session_id, mut header := http_initialize(url)!
	header.set_custom(mcp_session_id_header, session_id)!
	notification_response := http.fetch(
		method: .post
		url:    url
		data:   new_notification('notifications/initialized', empty).encode()
		header: header
	)!
	assert notification_response.status_code == 202

	// First batch: drained on the initial GET, assigns ids 1..2.
	server.notify_log(.info, 'svc', '"first"')
	server.notify_log(.info, 'svc', '"second"')

	mut get_header := http.new_header()
	get_header.set(.accept, 'text/event-stream')
	get_header.set_custom(mcp_session_id_header, session_id)!
	first := http.fetch(method: .get, url: url, header: get_header)!
	assert first.status_code == 200
	assert first.body.contains('id: 1')
	assert first.body.contains('id: 2')

	// Second batch arrives while the client is between GETs — it stays in the
	// notification queue and would be missed if the resume only replayed the
	// event log without draining first.
	server.notify_log(.info, 'svc', '"third"')
	server.notify_log(.info, 'svc', '"fourth"')

	mut resume_header := get_header
	resume_header.set_custom(last_event_id_header, '2')!
	resume := http.fetch(method: .get, url: url, header: resume_header)!
	assert resume.status_code == 200
	assert resume.body.contains('id: 3')
	assert resume.body.contains('id: 4')
	assert resume.body.contains('"third"')
	assert resume.body.contains('"fourth"')

	server.close()
	server_thread.wait() or {}
}

fn test_http_returns_json_when_accept_lists_both() {
	mut server_value := new_server(
		name:    'json-default-server'
		version: '0.0.1'
	)
	mut server := &server_value
	server.add_tool(Tool{ name: 'steps' }, fn (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(1, 1, '')
		return tool_text_result('done')
	})!
	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'

	session_id, mut header := http_initialize(url)!
	header.set_custom(mcp_session_id_header, session_id)!
	notification_response := http.fetch(
		method: .post
		url:    url
		data:   new_notification('notifications/initialized', empty).encode()
		header: header
	)!
	assert notification_response.status_code == 202

	ping_response := http.fetch(
		method: .post
		url:    url
		data:   new_request(2, 'ping', empty).encode()
		header: header
	)!
	assert ping_response.status_code == 200
	assert ping_response.header.get(.content_type)?.starts_with(default_content_type)

	// A request with a progressToken gets SSE, which carries its progress.
	progress_response := http.fetch(
		method: .post
		url:    url
		data:   Request{
			id:     '3'
			method: 'tools/call'
			params: '{"name":"steps","_meta":{"progressToken":"p"}}'
		}.encode()
		header: header
	)!
	assert progress_response.status_code == 200
	assert progress_response.header.get(.content_type)?.starts_with(event_stream_content_type)
	messages := parse_sse_messages(progress_response.body)!
	assert messages.len == 2
	assert decode_notification(messages[0])!.method == 'notifications/progress'
	assert decode_response(messages[1])!.id == '3'

	server.close()
	server_thread.wait() or {}
}

fn test_initialize_negotiates_supported_protocol_version() {
	mut server := new_server(
		name:         'negotiation-server'
		version:      '1.0.0'
		instructions: 'Ask first.'
	)
	init_dispatch := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version_2026_07_28
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'future-client'
				version: '2.0.0'
			}
		})
	}.encode(), stdio_session_id, .stdio)!
	init_response := decode_response(init_dispatch.response)!
	assert init_response.error.code == 0
	init_result := init_response.decode_result[InitializeResult]()!
	// 2026-07-28 has no handshake, so `initialize` settles on a legacy version.
	assert init_result.protocol_version == protocol_version

	// The session runs on the revision the result announced.
	rlock server.state {
		assert server.state.sessions[stdio_session_id].protocol_version ==
			protocol_version_2025_11_25
	}
}

fn test_initialize_unknown_version_announces_server_preferred() {
	mut server := new_server(
		name:    'fallback-server'
		version: '1.0.0'
	)
	init_dispatch := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: '1999-01-01'
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'ancient-client'
				version: '0.0.1'
			}
		})
	}.encode(), stdio_session_id, .stdio)!
	init_result := decode_response(init_dispatch.response)!.decode_result[InitializeResult]()!
	assert init_result.protocol_version == protocol_version_2025_11_25

	rlock server.state {
		assert server.state.sessions[stdio_session_id].protocol_version ==
			protocol_version_2025_11_25
	}
}

fn test_server_discover_works_without_initialize_over_stdio() {
	mut server := new_server(
		name:    'discover-server'
		version: '1.0.0'
	)
	server.add_tool(Tool{ name: 'noop' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!

	discover := server.dispatch_message(new_request(1, 'server/discover', empty).encode(),
		stdio_session_id, .stdio)!
	assert discover.has_response
	discover_response := decode_response(discover.response)!
	assert discover_response.error.code == 0
	result := discover_response.result
	assert result.contains('"supportedVersions":["2025-11-25","2026-07-28"]')
	assert result.contains('"capabilities":{"tools":{"listChanged":true}}')
	// No instructions were configured, so the key must be absent.
	assert !result.contains('"instructions"')
	// The CacheableResult fields only exist on 2026-07-28 sessions.
	assert !result.contains('"resultType"')
	assert !result.contains('"ttlMs"')
	assert !result.contains('"cacheScope"')
}

fn test_server_discover_on_2026_session_includes_cacheable_fields() {
	mut server := new_server(
		name:         'discover-2026-server'
		version:      '1.0.0'
		instructions: 'Be brief.'
		cache_ttl_ms: 60_000
		cache_scope:  'public'
	)
	// `initialize` never negotiates 2026-07-28: a 2026-07-28 request names its
	// revision in `_meta`.
	discover := server.dispatch_message(stateless_request(2, 'server/discover', '', '',
		''), stdio_session_id, .stdio)!
	result := decode_response(discover.response)!.result
	assert result.contains('"supportedVersions":["2025-11-25","2026-07-28"]')
	assert result.contains('"instructions":"Be brief."')
	assert result.contains('"resultType":"complete"')
	assert result.contains('"ttlMs":60000')
	assert result.contains('"cacheScope":"public"')
}

fn test_server_discover_defaults_to_server_preference_without_session() {
	mut server := new_server(
		name:             'discover-default-server'
		version:          '1.0.0'
		protocol_version: protocol_version_2026_07_28
	)
	assert server.supported_versions == default_supported_versions

	discover := server.dispatch_message(new_request(1, 'server/discover', empty).encode(),
		stdio_session_id, .stdio)!
	result := decode_response(discover.response)!.result
	// With no session the server preference applies, so the 2026-only
	// CacheableResult fields are present.
	assert result.contains('"resultType":"complete"')
	assert result.contains('"ttlMs":300000')
	assert result.contains('"cacheScope":"private"')
}

// stateless_params builds 2026-07-28 request params carrying the reserved
// `_meta` keys, with an optional progress token and the given `Mcp-Name` target
// spliced into the body.
fn stateless_params(method string, name string, log_level string, client_name string) string {
	mut meta := []string{}
	meta << '"${meta_protocol_version_key}":"${protocol_version_2026_07_28}"'
	meta << '"${meta_client_capabilities_key}":{}'
	if log_level != '' {
		meta << '"${meta_log_level_key}":"${log_level}"'
	}
	if client_name != '' {
		meta << '"${meta_client_info_key}":{"name":"${client_name}","version":"9.9.9"}'
	}
	meta_fields := meta.join(',')
	mut fields := ['"_meta":{${meta_fields}}']
	match method {
		'tools/call' {
			fields << '"name":"${name}"'
			fields << '"arguments":{}'
		}
		'resources/read' {
			fields << '"uri":"${name}"'
		}
		'prompts/get' {
			fields << '"name":"${name}"'
		}
		else {}
	}
	return '{${fields.join(',')}}'
}

fn stateless_request(id int, method string, name string, log_level string, client_name string) string {
	return Request{
		id:     encode_id(id)
		method: method
		params: stateless_params(method, name, log_level, client_name)
	}.encode()
}

// build_stateless_header assembles the request headers of a 2026-07-28
// Streamable HTTP POST. An empty `version`, `method` or `name` omits that
// header, which is how the mismatch cases are built.
fn build_stateless_header(version string, method string, name string) http.Header {
	mut header := http.new_header(http.HeaderConfig{
		key:   .content_type
		value: 'application/json'
	}, http.HeaderConfig{
		key:   .accept
		value: 'application/json, text/event-stream'
	})
	if version != '' {
		header.set_custom(mcp_protocol_version_header, version) or {}
	}
	if method != '' {
		header.set_custom(mcp_method_header, method) or {}
	}
	if name != '' {
		header.set_custom(mcp_name_header, name) or {}
	}
	return header
}

fn stateless_http_header(method string, name string) http.Header {
	return build_stateless_header(protocol_version_2026_07_28, method, name)
}

fn new_stateless_test_server() !&Server {
	mut server_value := new_server(
		name:           'stateless-server'
		version:        '2.0.0'
		enable_logging: true
	)
	mut server := &server_value
	server.add_tool(Tool{ name: 'shout' }, fn (ctx Context, arguments string) !ToolResult {
		ctx.log(.debug, 'shout', '{"volume":11}')
		return tool_text_result('shouting from ${ctx.protocol_version} for ${ctx.client_info.name}')
	})!
	server.add_resource(Resource{
		uri:  'resource://note'
		name: 'note'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [
				ResourceContents{
					uri:  uri
					text: 'a note'
				},
			]
		}
	})!
	return server
}

fn spawn_stateless_server() !(&Server, string) {
	mut server := new_stateless_test_server()!
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	return server, 'http://${server.http_server.addr}/mcp'
}

fn test_http_stateless_tools_list_needs_no_session() {
	mut server, url := spawn_stateless_server()!

	response := http.fetch(
		method: .post
		url:    url
		data:   stateless_request(1, 'tools/list', '', '', '')
		header: stateless_http_header('tools/list', '')
	)!
	assert response.status_code == 200
	assert response.body.contains('"resultType":"complete"')
	assert response.body.contains('"ttlMs":300000')
	assert response.body.contains('"cacheScope":"private"')
	assert response.body.contains('shout')
	// 2026-07-28 is sessionless, so no MCP-Session-Id may be handed out.
	assert response.header.get_custom(mcp_session_id_header) or { '' } == ''

	// The ephemeral session is dropped with the request.
	rlock server.state {
		assert server.state.sessions.len == 0
	}

	server.close()
}

fn test_http_stateless_rejects_version_mismatch() {
	mut server := new_stateless_test_server()!

	// `_meta` says 2026-07-28, the header says 2025-11-25.
	mut response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   stateless_request(1, 'tools/list', '', '', '')
		header: build_stateless_header(protocol_version_2025_11_25, 'tools/list', '')
	})
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code

	// A missing header is a mismatch too.
	response = server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   stateless_request(2, 'tools/list', '', '', '')
		header: build_stateless_header('', 'tools/list', '')
	})
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code
}

fn test_http_stateless_rejects_unsupported_version() {
	mut server := new_stateless_test_server()!

	mut header := stateless_http_header('tools/list', '')
	header.set_custom(mcp_protocol_version_header, '1999-01-01')!
	body := Request{
		id:     encode_id(1)
		method: 'tools/list'
		params: '{"_meta":{"${meta_protocol_version_key}":"1999-01-01"}}'
	}.encode()
	response := server.handle_http_request(http.Request{ method: .post, url: '/mcp', data: body, header: header })
	assert response.status_code == 400
	err := decode_response(response.body)!.error
	assert err.code == unsupported_protocol_version.code
	assert err.data.contains('"supported":["2025-11-25","2026-07-28"]')
	assert err.data.contains('"requested":"1999-01-01"')
}

fn test_http_stateless_requires_matching_mcp_headers() {
	mut server, url := spawn_stateless_server()!

	// Missing `Mcp-Method`.
	mut response := http.fetch(
		method: .post
		url:    url
		data:   stateless_request(1, 'tools/list', '', '', '')
		header: build_stateless_header(protocol_version_2026_07_28, '', '')
	)!
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code

	// `Mcp-Method` contradicting the body.
	response = http.fetch(
		method: .post
		url:    url
		data:   stateless_request(2, 'tools/list', '', '', '')
		header: stateless_http_header('resources/list', '')
	)!
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code

	// `Mcp-Name` contradicting the tool named in the body.
	response = http.fetch(
		method: .post
		url:    url
		data:   stateless_request(3, 'tools/call', 'shout', '', '')
		header: stateless_http_header('tools/call', 'whisper')
	)!
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code

	// `Mcp-Name` missing for a method that requires it.
	response = http.fetch(
		method: .post
		url:    url
		data:   stateless_request(4, 'tools/call', 'shout', '', '')
		header: stateless_http_header('tools/call', '')
	)!
	assert response.status_code == 400
	assert decode_response(response.body)!.error.code == header_mismatch.code

	server.close()
}

fn test_http_stateless_rejects_removed_methods() {
	mut server := new_stateless_test_server()!

	for method in ['ping', 'resources/subscribe'] {
		response := server.handle_http_request(http.Request{
			method: .post
			url:    '/mcp'
			data:   stateless_request(1, method, '', '', '')
			header: stateless_http_header(method, '')
		})
		// The transport requires 404 for a method the server does not implement.
		assert response.status_code == 404
		assert decode_response(response.body)!.error.code == method_not_found.code
	}
}

fn test_http_stateless_tools_call_sees_request_state() {
	mut server := new_stateless_test_server()!

	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   stateless_request(1, 'tools/call', 'shout', '', 'wire-client')
		header: stateless_http_header('tools/call', 'shout')
	})
	assert response.status_code == 200
	assert response.body.contains('"resultType":"complete"')
	// The handler sees the request's own version and `_meta` clientInfo.
	assert response.body.contains('shouting from ${protocol_version_2026_07_28} for wire-client')
	// A non-cacheable method carries no cache hints.
	assert !response.body.contains('"ttlMs"')
	assert !response.body.contains('"cacheScope"')
}

fn test_http_stateless_resources_read_is_cacheable() {
	mut server := new_stateless_test_server()!

	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   stateless_request(1, 'resources/read', 'resource://note', '', '')
		header: stateless_http_header('resources/read', 'resource://note')
	})
	assert response.status_code == 200
	assert response.body.contains('"resultType":"complete"')
	assert response.body.contains('"ttlMs":300000')
	assert response.body.contains('"cacheScope":"private"')
}

fn test_http_stateless_logs_need_a_requested_log_level() {
	mut server, url := spawn_stateless_server()!

	// Without `_meta` logLevel the handler's log must not be delivered, not
	// even on a stream that would otherwise carry it.
	mut header := stateless_http_header('tools/call', 'shout')
	header.set(.accept, 'text/event-stream')
	silent := http.fetch(
		method: .post
		url:    url
		data:   stateless_request(1, 'tools/call', 'shout', '', '')
		header: header
	)!
	assert silent.status_code == 200
	assert !silent.body.contains('notifications/message')

	// With one, the log rides the SSE stream of the very same request.
	logged := http.fetch(
		method: .post
		url:    url
		data:   stateless_request(2, 'tools/call', 'shout', 'debug', '')
		header: header
	)!
	assert logged.status_code == 200
	assert logged.body.contains('notifications/message')
	assert logged.body.contains('"volume":11')

	server.close()
}

fn test_stdio_stateless_logs_need_a_requested_log_level() {
	mut server := new_server(
		name:           'stateless-log-server'
		version:        '2.0.0'
		enable_logging: true
	)
	server.add_tool(Tool{ name: 'shout' }, fn (ctx Context, _ string) !ToolResult {
		ctx.log(.debug, 'shout', '{"volume":11}')
		return tool_text_result('ok')
	})!

	silent := server.dispatch_message(stateless_request(1, 'tools/call', 'shout', '', ''),
		stdio_session_id, .stdio)!
	assert decode_response(silent.response)!.error.code == 0
	assert silent.events.len == 0
	// no session is left behind to buffer the request-scoped notification
	assert !server.session_exists(stdio_session_id)

	logged := server.dispatch_message(stateless_request(2, 'tools/call', 'shout', 'debug', ''),
		stdio_session_id, .stdio)!
	assert decode_response(logged.response)!.error.code == 0
	// without a running transport, the log is handed back for the response
	assert logged.events.len == 1
	assert logged.events[0].body.contains('"volume":11')
	assert !server.session_exists(stdio_session_id)
}

fn test_stdio_stateless_tools_list_needs_no_initialize() {
	mut server := new_server(
		name:    'stateless-stdio-server'
		version: '2.0.0'
	)
	server.add_tool(Tool{ name: 'shout' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!

	dispatch := server.dispatch_message(stateless_request(1, 'tools/list', '', '', ''),
		stdio_session_id, .stdio)!
	assert dispatch.has_response
	response := decode_response(dispatch.response)!
	assert response.error.code == 0
	assert response.result.contains('"resultType":"complete"')
	assert response.result.contains('"ttlMs":300000')
	assert response.result.contains('"cacheScope":"private"')
	// No session was created by the stateless request.
	assert !server.session_exists(stdio_session_id)

	// The 2025-11-25 path is untouched: it still needs the handshake.
	legacy := server.dispatch_message(new_request(2, 'tools/list', empty).encode(),
		stdio_session_id, .stdio)!
	assert decode_response(legacy.response)!.error.code == server_not_initialized.code
}

fn test_stdio_stateless_2025_declaration_keeps_2025_wire_behaviour() {
	mut server := new_server(
		name:    'stateless-stdio-2025-server'
		version: '2.0.0'
	)
	server.add_tool(Tool{ name: 'shout' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!

	// A request that declares 2025-11-25 through `_meta` is dispatched
	// sessionlessly, but must keep the 2025 wire behaviour: no `resultType`,
	// no cache hints, and the session-bound methods stay available.
	meta_params := '{"_meta":{"${meta_protocol_version_key}":"${protocol_version_2025_11_25}"}}'
	dispatch := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'tools/list'
		params: meta_params
	}.encode(), stdio_session_id, .stdio)!
	assert dispatch.has_response
	response := decode_response(dispatch.response)!
	assert response.error.code == 0
	assert !response.result.contains('"resultType"')
	assert !response.result.contains('"ttlMs"')
	assert !response.result.contains('"cacheScope"')
	assert !server.session_exists(stdio_session_id)

	ping := server.dispatch_message(Request{
		id:     encode_id(2)
		method: 'ping'
		params: meta_params
	}.encode(), stdio_session_id, .stdio)!
	assert decode_response(ping.response)!.error.code == 0
}

// listen_request builds a 2026-07-28 `subscriptions/listen` request with the
// given opt-in filter.
fn listen_request(id int, tools_changed bool, prompts_changed bool, resources_changed bool, uris []string) string {
	mut notifications := []string{}
	if tools_changed {
		notifications << '"toolsListChanged":true'
	}
	if prompts_changed {
		notifications << '"promptsListChanged":true'
	}
	if resources_changed {
		notifications << '"resourcesListChanged":true'
	}
	if uris.len != 0 {
		notifications << '"resourceSubscriptions":${json.encode(uris)}'
	}
	return Request{
		id:     encode_id(id)
		method: 'subscriptions/listen'
		params: '{"notifications":{${notifications.join(',')}},"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":{}}}'
	}.encode()
}

fn subscription_id_json(params string) !string {
	return json.decode[SubscriptionIdEnvelope](params)!.meta.subscription_id
}

fn noop_tool_handler(_ Context, _ string) !ToolResult {
	return tool_text_result('ok')
}

fn noop_prompt_handler(_ Context, _ string) !GetPromptResult {
	return GetPromptResult{}
}

fn noop_resource_handler(_ Context, uri string) !ReadResourceResult {
	return ReadResourceResult{
		contents: [
			ResourceContents{
				uri:  uri
				text: 'hi'
			},
		]
	}
}

fn test_stdio_listen_acknowledges_then_pushes_tagged_notifications() {
	mut server := new_server(
		name:    'listen-server'
		version: '1.0.0'
	)
	// A tool and a resource exist before the listen, so both kinds are honored.
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!
	server.add_resource(Resource{
		uri:  'resource://note'
		name: 'note'
	}, noop_resource_handler)!
	dispatch := server.dispatch_message(listen_request(7, true, false, true, ['resource://note']),
		stdio_session_id, .stdio)!
	// The stream stays open, so the listen request itself gets no response.
	assert !dispatch.has_response

	out := server.drain_session_notifications(stdio_session_id)
	assert out.len == 1
	ack := decode_notification(out[0])!
	assert ack.method == 'notifications/subscriptions/acknowledged'
	assert ack.params.contains('"toolsListChanged":true')
	assert ack.params.contains('"resourcesListChanged":true')
	assert ack.params.contains('"resourceSubscriptions":["resource://note"]')
	// A type that was not opted into is never acknowledged.
	assert !ack.params.contains('"promptsListChanged"')
	assert subscription_id_json(ack.params)! == '7'

	// An opted-in change arrives, tagged with the subscription id.
	server.add_tool(Tool{ name: 'whisper' }, noop_tool_handler)!
	mut events := server.drain_session_notifications(stdio_session_id)
	assert events.len == 1
	changed := decode_notification(events[0])!
	assert changed.method == 'notifications/tools/list_changed'
	assert subscription_id_json(changed.params)! == '7'

	// A type the subscription did not opt into never reaches its stream.
	server.add_prompt(Prompt{ name: 'review' }, noop_prompt_handler)!
	assert server.drain_session_notifications(stdio_session_id).len == 0

	// `resources/updated` only flows for a uri the subscription named.
	server.notify_resource_updated('resource://other')
	assert server.drain_session_notifications(stdio_session_id).len == 0
	server.notify_resource_updated('resource://note')
	events = server.drain_session_notifications(stdio_session_id)
	assert events.len == 1
	updated := decode_notification(events[0])!
	assert updated.method == 'notifications/resources/updated'
	assert updated.params.contains('"uri":"resource://note"')
	assert subscription_id_json(updated.params)! == '7'
}

fn test_stdio_listen_preserves_distinct_request_id_types() {
	mut server := new_server(name: 'typed-listen-server', version: '1.0.0')
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!
	request := decode_request(listen_request(7, true, false, false, []))!
	raw_ids := ['7', '"7"', '9007199254740993', '""', r'"quote\" slash\\ snowman\u2603"']
	for raw_id in raw_ids {
		dispatch := server.dispatch_message(Request{
			id:     raw_id
			method: request.method
			params: request.params
		}.encode(), stdio_session_id, .stdio)!
		assert !dispatch.has_response
		acknowledgements := server.drain_session_notifications(stdio_session_id)
		assert acknowledgements.len == 1
		ack := decode_notification(acknowledgements[0])!
		assert ack.method == listen_acknowledged_method
		assert subscription_id_json(ack.params)! == raw_id
	}

	server.add_tool(Tool{ name: 'whisper' }, noop_tool_handler)!
	events := server.drain_session_notifications(stdio_session_id)
	assert events.len == raw_ids.len
	mut event_ids := []string{}
	for event in events {
		notification := decode_notification(event)!
		assert notification.method == 'notifications/tools/list_changed'
		event_ids << subscription_id_json(notification.params)!
	}
	for raw_id in raw_ids {
		assert event_ids.filter(it == raw_id).len == 1
	}

	cancellations := server.terminate_listen_subscriptions()
	assert cancellations.len == raw_ids.len
	mut cancelled_ids := []string{}
	for cancellation in cancellations {
		notification := decode_notification(cancellation)!
		assert notification.method == 'notifications/cancelled'
		cancelled_ids << notification.decode_params[CancelledParams]()!.request_id
	}
	for raw_id in raw_ids {
		assert cancelled_ids.filter(it == raw_id).len == 1
	}
}

fn test_stdio_listen_terminates_with_notifications_cancelled() {
	mut server := new_server(name: 'teardown-server', version: '1.0.0')
	server.dispatch_message(listen_request(3, true, false, false, []), stdio_session_id, .stdio)!
	assert server.drain_session_notifications(stdio_session_id).len == 1

	cancellations := server.terminate_listen_subscriptions()
	assert cancellations.len == 1
	cancelled := decode_notification(cancellations[0])!
	assert cancelled.method == 'notifications/cancelled'
	assert cancelled.params.contains('"requestId":3')
	// The registrations are gone, so later changes reach nobody.
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!
	assert server.drain_session_notifications(stdio_session_id).len == 0
}

fn test_stdio_listen_is_not_a_2025_method() {
	mut server := new_server(name: 'legacy-server', version: '1.0.0')
	legacy := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'subscriptions/listen'
		params: '{"notifications":{"toolsListChanged":true}}'
	}.encode(), stdio_session_id, .stdio)!
	assert decode_response(legacy.response)!.error.code == server_not_initialized.code
}

// post_listen posts a listen request and returns its response once the
// stream ended.
fn post_listen(url string, data string, header http.Header) !http.Response {
	return http.fetch(method: .post, url: url, data: data, header: header)
}

// wait_for_sse_listeners waits until `count` HTTP listen streams are open.
fn wait_for_sse_listeners(server &Server, count int) bool {
	for _ in 0 .. 1000 {
		if server.sse_listener_count() == count {
			return true
		}
		time.sleep(5 * time.millisecond)
	}
	return false
}

fn test_http_listen_stream_stays_open_until_the_server_ends_it() {
	mut server, url := spawn_stateless_server()!
	// Both media types, as the spec requires of the client.
	header := stateless_http_header('subscriptions/listen', '')
	request := decode_request(listen_request(11, true, false, false, []))!
	for raw_id in ['11', '"11"', '9007199254740993', '""', r'"quote\" slash\\ snowman\u2603"'] {
		data := Request{
			id:     raw_id
			method: request.method
			params: request.params
		}.encode()
		listen := spawn post_listen(url, data, header)
		assert wait_for_sse_listeners(server, 1)
		// The stream is still open: a change reaches it, tagged with its id.
		server.notify_tools_list_changed()
		server.end_sse_listeners()
		response := listen.wait()!
		assert response.status_code == 200
		assert response.header.get(.content_type)?.starts_with(event_stream_content_type)
		assert response.header.get_custom('X-Accel-Buffering')? == 'no'
		messages := parse_sse_messages(response.body)!
		assert messages.len == 3
		ack := decode_notification(messages[0])!
		assert ack.method == listen_acknowledged_method
		assert ack.params.contains('"toolsListChanged":true')
		assert subscription_id_json(ack.params)! == raw_id
		changed := decode_notification(messages[1])!
		assert changed.method == 'notifications/tools/list_changed'
		assert subscription_id_json(changed.params)! == raw_id
		closing := decode_response(messages[2])!
		assert closing.id == raw_id
		assert closing.error.code == 0
		assert closing.decode_result[MetaMergeProbe]()!.result_type == 'complete'
		assert subscription_id_json(closing.result)! == raw_id
		assert response.header.get_custom(mcp_session_id_header) or { '' } == ''
		assert wait_for_sse_listeners(server, 0)
	}

	server.close()
}

fn test_http_listen_requires_sse_acceptance() {
	mut server, url := spawn_stateless_server()!
	mut header := stateless_http_header('subscriptions/listen', '')
	header.set(.accept, 'application/json')
	response := http.fetch(
		method: .post
		url:    url
		data:   listen_request(1, true, false, false, [])
		header: header
	)!
	assert response.status_code == 406
	server.close()
}

fn test_http_listen_streams_are_capped_to_half_the_workers() {
	mut server_value := new_server(name: 'capped', version: '1.0.0', http_workers: 2)
	mut server := &server_value
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'
	header := stateless_http_header('subscriptions/listen', '')
	listen := spawn post_listen(url, listen_request(1, true, false, false, []), header)
	assert wait_for_sse_listeners(server, 1)
	rejected := http.fetch(
		method: .post
		url:    url
		data:   listen_request(2, true, false, false, [])
		header: header
	)!
	assert rejected.status_code == 503
	assert decode_response(rejected.body)!.id == '2'
	server.close()
	ended := listen.wait()!
	assert ended.status_code == 200
}

struct MetaMergeProbe {
	result_type string @[json: resultType]
	meta        string @[json: '_meta'; raw]
}

fn test_with_result_meta_member_merges_into_an_existing_meta_object() {
	merged := with_result_meta_member('{"resultType":"complete","_meta":{"${meta_subscription_id_key}":"7"}}',
		meta_server_info_key, '{"name":"srv","version":"1.0"}')
	probe := json.decode[MetaMergeProbe](merged)!
	assert probe.result_type == 'complete'
	assert probe.meta.contains('"${meta_subscription_id_key}":"7"')
	assert probe.meta.contains('"${meta_server_info_key}":{"name":"srv","version":"1.0"}')

	created := with_result_meta_member('{"resultType":"complete"}', meta_server_info_key,
		'{"name":"srv","version":"1.0"}')
	created_probe := json.decode[MetaMergeProbe](created)!
	assert created_probe.result_type == 'complete'
	assert created_probe.meta.contains('"${meta_server_info_key}"')
}

fn test_http_listen_client_server_round_trip() {
	mut server, url := spawn_stateless_server()!
	mut client := connect_2026(url, ClientConfig{
		client_info: Implementation{
			name:    'listen-round-trip'
			version: '0.1.0'
		}
	})!

	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed:   true
			prompts_list_changed: true
		}
	})!

	// The server honors only what it can produce: a tool is registered, but
	// no prompts are.
	assert filter.tools_list_changed
	assert !filter.prompts_list_changed

	client.close()
	server.close()
}

fn test_http_listen_delivers_later_notifications_without_blocking() {
	mut server, url := spawn_stateless_server()!
	mut client := connect_2026(url, ClientConfig{})!
	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed: true
		}
	})!
	assert filter.tools_list_changed
	acks := client.take_notifications()
	assert acks.len == 1
	subscription_id := subscription_id_of(acks[0])?
	assert server.sse_listener_count() == 1
	server.notify_tools_list_changed()
	mut changed := []Notification{}
	for _ in 0 .. 500 {
		changed << client.take_notifications().filter(it.method == 'notifications/tools/list_changed')
		if changed.len != 0 {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	assert changed.len == 1
	assert subscription_id_of(changed[0])? == subscription_id
	// The client closing its stream ends the subscription on the server.
	client.close()
	for _ in 0 .. 1000 {
		if server.sse_listener_count() == 0 {
			break
		}
		time.sleep(10 * time.millisecond)
	}
	assert server.sse_listener_count() == 0
	server.close()
}

// HoldingListenHandler answers `subscriptions/listen` with a stream that
// stays open and sends a change every 20 ms, and lets an MCP server answer
// the rest. With `wrong_id`, every message names another subscription.
struct HoldingListenHandler {
mut:
	inner    http.Handler
	accepts  chan string
	wrong_id bool
}

fn (mut h HoldingListenHandler) handle(req http.Request) http.Response {
	if req.header.get_custom(mcp_method_header) or { '' } != 'subscriptions/listen' {
		return h.inner.handle(req)
	}
	h.accepts <- req.header.get(.accept) or { '' }
	id := if h.wrong_id { '999' } else { (decode_envelope(req.data) or { MessageEnvelope{} }).id }
	mut response := http.new_response(
		header: http.new_header(key: .content_type, value: event_stream_content_type)
	)
	response.stream = fn [id] (mut writer http.StreamWriter) ! {
		writer.write_event(
			data: encode_listen_acknowledged(SubscriptionFilter{
				tools_list_changed: true
			}, id)
		)!
		for {
			time.sleep(20 * time.millisecond)
			writer.write_event(
				data: build_notification_message('notifications/tools/list_changed',
					tag_subscription_params('{}', id))
			)!
		}
	}
	return response
}

fn test_http_client_listen_returns_while_the_stream_stays_open() {
	mut server := new_server(
		name:             'holding'
		version:          '1.0.0'
		protocol_version: protocol_version_2026_07_28
	)
	accepts := chan string{cap: 1}
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              HoldingListenHandler{
			inner:   server.http_handler()
			accepts: accepts
		}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(http_test_startup)!
	mut client := connect_2026('http://${host.addr}/mcp', request_timeout: 0)!
	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed: true
		}
	})!
	assert filter.tools_list_changed
	// The client lists both media types, as the spec requires.
	accept := <-accepts
	assert accept == streamable_http_accept
	mut changed := 0
	for _ in 0 .. 500 {
		changed += client.take_notifications().filter(it.method == 'notifications/tools/list_changed').len
		if changed >= 2 {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	assert changed >= 2
	client.close()
	host.close()
}

fn test_http_client_listen_gives_up_without_a_matching_acknowledgement() {
	mut server := new_server(
		name:             'holding'
		version:          '1.0.0'
		protocol_version: protocol_version_2026_07_28
	)
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              HoldingListenHandler{
			inner:    server.http_handler()
			accepts:  chan string{cap: 1}
			wrong_id: true
		}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
	}
	spawn host.listen_and_serve()
	host.wait_till_running(http_test_startup)!
	mut client := connect_2026('http://${host.addr}/mcp', request_timeout: 300 * time.millisecond)!
	started := time.now()
	client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{
			tools_list_changed: true
		}
	}) or {
		assert err is RequestTimeoutError, err.msg()
		assert time.since(started) < 5 * time.second
		// The stream given up is forgotten.
		client.take_notifications()
		if mut client.transport is HttpTransport {
			assert client.transport.listen_streams.len == 0
		}
		client.close()
		host.close()
		return
	}
	assert false, 'listen must fail without a matching acknowledgement'
}

// progress_request builds a 2026-07-28 `tools/call` with a progressToken.
fn progress_request(tool string) string {
	return Request{
		id:     encode_id(1)
		method: 'tools/call'
		params: '{"name":"${tool}","_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":{},"progressToken":"p"}}'
	}.encode()
}

fn test_http_progress_is_sent_while_the_tool_runs() {
	mut server, url := spawn_stateless_server()!
	seen := chan bool{cap: 1}
	server.add_tool(Tool{ name: 'waits' }, fn [seen] (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(1, 2, 'half')
		// The client signals when the progress reached it, which only
		// happens if it is not held back until the result.
		mut got := false
		select {
			got = <-seen {
			}
			3 * time.second {
			}
		}
		return tool_text_result(if got { 'seen' } else { 'not seen' })
	})!
	response := http.fetch(
		method:           .post
		url:              url
		data:             progress_request('waits')
		header:           stateless_http_header('tools/call', 'waits')
		on_progress_body: fn [seen] (_ &http.Request, chunk []u8, _ u64, _ u64, _ int) ! {
			if chunk.bytestr().contains('notifications/progress') {
				seen <- true
			}
		}
	)!
	assert response.status_code == 200
	assert response.header.get(.content_type)?.starts_with(event_stream_content_type)
	assert response.header.get_custom('X-Accel-Buffering')? == 'no'
	messages := parse_sse_messages(response.body)!
	assert messages.len == 2
	assert decode_notification(messages[0])!.method == 'notifications/progress'
	assert messages[1].contains('"text":"seen"')
	server.close()
}

fn test_http_closed_stream_cancels_its_request() {
	mut server, url := spawn_stateless_server()!
	cancelled := chan bool{cap: 1}
	server.add_tool(Tool{ name: 'endless' }, fn [cancelled] (ctx Context, _ string) !ToolResult {
		for i in 0 .. 400 {
			if ctx.is_cancelled() {
				cancelled <- true
				return tool_text_result('cancelled')
			}
			ctx.notify_progress(i + 1, 0, '')
			time.sleep(20 * time.millisecond)
		}
		cancelled <- false
		return tool_text_result('done')
	})!
	// The client drops the connection as soon as the first event comes.
	http.fetch(
		method:                   .post
		url:                      url
		data:                     progress_request('endless')
		header:                   stateless_http_header('tools/call', 'endless')
		max_retries:              0
		disable_connection_reuse: true
		on_progress_body:         fn (_ &http.Request, chunk []u8, _ u64, _ u64, _ int) ! {
			if chunk.len != 0 {
				return error('closing the stream')
			}
		}
	) or {}
	was_cancelled := <-cancelled
	assert was_cancelled
	server.close()
}

// silent_stream_is_cancelled calls a tool that never sends a notification,
// drops the SSE stream at its first chunk, and reports whether the tool saw the
// request cancelled.
fn silent_stream_is_cancelled(data string, header http.Header) !bool {
	mut server, url := spawn_stateless_server()!
	defer {
		server.close()
	}
	cancelled := chan bool{cap: 1}
	server.add_tool(Tool{ name: 'quiet' }, fn [cancelled] (ctx Context, _ string) !ToolResult {
		for _ in 0 .. 400 {
			if ctx.is_cancelled() {
				cancelled <- true
				return tool_text_result('cancelled')
			}
			time.sleep(20 * time.millisecond)
		}
		cancelled <- false
		return tool_text_result('done')
	})!
	first_chunks := chan string{cap: 1}
	http.fetch(
		method:                   .post
		url:                      url
		data:                     data
		header:                   header
		max_retries:              0
		disable_connection_reuse: true
		on_progress_body:         fn [first_chunks] (_ &http.Request, chunk []u8, _ u64, _ u64, _ int) ! {
			if chunk.len != 0 {
				first_chunks <- chunk.bytestr()
				return error('closing the stream')
			}
		}
	) or {}
	// A silent request is streamed with keepalive comments.
	first_chunk := <-first_chunks
	assert first_chunk.starts_with(':')
	return <-cancelled
}

fn test_http_closed_stream_cancels_a_silent_progress_request() {
	assert silent_stream_is_cancelled(progress_request('quiet'), stateless_http_header('tools/call',
		'quiet'))!
}

fn test_http_closed_stream_cancels_a_silent_sse_only_request() {
	mut header := stateless_http_header('tools/call', 'quiet')
	header.set(.accept, event_stream_content_type)
	data := stateless_request(1, 'tools/call', 'quiet', '', '')
	assert silent_stream_is_cancelled(data, header)!
}

fn test_http_error_before_any_notification_keeps_its_status() {
	mut server, url := spawn_stateless_server()!
	// A request that may stream is only streamed once it sends a
	// notification, so an error that ends it first keeps its HTTP status.
	mut header := stateless_http_header('foo/bar', '')
	header.set(.accept, 'text/event-stream')
	response := http.fetch(
		method: .post
		url:    url
		data:   progress_request('x').replace('"tools/call"', '"foo/bar"')
		header: header
	)!
	assert response.status_code == 404
	assert decode_response(parse_sse_messages(response.body)![0])!.error.code == method_not_found.code
	server.close()
}

// mrtr_tool asks for an elicitation the first time and uses the answer on the
// retry, which is the take-or-require pattern.
fn mrtr_tool(ctx Context, _ string) !ToolResult {
	answer := ctx.take_elicit_result('ok') or {
		return ctx.require_elicit('ok', ElicitParams{
			message:          'May I proceed?'
			requested_schema: ElicitSchema{
				properties: '{"proceed":{"type":"boolean"}}'
				required:   ['proceed']
			}
		})
	}
	return tool_text_result('client said ${answer.action}')
}

fn mrtr_params(with_answer bool) string {
	// The client must declare elicitation to be asked for it.
	meta := '{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":{"elicitation":{}}}'
	if !with_answer {
		return '{"name":"confirm","arguments":{},"_meta":${meta}}'
	}
	answer := '{"ok":{"action":"accept","content":{}}}'
	return '{"name":"confirm","arguments":{},"_meta":${meta},"inputResponses":${answer},"requestState":"rs-1"}'
}

fn test_stateless_input_required_asks_then_completes() {
	mut server := new_server(name: 'mrtr-server', version: '1.0.0')
	server.add_tool(Tool{ name: 'confirm' }, fn (ctx Context, _ string) !ToolResult {
		answer := ctx.take_elicit_result('ok') or {
			return ctx.require_elicit('ok', ElicitParams{
				message:          'May I proceed?'
				requested_schema: ElicitSchema{
					properties: '{"proceed":{"type":"boolean"}}'
					required:   ['proceed']
				}
			})
		}
		return tool_text_result('client said ${answer.action} state=${ctx.request_state}')
	})!

	first := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'tools/call'
		params: mrtr_params(false)
	}.encode(), stdio_session_id, .stdio)!
	first_response := decode_response(first.response)!
	// The ask is a success, not an error.
	assert first_response.error.code == 0
	assert first_response.result.contains('"resultType":"input_required"')
	// `apply_stateless_result_fields` must not stamp a second resultType.
	assert first_response.result.count('"resultType"') == 1
	assert first_response.result.contains('"inputRequests"')
	assert first_response.result.contains('"elicitation/create"')
	assert first_response.result.contains('"proceed"')
	// `requestState` is optional and the client sent none to echo.
	assert !first_response.result.contains('"requestState"')

	second := server.dispatch_message(Request{
		id:     encode_id(2)
		method: 'tools/call'
		params: mrtr_params(true)
	}.encode(), stdio_session_id, .stdio)!
	second_response := decode_response(second.response)!
	assert second_response.error.code == 0
	assert second_response.result.contains('"resultType":"complete"')
	assert second_response.result.contains('client said accept')
	assert !second_response.result.contains('input_required')
	// The handler is re-invoked from the start and sees the echoed state.
	assert second_response.result.contains('state=rs-1')
}

fn test_input_required_stays_an_error_on_2025() {
	mut server := new_server(name: 'mrtr-2025-server', version: '1.0.0')
	server.add_tool(Tool{ name: 'confirm' }, mrtr_tool)!

	legacy := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'tools/call'
		params: '{"name":"confirm","arguments":{}}'
	}.encode(), stdio_session_id, .stdio)!
	// Without a handshake the request is refused before the handler runs.
	assert decode_response(legacy.response)!.error.code == server_not_initialized.code

	server.dispatch_message(Request{
		id:     encode_id(2)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'legacy-client'
				version: '0'
			}
		})
	}.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!

	stateful := server.dispatch_message(Request{
		id:     encode_id(3)
		method: 'tools/call'
		params: '{"name":"confirm","arguments":{}}'
	}.encode(), stdio_session_id, .stdio)!
	err := decode_response(stateful.response)!.error
	// 2025-11-25 has no way to ask through the result, so it stays an error.
	assert err.code == internal_error.code
}

fn test_stdio_listen_acknowledgement_omits_kinds_the_server_cannot_produce() {
	mut server := new_server(name: 'partial-server', version: '1.0.0')
	// Only tools exist, so the acknowledgement must drop the other kinds even
	// though the client asked for all of them.
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!

	dispatch := server.dispatch_message(listen_request(4, true, true, true, []),
		stdio_session_id, .stdio)!
	assert !dispatch.has_response
	out := server.drain_session_notifications(stdio_session_id)
	assert out.len == 1
	ack := decode_notification(out[0])!
	assert ack.params.contains('"toolsListChanged":true')
	assert !ack.params.contains('"promptsListChanged"')
	assert !ack.params.contains('"resourcesListChanged"')

	// A kind the server dropped is never pushed either.
	server.add_prompt(Prompt{ name: 'review' }, noop_prompt_handler)!
	assert server.drain_session_notifications(stdio_session_id).len == 0
	// The honored kind still flows.
	server.add_tool(Tool{ name: 'whisper' }, noop_tool_handler)!
	events := server.drain_session_notifications(stdio_session_id)
	assert events.len == 1
	assert decode_notification(events[0])!.method == 'notifications/tools/list_changed'
}

fn test_stateless_request_requires_client_capabilities_in_meta() {
	mut server := new_server(name: 'strict-server', version: '1.0.0')
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!

	// A 2026-07-28 request must name both the revision and the capabilities.
	missing := '{"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}"}}'
	dispatch := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'tools/list'
		params: missing
	}.encode(), stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	// A request missing a required field is malformed: invalid params.
	assert response.error.code == invalid_params.code
	// The message names the key that is missing.
	assert response.error.message.contains(meta_client_capabilities_key)

	// With the key present the same request is served normally.
	ok_params := '{"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}",' +
		'"${meta_client_capabilities_key}":{}}}'
	ok := server.dispatch_message(Request{
		id:     encode_id(2)
		method: 'tools/list'
		params: ok_params
	}.encode(), stdio_session_id, .stdio)!
	assert decode_response(ok.response)!.error.code == 0
}

fn test_result_meta_merge_preserves_other_members() {
	for input in [
		'{"_meta":{"subscriptionId":"2"},"resultType":"complete","count":1e2}',
		'{"resultType":"complete", "_meta" : {"subscriptionId":"2"}, "count":1e2}',
		'{"resultType":"complete","count":1e2,"_meta":{"subscriptionId":"2"}}',
		'{"_meta":{"subscriptionId":"2"}}',
		'{}',
		'{"text":"_meta", "nested":{"_meta":{"ignored":true}}}',
	] {
		merged := with_result_meta_member(input, 'serverInfo', '{"name":"server","version":"1"}')
		object := json.decode[map[string]json.Any](merged)!
		meta := object['_meta'] or { panic('missing metadata') }
		info := meta.as_map()['serverInfo'] or { panic('missing server info') }
		assert (info.as_map()['name'] or { panic('missing server name') }).str() == 'server'
		if input.contains('subscriptionId') {
			assert (meta.as_map()['subscriptionId'] or { panic('missing subscription id') }).str() == '2'
		}
		if input.contains('resultType') {
			assert (object['resultType'] or { panic('missing result type') }).str() == 'complete'
			assert merged.contains('"count":1e2')
		}
	}
}

fn test_http_client_and_server_listen_round_trip() {
	mut server, url := spawn_stateless_server()!
	defer { server.close() }
	mut client := connect_2026(url, ClientConfig{})!
	defer { client.close() }
	assert client.initialize()!.protocol_version == protocol_version_2026_07_28
	filter := client.listen(SubscriptionListenParams{
		notifications: SubscriptionFilter{ tools_list_changed: true }
	})!
	assert filter.tools_list_changed
	notifications := client.take_notifications()
	assert notifications.len == 1
	assert subscription_id_of(notifications[0]) or { '' } == '2'
	assert client.request_message('tools/list', empty_object)!.error.code == 0
}

// MountedHostHandler is a host server that delegates `/mcp` to an MCP handler
// and answers everything else itself.
struct MountedHostHandler {
mut:
	mcp http.Handler
}

fn (mut h MountedHostHandler) handle(req http.Request) http.Response {
	if req.url.all_before('?') == '/mcp' {
		return h.mcp.handle(req)
	}
	mut response := http.Response{}
	response.set_status(.not_found)
	return response
}

fn test_http_handler_mounts_on_existing_server() {
	mut server := new_server(
		name:    'mounted-server'
		version: '0.0.1'
	)
	server.add_tool(Tool{
		name: 'ping_tool'
	}, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('pong')
	})!

	// The per-request entry point is directly callable by a host route.
	not_found := server.handle_http_request(http.Request{
		method: .post
		url:    '/not-mcp'
	})
	assert not_found.status_code == 404

	ready := chan bool{}
	cancel := chan bool{cap: 1}
	mut host := &http.Server{
		addr:                 '127.0.0.1:0'
		handler:              MountedHostHandler{
			mcp: server.http_handler()
		}
		accept_timeout:       100 * time.millisecond
		show_startup_message: false
		on_running:           fn [ready, cancel] (mut srv http.Server) {
			select {
				ready <- true {
				}
				_ := <-cancel {
					srv.stop()
				}
			}
		}
	}
	host_thread := spawn host.listen_and_serve()
	select {
		_ := <-ready {
		}
		2 * time.second {
			// Stop a late host before it enters the accept loop.
			cancel <- true
			host_thread.wait()
			assert false, 'HTTP host did not start'
			return
		}
	}
	defer {
		host.close()
		host_thread.wait()
	}
	url := 'http://${host.addr}/mcp'

	session_id, mut header := http_initialize(url)!
	header.set_custom(mcp_session_id_header, session_id)!
	notification_response := http.fetch(
		method: .post
		url:    url
		data:   new_notification('notifications/initialized', empty).encode()
		header: header
	)!
	assert notification_response.status_code == 202

	list_response := http.fetch(
		method: .post
		url:    url
		data:   new_request(2, 'tools/list', empty).encode()
		header: header
	)!
	assert list_response.status_code == 200
	list_result := decode_response(list_response.body)!.decode_result[ListToolsResult]()!
	assert list_result.tools.len == 1
	assert list_result.tools[0].name == 'ping_tool'

	missing := http.fetch(
		method: .post
		url:    'http://${host.addr}/other'
		data:   '{}'
	)!
	assert missing.status_code == 404
}

// StdioLines feeds a stdio transport one line per read, and ends its input when
// the channel is closed.
struct StdioLines {
	lines chan string
}

fn (mut r StdioLines) read(mut buf []u8) !int {
	line := <-r.lines or { return io.Eof{} }
	return copy(mut buf, line.bytes())
}

// StdioCapture collects what a stdio transport writes.
@[heap]
struct StdioCapture {
	changed chan bool = chan bool{cap: 1}
mut:
	mutex  &sync.Mutex = sync.new_mutex()
	output string
}

fn (mut w StdioCapture) write(buf []u8) !int {
	w.mutex.lock()
	w.output += buf.bytestr()
	w.mutex.unlock()
	// One pending wakeup covers all writes since the last snapshot.
	w.changed.try_push(true)
	return buf.len
}

// wait_for returns the first line written that contains `text`, waiting for it
// up to two seconds.
fn (mut w StdioCapture) wait_for(text string) ?string {
	watch := time.new_stopwatch()
	for {
		w.mutex.lock()
		output := w.output
		w.mutex.unlock()
		for line in output.split_into_lines() {
			if line.contains(text) {
				return line
			}
		}
		remaining := 2 * time.second - watch.elapsed()
		if remaining <= 0 {
			break
		}
		select {
			_ := <-w.changed {
			}
			remaining {
				return none
			}
		}
	}
	return none
}

fn serve_stdio_lines(mut server Server, lines chan string, mut capture StdioCapture) {
	mut reader := StdioLines{
		lines: lines
	}
	server.serve_stdio_transport(mut reader, mut capture, stdio_session_id, .stdio) or {
		panic(err)
	}
}

fn test_stdio_server_answers_the_final_frame_without_a_newline() {
	mut server := new_server(name: 'final-frame', version: '1')
	lines := chan string{cap: 1}
	lines <- '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${protocol_version}","capabilities":{},"clientInfo":{"name":"c","version":"0"}}}'
	lines.close()
	mut capture := &StdioCapture{}
	serve_stdio_lines(mut server, lines, mut capture)

	replies := capture.output.split_into_lines()
	assert replies.len == 1
	response := decode_response(replies[0])!
	assert response.id == '1'
	assert response.error.code == 0
}

fn test_stdio_server_reports_one_oversized_frame_and_resumes() {
	mut server := new_server(name: 'bounded', version: '1', max_stdio_frame_bytes: 512)
	lines := chan string{cap: 3}
	chunk := 'x'.repeat(4096)
	lines <- chunk
	lines <- chunk
	lines <- 'x\r\n{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${protocol_version}","capabilities":{},"clientInfo":{"name":"c","version":"0"}}}\r\n'
	lines.close()
	mut capture := &StdioCapture{}
	serve_stdio_lines(mut server, lines, mut capture)

	replies := capture.output.split_into_lines()
	assert replies.len == 2
	rejected := decode_response(replies[0])!
	assert rejected.id == 'null'
	assert rejected.error.code == invalid_request.code
	assert rejected.error.message == 'mcp.stdio: frame exceeds 512 bytes'
	resumed := decode_response(replies[1])!
	assert resumed.id == '1'
	assert resumed.error.code == 0
}

fn test_stdio_notification_handler_asks_for_roots_without_waiting_for_the_client() {
	roots := chan string{cap: 1}
	mut server_value := new_server(
		name:                 'roots-server'
		version:              '1'
		notification_handler: fn [roots] (ctx Context, method string, _ string) {
			if method != 'notifications/initialized' {
				return
			}
			// the read loop must go on reading to receive the answer
			spawn fn [roots] (ctx Context) {
				result := ctx.list_roots(2 * time.second) or {
					roots <- 'error: ${err}'
					return
				}
				roots <- result.roots.map(it.uri).join(',')
			}(ctx)
		}
	)
	mut server := &server_value
	lines := chan string{cap: 1}
	mut capture := &StdioCapture{}
	transport := spawn serve_stdio_lines(mut server, lines, mut capture)
	lines <- '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${protocol_version}","capabilities":{"roots":{}},"clientInfo":{"name":"c","version":"0"}}}\n'
	capture.wait_for('"id":1') or { assert false, 'no answer to initialize' }
	lines <- '{"jsonrpc":"2.0","method":"notifications/initialized"}\n'
	// the request is written although the client sends nothing more
	request_line := capture.wait_for('"method":"roots/list"') or {
		assert false, 'roots/list was not written: ${capture.output}'
		return
	}
	request := decode_envelope(request_line)!
	lines <- '{"jsonrpc":"2.0","id":${request.id},"result":{"roots":[{"uri":"file:///work"}]}}\n'
	mut got := ''
	select {
		got = <-roots {
		}
		3 * time.second {
			assert false, 'list_roots did not return'
		}
	}
	assert got == 'file:///work'
	lines.close()
	transport.wait()
}

fn test_stdio_tool_handler_asks_the_client_and_gets_its_answer() {
	// the read loop ran the tool's handler, so it read no more while the handler
	// waited, and the client's answer to roots/list came only after list_roots had
	// timed out
	mut server_value := new_server(name: 'roots-tool-server', version: '1')
	mut server := &server_value
	server.add_tool(Tool{ name: 'where' }, fn (ctx Context, _ string) !ToolResult {
		result := ctx.list_roots(2 * time.second)!
		return tool_text_result(result.roots.map(it.uri).join(','))
	})!
	lines := chan string{cap: 2}
	mut capture := &StdioCapture{}
	transport := spawn serve_stdio_lines(mut server, lines, mut capture)
	lines <- '{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"${protocol_version}","capabilities":{"roots":{}},"clientInfo":{"name":"c","version":"0"}}}\n'
	capture.wait_for('"id":1') or { assert false, 'no answer to initialize' }
	lines <- '{"jsonrpc":"2.0","method":"notifications/initialized"}\n'
	lines <- '{"jsonrpc":"2.0","id":2,"method":"tools/call","params":{"name":"where","arguments":{}}}\n'
	request_line := capture.wait_for('"method":"roots/list"') or {
		assert false, 'roots/list was not written: ${capture.output}'
		return
	}
	request := decode_envelope(request_line)!
	sent := time.now()
	lines <- '{"jsonrpc":"2.0","id":${request.id},"result":{"roots":[{"uri":"file:///work"}]}}\n'
	answer := capture.wait_for('"id":2') or {
		assert false, 'no answer to tools/call: ${capture.output}'
		return
	}
	assert answer.contains('file:///work'), answer
	assert time.since(sent) < time.second
	// the requests after it are answered, in order
	lines <- '{"jsonrpc":"2.0","id":3,"method":"ping"}\n'
	capture.wait_for('"id":3') or { assert false, 'no answer to ping' }
	lines.close()
	transport.wait()
}

fn test_notification_handler_sees_every_client_notification() {
	seen := chan string{cap: 4}
	mut server := new_server(
		name:                 'notified-server'
		version:              '1'
		notification_handler: fn [seen] (ctx Context, method string, params string) {
			seen <- '${ctx.session_id} ${method} ${params}'
		}
	)
	server.dispatch_message(new_notification('notifications/roots/list_changed', empty).encode(),
		stdio_session_id, .stdio)!
	mut got := ''
	assert seen.try_pop(mut got) == .success
	assert got == '${stdio_session_id} notifications/roots/list_changed '
	server.dispatch_message('{"jsonrpc":"2.0","method":"notifications/x","params":{"a":1}}',
		stdio_session_id, .stdio)!
	assert seen.try_pop(mut got) == .success
	assert got == '${stdio_session_id} notifications/x {"a":1}'
}

// initialize_stdio_session runs the handshake and the initialized notification
// on the stdio session, which is what every session-level test needs first.
fn initialize_stdio_session(mut server Server) ! {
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
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!
}

// next_server_request returns the next request the server queued for the
// client, waiting for it up to two seconds.
fn next_server_request(mut server Server) !Request {
	deadline := time.now().add(2 * time.second)
	for time.now() < deadline {
		queued := server.drain_session_notifications(stdio_session_id)
		if queued.len != 0 {
			return decode_request(queued[0])
		}
		time.sleep(2 * time.millisecond)
	}
	return error('no server request was queued')
}

fn test_notify_list_changed_methods_queue_catalog_notifications() {
	mut server := new_server(name: 'listchanged', version: '0')
	initialize_stdio_session(mut server)!
	server.notify_tools_list_changed()
	server.notify_resources_list_changed()
	server.notify_prompts_list_changed()
	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 3
	assert decode_notification(queue[0])!.method == 'notifications/tools/list_changed'
	assert decode_notification(queue[1])!.method == 'notifications/resources/list_changed'
	assert decode_notification(queue[2])!.method == 'notifications/prompts/list_changed'
}

fn test_server_sample_request_round_trip() ! {
	mut server := new_server(name: 'sample', version: '0')
	initialize_stdio_session(mut server)!
	mut request_thread := spawn fn [mut server] () !CreateMessageResult {
		return server.sample(stdio_session_id, CreateMessageParams{
			messages:   [
				SamplingMessage{
					role:    'user'
					content: '{"type":"text","text":"hi"}'
				},
			]
			max_tokens: 16
		}, 2 * time.second)
	}()
	request := next_server_request(mut server)!
	assert request.method == 'sampling/createMessage'
	assert request.params.contains('"maxTokens":16')
	reply := Response{
		id:     request.id
		result: '{"role":"assistant","content":{"type":"text","text":"hello"},' +
			'"model":"mock","stopReason":"endTurn"}'
	}.encode()
	server.dispatch_message(reply, stdio_session_id, .stdio)!
	result := request_thread.wait()!
	assert result.role == 'assistant'
	assert result.model == 'mock'
	assert result.stop_reason == 'endTurn'
}

fn test_server_elicit_request_round_trip() ! {
	mut server := new_server(name: 'elicit', version: '0')
	initialize_stdio_session(mut server)!
	mut request_thread := spawn fn [mut server] () !ElicitResult {
		return server.elicit(stdio_session_id, ElicitParams{
			message:          'May I proceed?'
			requested_schema: ElicitSchema{
				properties: '{"proceed":{"type":"boolean"}}'
				required:   ['proceed']
			}
		}, 2 * time.second)
	}()
	request := next_server_request(mut server)!
	assert request.method == 'elicitation/create'
	assert request.params.contains('"requestedSchema"')
	assert request.params.contains('"proceed"')
	reply := Response{
		id:     request.id
		result: '{"action":"accept","content":{"proceed":true}}'
	}.encode()
	server.dispatch_message(reply, stdio_session_id, .stdio)!
	result := request_thread.wait()!
	assert result.action == 'accept'
	assert result.content == '{"proceed":true}'
}

fn test_stateless_input_required_for_roots_and_sampling() ! {
	mut server := new_server(name: 'mrtr-roots', version: '1.0.0')
	server.add_tool(Tool{ name: 'ask' }, fn (ctx Context, _ string) !ToolResult {
		roots := ctx.take_roots_result('roots') or {
			return ctx.require_roots('roots')
		}
		sampling := ctx.take_sampling_result('sample') or {
			return ctx.require_sampling('sample', CreateMessageParams{
				messages:   [
					SamplingMessage{
						role:    'user'
						content: '{"type":"text","text":"hi"}'
					},
				]
				max_tokens: 8
			})
		}
		return tool_text_result('${roots.roots.len}:${sampling.model}')
	})!
	// The sentinel is not a wire error: its code is zero by contract.
	assert InputRequired{}.code() == 0
	// The client must declare roots and sampling to be asked for them.
	meta := '"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}",' +
		'"${meta_client_capabilities_key}":{"roots":{},"sampling":{}}}'
	first := server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'tools/call'
		params: '{"name":"ask","arguments":{},${meta}}'
	}.encode(), stdio_session_id, .stdio)!
	first_result := decode_response(first.response)!.result
	assert first_result.contains('"resultType":"input_required"')
	assert first_result.contains('roots/list')

	second := server.dispatch_message(Request{
		id:     encode_id(2)
		method: 'tools/call'
		params: '{"name":"ask","arguments":{},${meta},' +
			'"inputResponses":{"roots":{"roots":[{"uri":"file:///a"},{"uri":"file:///b"}]}}}'
	}.encode(), stdio_session_id, .stdio)!
	second_result := decode_response(second.response)!.result
	assert second_result.contains('"resultType":"input_required"')
	assert second_result.contains('sampling/createMessage')

	third := server.dispatch_message(Request{
		id:     encode_id(3)
		method: 'tools/call'
		params: '{"name":"ask","arguments":{},${meta},' +
			'"inputResponses":{"roots":{"roots":[{"uri":"file:///a"}]},' +
			'"sample":{"role":"assistant","content":{"type":"text","text":"ok"},' +
			'"model":"mock","stopReason":"endTurn"}}}'
	}.encode(), stdio_session_id, .stdio)!
	third_response := decode_response(third.response)!
	assert third_response.error.code == 0
	assert third_response.result.contains('1:mock')
}

fn test_dispatch_errors_expose_json_rpc_code_and_message() {
	mut server := new_server(name: 'errors', version: '0')
	for raw, expected in {
		'[]':       invalid_request
		'not json': parse_error
	} {
		mut seen := false
		server.dispatch_message(raw, stdio_session_id, .stdio) or {
			seen = true
			assert err.code() == expected.code
			assert err.msg() == expected.message
		}
		assert seen, raw
	}
}

fn test_origin_is_allowed_accepts_loopback_and_configured_origins() {
	server := new_server(name: 'origin', version: '0')
	for origin in ['http://localhost:3000', 'https://127.0.0.1:8443', 'http://[::1]:9000', 'null'] {
		assert server.origin_is_allowed(origin), origin
	}
	for origin in ['https://attacker.example', 'http://localhost.evil.example'] {
		assert !server.origin_is_allowed(origin), origin
	}
	restricted := new_server(
		name:            'origin'
		version:         '0'
		allowed_origins: [
			'https://app.example',
		]
	)
	assert restricted.origin_is_allowed('https://app.example')
	assert !restricted.origin_is_allowed('http://localhost:3000')
	wildcard := new_server(name: 'origin', version: '0', allowed_origins: ['*'])
	assert wildcard.origin_is_allowed('https://anything.example')
}

fn initialize_request(id int, version string) string {
	return Request{
		id:     encode_id(id)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'legacy-client'
				version: '1.0.0'
			}
		})
	}.encode()
}

fn new_modern_only_server() Server {
	return new_server(
		name:               'modern-only'
		version:            '1.0.0'
		protocol_version:   protocol_version_2026_07_28
		supported_versions: [protocol_version_2026_07_28]
	)
}

fn assert_names_supported_versions(err ResponseError) {
	assert err.message.contains(protocol_version_2026_07_28)
	assert err.data == '{"supported":["${protocol_version_2026_07_28}"]}'
}

fn test_dual_era_initialize_echoes_the_requested_legacy_version() {
	mut server := new_server(
		name:               'dual-era'
		version:            '1.0.0'
		protocol_version:   protocol_version_2026_07_28
		supported_versions: ['2025-06-18', protocol_version_2025_11_25, protocol_version_2026_07_28]
	)
	dispatch := server.dispatch_message(initialize_request(1, '2025-06-18'), stdio_session_id,
		.stdio)!
	result := decode_response(dispatch.response)!.decode_result[InitializeResult]()!
	assert result.protocol_version == '2025-06-18'
	rlock server.state {
		assert server.state.sessions[stdio_session_id].protocol_version == '2025-06-18'
	}

	// An unknown version gets the latest legacy one, never 2026-07-28.
	mut http_server := new_server(
		name:               'dual-era-http'
		version:            '1.0.0'
		protocol_version:   protocol_version_2026_07_28
		supported_versions: ['2025-06-18', protocol_version_2025_11_25, protocol_version_2026_07_28]
	)
	response := http_server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   initialize_request(2, '1999-01-01')
		header: build_stateless_header('', '', '')
	})
	assert response.status_code == 200
	fallback := decode_response(response.body)!.decode_result[InitializeResult]()!
	assert fallback.protocol_version == protocol_version_2025_11_25
}

fn test_fallback_legacy_version_prefers_the_preferred_then_the_latest() {
	assert fallback_legacy_version('2025-06-18', ['2025-06-18', '2025-11-25']) == '2025-06-18'
	assert fallback_legacy_version(protocol_version_2026_07_28, ['2025-06-18', '2025-11-25',
		protocol_version_2026_07_28]) == '2025-11-25'
	assert fallback_legacy_version(protocol_version_2026_07_28, [protocol_version_2026_07_28]) == ''
}

fn test_modern_only_http_has_no_legacy_surface() {
	mut server := new_modern_only_server()
	for method in [http.Method.get, .delete] {
		for session in ['', 'abc'] {
			mut header := http.new_header(key: .accept, value: 'text/event-stream')
			if session != '' {
				header.set_custom(mcp_session_id_header, session) or {}
			}
			response := server.handle_http_request(http.Request{
				method: method
				url:    '/mcp'
				header: header
			})
			assert response.status_code == 405
			assert response.header.get(.allow) or { '' } == 'POST'
		}
	}

	// A header-less POST, `initialize` included, fails the 2026-07-28 header
	// validation and names the supported versions; no session is minted.
	for body in [initialize_request(1, protocol_version_2025_11_25),
		new_request(2, 'tools/list', empty).encode()] {
		response := server.handle_http_request(http.Request{
			method: .post
			url:    '/mcp'
			data:   body
			header: build_stateless_header('', '', '')
		})
		assert response.status_code == 400
		assert response.header.get_custom(mcp_session_id_header) or { '' } == ''
		err := decode_response(response.body)!.error
		assert err.code == header_mismatch.code
		assert_names_supported_versions(err)
	}
	rlock server.state {
		assert server.state.sessions.len == 0
	}

	// A valid 2026-07-28 request is served, and its `MCP-Session-Id` neither
	// echoed nor looked up.
	mut header := stateless_http_header('tools/list', '')
	header.set_custom(mcp_session_id_header, 'stale')!
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   stateless_request(3, 'tools/list', '', '', '')
		header: header
	})
	assert response.status_code == 200
	assert response.header.get_custom(mcp_session_id_header) or { '' } == ''
	assert decode_response(response.body)!.error.code == 0
}

fn test_modern_only_stdio_rejects_requests_without_meta() {
	mut server := new_modern_only_server()
	for raw in [new_request(1, 'tools/list', empty).encode(),
		initialize_request(2, protocol_version_2025_11_25)] {
		dispatch := server.dispatch_message(raw, stdio_session_id, .stdio)!
		err := decode_response(dispatch.response)!.error
		assert err.code == invalid_params.code
		assert_names_supported_versions(err)
	}
	assert !server.session_exists(stdio_session_id)

	// There is no handshake to confirm, so -32002 never comes up.
	mut code := 0
	server.dispatch_message('{"jsonrpc":"2.0","method":"notifications/initialized"}',
		stdio_session_id, .stdio) or { code = normalize_response_error(err).code }
	assert code == method_not_found.code

	dispatch := server.dispatch_message(stateless_request(3, 'tools/list', '', '', ''),
		stdio_session_id, .stdio)!
	assert decode_response(dispatch.response)!.error.code == 0
}

// stateless_line is a 2026-07-28 stdio request line whose `_meta` also holds
// `extra_meta`, a list of JSON members.
fn stateless_line(id string, method string, params string, extra_meta string) string {
	mut meta := '"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":{}'
	if extra_meta != '' {
		meta += ',' + extra_meta
	}
	sep := if params == '' { '' } else { ',' }
	return '{"jsonrpc":"2.0","id":${id},"method":"${method}","params":{${params}${sep}"_meta":{${meta}}}}\n'
}

fn test_context_log_reaches_only_its_own_request() {
	mut server_value := new_server(name: 'scoped-log', version: '1', enable_logging: true)
	mut server := &server_value
	server.add_tool(Tool{ name: 'work' }, fn (ctx Context, _ string) !ToolResult {
		ctx.log(.debug, 'work', '"below the level"')
		ctx.log(.error, 'work', '"own"')
		// the server-wide broadcast has no request: it reaches no 2026-07-28 request
		mut handler_server := ctx.server
		handler_server.notify_log(.error, 'work', '"broadcast"')
		return tool_text_result('ok')
	})!
	// a concurrent 2026-07-28 request that asked for every log
	server.store_session(Session{
		id:            'stateless-other'
		ephemeral:     true
		initialized:   true
		log_level_set: true
	})

	logged := server.dispatch_message(stateless_request(1, 'tools/call', 'work', 'warning', ''),
		stdio_session_id, .stdio)!
	assert decode_response(logged.response)!.error.code == 0
	assert logged.events.len == 1
	assert logged.events[0].body.contains('"data":"own"')
	assert server.drain_session_notifications('stateless-other').len == 0

	silent := server.dispatch_message(stateless_request(2, 'tools/call', 'work', '', ''),
		stdio_session_id, .stdio)!
	assert decode_response(silent.response)!.error.code == 0
	assert silent.events.len == 0
	assert server.drain_session_notifications('stateless-other').len == 0
}

fn test_context_log_follows_the_legacy_session_level() {
	mut server := new_server(name: 'legacy-log', version: '1', enable_logging: true)
	server.add_tool(Tool{ name: 'work' }, fn (ctx Context, _ string) !ToolResult {
		ctx.log(.debug, 'work', '"low"')
		ctx.log(.error, 'work', '"high"')
		return tool_text_result('ok')
	})!
	initialize_stdio_session(mut server)!
	server.dispatch_message(new_request(2, 'logging/setLevel', SetLevelParams{
		level: 'warning'
	}).encode(), stdio_session_id, .stdio)!
	server.dispatch_message('{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"work","arguments":{}}}',
		stdio_session_id, .stdio)!
	queue := server.drain_session_notifications(stdio_session_id)
	assert queue.len == 1
	assert queue[0].contains('"data":"high"')
}

fn test_stdio_2026_request_notifications_precede_its_response() {
	mut server_value := new_server(name: 'stdio-notes', version: '1', enable_logging: true)
	mut server := &server_value
	server.add_tool(Tool{ name: 'work' }, fn (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(1, 2, 'half')
		ctx.log(.info, 'work', '"hello"')
		return tool_text_result('done')
	})!
	lines := chan string{cap: 1}
	lines <- stateless_line('1', 'tools/call', '"name":"work","arguments":{}',
		'"progressToken":"p1","${meta_log_level_key}":"debug"')
	lines.close()
	mut capture := &StdioCapture{}
	serve_stdio_lines(mut server, lines, mut capture)

	replies := capture.output.split_into_lines()
	assert replies.len == 3, capture.output
	assert replies[0].contains('"method":"notifications/progress"')
	assert replies[0].contains('"progressToken":"p1"')
	assert replies[1].contains('"method":"notifications/message"')
	assert replies[1].contains('"data":"hello"')
	assert decode_response(replies[2])!.id == '1'
}

fn test_stdio_cancellation_reaches_the_running_request() {
	for modern in [true, false] {
		started := chan bool{cap: 1}
		saw := chan bool{cap: 1}
		mut server_value := new_server(name: 'stdio-cancel', version: '1', enable_logging: true)
		mut server := &server_value
		server.add_tool(Tool{ name: 'slow' }, fn [started, saw] (ctx Context, _ string) !ToolResult {
			started <- true
			watch := time.new_stopwatch()
			for !ctx.is_cancelled() && watch.elapsed() < 3 * time.second {
				time.sleep(5 * time.millisecond)
			}
			saw <- ctx.is_cancelled()
			// nothing more may be sent for a cancelled request
			ctx.notify_progress(2, 0, 'after cancel')
			ctx.log(.error, 'slow', '"after cancel"')
			return tool_text_result('done')
		})!
		lines := chan string{cap: 4}
		mut capture := &StdioCapture{}
		transport := spawn serve_stdio_lines(mut server, lines, mut capture)
		mut next_line := ''
		if modern {
			lines <- stateless_line('1', 'tools/call', '"name":"slow","arguments":{}',
				'"progressToken":"p1","${meta_log_level_key}":"debug"')
			next_line = stateless_line('2', 'tools/list', '', '')
		} else {
			lines <- initialize_request(9, protocol_version_2025_11_25) + '\n'
			capture.wait_for('"id":9') or { assert false, 'no answer to initialize' }
			lines <- '{"jsonrpc":"2.0","method":"notifications/initialized"}\n'
			lines <- '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"slow","arguments":{},"_meta":{"progressToken":"p1"}}}\n'
			next_line = '{"jsonrpc":"2.0","id":2,"method":"tools/list"}\n'
		}
		select {
			_ := <-started {
			}
			2 * time.second {
				assert false, 'slow did not start'
			}
		}
		lines <- '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}\n'
		mut observed := false
		select {
			observed = <-saw {
			}
			4 * time.second {
				assert false, 'slow did not return'
			}
		}
		assert observed
		lines <- next_line
		capture.wait_for('"id":2') or { assert false, 'no answer to the next request' }
		lines.close()
		transport.wait()
		for line in capture.output.split_into_lines() {
			assert !line.contains('after cancel'), line
			if envelope := decode_envelope(line) {
				assert envelope.id != '1', line
			}
		}
	}
}

fn test_stdio_late_cancel_spares_a_request_reusing_the_id() {
	release := chan bool{cap: 1}
	mut server_value := new_server(name: 'stdio-late-cancel', version: '1')
	mut server := &server_value
	server.add_tool(Tool{ name: 'touch' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('touched')
	})!
	server.add_tool(Tool{ name: 'slow' }, fn [release] (_ Context, _ string) !ToolResult {
		_ := <-release
		return tool_text_result('slow done')
	})!
	lines := chan string{cap: 8}
	mut capture := &StdioCapture{}
	transport := spawn serve_stdio_lines(mut server, lines, mut capture)
	lines <- stateless_line('1', 'tools/call', '"name":"touch","arguments":{}', '')
	capture.wait_for('touched') or { assert false, 'no answer to the first touch' }
	// The handler thread is busy with `slow` while the read loop reads a late
	// cancel for 1 and a new request that reuses 1.
	lines <- stateless_line('7', 'tools/call', '"name":"slow","arguments":{}', '')
	lines <- '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":1}}\n'
	lines <- stateless_line('1', 'tools/call', '"name":"touch","arguments":{}', '')
	watch := time.new_stopwatch()
	for watch.elapsed() < 2 * time.second {
		recorded := rlock server.state {
			'1' in server.state.stdio_requests
		}
		if recorded {
			break
		}
		time.sleep(2 * time.millisecond)
	}
	release <- true
	lines.close()
	// The transport answers what it read before it returns.
	transport.wait()
	assert capture.output.contains('slow done'), capture.output
	assert capture.output.count('touched') == 2, capture.output
}

fn test_stdio_cancelled_listen_subscription_gets_nothing_more() {
	mut server_value := new_server(name: 'stdio-listen-cancel', version: '1')
	mut server := &server_value
	server.add_tool(Tool{ name: 'touch' }, fn (ctx Context, _ string) !ToolResult {
		mut handler_server := ctx.server
		handler_server.notify_tools_list_changed()
		return tool_text_result('touched')
	})!
	lines := chan string{cap: 4}
	mut capture := &StdioCapture{}
	transport := spawn serve_stdio_lines(mut server, lines, mut capture)
	lines <- stateless_line('"sub"', 'subscriptions/listen', '"notifications":{"toolsListChanged":true}',
		'')
	capture.wait_for(listen_acknowledged_method) or { assert false, 'no acknowledgement' }
	lines <- '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":"sub"}}\n'
	lines <- stateless_line('2', 'tools/call', '"name":"touch","arguments":{}', '')
	capture.wait_for('"id":2') or { assert false, 'no answer to touch' }
	lines.close()
	transport.wait()
	assert !capture.output.contains('notifications/tools/list_changed'), capture.output
	assert !capture.output.contains('notifications/cancelled'), capture.output
}

fn test_stdio_listen_cancelled_right_after_it_opens_gets_nothing_more() {
	// The cancel follows the listen line at once, so the read loop may apply it
	// while the handler thread is opening the subscription.
	for _ in 0 .. 20 {
		mut server_value := new_server(name: 'stdio-listen-race', version: '1')
		mut server := &server_value
		server.add_tool(Tool{ name: 'touch' }, fn (ctx Context, _ string) !ToolResult {
			mut handler_server := ctx.server
			handler_server.notify_tools_list_changed()
			return tool_text_result('touched')
		})!
		lines := chan string{cap: 4}
		mut capture := &StdioCapture{}
		transport := spawn serve_stdio_lines(mut server, lines, mut capture)
		lines <- stateless_line('"sub"', 'subscriptions/listen',
			'"notifications":{"toolsListChanged":true}', '')
		lines <- '{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":"sub"}}\n'
		lines <- stateless_line('2', 'tools/call', '"name":"touch","arguments":{}', '')
		capture.wait_for('"id":2') or { assert false, 'no answer to touch' }
		lines.close()
		transport.wait()
		assert !capture.output.contains('notifications/tools/list_changed'), capture.output
		assert !capture.output.contains('notifications/cancelled'), capture.output
		assert rlock server.state {
			server.state.listen_subscriptions.len == 0
		}
	}
}

fn test_stdio_listen_cancelled_before_it_registers_is_not_opened() {
	mut server := new_server(name: 'stdio-listen-cancelled', version: '1')
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!
	lock server.state {
		server.state.stdio_requests['"sub"'] = true
	}
	dispatch := server.dispatch_message(stateless_line('"sub"', 'subscriptions/listen',
		'"notifications":{"toolsListChanged":true}', ''), stdio_session_id, .stdio)!
	assert !dispatch.has_response
	assert server.drain_session_notifications(stdio_session_id).len == 0
	server.add_tool(Tool{ name: 'whisper' }, noop_tool_handler)!
	assert server.drain_session_notifications(stdio_session_id).len == 0
	assert server.terminate_listen_subscriptions().len == 0
}

fn test_stdio_request_notifications_stop_once_a_cancel_is_applied() {
	mut server := new_server(name: 'stdio-cancel-window', version: '1', enable_logging: true)
	initialize_stdio_session(mut server)!
	mut capture := &StdioCapture{}
	server.set_stdio_output(&StdioOutput{
		writer: capture
	})
	defer {
		server.set_stdio_output(unsafe { nil })
	}
	lock server.state {
		server.state.stdio_requests['1'] = false
		server.state.stdio_requests['2'] = false
	}
	server.cancel_stdio_request('1')
	// What a handler sends after its cancel check, once the read loop applied
	// the cancel, is dropped; another request is unaffected.
	server.notify_progress_for(stdio_session_id, '1', '"p1"', 1, 0, 'late')
	server.queue_log(stdio_session_id, '1', .error, 'work', '"late"')
	assert capture.output == ''
	server.notify_progress_for(stdio_session_id, '2', '"p2"', 1, 0, 'live')
	server.queue_log(stdio_session_id, '2', .error, 'work', '"live"')
	lines := capture.output.split_into_lines()
	assert lines.len == 2, capture.output
	assert lines[0].contains('"progressToken":"p2"')
	assert lines[1].contains('"data":"live"')
	assert server.drain_session_notifications(stdio_session_id).len == 0
}

fn test_stdio_cancel_applied_before_the_answer_is_written_drops_it() {
	release := chan bool{cap: 1}
	mut server_value := new_server(name: 'stdio-cancel-answer', version: '1')
	mut server := &server_value
	server.add_tool(Tool{ name: 'gate' }, fn [release] (_ Context, _ string) !ToolResult {
		_ := <-release
		return tool_text_result('done')
	})!
	lines := chan string{cap: 4}
	mut capture := &StdioCapture{}
	transport := spawn serve_stdio_lines(mut server, lines, mut capture)
	lines <- stateless_line('1', 'tools/call', '"name":"gate","arguments":{}', '')
	watch := time.new_stopwatch()
	for !server.is_stdio_running() || !server.is_stdio_request_in_flight('1') {
		assert watch.elapsed() < 2 * time.second, 'request 1 was not read'
		time.sleep(time.millisecond)
	}
	// The read loop applies a cancel under the output lock: hold it while the
	// handler returns, and apply the cancel as cancel_stdio_request does once
	// the handler waits for the lock to write its answer.
	mut output := server.lock_stdio_output()
	release <- true
	time.sleep(100 * time.millisecond)
	lock server.state {
		if '1' in server.state.stdio_requests {
			server.state.stdio_requests['1'] = true
		}
	}
	output.mutex.unlock()
	lines <- stateless_line('2', 'tools/list', '', '')
	capture.wait_for('"id":2') or { assert false, 'no answer to the next request' }
	lines.close()
	transport.wait()
	for line in capture.output.split_into_lines() {
		if envelope := decode_envelope(line) {
			assert envelope.id != '1', line
		}
	}
}

// is_stdio_request_in_flight reports whether the read loop recorded stdio
// request `request_id` and its handler has not finished it.
fn (s &Server) is_stdio_request_in_flight(request_id string) bool {
	rlock s.state {
		return request_id in s.state.stdio_requests
	}
	return false
}

fn test_server_requests_fail_at_once_on_a_2026_request() {
	mut server := new_server(name: 'no-legacy-requests', version: '1')
	server.add_tool(Tool{ name: 'ask' }, fn (ctx Context, _ string) !ToolResult {
		mut errors := []string{}
		ctx.list_roots(5 * time.second) or { errors << err.msg() }
		mut handler_server := ctx.server
		handler_server.sample(ctx.session_id, CreateMessageParams{}, 5 * time.second) or {
			errors << err.msg()
		}
		handler_server.elicit(ctx.session_id, ElicitParams{}, 5 * time.second) or {
			errors << err.msg()
		}
		return tool_text_result(errors.join('\n'))
	})!
	watch := time.new_stopwatch()
	dispatch := server.dispatch_message(stateless_request(1, 'tools/call', 'ask', '', ''),
		stdio_session_id, .stdio)!
	assert watch.elapsed() < 2 * time.second
	// nothing was queued for the client
	assert dispatch.events.len == 0
	response := decode_response(dispatch.response)!
	for method in ['roots/list', 'sampling/createMessage', 'elicitation/create'] {
		assert response.result.contains('cannot send `${method}`'), response.result
	}
	assert response.result.contains('require_roots')
}

fn test_handle_http_request_buffers_a_streamed_answer() {
	mut server := new_stateless_test_server()!
	server.add_tool(Tool{ name: 'slow' }, fn (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(1, 2, 'half')
		time.sleep(200 * time.millisecond)
		return tool_text_result('done')
	})!
	// A host route that only copies `body` must get the whole answer.
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   progress_request('slow')
		header: stateless_http_header('tools/call', 'slow')
	})
	assert isnil(response.stream)
	assert response.status_code == 200
	assert response.header.get(.content_type)?.starts_with(event_stream_content_type)
	messages := parse_sse_messages(response.body)!
	assert messages.len == 2
	assert decode_notification(messages[0])!.method == 'notifications/progress'
	assert messages[1].contains('"text":"done"')
}

fn test_handle_http_request_answers_a_listen_with_a_finite_stream() {
	mut server := new_stateless_test_server()!
	response := server.handle_http_request(http.Request{
		method: .post
		url:    '/mcp'
		data:   listen_request(4, true, false, false, [])
		header: stateless_http_header('subscriptions/listen', '')
	})
	assert isnil(response.stream)
	messages := parse_sse_messages(response.body)!
	assert messages.len == 2
	assert decode_notification(messages[0])!.method == listen_acknowledged_method
	assert decode_response(messages[1])!.id == '4'
	// Nothing is left open, so nothing keeps collecting notifications.
	assert server.sse_listener_count() == 0
	rlock server.state {
		assert server.state.sse_streams.len == 0
	}
}

fn test_close_drops_a_listen_stream_whose_writer_never_ran() {
	mut server := new_stateless_test_server()!
	mut handler := server.http_handler()
	response := handler.handle(http.Request{
		method: .post
		url:    '/mcp'
		data:   listen_request(5, true, false, false, [])
		header: stateless_http_header('subscriptions/listen', '')
	})
	assert !isnil(response.stream)
	assert wait_for_sse_listeners(server, 1)
	// The host never writes the stream; closing the server must still drop it.
	server.close()
	mut dropped := false
	for _ in 0 .. 200 {
		rlock server.state {
			dropped = server.state.sse_streams.len == 0
		}
		if dropped {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	assert dropped
}

fn test_sse_listen_slots_are_never_overcommitted() {
	mut server_value := new_server(name: 'slots', version: '1.0.0')
	mut server := &server_value
	server.max_sse_listeners = 3
	mut threads := []thread bool{}
	for _ in 0 .. 16 {
		threads << spawn server.reserve_sse_listen()
	}
	granted := threads.wait()
	assert granted.filter(it).len == 3
	mut stream := &SseStream{
		reserved: true
	}
	server.release_sse_listen(mut stream)
	assert !stream.reserved
	assert server.reserve_sse_listen()
	assert !server.reserve_sse_listen()
}

fn test_http_listen_slot_is_given_back_when_the_stream_ends() {
	mut server_value := new_server(name: 'capped', version: '1.0.0', http_workers: 2)
	mut server := &server_value
	server.add_tool(Tool{ name: 'shout' }, noop_tool_handler)!
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'
	header := stateless_http_header('subscriptions/listen', '')
	for id in 1 .. 3 {
		// With one slot, the second listen only opens if the first gave it back.
		listen := spawn post_listen(url, listen_request(id, true, false, false, []), header)
		assert wait_for_sse_listeners(server, 1)
		server.end_sse_listeners()
		ended := listen.wait()!
		assert ended.status_code == 200
		assert wait_for_sse_listeners(server, 0)
	}
	mut slots := -1
	for _ in 0 .. 200 {
		rlock server.state {
			slots = server.state.sse_listen_slots
		}
		if slots == 0 {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	assert slots == 0
	server.close()
}

fn test_http_2025_progress_post_carries_only_its_own_notifications() {
	mut server_value := new_server(name: 'own-progress', version: '0.0.1')
	mut server := &server_value
	server.add_tool(Tool{ name: 'steps' }, fn (ctx Context, _ string) !ToolResult {
		ctx.notify_progress(1, 1, '')
		return tool_text_result('done')
	})!
	server_thread := spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(http_test_startup)!
	url := 'http://${server.http_server.addr}/mcp'
	session_id, mut header := http_initialize(url)!
	header.set_custom(mcp_session_id_header, session_id)!
	http.fetch(
		method: .post
		url:    url
		data:   new_notification('notifications/initialized', empty).encode()
		header: header
	)!
	server.notify_tools_list_changed()
	response := http.fetch(
		method: .post
		url:    url
		data:   Request{
			id:     '3'
			method: 'tools/call'
			params: '{"name":"steps","_meta":{"progressToken":"p"}}'
		}.encode()
		header: header
	)!
	assert response.header.get(.content_type)?.starts_with(event_stream_content_type)
	messages := parse_sse_messages(response.body)!
	assert messages.len == 2
	assert decode_notification(messages[0])!.params.contains('"progressToken":"p"')
	assert decode_response(messages[1])!.id == '3'
	// The unrelated notification waits for the GET stream.
	mut get_header := header
	get_header.set(.accept, event_stream_content_type)
	polled := http.fetch(method: .get, url: url, header: get_header)!
	pending := parse_sse_messages(polled.body)!
	assert pending.len == 1
	assert decode_notification(pending[0])!.method == 'notifications/tools/list_changed'
	server.close()
	server_thread.wait() or {}
}

fn test_empty_stateless_result_remains_a_json_object() {
	server := new_server(name: 'test-server', version: '1.0.0')
	for empty_result in ['{}', '{  }'] {
		response := server.apply_stateless_result_fields(Request{ method: 'ping' }, Response{
			id:     '1'
			result: empty_result
		})
		assert !response.result.contains(',,')
		fields := json.decode_standard[map[string]json.Any](response.result)!
		assert fields['resultType']!.str() == 'complete'
		assert '_meta' in fields
	}
}

fn cap_test_initialize_request() http.Request {
	return http.Request{
		method: .post
		url:    '/mcp'
		data:   Request{
			id:     encode_id(1)
			method: 'initialize'
			params: encode_initialize_params(InitializeParams{
				protocol_version: protocol_version
				capabilities:     '{}'
				client_info:      Implementation{
					name:    'cap-test'
					version: '0.0.1'
				}
			})
		}.encode()
		header: http.new_header(http.HeaderConfig{
			key:   .content_type
			value: 'application/json'
		}, http.HeaderConfig{
			key:   .accept
			value: 'application/json, text/event-stream'
		})
	}
}

fn test_http_initialize_caps_unbounded_sessions() {
	mut server := new_server(ServerConfig{
		name:           'session-cap-server'
		version:        '0.0.1'
		max_sessions:   2
		session_ttl_ms: 0
	})
	first := server.handle_http_request(cap_test_initialize_request())
	assert first.status_code == 200
	second := server.handle_http_request(cap_test_initialize_request())
	assert second.status_code == 200
	third := server.handle_http_request(cap_test_initialize_request())
	assert third.status_code == 503
	assert third.body.contains('Too many active MCP sessions'), third.body

	// An explicit DELETE frees a slot again.
	session_id := first.header.get_custom(mcp_session_id_header) or {
		assert false, 'missing session id'
		return
	}
	mut delete_req := http.Request{
		method: .delete
		url:    '/mcp'
		header: http.new_header()
	}
	delete_req.header.set_custom(mcp_session_id_header, session_id)!
	assert server.handle_http_request(delete_req).status_code == 200
	assert server.handle_http_request(cap_test_initialize_request()).status_code == 200
}

fn test_idle_sessions_are_reaped_when_the_cap_is_reached() {
	mut server := new_server(ServerConfig{
		name:           'session-ttl-server'
		version:        '0.0.1'
		max_sessions:   1
		session_ttl_ms: 1
	})
	assert server.handle_http_request(cap_test_initialize_request()).status_code == 200
	time.sleep(5 * time.millisecond)
	// The expired session is reaped before the cap is checked.
	response := server.handle_http_request(cap_test_initialize_request())
	assert response.status_code == 200
}
