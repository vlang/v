module mcp

// Regression tests for the validation of handler output, request params and
// server configuration (issues #35448, #35450, #35451 and #35452).

// call_2026 dispatches one 2026-07-28 request declaring `capabilities` and
// returns its response.
fn call_2026(mut server Server, method string, fields string, capabilities string) Response {
	meta := '"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}",' +
		'"${meta_client_capabilities_key}":${capabilities}}'
	params := if fields == '' { '{${meta}}' } else { '{${fields},${meta}}' }
	dispatch := server.dispatch_message(Request{
		id:     encode_id(1)
		method: method
		params: params
	}.encode(), stdio_session_id, .stdio) or { panic(err) }
	return decode_response(dispatch.response) or { panic(err) }
}

// ask_server returns a server whose `ask` tool returns what `kind` selects.
fn ask_server() Server {
	mut server := new_server(name: 'ask', version: '0')
	server.add_tool(Tool{ name: 'ask' }, fn (ctx Context, arguments string) !ToolResult {
		if answer := ctx.take_elicit_result('who') {
			return tool_text_result('action=${answer.action}')
		}
		return match arguments {
			'{"kind":"url"}' {
				ctx.require_elicit('who', ElicitParams{
					mode:           'url'
					message:        'Sign in'
					url:            'https://example.com'
					elicitation_id: 'e1'
				})
			}
			'{"kind":"roots"}' {
				ctx.require_roots('who')
			}
			'{"kind":"tools"}' {
				ctx.require_sampling('who', CreateMessageParams{
					messages:   [SamplingMessage{
						role:    'user'
						content: '{"type":"text","text":"hi"}'
					}]
					max_tokens: 8
					tools:      [Tool{
						name: 't'
					}]
				})
			}
			'{"kind":"method"}' {
				ctx.require_input('who', 'tools/list', '{}')
			}
			'{"kind":"bad-json"}' {
				ctx.require_input('who', 'roots/list', 'not json')
			}
			'{"kind":"empty"}' {
				InputRequired{}
			}
			'{"kind":"state"}' {
				InputRequired{
					request_state: 's1'
				}
			}
			else {
				ctx.require_elicit('who', ElicitParams{ message: 'Name?' })
			}
		}
	}) or { panic(err) }
	return server
}

fn test_input_requests_need_the_client_capability() {
	mut server := ask_server()
	for kind, expected in {
		'form':  '{"elicitation":{}}'
		'url':   '{"elicitation":{"url":{}}}'
		'roots': '{"roots":{}}'
		'tools': '{"sampling":{"tools":{}}}'
	} {
		response := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{"kind":"${kind}"}',
			'{}')
		assert response.error.code == missing_required_client_capability.code, kind
		assert response.error.data == '{"requiredCapabilities":${expected}}', kind
	}
	// A declared capability lets the request through.
	for kind, capabilities in {
		'form':  '{"elicitation":{}}'
		'url':   '{"elicitation":{"url":{}}}'
		'roots': '{"roots":{}}'
		'tools': '{"sampling":{"tools":{}}}'
	} {
		response := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{"kind":"${kind}"}',
			capabilities)
		assert response.error.code == 0, kind
		assert response.result.contains('"resultType":"input_required"'), kind
	}
	// Declaring only URL mode does not allow a form request.
	response := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{"kind":"form"}',
		'{"elicitation":{"url":{}}}')
	assert response.error.data == '{"requiredCapabilities":{"elicitation":{"form":{}}}}'
	// Sampling without tools does not cover a tool-enabled request.
	tools := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{"kind":"tools"}',
		'{"sampling":{}}')
	assert tools.error.data == '{"requiredCapabilities":{"sampling":{"tools":{}}}}'
}

fn test_malformed_input_required_is_an_internal_error() {
	mut server := ask_server()
	all := '{"elicitation":{"form":{},"url":{}},"sampling":{"tools":{}},"roots":{}}'
	for kind in ['method', 'bad-json', 'empty'] {
		response := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{"kind":"${kind}"}',
			all)
		assert response.error.code == internal_error.code, kind
		assert !response.result.contains('input_required'), kind
	}
	// requestState alone is a valid ask.
	state := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{"kind":"state"}',
		'{}')
	assert state.error.code == 0
	assert state.result.contains('"requestState":"s1"')
	assert !state.result.contains('inputRequests')
}

fn test_input_required_only_on_allowed_methods() {
	for method in input_required_methods {
		check_input_required(InputRequired{ request_state: 's' }, method, '{}') or { panic(err) }
	}
	check_input_required(InputRequired{ request_state: 's' }, 'completion/complete', '{}') or {
		assert err.code() == internal_error.code
		return
	}
	assert false
}

fn test_malformed_input_responses_are_invalid_params() {
	mut server := ask_server()
	caps := '{"elicitation":{}}'
	for responses in ['"garbage"', '[1]', '{"who":{"bogus":1}}', '{"who":"accept"}',
		'{"who":{"action":"maybe"}}', '{"who":{"roots":[{"name":"no uri"}]}}'] {
		response := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{},"inputResponses":${responses}',
			caps)
		assert response.error.code == invalid_params.code, responses
	}
	state := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{},"requestState":7',
		caps)
	assert state.error.code == invalid_params.code
	// A null value reads as absent, so the server asks again.
	null_answers := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{},"inputResponses":null',
		caps)
	assert null_answers.result.contains('"resultType":"input_required"')
	// A valid answer of another kind is not an elicitation answer: ask again.
	other := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{},"inputResponses":{"who":{"roots":[]}}',
		caps)
	assert other.error.code == 0
	assert other.result.contains('"resultType":"input_required"')
	// A valid answer completes the request.
	done := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{},"inputResponses":{"who":{"action":"decline"}}',
		caps)
	assert done.result.contains('action=decline')
}

fn test_tools_call_arguments_must_be_an_object() {
	mut server := new_server(name: 'echo', version: '0')
	server.add_tool(Tool{ name: 'echo' }, fn (_ Context, arguments string) !ToolResult {
		return tool_text_result('got ${arguments}')
	})!
	for arguments in ['[1,2]', '"s"', '3', 'true'] {
		response := call_2026(mut server, 'tools/call', '"name":"echo","arguments":${arguments}',
			'{}')
		assert response.error.code == invalid_params.code, arguments
		assert !response.result.contains('got'), arguments
	}
	for arguments in ['null', '{"a":1}'] {
		response := call_2026(mut server, 'tools/call', '"name":"echo","arguments":${arguments}',
			'{}')
		assert response.error.code == 0, arguments
	}
}

fn test_prompts_get_checks_declared_arguments() {
	mut server := new_server(name: 'greet', version: '0')
	server.add_prompt(Prompt{
		name:      'greet'
		arguments: [PromptArgument{
			name:     'who'
			required: true
		}, PromptArgument{
			name: 'tone'
		}]
	}, fn (_ Context, arguments string) !GetPromptResult {
		return GetPromptResult{
			messages: [prompt_text_message('user', 'args=${arguments}')]
		}
	})!
	for arguments in ['', ',"arguments":{}', ',"arguments":{"tone":"warm"}', ',"arguments":{"who":1}',
		',"arguments":["who"]', ',"arguments":"who"'] {
		response := call_2026(mut server, 'prompts/get', '"name":"greet"${arguments}', '{}')
		assert response.error.code == invalid_params.code, arguments
	}
	response := call_2026(mut server, 'prompts/get', '"name":"greet","arguments":{"who":"w"}',
		'{}')
	assert response.error.code == 0
	assert response.result.contains('args={')
}

fn test_completion_rejects_unknown_prompts_and_missing_argument() {
	mut server := new_server(name: 'cplt', version: '0')
	server.add_prompt(Prompt{
		name:      'greet'
		arguments: [PromptArgument{
			name: 'who'
		}, PromptArgument{
			name: 'tone'
		}]
	}, fn (_ Context, _ string) !GetPromptResult {
		return GetPromptResult{}
	})!
	server.add_completion(CompletionRef{ ref_type: 'ref/prompt', name: 'greet' }, 'who',
		fn (_ Context, _ string, _ string) !CompletionResult {
			return CompletionResult{
				values: ['world']
			}
		})!
	unknown := call_2026(mut server, 'completion/complete', '"ref":{"type":"ref/prompt","name":"nope"},"argument":{"name":"who","value":"w"}',
		'{}')
	assert unknown.error.code == invalid_params.code
	missing := call_2026(mut server, 'completion/complete', '"ref":{"type":"ref/prompt","name":"greet"}',
		'{}')
	assert missing.error.code == invalid_params.code
	// A known prompt argument without a completer still gets an empty list.
	empty_list := call_2026(mut server, 'completion/complete', '"ref":{"type":"ref/prompt","name":"greet"},"argument":{"name":"tone","value":""}',
		'{}')
	assert empty_list.error.code == 0
	assert empty_list.result.contains('"values":[]')
	found := call_2026(mut server, 'completion/complete', '"ref":{"type":"ref/prompt","name":"greet"},"argument":{"name":"who","value":"w"}',
		'{}')
	assert found.result.contains('"values":["world"]')
}

fn noop_tool(_ Context, _ string) !ToolResult {
	return tool_text_result('ok')
}

fn test_add_tool_rejects_invalid_names_and_schemas() {
	mut server := new_server(name: 'tools', version: '0')
	for tool in [
		Tool{
			name: ' padded '
		},
		Tool{
			name: 'tab\t'
		},
		Tool{
			name:         'str'
			input_schema: '{"type":"string"}'
		},
		Tool{
			name:         'untyped'
			input_schema: '{"properties":{}}'
		},
		Tool{
			name:         'nul'
			input_schema: 'null'
		},
		Tool{
			name:         'trailing'
			input_schema: '{"type":"object"} x'
		},
		Tool{
			name:          'bad'
			output_schema: 'not json'
		},
		Tool{
			name:          'list'
			output_schema: '[]'
		},
	] {
		server.add_tool(tool, noop_tool) or { continue }
		assert false, 'add_tool accepted `${tool.name}`'
	}
	assert server.tools.len == 0
	server.add_tool(Tool{
		name:          'ok'
		input_schema:  ' {"type":"object","properties":{"a":{"type":"string"}}} '
		output_schema: '{"properties":{"b":{"type":"number"}}}'
	}, noop_tool)!
	server.add_tool(Tool{ name: 'default' }, noop_tool)!
	assert server.tools['ok'].tool.input_schema == '{"type":"object","properties":{"a":{"type":"string"}}}'
	assert server.tools['default'].tool.input_schema == default_tool_input_schema
}

fn test_cache_hints_are_validated() {
	check_cache_hints(0, 'public')!
	check_cache_hints(300_000, 'private')!
	if _ := check_cache_hints(-5, 'private') {
		assert false, 'a negative TTL must be rejected'
	} else {
		assert err.msg().contains('cache_ttl_ms')
	}
	if _ := check_cache_hints(1, 'shared') {
		assert false, 'an unknown scope must be rejected'
	} else {
		assert err.msg().contains('cache_scope')
	}
}

fn test_empty_resource_contents_keep_text_or_blob() {
	assert ResourceContents{
		uri:       'file:///empty.txt'
		mime_type: 'text/plain'
	}.to_json() == '{"uri":"file:///empty.txt","mimeType":"text/plain","text":""}'
	assert ResourceContents{
		uri:  'file:///a.bin'
		blob: 'AA=='
	}.to_json() == '{"uri":"file:///a.bin","blob":"AA=="}'
	mut server := new_server(name: 'res', version: '0')
	server.add_resource(Resource{
		uri:       'file:///empty.txt'
		name:      'empty'
		mime_type: 'text/plain'
	}, fn (_ Context, uri string) !ReadResourceResult {
		return ReadResourceResult{
			contents: [ResourceContents{
				uri:       uri
				mime_type: 'text/plain'
			}]
		}
	})!
	response := call_2026(mut server, 'resources/read', '"uri":"file:///empty.txt"', '{}')
	assert response.result.contains('"contents":[{"uri":"file:///empty.txt","mimeType":"text/plain","text":""}]')
}

// LoopbackTransport hands every client message straight to an in-process
// server and queues its answer, so a real Client talks to a real Server.
struct LoopbackTransport {
mut:
	server  &Server
	replies []string
	sent    []string
}

fn (mut transport LoopbackTransport) send(message string) ! {
	transport.sent << message
	result := transport.server.dispatch_message(message, stdio_session_id, .stdio)!
	if result.has_response {
		transport.replies << result.response
	}
}

fn (mut transport LoopbackTransport) receive() !string {
	if transport.replies.len == 0 {
		return error('no reply queued in LoopbackTransport')
	}
	reply := transport.replies[0]
	transport.replies.delete(0)
	return reply
}

fn (mut transport LoopbackTransport) close() {}

fn test_client_handlers_declare_their_capabilities_to_a_v_server() {
	mut server := ask_server()
	mut transport := &LoopbackTransport{
		server: &server
	}
	// The caller declares no capability: setting the handler is enough.
	mut client := new_client(transport, ClientConfig{
		stateless_2026:      true
		protocol_version:    protocol_version_2026_07_28
		elicitation_handler: fn (_ string) string {
			return '{"action":"accept","content":{"ok":true}}'
		}
	})
	reply := client.request_message('tools/call', ToolCallParams{
		name:      'ask'
		arguments: '{}'
	})!
	assert reply.error.code == 0, reply.error.message
	assert reply.result.contains('action=accept')
	assert transport.sent.last().contains('"io.modelcontextprotocol/clientCapabilities":{"elicitation":{}}')
}

fn test_handler_capabilities_keep_what_the_caller_declared() {
	handler := fn (_ string) string {
		return '{}'
	}
	assert handler_capabilities(ClientConfig{}) == '{}'
	assert handler_capabilities(ClientConfig{
		roots_handler:       fn () string {
			return '{"roots":[]}'
		}
		sampling_handler:    handler
		elicitation_handler: handler
	}) == '{"roots":{},"sampling":{},"elicitation":{}}'
	// A declared capability, with its sub-capabilities, is left alone.
	assert handler_capabilities(ClientConfig{
		capabilities:        '{"elicitation":{"url":{}}}'
		elicitation_handler: handler
		sampling_handler:    handler
	}) == '{"elicitation":{"url":{}},"sampling":{}}'
}

fn test_retry_input_is_only_read_on_methods_that_can_ask_for_input() {
	mut server := ask_server()
	caps := '{"elicitation":{}}'
	unknown := call_2026(mut server, 'nope/method', '"inputResponses":7', caps)
	assert unknown.error.code == method_not_found.code
	for method in ['tools/list', 'resources/list', 'server/discover'] {
		listed := call_2026(mut server, method, '"inputResponses":7', caps)
		assert listed.error.code == 0, method
	}
	// The methods that can ask for input still reject a malformed answer.
	call := call_2026(mut server, 'tools/call', '"name":"ask","arguments":{},"inputResponses":7',
		caps)
	assert call.error.code == invalid_params.code
}
