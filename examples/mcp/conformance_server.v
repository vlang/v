// Server for the official MCP conformance suite
// (https://github.com/modelcontextprotocol/conformance). It exposes the
// fixtures of the suite's reference server (`everything-server.ts`), so that
// the suite can check `vlib/mcp` against the 2026-07-28 revision, and against
// 2025-11-25 with `--spec-version 2025-11-25`:
//
//   v run examples/mcp/conformance_server.v -- 127.0.0.1:3000
//   npx @modelcontextprotocol/conformance server --url http://127.0.0.1:3000/mcp
module main

import crypto.hmac
import crypto.sha256
import json2 as json
import mcp
import os
import rand
import time

const test_image_base64 = 'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8DwHwAFBQIAX8jx0gAAAABJRU5ErkJggg=='
const test_audio_base64 = 'UklGRiYAAABXQVZFZm10IBAAAAABAAEAQB8AAAB9AAACABAAZGF0YQIAAAA='
const empty_object_schema = '{"type":"object","properties":{}}'

// json_schema_2020_12 uses keywords beyond `properties` and `required`, which a
// server must hand over unchanged (SEP-1613, SEP-2106).
const json_schema_2020_12 = '{"\$schema":"https://json-schema.org/draft/2020-12/schema","type":"object","\$defs":{"address":{"\$anchor":"addressDef","type":"object","properties":{"street":{"type":"string"},"city":{"type":"string"}}}},"properties":{"name":{"type":"string"},"address":{"\$ref":"#/\$defs/address"},"contactMethod":{"type":"string","enum":["phone","email"]},"phone":{"type":"string"},"email":{"type":"string"}},"allOf":[{"anyOf":[{"required":["phone"]},{"required":["email"]}]}],"if":{"properties":{"contactMethod":{"const":"phone"}},"required":["contactMethod"]},"then":{"required":["phone"]},"else":{"required":["email"]},"additionalProperties":false}'

// custom_headers_schema annotates parameters with `x-mcp-header` (SEP-2243).
const custom_headers_schema = '{"type":"object","properties":{"region":{"type":"string","x-mcp-header":"Region"},"priority":{"type":"integer","x-mcp-header":"Priority"},"query":{"type":"string"}},"required":["region"]}'

fn main() {
	args := os.args[1..].filter(it != '--')
	addr := if args.len > 0 { args[0] } else { '127.0.0.1:3000' }
	mut server := mcp.new_server(
		name:           'v-mcp-conformance-server'
		version:        '1.0.0'
		enable_logging: true
		enable_tasks:   true
	)
	register_tools(mut server)!
	register_resources(mut server)!
	register_prompts(mut server)!
	register_mrtr_fixtures(mut server)!
	register_stateless_diagnostics(mut server)!
	register_session_fixtures(mut server)!
	register_task_fixtures(mut server)!
	println('MCP conformance server on http://${addr}/mcp')
	server.serve_http(addr)!
}

fn content(blocks ...string) string {
	return '[${blocks.join(',')}]'
}

fn register_tools(mut server mcp.Server) ! {
	server.add_tool(mcp.Tool{
		name:         'test_simple_text'
		description:  'Tests simple text content response'
		input_schema: empty_object_schema
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.tool_text_result('This is a simple text response for testing.')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_image_content'
		description:  'Tests image content response'
		input_schema: empty_object_schema
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.ToolResult{
			content: content(mcp.image_content(test_image_base64, 'image/png'))
		}
	})!
	server.add_tool(mcp.Tool{
		name:         'test_audio_content'
		description:  'Tests audio content response'
		input_schema: empty_object_schema
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.ToolResult{
			content: content(mcp.audio_content(test_audio_base64, 'audio/wav'))
		}
	})!
	server.add_tool(mcp.Tool{
		name:         'test_embedded_resource'
		description:  'Tests embedded resource content response'
		input_schema: empty_object_schema
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.ToolResult{
			content: content(mcp.embedded_text_resource('test://embedded-resource', 'text/plain',
				'This is an embedded resource content.'))
		}
	})!
	server.add_tool(mcp.Tool{
		name:         'test_multiple_content_types'
		description:  'Tests response with multiple content types (text, image, resource)'
		input_schema: empty_object_schema
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.ToolResult{
			content: content(mcp.text_content('Multiple content types test:'), mcp.image_content(test_image_base64,
				'image/png'), mcp.embedded_text_resource('test://mixed-content-resource',
				'application/json', '{"test":"data","value":123}'))
		}
	})!
	server.add_tool(mcp.Tool{
		name:         'test_tool_with_progress'
		description:  'Tests tool that reports progress notifications'
		input_schema: empty_object_schema
	}, fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		for step in [0.0, 50.0, 100.0] {
			ctx.notify_progress(step, 100, 'Completed step ${int(step)} of 100')
		}
		token := ctx.progress_token.trim('"')
		return mcp.tool_text_result(if token == '' { '0' } else { token })
	})!
	server.add_tool(mcp.Tool{
		name:         'test_error_handling'
		description:  'Tests error response handling'
		input_schema: empty_object_schema
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.ToolResult{
			content:  content(mcp.text_content('This tool intentionally returns an error for testing'))
			is_error: true
		}
	})!
	server.add_tool(mcp.Tool{
		name:         'json_schema_2020_12_tool'
		description:  'Tool with JSON Schema 2020-12 features for conformance testing (SEP-1613)'
		input_schema: json_schema_2020_12
	}, fn (_ mcp.Context, arguments string) !mcp.ToolResult {
		return mcp.tool_text_result('JSON Schema 2020-12 tool called with: ${arguments}')
	})!
	// Over 2026-07-28 HTTP, `region` and `priority` travel in the
	// `Mcp-Param-Region` and `Mcp-Param-Priority` headers too, which the
	// server checks against the arguments (SEP-2243).
	server.add_tool(mcp.Tool{
		name:         'test_custom_headers'
		description:  'Tool whose parameters are mirrored into Mcp-Param headers'
		input_schema: custom_headers_schema
	}, fn (_ mcp.Context, arguments string) !mcp.ToolResult {
		return mcp.tool_text_result('Custom headers tool called with: ${arguments}')
	})!
}

fn register_resources(mut server mcp.Server) ! {
	server.add_resource(mcp.Resource{
		uri:         'test://static-text'
		name:        'static-text'
		title:       'Static Text Resource'
		description: 'A static text resource for testing'
		mime_type:   'text/plain'
	}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'This is the content of the static text resource.'
				},
			]
		}
	})!
	server.add_resource(mcp.Resource{
		uri:         'test://static-binary'
		name:        'static-binary'
		title:       'Static Binary Resource'
		description: 'A static binary resource (image) for testing'
		mime_type:   'image/png'
	}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'image/png'
					blob:      test_image_base64
				},
			]
		}
	})!
	server.add_resource(mcp.Resource{
		uri:         'test://watched-resource'
		name:        'watched-resource'
		title:       'Watched Resource'
		description: 'A resource that auto-updates every 3 seconds'
		mime_type:   'text/plain'
	}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'text/plain'
					text:      'Watched resource content'
				},
			]
		}
	})!
	server.add_resource_template_handler(mcp.ResourceTemplate{
		uri_template: 'test://template/{id}/data'
		name:         'template'
		title:        'Resource Template'
		description:  'A resource template with parameter substitution'
		mime_type:    'application/json'
	}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
		id := uri.all_after('test://template/').all_before('/data')
		return mcp.ReadResourceResult{
			contents: [
				mcp.ResourceContents{
					uri:       uri
					mime_type: 'application/json'
					text:      '{"id":${json.encode(id)},"templateTest":true,"data":${json.encode('Data for ID: ${id}')}}'
				},
			]
		}
	})!
}

fn user_message(content_json string) mcp.PromptMessage {
	return mcp.PromptMessage{
		role:    'user'
		content: content_json
	}
}

fn register_prompts(mut server mcp.Server) ! {
	server.add_prompt(mcp.Prompt{
		name:        'test_simple_prompt'
		title:       'Simple Test Prompt'
		description: 'A simple prompt without arguments'
	}, fn (_ mcp.Context, _ string) !mcp.GetPromptResult {
		return mcp.GetPromptResult{
			messages: [user_message(mcp.text_content('This is a simple prompt for testing.'))]
		}
	})!
	server.add_prompt(mcp.Prompt{
		name:        'test_prompt_with_arguments'
		title:       'Prompt With Arguments'
		description: 'A prompt with required arguments'
		arguments:   [
			mcp.PromptArgument{
				name:        'arg1'
				description: 'First test argument'
				required:    true
			},
			mcp.PromptArgument{
				name:        'arg2'
				description: 'Second test argument'
				required:    true
			},
		]
	}, fn (_ mcp.Context, arguments string) !mcp.GetPromptResult {
		args := json.decode[map[string]string](arguments) or { map[string]string{} }
		arg1 := args['arg1'] or { '' }
		arg2 := args['arg2'] or { '' }
		return mcp.GetPromptResult{
			messages: [
				user_message(mcp.text_content("Prompt with arguments: arg1='${arg1}', arg2='${arg2}'")),
			]
		}
	})!
	server.add_prompt(mcp.Prompt{
		name:        'test_prompt_with_embedded_resource'
		title:       'Prompt With Embedded Resource'
		description: 'A prompt that includes an embedded resource'
		arguments:   [
			mcp.PromptArgument{
				name:        'resourceUri'
				description: 'URI of the resource to embed'
				required:    true
			},
		]
	}, fn (_ mcp.Context, arguments string) !mcp.GetPromptResult {
		args := json.decode[map[string]string](arguments) or { map[string]string{} }
		uri := args['resourceUri'] or { '' }
		return mcp.GetPromptResult{
			messages: [
				user_message(mcp.embedded_text_resource(uri, 'text/plain', 'Embedded resource content for testing.')),
				user_message(mcp.text_content('Please process the embedded resource above.')),
			]
		}
	})!
	server.add_prompt(mcp.Prompt{
		name:        'test_prompt_with_image'
		title:       'Prompt With Image'
		description: 'A prompt that includes image content'
	}, fn (_ mcp.Context, _ string) !mcp.GetPromptResult {
		return mcp.GetPromptResult{
			messages: [
				user_message(mcp.image_content(test_image_base64, 'image/png')),
				user_message(mcp.text_content('Please analyze the image above.')),
			]
		}
	})!
	for argument in ['arg1', 'arg2'] {
		server.add_completion(mcp.CompletionRef{
			ref_type: 'ref/prompt'
			name:     'test_prompt_with_arguments'
		}, argument, fn (_ mcp.Context, _ string, _ string) !mcp.CompletionResult {
			return mcp.CompletionResult{
				values:   []
				total:    0
				has_more: false
			}
		})!
	}
}

// ---------- 2026-07-28 fixtures: multi round-trip requests (SEP-2322) ----------

const mrtr_state_secret = 'conformance-mrtr-secret-${rand.uuid_v4()}'

fn elicit_request(message string, field string, field_type string) string {
	return '{"method":"elicitation/create","params":{"message":${json.encode(message)},"requestedSchema":{"type":"object","properties":{${json.encode(field)}:{"type":${json.encode(field_type)}}},"required":[${json.encode(field)}]}}}'
}

fn sampling_request(text string, max_tokens int) string {
	return '{"method":"sampling/createMessage","params":{"messages":[{"role":"user","content":{"type":"text","text":${json.encode(text)}}}],"maxTokens":${max_tokens}}}'
}

const roots_request = '{"method":"roots/list","params":{}}'

// input_object decodes one entry of `inputResponses`, or none when the client
// did not answer `key`.
fn input_object(ctx mcp.Context, key string) ?map[string]json.Any {
	raw := ctx.take_input_response(key)?
	return (json.decode[json.Any](raw) or { return none }).as_map()
}

// input_text reads `content.<field>` of an elicitation answer, as the
// reference server does.
fn input_text(ctx mcp.Context, key string, field string) string {
	answer := input_object(ctx, key) or { return 'unknown' }
	value := (answer['content'] or { return 'unknown' }).as_map()[field] or { return 'unknown' }
	return if value is string { value } else { 'unknown' }
}

fn state_object(ctx mcp.Context) map[string]json.Any {
	if ctx.request_state == '' {
		return map[string]json.Any{}
	}
	return (json.decode[json.Any](ctx.request_state) or { return map[string]json.Any{} }).as_map()
}

fn new_state(fields string) string {
	return '{${fields},"nonce":${json.encode(rand.uuid_v4())}}'
}

fn sign_state(payload string) string {
	mac := hmac.new(mrtr_state_secret.bytes(), payload.bytes(), sha256.sum, sha256.block_size).hex()
	return '{"data":${json.encode(payload)},"hmac":"${mac}"}'
}

fn verify_state(raw string) ?map[string]json.Any {
	signed := (json.decode[json.Any](raw) or { return none }).as_map()
	data := (signed['data'] or { return none }).str()
	mac := (signed['hmac'] or { return none }).str()
	expected := hmac.new(mrtr_state_secret.bytes(), data.bytes(), sha256.sum, sha256.block_size).hex()
	if !hmac.equal(mac.bytes(), expected.bytes()) {
		return none
	}
	return (json.decode[json.Any](data) or { return none }).as_map()
}

fn requires(input_requests map[string]string, request_state string) mcp.InputRequired {
	return mcp.InputRequired{
		input_requests: input_requests
		request_state:  request_state
	}
}

fn mrtr_tool(name string, description string) mcp.Tool {
	return mcp.Tool{
		name:         name
		description:  description
		input_schema: empty_object_schema
	}
}

fn register_mrtr_fixtures(mut server mcp.Server) ! {
	server.add_tool(mrtr_tool('test_input_required_result_elicitation', 'MRTR: returns InputRequiredResult with elicitation request'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			if ctx.take_input_response('user_name') != none {
				return mcp.tool_text_result('Hello, ${input_text(ctx, 'user_name', 'name')}!')
			}
			return requires({
				'user_name': elicit_request('What is your name?', 'name', 'string')
			}, '')
		})!
	server.add_tool(mrtr_tool('test_input_required_result_sampling', 'MRTR: returns InputRequiredResult with sampling request'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			if sample := input_object(ctx, 'sample_request') {
				answer_content := (sample['content'] or { json.Any(json.null) }).as_map()
				text := answer_content['text'] or { json.Any('no response') }
				return mcp.tool_text_result('Sampling result: ${if text is string {
					text
				} else {
					'no response'
				}}')
			}
			return requires({
				'sample_request': sampling_request('What is the capital of France?', 100)
			}, '')
		})!
	server.add_tool(mrtr_tool('test_input_required_result_list_roots', 'MRTR: returns InputRequiredResult with roots/list request'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			if roots := input_object(ctx, 'roots_request') {
				count := (roots['roots'] or { json.Any([]json.Any{}) }).as_array().len
				return mcp.tool_text_result('Found ${count} root(s)')
			}
			return requires({
				'roots_request': roots_request
			}, '')
		})!
	server.add_tool(mrtr_tool('test_input_required_result_request_state', 'MRTR: returns InputRequiredResult with requestState'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			if confirm := input_object(ctx, 'confirm') {
				state := state_object(ctx)
				ok := (confirm['content'] or { json.Any(json.null) }).as_map()['ok'] or { json.Any(false) }
				if (state['kind'] or { json.Any('') }).str() == 'request-state' && ok is bool && ok {
					return mcp.tool_text_result('state-ok: requestState validated')
				}
			}
			return requires({
				'confirm': elicit_request('Please confirm', 'ok', 'boolean')
			}, new_state('"kind":"request-state"'))
		})!
	server.add_tool(mrtr_tool('test_input_required_result_multiple_inputs', 'MRTR: returns InputRequiredResult with multiple input requests'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			if (state_object(ctx)['kind'] or { json.Any('') }).str() == 'multiple-inputs' {
				if greeting := input_object(ctx, 'greeting') {
					if roots := input_object(ctx, 'client_roots') {
						if ctx.take_input_response('user_name') != none {
							answer_content := (greeting['content'] or { json.Any(json.null) }).as_map()
							text := answer_content['text'] or { json.Any('Hello there!') }
							count := (roots['roots'] or { json.Any([]json.Any{}) }).as_array().len
							return mcp.tool_text_result('Name: ${input_text(ctx, 'user_name', 'name')}; Greeting: ${if text is string {
								text
							} else {
								'Hello there!'
							}}; Roots: ${count}')
						}
					}
				}
			}
			return requires({
				'user_name':    elicit_request('What is your name?', 'name', 'string')
				'greeting':     sampling_request('Generate a greeting', 50)
				'client_roots': roots_request
			}, new_state('"kind":"multiple-inputs"'))
		})!
	server.add_tool(mrtr_tool('test_input_required_result_multi_round', 'MRTR: multi-round InputRequiredResult workflow'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			state := state_object(ctx)
			round := (state['round'] or { json.Any(0) }).int()
			if round == 1 && ctx.take_input_response('step1') != none {
				name := input_text(ctx, 'step1', 'name')
				return requires({
					'step2': elicit_request('Step 2: What is your favorite color?', 'color', 'string')
				}, new_state('"round":2,"name":${json.encode(name)}'))
			}
			if round == 2 && ctx.take_input_response('step2') != none {
				name := (state['name'] or { json.Any('friend') }).str()
				return mcp.tool_text_result('Multi-round complete for ${name} who likes ${input_text(ctx, 'step2', 'color')}')
			}
			return requires({
				'step1': elicit_request('Step 1: What is your name?', 'name', 'string')
			}, new_state('"round":1'))
		})!
	server.add_tool(mrtr_tool('test_input_required_result_tampered_state', 'MRTR: HMAC-signed requestState integrity test'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			if ctx.request_state != '' {
				verified := verify_state(ctx.request_state) or {
					return mcp.ResponseError{
						code:    mcp.invalid_params.code
						message: 'requestState integrity check failed'
					}.err()
				}
				if (verified['kind'] or { json.Any('') }).str() == 'tamper-test'
					&& ctx.take_input_response('confirm') != none {
					return mcp.tool_text_result('integrity-ok: state verified')
				}
			}
			return requires({
				'confirm': elicit_request('Please confirm', 'ok', 'boolean')
			}, sign_state(new_state('"kind":"tamper-test"')))
		})!
	server.add_tool(mrtr_tool('test_input_required_result_capabilities', 'MRTR: respects client capabilities in inputRequests'),
		fn (ctx mcp.Context, _ string) !mcp.ToolResult {
			caps := (json.decode[json.Any](ctx.client_capabilities) or { json.Any(json.null) }).as_map()
			mut input_requests := map[string]string{}
			if 'elicitation' in caps {
				input_requests['elicit_input'] = elicit_request('Elicitation input', 'value',
					'string')
			}
			if 'sampling' in caps {
				input_requests['sample_input'] = sampling_request('Sample request', 50)
			}
			if ctx.input_responses.len > 0 {
				return mcp.tool_text_result('capabilities-ok: received ${ctx.input_responses.keys().join(',')}')
			}
			if input_requests.len == 0 {
				return mcp.tool_text_result('No supported capabilities declared')
			}
			return requires(input_requests, sign_state(new_state('"kind":"capabilities-test"')))
		})!
	server.add_prompt(mcp.Prompt{
		name:        'test_input_required_result_prompt'
		description: 'MRTR: prompt that requires elicitation input'
	}, fn (ctx mcp.Context, _ string) !mcp.GetPromptResult {
		if ctx.take_input_response('user_context') != none {
			return mcp.GetPromptResult{
				messages: [
					user_message(mcp.text_content('Prompt with context: ${input_text(ctx, 'user_context', 'context')}')),
				]
			}
		}
		return requires({
			'user_context': elicit_request('What context should the prompt use?', 'context',
				'string')
		}, '')
	})!
}

// ---------- 2026-07-28 fixtures: stateless diagnostics (SEP-2575) ----------

fn register_stateless_diagnostics(mut server mcp.Server) ! {
	srv := &server
	server.add_tool(mcp.Tool{
		name:         'test_missing_capability'
		description:  'Test tool requiring sampling'
		input_schema: empty_object_schema
	}, fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		caps := (json.decode[json.Any](ctx.client_capabilities) or { json.Any(json.null) }).as_map()
		if 'sampling' !in caps {
			return mcp.ResponseError{
				code:    mcp.missing_required_client_capability.code
				message: 'MissingRequiredClientCapabilityError'
				data:    '{"requiredCapabilities":{"sampling":{}}}'
			}.err()
		}
		return mcp.tool_text_result('Success')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_streaming_elicitation'
		description:  'Diagnostic tool validating response progress streams'
		input_schema: empty_object_schema
	}, fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		ctx.notify_progress(50, 100, 'Halfway')
		return mcp.tool_text_result('Streaming complete')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_logging_tool'
		description:  'Diagnostic logging validator tool'
		input_schema: empty_object_schema
	}, fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		ctx.log(.info, '', '"Diagnostic trace logging activated"')
		return mcp.tool_text_result('Logging evaluated')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_trigger_tool_change'
		description:  'Triggers notifications/tools/list_changed'
		input_schema: empty_object_schema
	}, fn [srv] (_ mcp.Context, _ string) !mcp.ToolResult {
		mut s := unsafe { srv }
		s.notify_tools_list_changed()
		return mcp.tool_text_result('Mutation triggered')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_trigger_prompt_change'
		description:  'Triggers notifications/prompts/list_changed'
		input_schema: empty_object_schema
	}, fn [srv] (_ mcp.Context, _ string) !mcp.ToolResult {
		mut s := unsafe { srv }
		s.notify_prompts_list_changed()
		return mcp.tool_text_result('Mutation triggered')
	})!
}

// ---------- 2025-11-25 fixtures: server-initiated requests and logs ----------

// The suite calls these tools only on a 2025-11-25 session, where a tool sends
// the client requests and log notifications while it runs. 2026-07-28 removed
// both: there, `require_sampling` and `require_elicit` return an
// InputRequiredResult instead (see register_mrtr_fixtures).

const server_request_timeout = 10 * time.second

// sep1034_properties has a default value for every primitive type (SEP-1034).
const sep1034_properties = '{"name":{"type":"string","description":"User name","default":"John Doe"},"age":{"type":"integer","description":"User age","default":30},"score":{"type":"number","description":"User score","default":95.5},"status":{"type":"string","description":"User status","enum":["active","inactive","pending"],"default":"active"},"verified":{"type":"boolean","description":"Verification status","default":true}}'

// sep1330_properties has every enum variant of SEP-1330.
const sep1330_properties = '{"untitledSingle":{"type":"string","description":"Select one option","enum":["option1","option2","option3"]},"titledSingle":{"type":"string","description":"Select one option with titles","oneOf":[{"const":"value1","title":"First Option"},{"const":"value2","title":"Second Option"},{"const":"value3","title":"Third Option"}]},"legacyEnum":{"type":"string","description":"Select one option (legacy)","enum":["opt1","opt2","opt3"],"enumNames":["Option One","Option Two","Option Three"]},"untitledMulti":{"type":"array","description":"Select multiple options","minItems":1,"maxItems":3,"items":{"type":"string","enum":["option1","option2","option3"]}},"titledMulti":{"type":"array","description":"Select multiple options with titles","minItems":1,"maxItems":3,"items":{"anyOf":[{"const":"value1","title":"First Choice"},{"const":"value2","title":"Second Choice"},{"const":"value3","title":"Third Choice"}]}}}'

// string_argument reads a string argument of a tool call.
fn string_argument(arguments string, name string) string {
	args := (json.decode[json.Any](arguments) or { json.Any(json.null) }).as_map()
	value := args[name] or { return '' }
	return if value is string { value } else { '' }
}

fn string_argument_schema(name string, description string) string {
	return '{"type":"object","properties":{${json.encode(name)}:{"type":"string","description":${json.encode(description)}}},"required":[${json.encode(name)}]}'
}

// elicitation_tool asks the client to fill `properties` and reports its answer.
fn elicitation_tool(srv &mcp.Server, ctx mcp.Context, message string, properties string, required []string, prefix string) !mcp.ToolResult {
	mut s := unsafe { srv }
	result := s.elicit(ctx.session_id, mcp.ElicitParams{
		message:          message
		requested_schema: mcp.ElicitSchema{
			properties: properties
			required:   required
		}
	}, server_request_timeout)!
	answer := if result.content == '' { '{}' } else { result.content }
	return mcp.tool_text_result('${prefix}: action=${result.action}, content=${answer}')
}

fn register_session_fixtures(mut server mcp.Server) ! {
	srv := &server
	server.add_tool(mcp.Tool{
		name:         'test_tool_with_logging'
		description:  'Tests tool that emits log messages during execution'
		input_schema: empty_object_schema
	}, fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		ctx.log(.info, '', '"Tool execution started"')
		time.sleep(50 * time.millisecond)
		ctx.log(.info, '', '"Tool processing data"')
		time.sleep(50 * time.millisecond)
		ctx.log(.info, '', '"Tool execution completed"')
		return mcp.tool_text_result('Tool with logging executed successfully')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_sampling'
		description:  'Tests server-initiated sampling (LLM completion request)'
		input_schema: string_argument_schema('prompt', 'The prompt to send to the LLM')
	}, fn [srv] (ctx mcp.Context, arguments string) !mcp.ToolResult {
		mut s := unsafe { srv }
		result := s.sample(ctx.session_id, mcp.CreateMessageParams{
			messages:   [
				mcp.SamplingMessage{
					role:    'user'
					content: mcp.text_content(string_argument(arguments, 'prompt'))
				},
			]
			max_tokens: 100
		}, server_request_timeout)!
		reply := (json.decode[json.Any](result.content) or { json.Any(json.null) }).as_map()
		text := reply['text'] or { json.Any('No response') }
		return mcp.tool_text_result('LLM response: ${text.str()}')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_elicitation'
		description:  'Tests server-initiated elicitation (user input request)'
		input_schema: string_argument_schema('message', 'The message to show the user')
	}, fn [srv] (ctx mcp.Context, arguments string) !mcp.ToolResult {
		return elicitation_tool(srv, ctx, string_argument(arguments, 'message'), '{"username":{"type":"string","description":"User\'s response"},"email":{"type":"string","description":"User\'s email address"}}',
			['username', 'email'], 'User response')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_elicitation_sep1034_defaults'
		description:  'Tests elicitation with default values per SEP-1034'
		input_schema: empty_object_schema
	}, fn [srv] (ctx mcp.Context, _ string) !mcp.ToolResult {
		return elicitation_tool(srv, ctx, 'Please review and update the form fields with defaults',
			sep1034_properties, [], 'Elicitation completed')
	})!
	server.add_tool(mcp.Tool{
		name:         'test_elicitation_sep1330_enums'
		description:  'Tests elicitation with enum schema improvements per SEP-1330'
		input_schema: empty_object_schema
	}, fn [srv] (ctx mcp.Context, _ string) !mcp.ToolResult {
		return elicitation_tool(srv, ctx, 'Please select options from the enum fields',
			sep1330_properties, [], 'Elicitation completed')
	})!
}

fn task_tool(name string, description string, support string, input_schema string) mcp.Tool {
	return mcp.Tool{
		name:         name
		description:  description
		input_schema: input_schema
		execution:    mcp.ToolExecution{
			task_support: support
		}
	}
}

// number_argument reads a numeric argument, or 0 when it is missing.
fn number_argument(arguments string, name string) f64 {
	args := (json.decode[json.Any](arguments) or { json.Any(json.null) }).as_map()
	value := args[name] or { return 0 }
	return value.f64()
}

// sleep_unless_cancelled waits `duration`, or less when the task is cancelled.
fn sleep_unless_cancelled(ctx mcp.Context, duration time.Duration) {
	deadline := time.now().add(duration)
	for time.now() < deadline && !ctx.is_cancelled() {
		time.sleep(20 * time.millisecond)
	}
}

// register_task_fixtures exposes the tools of the `tasks-*` scenarios, which
// check the Tasks extension (SEP-2663).
fn register_task_fixtures(mut server mcp.Server) ! {
	server.add_tool(mcp.Tool{
		name:         'greet'
		description:  'Tasks: a tool that never runs as a task'
		input_schema: string_argument_schema('name', 'Who to greet')
	}, fn (_ mcp.Context, arguments string) !mcp.ToolResult {
		return mcp.tool_text_result('Hello, ${string_argument(arguments, 'name')}!')
	})!
	server.add_tool(task_tool('slow_compute', 'Tasks: sleeps `seconds` inside a task', 'optional',
		'{"type":"object","properties":{"seconds":{"type":"number"},"label":{"type":"string"}}}'),
		fn (ctx mcp.Context, arguments string) !mcp.ToolResult {
			seconds := number_argument(arguments, 'seconds')
			label := string_argument(arguments, 'label')
			if seconds <= 0 {
				// Instant work needs no task.
				return mcp.tool_text_result('Computed ${label} at once')
			}
			if ctx.can_run_as_task() {
				return ctx.run_as_task()
			}
			sleep_unless_cancelled(ctx, time.Duration(seconds * f64(time.second)))
			return mcp.tool_text_result('Computed ${label} in ${seconds}s')
		})!
	server.add_tool(task_tool('failing_job', 'Tasks: a task that ends with a tool error', 'required',
		empty_object_schema), fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		sleep_unless_cancelled(ctx, 200 * time.millisecond)
		return mcp.ToolResult{
			content:  content(mcp.text_content('The job failed'))
			is_error: true
		}
	})!
	server.add_tool(task_tool('protocol_error_job', 'Tasks: a task that fails with a JSON-RPC error',
		'optional', empty_object_schema), fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		return mcp.ResponseError{
			code:    mcp.internal_error.code
			message: 'The job crashed'
		}
	})!
	server.add_tool(task_tool('confirm_delete', 'Tasks: a task that asks for a confirmation',
		'optional', string_argument_schema('filename', 'The file to delete')), fn (ctx mcp.Context, arguments string) !mcp.ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		filename := string_argument(arguments, 'filename')
		answer := ctx.take_elicit_result('confirm') or {
			return requires({
				'confirm': elicit_request('Delete ${filename}?', 'confirm', 'boolean')
			}, '')
		}
		verb := if answer.action == 'accept' { 'Deleted' } else { 'Kept' }
		return mcp.tool_text_result('${verb} ${filename}')
	})!
	server.add_tool(task_tool('multi_input', 'Tasks: a task that asks for two inputs at once',
		'optional', empty_object_schema), fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		if ctx.take_elicit_result('first') == none || ctx.take_elicit_result('second') == none {
			return requires({
				'first':  elicit_request('First input', 'name', 'string')
				'second': elicit_request('Second input', 'name', 'string')
			}, '')
		}
		return mcp.tool_text_result('Got ${input_text(ctx, 'first', 'name')} and ${input_text(ctx, 'second', 'name')}')
	})!
	server.add_tool(task_tool('test_tool_with_task', 'Tasks: asks for a name through MRTR, then runs as a task',
		'required', empty_object_schema), fn (ctx mcp.Context, _ string) !mcp.ToolResult {
		if ctx.take_elicit_result('user_name') == none {
			return requires({
				'user_name': elicit_request('What is your name?', 'name', 'string')
			}, '')
		}
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		return mcp.tool_text_result('Hello, ${input_text(ctx, 'user_name', 'name')}!')
	})!
}
