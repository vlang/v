module mcp

import json2 as json
import net.http
import os
import time

const tasks_caps = '{"elicitation":{},"extensions":{"${tasks_extension}":{}}}'

// tasks_stdio_probe makes the test binary serve `new_tasks_server` on stdio.
const tasks_stdio_probe = '--vtest-mcp-tasks-stdio'

fn testsuite_begin() {
	if os.args.len == 2 && os.args[1] == tasks_stdio_probe {
		mut server := new_tasks_server()
		server.serve_stdio() or { panic(err) }
		exit(0)
	}
}

// task_line is a 2026-07-28 request whose `_meta` declares `caps`.
fn task_line(id int, method string, params string, caps string) string {
	meta := '"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":${caps}}'
	sep := if params == '' { '' } else { ',' }
	return '{"jsonrpc":"2.0","id":${id},"method":"${method}","params":{${params}${sep}${meta}}}'
}

fn task_call(mut server Server, method string, params string, caps string) !Response {
	dispatch := server.dispatch_message(task_line(1, method, params, caps), stdio_session_id,
		.stdio)!
	return decode_response(dispatch.response)!
}

fn task_result(mut server Server, method string, params string) !map[string]json.Any {
	response := task_call(mut server, method, params, tasks_caps)!
	assert response.error.code == 0, response.error.message
	return json.decode[json.Any](response.result)!.as_map()
}

fn call_tool_params(name string) string {
	return '"name":"${name}","arguments":{}'
}

fn task_id_params(id string) string {
	return '"taskId":"${id}"'
}

// wait_for_task polls `tasks/get` until the task reaches `status` or ends.
fn wait_for_task(mut server Server, id string, status string) !map[string]json.Any {
	deadline := time.now().add(5 * time.second)
	for {
		task := task_result(mut server, 'tasks/get', task_id_params(id))!
		current := (task['status'] or { json.Any('') }).str()
		if current == status || current in ['completed', 'failed', 'cancelled'] {
			return task
		}
		if time.now() > deadline {
			return error('task ${id} stayed ${current}')
		}
		time.sleep(5 * time.millisecond)
	}
	return error('unreachable')
}

fn new_tasks_server() &Server {
	mut server_value := new_server(
		name:                  'tasks'
		version:               '1.0.0'
		enable_tasks:          true
		task_poll_interval_ms: 10
	)
	mut server := &server_value
	server.add_tool(Tool{
		name:      'slow'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		if ctx.task_id == '' {
			return tool_text_result('inline')
		}
		ctx.set_task_message('halfway')
		time.sleep(5 * time.millisecond)
		return tool_text_result('done in ${ctx.task_id}')
	}) or { panic(err) }
	server.add_tool(Tool{
		name:      'forever'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		for !ctx.is_cancelled() {
			time.sleep(2 * time.millisecond)
		}
		return tool_text_result('too late')
	}) or { panic(err) }
	server.add_tool(Tool{
		name:      'required'
		execution: ToolExecution{
			task_support: 'required'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return RunAsTask{
				status_message:   'queued'
				ttl_ms:           1234
				poll_interval_ms: 7
			}
		}
		return error('the tool failed')
	}) or { panic(err) }
	server.add_tool(Tool{
		name:      'broken'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		return ResponseError{
			code:    internal_error.code
			message: 'the backend is down'
		}
	}) or { panic(err) }
	server.add_tool(Tool{
		name:      'ask_two'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		first := ctx.take_elicit_result('first') or { ElicitResult{} }
		second := ctx.take_elicit_result('second') or { ElicitResult{} }
		if first.action == '' || second.action == '' {
			return InputRequired{
				input_requests: {
					'first':  '{"method":"elicitation/create","params":{"message":"1","requestedSchema":{"type":"object","properties":{}}}}'
					'second': '{"method":"elicitation/create","params":{"message":"2","requestedSchema":{"type":"object","properties":{}}}}'
				}
			}
		}
		return tool_text_result('${first.content} ${second.content}')
	}) or { panic(err) }
	server.add_tool(Tool{
		name:      'mrtr_then_task'
		execution: ToolExecution{
			task_support: 'required'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		answer := ctx.take_elicit_result('who') or {
			return ctx.require_elicit('who', ElicitParams{
				message:          'Who?'
				requested_schema: ElicitSchema{
					properties: '{"name":{"type":"string"}}'
				}
			})
		}
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		return tool_text_result('hello ${answer.content} from ${ctx.task_id != ''}')
	}) or { panic(err) }
	return server
}

fn test_tasks_extension_is_advertised_only_when_enabled_on_2026() {
	mut server := new_tasks_server()
	discovered := task_result(mut server, 'server/discover', '')!
	caps := json.encode(discovered['capabilities'] or { json.Any('') })
	assert caps.contains('"extensions":{"${tasks_extension}":{}}')
	assert !caps.contains('"tasks"')

	mut plain := new_server(name: 'plain', version: '1')
	plain.add_tool(Tool{ name: 't' }, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	})!
	plain_caps := json.encode(task_result(mut plain, 'server/discover', '')!['capabilities'] or {
		json.Any('')
	})
	assert !plain_caps.contains(tasks_extension)
	assert !server.capabilities_json(protocol_version_2025_11_25).contains(tasks_extension)
}

fn test_add_tool_rejects_an_unknown_task_support() {
	mut server := new_server(name: 's', version: '1')
	server.add_tool(Tool{
		name:      'bad'
		execution: ToolExecution{
			task_support: 'sometimes'
		}
	}, fn (_ Context, _ string) !ToolResult {
		return tool_text_result('ok')
	}) or {
		assert err.msg().contains('task_support')
		return
	}
	assert false, 'an unknown task_support was accepted'
}

fn test_a_tool_runs_as_a_task_and_completes() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('slow'))!
	assert created['resultType']!.str() == 'task'
	assert 'task' !in created
	assert 'result' !in created
	assert 'requestState' !in created
	id := created['taskId']!.str()
	assert id.len >= 32
	assert created['status']!.str() == 'working'
	assert created['ttlMs']!.int() == default_task_ttl_ms
	assert created['pollIntervalMs']!.int() == 10
	assert created['createdAt']!.str().contains('T')
	assert created['lastUpdatedAt']!.str().contains('T')
	// The task exists as soon as the CreateTaskResult is out.
	got := task_result(mut server, 'tasks/get', task_id_params(id))!
	assert got['taskId']!.str() == id
	assert got['resultType']!.str() == 'complete'

	done := wait_for_task(mut server, id, 'completed')!
	assert done['status']!.str() == 'completed'
	assert done['statusMessage']!.str() == 'halfway'
	result := done['result']!.as_map()
	assert result['resultType']!.str() == 'complete'
	assert result['isError']!.bool() == false
	assert json.encode(result['content']!).contains('done in ${id}')
	assert 'error' !in done
	assert !json.encode(done).contains('related-task')
	// The task outlives its completion.
	again := task_result(mut server, 'tasks/get', task_id_params(id))!
	assert again['status']!.str() == 'completed'
}

fn test_a_client_without_the_extension_gets_no_task() {
	mut server := new_tasks_server()
	sync := task_call(mut server, 'tools/call', call_tool_params('slow'), '{}')!
	assert sync.error.code == 0
	assert result_type_of(sync.result) == 'complete'
	assert sync.result.contains('inline')

	required := task_call(mut server, 'tools/call', call_tool_params('required'), '{}')!
	assert required.error.code == missing_required_client_capability.code
	assert required.error.data == '{"requiredCapabilities":{"extensions":{"${tasks_extension}":{}}}}'

	for method in ['tasks/get', 'tasks/update', 'tasks/cancel'] {
		gated := task_call(mut server, method, '"taskId":"x","inputResponses":{}', '{}')!
		assert gated.error.code == missing_required_client_capability.code, method
	}
}

fn test_task_methods_are_unknown_without_tasks_or_on_2025() {
	mut server := new_tasks_server()
	for method in ['tasks/result', 'tasks/list'] {
		removed := task_call(mut server, method, '"taskId":"x"', tasks_caps)!
		assert removed.error.code == method_not_found.code, method
	}
	mut plain := new_server(name: 'plain', version: '1')
	off := task_call(mut plain, 'tasks/get', '"taskId":"x"', tasks_caps)!
	assert off.error.code == method_not_found.code

	// A 2025-11-25 session has no tasks: the tool answers at once.
	server.dispatch_message(Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     tasks_caps
			client_info:      Implementation{
				name:    'legacy'
				version: '0'
			}
		})
	}.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!
	legacy := server.dispatch_message(new_request(2, 'tools/call', ToolCallParams{
		name:      'slow'
		arguments: '{}'
	}).encode(), stdio_session_id, .stdio)!
	assert legacy.response.contains('inline')
	assert !legacy.response.contains('resultType')
	legacy_get := server.dispatch_message(Request{
		id:     encode_id(3)
		method: 'tasks/get'
		params: '{"taskId":"x"}'
	}.encode(), stdio_session_id, .stdio)!
	assert decode_response(legacy_get.response)!.error.code == method_not_found.code
}

fn test_task_methods_reject_unknown_and_malformed_task_ids() {
	mut server := new_tasks_server()
	for method in ['tasks/get', 'tasks/update', 'tasks/cancel'] {
		unknown := task_call(mut server, method, '"taskId":"nope","inputResponses":{}',
			tasks_caps)!
		assert unknown.error.code == invalid_params.code, method
		assert unknown.error.message.contains('Task not found')
		missing := task_call(mut server, method, '', tasks_caps)!
		assert missing.error.code == invalid_params.code, method
		typed := task_call(mut server, method, '"taskId":7', tasks_caps)!
		assert typed.error.code == invalid_params.code, method
	}
	created := task_result(mut server, 'tools/call', call_tool_params('forever'))!
	id := created['taskId']!.str()
	no_answers := task_call(mut server, 'tasks/update', task_id_params(id), tasks_caps)!
	assert no_answers.error.code == invalid_params.code
	task_result(mut server, 'tasks/cancel', task_id_params(id))!
}

fn test_tool_errors_complete_and_protocol_errors_fail() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('required'))!
	assert created['statusMessage']!.str() == 'queued'
	assert created['ttlMs']!.int() == 1234
	assert created['pollIntervalMs']!.int() == 7
	tool_error := wait_for_task(mut server, created['taskId']!.str(), 'completed')!
	assert tool_error['status']!.str() == 'completed'
	assert tool_error['result']!.as_map()['isError']!.bool()

	broken := task_result(mut server, 'tools/call', call_tool_params('broken'))!
	failed := wait_for_task(mut server, broken['taskId']!.str(), 'failed')!
	assert failed['status']!.str() == 'failed'
	assert 'result' !in failed
	failure := failed['error']!.as_map()
	assert failure['code']!.int() == internal_error.code
	assert failure['message']!.str() == 'the backend is down'
	assert failed['statusMessage']!.str() == 'the backend is down'
}

fn test_cancel_settles_a_working_task_and_is_idempotent() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('forever'))!
	id := created['taskId']!.str()
	ack := task_result(mut server, 'tasks/cancel', task_id_params(id))!
	assert ack['resultType']!.str() == 'complete'
	for field in ['taskId', 'status', 'result', 'error', 'inputRequests'] {
		assert field !in ack
	}
	cancelled := task_result(mut server, 'tasks/get', task_id_params(id))!
	assert cancelled['status']!.str() == 'cancelled'
	// The handler stops and its late result is dropped.
	time.sleep(20 * time.millisecond)
	assert task_result(mut server, 'tasks/get', task_id_params(id))!['status']!.str() == 'cancelled'
	again := task_result(mut server, 'tasks/cancel', task_id_params(id))!
	assert again['resultType']!.str() == 'complete'
}

fn test_a_task_asks_for_input_and_resumes_after_every_answer() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	parked := wait_for_task(mut server, id, 'input_required')!
	assert parked['status']!.str() == 'input_required'
	requests := parked['inputRequests']!.as_map()
	assert requests.keys().len == 2
	assert requests['first']!.as_map()['method']!.str() == 'elicitation/create'

	// An unknown key is ignored, a partial answer keeps the other request.
	ack := task_result(mut server, 'tasks/update',
		'${task_id_params(id)},"inputResponses":{"unknown":{"ignored":true},"first":{"action":"accept","content":{"v":1}}}')!
	assert ack['resultType']!.str() == 'complete'
	assert 'status' !in ack
	partial := task_result(mut server, 'tasks/get', task_id_params(id))!
	assert partial['status']!.str() == 'input_required'
	assert partial['inputRequests']!.as_map().keys() == ['second']

	bad := task_call(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"second":{"nope":1}}',
		tasks_caps)!
	assert bad.error.code == invalid_params.code
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"second":{"action":"accept","content":{"v":2}}}')!
	done := wait_for_task(mut server, id, 'completed')!
	assert done['status']!.str() == 'completed'
	assert json.encode(done['result']!).contains('{\\"v\\":1} {\\"v\\":2}')
}

fn test_a_task_that_asks_again_for_an_answered_key_fails() {
	mut server := new_tasks_server()
	server.add_tool(Tool{
		name:      'nagging'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		return ctx.require_roots('roots')
	})!
	created := task_result(mut server, 'tools/call', call_tool_params('nagging'))!
	id := created['taskId']!.str()
	// The client declared no `roots` capability.
	failed := wait_for_task(mut server, id, 'input_required')!
	assert failed['status']!.str() == 'failed'
	assert failed['error']!.as_map()['code']!.int() == missing_required_client_capability.code

	caps := '{"roots":{},"extensions":{"${tasks_extension}":{}}}'
	response := task_call(mut server, 'tools/call', call_tool_params('nagging'), caps)!
	nag_id := json.decode[json.Any](response.result)!.as_map()['taskId']!.str()
	deadline := time.now().add(5 * time.second)
	for time.now() < deadline {
		get := task_call(mut server, 'tasks/get', task_id_params(nag_id), caps)!
		if get.result.contains('"input_required"') {
			break
		}
		time.sleep(5 * time.millisecond)
	}
	task_call(mut server, 'tasks/update', '${task_id_params(nag_id)},"inputResponses":{"roots":{"roots":[]}}',
		caps)!
	for time.now() < deadline {
		get := task_call(mut server, 'tasks/get', task_id_params(nag_id), caps)!
		if get.result.contains('"failed"') {
			assert get.result.contains('already answered')
			return
		}
		time.sleep(5 * time.millisecond)
	}
	assert false, 'the task did not fail'
}

fn test_mrtr_input_is_gathered_before_the_task_is_created() {
	mut server := new_tasks_server()
	first := task_result(mut server, 'tools/call', call_tool_params('mrtr_then_task'))!
	assert first['resultType']!.str() == 'input_required'
	assert 'taskId' !in first
	retry := task_result(mut server, 'tools/call',
		'${call_tool_params('mrtr_then_task')},"inputResponses":{"who":{"action":"accept","content":{"name":"Alice"}}}')!
	assert retry['resultType']!.str() == 'task'
	assert 'requestState' !in retry
	assert 'inputRequests' !in retry
	done := wait_for_task(mut server, retry['taskId']!.str(), 'completed')!
	text := json.encode(done['result']!)
	assert text.contains('Alice')
	assert text.contains('from true')
}

fn test_an_expired_task_is_forgotten() {
	mut server_value := new_server(name: 'ttl', version: '1', enable_tasks: true, task_ttl_ms: 30)
	mut server := &server_value
	server.add_tool(Tool{
		name:      'quick'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		return tool_text_result('ok')
	})!
	created := task_result(mut server, 'tools/call', call_tool_params('quick'))!
	assert created['ttlMs']!.int() == 30
	id := created['taskId']!.str()
	task_result(mut server, 'tasks/get', task_id_params(id))!
	time.sleep(60 * time.millisecond)
	expired := task_call(mut server, 'tasks/get', task_id_params(id), tasks_caps)!
	assert expired.error.code == invalid_params.code

	mut forever_value := new_server(name: 'ttl', version: '1', enable_tasks: true, task_ttl_ms: 0)
	mut forever := &forever_value
	forever.add_tool(Tool{
		name:      'quick'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		return ctx.run_as_task()
	})!
	unlimited := task_call(mut forever, 'tools/call', call_tool_params('quick'), tasks_caps)!
	assert unlimited.result.contains('"ttlMs":null')
}

fn test_run_as_task_is_an_internal_error_when_the_request_cannot_get_one() {
	mut server := new_server(name: 's', version: '1', enable_tasks: true)
	server.add_tool(Tool{ name: 'eager' }, fn (ctx Context, _ string) !ToolResult {
		return ctx.run_as_task()
	})!
	response := task_call(mut server, 'tools/call', call_tool_params('eager'), tasks_caps)!
	assert response.error.code == internal_error.code
}

fn test_task_requests_check_the_mcp_name_header() {
	envelope := decode_envelope(task_line(1, 'tasks/get', '"taskId":"abc"', tasks_caps))!
	mut matching := http.Request{
		header: build_task_header('tasks/get', 'abc')
	}
	assert validate_stateless_headers(matching, envelope) == none
	mut wrong := http.Request{
		header: build_task_header('tasks/get', 'other')
	}
	assert validate_stateless_headers(wrong, envelope)?.code == header_mismatch.code
	mut missing := http.Request{
		header: build_task_header('tasks/get', '')
	}
	assert validate_stateless_headers(missing, envelope)?.code == header_mismatch.code
	assert request_target(envelope) == 'abc'
}

fn build_task_header(method string, name string) http.Header {
	mut header := http.new_header()
	header.set_custom(mcp_method_header, method) or {}
	if name != '' {
		header.set_custom(mcp_name_header, name) or {}
	}
	return header
}

fn test_removed_task_methods_ignore_the_mcp_name_header() {
	for method in ['tasks/result', 'tasks/list'] {
		envelope := decode_envelope(task_line(1, method, '"taskId":"abc"', tasks_caps))!
		named := http.Request{
			header: build_task_header(method, 'abc')
		}
		// The dispatch answers -32601, not a header mismatch.
		assert validate_stateless_headers(named, envelope) == none, method
	}
	envelope := decode_envelope(task_line(1, 'tools/list', '', tasks_caps))!
	stray := http.Request{
		header: build_task_header('tools/list', 'abc')
	}
	assert validate_stateless_headers(stray, envelope)?.code == header_mismatch.code
}

fn test_tools_list_sends_no_execution_on_2026() {
	mut server := new_tasks_server()
	listed := task_result(mut server, 'tools/list', '')!
	encoded := json.encode(listed['tools']!)
	assert encoded.contains('"name":"slow"')
	assert !encoded.contains('execution')
	assert !encoded.contains('taskSupport')
}

fn test_a_task_keeps_the_request_state_of_its_last_round() {
	mut server := new_tasks_server()
	ask := '{"method":"elicitation/create","params":{"message":"?","requestedSchema":{"type":"object","properties":{}}}}'
	server.add_tool(Tool{
		name:      'stateful'
		execution: ToolExecution{
			task_support: 'required'
		}
	}, fn [ask] (ctx Context, _ string) !ToolResult {
		ctx.take_elicit_result('who') or {
			return InputRequired{
				input_requests: {
					'who': ask
				}
				request_state:  'before-task'
			}
		}
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		ctx.take_elicit_result('more') or {
			return InputRequired{
				input_requests: {
					'more': ask
				}
				request_state:  '${ctx.request_state}+in-task'
			}
		}
		return tool_text_result('state=${ctx.request_state}')
	})!
	first := task_result(mut server, 'tools/call', call_tool_params('stateful'))!
	assert first['requestState']!.str() == 'before-task'
	created := task_result(mut server, 'tools/call',
		'${call_tool_params('stateful')},"requestState":"before-task","inputResponses":{"who":{"action":"accept"}}')!
	id := created['taskId']!.str()
	parked := wait_for_task(mut server, id, 'input_required')!
	assert parked['status']!.str() == 'input_required'
	assert 'requestState' !in parked
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"more":{"action":"accept"}}')!
	done := wait_for_task(mut server, id, 'completed')!
	assert json.encode(done['result']!).contains('state=before-task+in-task')
}

fn test_an_update_that_answers_no_outstanding_key_changes_nothing() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	parked := wait_for_task(mut server, id, 'input_required')!
	time.sleep(5 * time.millisecond)
	for answers in ['{}', '{"zzz":5}', '{"unknown":{"action":"accept"}}'] {
		task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":${answers}')!
		again := task_result(mut server, 'tasks/get', task_id_params(id))!
		assert again['lastUpdatedAt']!.str() == parked['lastUpdatedAt']!.str(), answers
		assert again['inputRequests']!.as_map().keys().len == 2
	}
	// An answer already consumed is not outstanding any more.
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"first":{"action":"accept"}}')!
	partial := task_result(mut server, 'tasks/get', task_id_params(id))!
	time.sleep(5 * time.millisecond)
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"first":{"action":"decline"}}')!
	assert task_result(mut server, 'tasks/get', task_id_params(id))!['lastUpdatedAt']!.str() == partial['lastUpdatedAt']!.str()
}

fn test_a_rejected_update_leaves_the_task_untouched() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	parked := wait_for_task(mut server, id, 'input_required')!
	time.sleep(5 * time.millisecond)
	rejected := task_call(mut server, 'tasks/update',
		'${task_id_params(id)},"inputResponses":{"first":{"action":"accept"},"second":42}',
		tasks_caps)!
	assert rejected.error.code == -32602
	again := task_result(mut server, 'tasks/get', task_id_params(id))!
	assert again['lastUpdatedAt']!.str() == parked['lastUpdatedAt']!.str()
	assert again['inputRequests']!.as_map().keys().len == 2
	// The answer to `first` was not kept: answering `second` alone leaves
	// `first` outstanding.
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"second":{"action":"accept"}}')!
	partial := task_result(mut server, 'tasks/get', task_id_params(id))!
	assert partial['status']!.str() == 'input_required'
	assert partial['inputRequests']!.as_map().keys() == ['first']
}

fn test_an_answer_of_the_wrong_kind_is_rejected_and_changes_nothing() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	parked := wait_for_task(mut server, id, 'input_required')!
	time.sleep(5 * time.millisecond)
	// `first` asks for an elicitation: a ListRootsResult or a
	// CreateMessageResult does not answer it.
	for answer in ['{"roots":[]}',
		'{"role":"assistant","model":"m","content":{"type":"text","text":"hi"}}'] {
		rejected := task_call(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"first":${answer},"second":{"action":"accept"}}',
			tasks_caps)!
		assert rejected.error.code == -32602, answer
		assert rejected.error.message.contains('ElicitResult'), rejected.error.message
		again := task_result(mut server, 'tasks/get', task_id_params(id))!
		assert again['status']!.str() == 'input_required', answer
		assert again['lastUpdatedAt']!.str() == parked['lastUpdatedAt']!.str(), answer
		assert again['inputRequests']!.as_map().keys().len == 2, answer
	}
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"first":{"action":"accept"},"second":{"action":"accept"}}')!
	assert wait_for_task(mut server, id, 'completed')!['status']!.str() == 'completed'

	server.add_tool(Tool{
		name:      'ask_roots'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		roots := ctx.take_roots_result('where') or { return ctx.require_roots('where') }
		return tool_text_result('${roots.roots.len} roots')
	})!
	roots_caps := '{"roots":{},"extensions":{"${tasks_extension}":{}}}'
	asked := task_call(mut server, 'tools/call', call_tool_params('ask_roots'), roots_caps)!
	roots_id := json.decode[json.Any](asked.result)!.as_map()['taskId']!.str()
	wait_for_task(mut server, roots_id, 'input_required')!
	elicited := task_call(mut server, 'tasks/update', '${task_id_params(roots_id)},"inputResponses":{"where":{"action":"accept"}}',
		roots_caps)!
	assert elicited.error.code == -32602
	assert elicited.error.message.contains('ListRootsResult'), elicited.error.message
	assert task_result(mut server, 'tasks/get', task_id_params(roots_id))!['status']!.str() == 'input_required'
	answered := task_call(mut server, 'tasks/update', '${task_id_params(roots_id)},"inputResponses":{"where":{"roots":[]}}',
		roots_caps)!
	assert answered.error.code == 0, answered.error.message
	done := wait_for_task(mut server, roots_id, 'completed')!
	assert json.encode(done['result']!).contains('0 roots')
}

// stamped_after_the_lock runs `change` on a thread of its own while the test
// holds the state lock, and reports whether task `id` was stamped no earlier
// than the release of the lock: a change stamped with the time it started to
// wait would make `lastUpdatedAt` go backwards.
fn stamped_after_the_lock(mut server Server, id string, change fn (mut server Server)) bool {
	mut threads := []thread{}
	mut released := time.Time{}
	// The thread needs its own handle on the server: the one that locates the
	// locked state cannot be lent.
	mut worker := unsafe { &server }
	lock server.state {
		threads << spawn change(mut worker)
		time.sleep(20 * time.millisecond)
		released = time.utc()
	}
	threads.wait()
	mut stamped := time.Time{}
	rlock server.state {
		stamped = server.state.tasks[id] or { return false }.updated_at
	}
	return !(stamped < released)
}

fn test_task_changes_are_stamped_once_they_hold_the_state_lock() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	wait_for_task(mut server, id, 'input_required')!
	assert stamped_after_the_lock(mut server, id, fn [id] (mut server Server) {
		server.handle_tasks_update(Request{ id: '1', method: 'tasks/update' }, TaskRequestParams{
			task_id:         id
			input_responses: '{"first":{"action":"accept"}}'
		}) or { panic(err) }
	})
	assert stamped_after_the_lock(mut server, id, fn [id] (mut server Server) {
		server.handle_tasks_cancel(Request{ id: '1', method: 'tasks/cancel' }, id) or {
			panic(err)
		}
	})
	other := task_result(mut server, 'tools/call', call_tool_params('forever'))!['taskId']!.str()
	assert stamped_after_the_lock(mut server, other, fn (mut server Server) {
		server.cancel_all_tasks()
	})
}

// caller_line dispatches a 2026-07-28 request as one from `caller`.
fn caller_line(mut server Server, caller string, method string, params string) !Response {
	envelope := decode_envelope(task_line(1, method, params, tasks_caps))!
	dispatch := server.dispatch_envelope_on(envelope, '', .http, unsafe { nil }, '', caller)!
	return decode_response(dispatch.response)!
}

fn test_a_task_is_reachable_by_its_caller_only() {
	mut server := new_tasks_server()
	server.add_tool(Tool{
		name:      'whoami'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		ctx.take_elicit_result('go') or {
			return ctx.require_elicit('go', ElicitParams{
				message: 'go?'
			})
		}
		return tool_text_result('caller=${ctx.caller}')
	})!
	created := caller_line(mut server, 'alice', 'tools/call', call_tool_params('whoami'))!
	id := json.decode[json.Any](created.result)!.as_map()['taskId']!.str()
	mut parked := false
	for _ in 0 .. 500 {
		got := caller_line(mut server, 'alice', 'tasks/get', task_id_params(id))!
		if got.result.contains('"input_required"') {
			parked = true
			break
		}
		time.sleep(5 * time.millisecond)
	}
	assert parked
	for caller in ['bob', ''] {
		for method in ['tasks/get', 'tasks/update', 'tasks/cancel'] {
			other := caller_line(mut server, caller, method, '${task_id_params(id)},"inputResponses":{"go":{"action":"accept"}}')!
			assert other.error.code == invalid_params.code, '${caller} ${method}'
			assert other.error.message.contains('Task not found')
		}
	}
	caller_line(mut server, 'alice', 'tasks/update', '${task_id_params(id)},"inputResponses":{"go":{"action":"accept"}}')!
	for _ in 0 .. 500 {
		got := caller_line(mut server, 'alice', 'tasks/get', task_id_params(id))!
		if got.result.contains('"completed"') {
			assert got.result.contains('caller=alice')
			return
		}
		time.sleep(5 * time.millisecond)
	}
	assert false, 'the task did not complete'
}

fn test_caller_identity_names_the_http_caller() {
	mut server := new_server(
		name:            'callers'
		version:         '1'
		caller_identity: fn (req http.Request) string {
			return req.header.get(.authorization) or { '' }
		}
	)
	mut header := http.new_header()
	header.add(.authorization, 'Bearer alice')
	assert server.caller_of(http.Request{ header: header }) == 'Bearer alice'
	assert server.caller_of(http.Request{}) == ''
	mut anonymous := new_server(name: 'anonymous', version: '1')
	assert anonymous.caller_of(http.Request{ header: header }) == ''
}

fn test_close_cancels_the_running_tasks() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('forever'))!
	server.close()
	got := task_result(mut server, 'tasks/get', task_id_params(created['taskId']!.str()))!
	assert got['status']!.str() == 'cancelled'
}

fn test_listen_names_only_the_tasks_its_caller_can_reach() {
	mut server := new_tasks_server()
	created := caller_line(mut server, 'alice', 'tools/call', call_tool_params('forever'))!
	id := json.decode[json.Any](created.result)!.as_map()['taskId']!.str()
	listen := decode_envelope(task_line(9, 'subscriptions/listen', '"notifications":{"taskIds":["${id}"]}',
		tasks_caps))!
	server.dispatch_envelope_on(listen, stdio_session_id, .stdio, unsafe { nil }, '', 'bob')!
	ack := server.drain_session_notifications(stdio_session_id)
	assert ack.len == 1
	assert !ack[0].contains(id)
	caller_line(mut server, 'alice', 'tasks/cancel', task_id_params(id))!
	// Bob's stream gets no notification for Alice's task.
	assert server.drain_session_notifications(stdio_session_id).len == 0
}

fn test_an_update_that_answers_no_outstanding_key_notifies_nothing() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	wait_for_task(mut server, id, 'input_required')!
	server.dispatch_message(task_line(9, 'subscriptions/listen', '"notifications":{"taskIds":["${id}"]}',
		tasks_caps), stdio_session_id, .stdio)!
	assert server.drain_session_notifications(stdio_session_id).len == 1
	for answers in ['{}', '{"zzz":5}'] {
		task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":${answers}')!
		assert server.drain_session_notifications(stdio_session_id).len == 0, answers
	}
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"first":{"action":"accept"}}')!
	assert server.drain_session_notifications(stdio_session_id).len == 1
	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"first":{"action":"accept"}}')!
	assert server.drain_session_notifications(stdio_session_id).len == 0
	task_result(mut server, 'tasks/cancel', task_id_params(id))!
}

// listen_to_task_on_sse binds a listening SSE stream for task `id` to the
// per-request session `session_id`, as an HTTP `subscriptions/listen` does,
// and drops its acknowledgement.
fn listen_to_task_on_sse(mut server Server, session_id string, id string) &SseStream {
	mut stream := &SseStream{}
	server.bind_sse_stream(session_id, mut stream)
	assert server.open_sse_listen(session_id, ListenSubscription{
		id:      '7'
		honored: SubscriptionFilter{
			task_ids: [id]
		}
	})
	stream.take()
	return stream
}

// check_cancelled_task_notifications checks the `notifications/tasks` about
// task `id` among `messages`, which a stream got while the task was cancelled:
// they never go back to an older state, so the last one, and only that one,
// says `cancelled`.
fn check_cancelled_task_notifications(messages []string, id string) ! {
	mut statuses := []string{}
	mut last_updated_at := ''
	for message in messages {
		notification := decode_notification(message)!
		params := json.decode[json.Any](notification.params)!.as_map()
		if notification.method != 'notifications/tasks' || params['taskId']!.str() != id {
			continue
		}
		statuses << params['status']!.str()
		updated_at := params['lastUpdatedAt']!.str()
		if updated_at < last_updated_at {
			return error('lastUpdatedAt went back from ${last_updated_at} to ${updated_at}')
		}
		last_updated_at = updated_at
	}
	if statuses.len == 0 || statuses.index('cancelled') != statuses.len - 1 {
		return error('the notifications end with ${statuses#[-3..]}')
	}
}

fn test_task_notifications_never_go_back_to_an_older_state() {
	mut server := new_tasks_server()
	server.add_tool(Tool{
		name:      'ticker'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		mut tick := 0
		for !ctx.is_cancelled() {
			ctx.set_task_message('tick ${tick}')
			tick++
		}
		return tool_text_result('stopped')
	})!
	// Each `set_task_message` races the cancel: a notification built before
	// it must not reach a stream after the one that says `cancelled`.
	for round in 0 .. 100 {
		created := task_result(mut server, 'tools/call', call_tool_params('ticker'))!
		id := created['taskId']!.str()
		listen_id := 100 + round
		server.dispatch_message(task_line(listen_id, 'subscriptions/listen', '"notifications":{"taskIds":["${id}"]}',
			tasks_caps), stdio_session_id, .stdio)!
		session_id := 'listen-${round}'
		mut stream := listen_to_task_on_sse(mut server, session_id, id)
		time.sleep(200 * time.microsecond)
		task_result(mut server, 'tasks/cancel', task_id_params(id))!
		time.sleep(5 * time.millisecond)
		check_cancelled_task_notifications(server.drain_session_notifications(stdio_session_id),
			id) or { assert false, 'stdio, round ${round}: ${err}' }
		sse, _ := stream.take()
		check_cancelled_task_notifications(sse, id) or {
			assert false, 'sse, round ${round}: ${err}'
		}
		server.dispatch_message('{"jsonrpc":"2.0","method":"notifications/cancelled","params":{"requestId":${listen_id}}}',
			stdio_session_id, .stdio)!
		lock server.state {
			server.state.sse_streams.delete(session_id)
		}
		server.drain_session_notifications(stdio_session_id)
	}
}

fn test_a_task_notification_overtaken_by_a_newer_change_is_dropped() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	wait_for_task(mut server, id, 'input_required')!
	server.dispatch_message(task_line(9, 'subscriptions/listen', '"notifications":{"taskIds":["${id}"]}',
		tasks_caps), stdio_session_id, .stdio)!
	assert server.drain_session_notifications(stdio_session_id).len == 1
	mut stream := listen_to_task_on_sse(mut server, 'overtaken', id)
	// A notice built under the state lock, then overtaken by the cancel before
	// it reaches the streams.
	mut stale := TaskNotice{}
	lock server.state {
		mut record := server.state.tasks[id] or { panic('no task ${id}') }
		record.status_message = 'stale'
		stale = record.changed()
		server.state.tasks[id] = record
	}
	task_result(mut server, 'tasks/cancel', task_id_params(id))!
	server.notify_task(stale)
	stdio := server.drain_session_notifications(stdio_session_id)
	sse, _ := stream.take()
	for messages in [stdio, sse] {
		assert messages.len == 1
		assert messages[0].contains('"status":"cancelled"')
		assert !messages[0].contains('stale')
	}
	// The notice of the latest change goes out, as often as it is sent.
	mut current := TaskNotice{}
	rlock server.state {
		record := server.state.tasks[id] or { panic('no task ${id}') }
		current = TaskNotice{
			task_id:  id
			revision: record.revision
			detailed: record.encode_detailed()
		}
	}
	server.notify_task(current)
	assert server.drain_session_notifications(stdio_session_id).len == 1
	again, _ := stream.take()
	assert again.len == 1
	// A task that is gone gets no notification either.
	lock server.state {
		server.state.tasks.delete(id)
	}
	server.notify_task(current)
	assert server.drain_session_notifications(stdio_session_id).len == 0
	gone, _ := stream.take()
	assert gone.len == 0
}

fn test_listen_sends_the_status_changes_of_the_tasks_it_names() {
	mut server := new_tasks_server()
	created := task_result(mut server, 'tools/call', call_tool_params('ask_two'))!
	id := created['taskId']!.str()
	wait_for_task(mut server, id, 'input_required')!

	refused := task_call(mut server, 'subscriptions/listen', '"notifications":{"taskIds":["${id}"]}',
		'{}')!
	assert refused.error.code == missing_required_client_capability.code

	listen := server.dispatch_message(task_line(9, 'subscriptions/listen', '"notifications":{"taskIds":["${id}","unknown"]}',
		tasks_caps), stdio_session_id, .stdio)!
	assert !listen.has_response
	ack := server.drain_session_notifications(stdio_session_id)
	assert ack.len == 1
	assert ack[0].contains('"taskIds":["${id}"]')

	task_result(mut server, 'tasks/update', '${task_id_params(id)},"inputResponses":{"first":{"action":"accept"},"second":{"action":"accept"}}')!
	wait_for_task(mut server, id, 'completed')!
	mut statuses := []string{}
	// The task is completed before the notification of that is there.
	mut messages := server.drain_session_notifications(stdio_session_id)
	for _ in 0 .. 1000 {
		if messages.len >= 2 {
			break
		}
		time.sleep(10 * time.millisecond)
		messages << server.drain_session_notifications(stdio_session_id)
	}
	for message in messages {
		notification := decode_notification(message)!
		assert notification.method == 'notifications/tasks'
		params := json.decode[json.Any](notification.params)!.as_map()
		assert params['taskId']!.str() == id
		assert json.encode(params['_meta']!).contains('"${meta_subscription_id_key}":9')
		statuses << params['status']!.str()
		if params['status']!.str() == 'completed' {
			assert 'result' in params
		}
	}
	assert statuses == ['working', 'completed']
}

fn spawn_tasks_server() !(&Server, string) {
	mut server := new_tasks_server()
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	return server, 'http://${server.http_server.addr}/mcp'
}

fn elicit_answer(params string) string {
	message := (json.decode[json.Any](params) or { json.Any(json.null) }).as_map()['message'] or {
		json.Any('')
	}
	return '{"action":"accept","content":{"name":"answer-${message.str()}"}}'
}

fn test_client_declares_the_extension_once() {
	assert with_tasks_extension('{}', true) == '{"extensions":{"${tasks_extension}":{}}}'
	assert with_tasks_extension('{}', false) == '{}'
	merged := with_tasks_extension('{"extensions":{"other":{}}}', true)
	assert merged.contains('"other":{}')
	assert merged.contains('"${tasks_extension}":{}')
	declared := '{"extensions":{"${tasks_extension}":{"x":1}}}'
	assert with_tasks_extension(declared, true) == declared
	assert handler_capabilities(ClientConfig{
		enable_tasks:        true
		elicitation_handler: elicit_answer
	}).contains(tasks_extension)
}

fn test_client_drives_tasks_over_http() {
	mut server, url := spawn_tasks_server()!
	defer {
		server.close()
	}
	mut client := connect_2026(url, ClientConfig{
		enable_tasks:        true
		elicitation_handler: elicit_answer
	})!
	defer {
		client.close()
	}
	done := client.call_tool('slow', '{}')!
	assert done.content.contains('done in ')
	assert !done.is_error

	// Both input requests of the task are answered through the handler.
	asked := client.call_tool('ask_two', '')!
	assert asked.content.contains('answer-1')
	assert asked.content.contains('answer-2')

	// MRTR runs before the task, and its answer reaches the task.
	composed := client.call_tool('mrtr_then_task', '{}')!
	assert composed.content.contains('answer-Who?')
	assert composed.content.contains('from true')

	tool_error := client.call_tool('required', '{}')!
	assert tool_error.is_error
	if _ := client.call_tool('broken', '{}') {
		assert false, 'a failed task returned a result'
	} else {
		assert err.code() == internal_error.code
		assert err.msg() == 'the backend is down'
	}

	// The raw answer exposes the task, which the client then drives itself.
	response := client.request_message('tools/call', ToolCallParams{
		name:      'forever'
		arguments: '{}'
	})!
	created := response.task() or { panic('no task in ${response.result}') }
	assert created.status == .working
	assert created.poll_interval_ms == 10
	assert created.ttl_ms or { 0 } == default_task_ttl_ms
	working := client.get_task(created.task_id)!
	assert working.task_id == created.task_id
	client.cancel_task(created.task_id)!
	cancelled := client.wait_task(created.task_id, timeout: 5 * time.second)!
	assert cancelled.status == .cancelled
	client.get_task('missing') or {
		assert err.code() == invalid_params.code
		return
	}
	assert false, 'an unknown task was found'
}

fn test_client_without_the_extension_gets_results_and_no_task_methods() {
	mut server, url := spawn_tasks_server()!
	defer {
		server.close()
	}
	mut client := connect_2026(url, ClientConfig{})!
	defer {
		client.close()
	}
	inline := client.call_tool('slow', '{}')!
	assert inline.content.contains('inline')
	if _ := client.call_tool('required', '{}') {
		assert false, 'a required task ran without the extension'
	} else {
		assert err.code() == missing_required_client_capability.code
	}
	client.get_task('any') or {
		assert err.msg().contains('enable_tasks')
		return
	}
	assert false, 'tasks/get was sent without the extension'
}

fn test_client_rejects_a_task_for_another_method() {
	mut transport := &OneAnswerTransport{
		result: '{"resultType":"task","taskId":"t","status":"working","createdAt":"x","lastUpdatedAt":"x","ttlMs":null}'
	}
	mut client := new_client(transport, ClientConfig{
		protocol_version: protocol_version_2026_07_28
		enable_tasks:     true
	})
	client.request_message('prompts/get', EmptyObject{}) or {
		assert err.msg().contains('resultType')
		return
	}
	assert false, 'a task was accepted for prompts/get'
}

fn test_call_tool_reports_a_malformed_task() {
	for result in [
		'{"resultType":"task","taskId":"t1","status":"paused","createdAt":"x","lastUpdatedAt":"x","ttlMs":null}',
		'{"resultType":"task","status":"working","createdAt":"x","lastUpdatedAt":"x","ttlMs":null}',
		'{"resultType":"task","taskId":7,"status":"working"}',
	] {
		mut transport := &OneAnswerTransport{
			result: result
		}
		mut client := new_client(transport, ClientConfig{
			protocol_version: protocol_version_2026_07_28
			enable_tasks:     true
		})
		if got := client.call_tool('x', '{}') {
			assert false, 'a malformed task returned ${got}'
		} else {
			assert err.msg().contains('malformed task'), err.msg()
		}
		assert 'tasks/get' !in transport.methods
		assert 'tasks/cancel' !in transport.methods
	}
}

// spawn_sleepy_server serves `new_tasks_server` plus `sleepy`, a task that
// suggests a poll interval of a minute and runs until it is cancelled.
fn spawn_sleepy_server(config ServerConfig) !(&Server, string) {
	mut server_value := new_server(ServerConfig{
		...config
		name:         'sleepy'
		version:      '1'
		enable_tasks: true
	})
	mut server := &server_value
	server.add_tool(Tool{
		name:      'sleepy'
		execution: ToolExecution{
			task_support: 'required'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return RunAsTask{
				poll_interval_ms: 60_000
			}
		}
		for !ctx.is_cancelled() {
			time.sleep(2 * time.millisecond)
		}
		return tool_text_result('too late')
	})!
	spawn server.serve_http('127.0.0.1:0')
	server.wait_till_running(max_retries: 500, retry_period_ms: 10)!
	return server, 'http://${server.http_server.addr}/mcp'
}

fn test_call_tool_timeout_bounds_the_wait_and_cancels_the_task() {
	// A task kept for ever, which suggests polling once a minute.
	mut server, url := spawn_sleepy_server(task_ttl_ms: 0)!
	defer {
		server.close()
	}
	mut client := connect_2026(url, ClientConfig{
		enable_tasks: true
	})!
	defer {
		client.close()
	}
	started := time.now()
	client.call_tool('sleepy', '{}', timeout: 300 * time.millisecond) or {
		elapsed := time.since(started)
		assert elapsed < 5 * time.second, 'the call took ${elapsed}'
		assert err is TaskTimeoutError, err.msg()
		timed_out := err as TaskTimeoutError
		assert timed_out.cancelled
		assert timed_out.msg().contains(timed_out.task_id)
		assert client.get_task(timed_out.task_id)!.status == .cancelled
		return
	}
	assert false, 'a task that never ends returned a result'
}

fn test_wait_task_timeout_caps_the_poll_interval_and_keeps_the_task() {
	mut server, url := spawn_sleepy_server()!
	defer {
		server.close()
	}
	mut client := connect_2026(url, ClientConfig{
		enable_tasks: true
	})!
	defer {
		client.close()
	}
	response := client.request_message('tools/call', ToolCallParams{
		name:      'sleepy'
		arguments: '{}'
	})!
	created := response.task() or { panic('no task in ${response.result}') }
	assert created.poll_interval_ms == 60_000
	started := time.now()
	client.wait_task(created.task_id, timeout: 200 * time.millisecond) or {
		assert time.since(started) < 5 * time.second
		assert err is TaskTimeoutError, err.msg()
		assert !(err as TaskTimeoutError).cancelled
		assert client.get_task(created.task_id)!.status == .working
		client.cancel_task(created.task_id)!
		return
	}
	assert false, 'a task that never ends was waited for'
}

fn test_a_task_is_reachable_over_http_by_its_caller_only() {
	mut server, url := spawn_sleepy_server(
		caller_identity: fn (req http.Request) string {
			return req.header.get(.authorization) or { '' }
		}
	)!
	defer {
		server.close()
	}
	mut alice := connect_2026(url, ClientConfig{
		enable_tasks: true
		headers:      {
			'Authorization': 'Bearer alice'
		}
	})!
	defer {
		alice.close()
	}
	mut bob := connect_2026(url, ClientConfig{
		enable_tasks: true
		headers:      {
			'Authorization': 'Bearer bob'
		}
	})!
	defer {
		bob.close()
	}
	response := alice.request_message('tools/call', ToolCallParams{
		name:      'sleepy'
		arguments: '{}'
	})!
	created := response.task() or { panic('no task in ${response.result}') }
	bob.get_task(created.task_id) or {
		assert err.code() == invalid_params.code
		mut refused := false
		bob.cancel_task(created.task_id) or {
			assert err.code() == invalid_params.code
			refused = true
		}
		assert refused
		assert alice.get_task(created.task_id)!.status == .working
		alice.cancel_task(created.task_id)!
		return
	}
	assert false, 'bob reached the task of alice'
}

fn test_decode_task_reads_every_status_shape() {
	task := decode_task('{"taskId":"a","status":"input_required","createdAt":"c","lastUpdatedAt":"u","ttlMs":null,"inputRequests":{"k":{"method":"roots/list","params":{}}}}')!
	assert task.status == .input_required
	assert task.ttl_ms == none
	assert task.poll_interval_ms == 0
	assert task.input_requests['k'] == '{"method":"roots/list","params":{}}'
	failed := decode_task('{"taskId":"a","status":"failed","createdAt":"c","lastUpdatedAt":"u","ttlMs":5,"error":{"code":-32603,"message":"boom"}}')!
	assert failed.error.code == -32603
	assert failed.ttl_ms or { 0 } == 5
	decode_task('{"taskId":"a","status":"sleeping"}') or { return }
	assert false, 'an unknown status was accepted'
}

// OneAnswerTransport answers `server/discover`, then every request with
// `result`.
struct OneAnswerTransport {
mut:
	result string
	queue  []string
	// methods are the methods of the requests sent, in order.
	methods []string
}

fn (mut t OneAnswerTransport) send(message string) ! {
	envelope := decode_envelope(message)!
	if envelope.method == '' || is_notification_id(envelope.id) {
		return
	}
	t.methods << envelope.method
	result := if envelope.method == 'server/discover' {
		'{"resultType":"complete","supportedVersions":["2026-07-28"],"capabilities":{}}'
	} else {
		t.result
	}
	t.queue << '{"jsonrpc":"2.0","id":${envelope.id},"result":${result}}'
}

fn (mut t OneAnswerTransport) receive() !string {
	if t.queue.len == 0 {
		return error('nothing queued')
	}
	return t.queue.pop_left()
}

fn (mut t OneAnswerTransport) close() {}

fn test_client_drives_tasks_over_stdio() {
	mut client := connect_stdio(os.executable(), [tasks_stdio_probe], ClientConfig{
		protocol_version:    protocol_version_2026_07_28
		enable_tasks:        true
		elicitation_handler: elicit_answer
		request_timeout:     10 * time.second
	})!
	defer {
		client.close()
	}
	asked := client.call_tool('ask_two', '{}')!
	assert asked.content.contains('answer-1')
	assert asked.content.contains('answer-2')
	response := client.request_message('tools/call', ToolCallParams{
		name:      'forever'
		arguments: '{}'
	})!
	created := response.task() or { panic('no task in ${response.result}') }
	client.cancel_task(created.task_id)!
	assert client.get_task(created.task_id)!.status == .cancelled
}

fn test_task_round_trip_rechecks_remaining_time() {
	start := time.now()
	short := task_round_trip('a', time.second, time.minute, start)!
	assert short.timeout == time.second
	used := start.add(-30 * time.second)
	update := task_round_trip('a', 0, time.minute, used)!
	assert update.timeout > 0 && update.timeout <= 30 * time.second
	task_round_trip('a', 0, time.second, used) or {
		assert err is TaskTimeoutError
		return
	}
	assert false, 'an expired task must not send another request'
}
