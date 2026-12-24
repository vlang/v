module mcp

import json2 as json

// tasks_client_capabilities declares the Tasks extension in the per-request
// client capabilities of the 2026-07-28 stateless path.
const tasks_client_capabilities = '{"extensions":{"io.modelcontextprotocol/tasks":{}}}'

// tasks_request builds a 2026-07-28 request with the required `_meta`.
// `params_object` is the params object of the method, `{}` or empty when it
// has none; `_meta` is merged into it.
fn tasks_request(id int, method string, params_object string, client_capabilities string) string {
	mut body := params_object.trim_space()
	if body.len >= 2 && body[0] == `{` && body[body.len - 1] == `}` {
		body = body[1..body.len - 1]
	}
	meta := '"_meta":{"io.modelcontextprotocol/protocolVersion":"${protocol_version_2026_07_28}",' +
		'"io.modelcontextprotocol/clientCapabilities":${client_capabilities}}'
	params := if body == '' { '{${meta}}' } else { '{${body},${meta}}' }
	return Request{
		id:     encode_id(id)
		method: method
		params: params
	}.encode()
}

// tasks_dispatch sends a 2026-07-28 request over the stdio session and returns
// the decoded response.
fn tasks_dispatch(mut server Server, id int, method string, fields string, client_capabilities string) !Response {
	dispatch := server.dispatch_message(tasks_request(id, method, fields, client_capabilities),
		stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!
}

// tasks_initialize performs the 2025-11-25 handshake and returns the
// InitializeResult.
fn tasks_initialize(mut server Server) !InitializeResult {
	init_request := Request{
		id:     encode_id(1)
		method: 'initialize'
		params: encode_initialize_params(InitializeParams{
			protocol_version: protocol_version
			capabilities:     '{}'
			client_info:      Implementation{
				name:    'tasks-test'
				version: '0.0.1'
			}
		})
	}
	dispatch := server.dispatch_message(init_request.encode(), stdio_session_id, .stdio)!
	server.dispatch_message(new_notification('notifications/initialized', empty).encode(),
		stdio_session_id, .stdio)!
	return decode_response(dispatch.response)!.decode_result[InitializeResult]()!
}

// tasks_get fetches one task over the wire with the Tasks extension declared.
fn tasks_get(mut server Server, id int, task_id string) !Task {
	response := tasks_dispatch(mut server, id, 'tasks/get', '{"taskId":${json.encode(task_id)}}',
		tasks_client_capabilities)!
	assert response.error.code == 0
	return response.decode_result[Task]()!
}

fn test_tasks_capability_is_advertised_for_2026_only() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	init_result := tasks_initialize(mut server)!
	// `extensions` only exists in the 2026-07-28 capabilities schema.
	assert !init_result.capabilities.contains('extensions')
	discover := tasks_dispatch(mut server, 2, 'server/discover', '', tasks_client_capabilities)!
	assert discover.error.code == 0
	assert discover.result.contains('"extensions":{"io.modelcontextprotocol/tasks":{}}')

	mut plain := new_server(name: 'plain', version: '1.0.0')
	plain_discover := tasks_dispatch(mut plain, 2, 'server/discover', '',
		tasks_client_capabilities)!
	assert !plain_discover.result.contains('extensions')
}

fn test_tasks_get_update_cancel_round_trip() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	created := server.create_task(TaskConfig{
		status_message:   'starting'
		ttl_ms:           60000
		poll_interval_ms: 500
	})!
	assert created.status == task_status_working
	// rand.hex(32) is 128 bits of entropy in 32 hex characters.
	assert created.task_id.len == 32

	working := tasks_get(mut server, 2, created.task_id)!
	assert working.status == task_status_working
	assert working.status_message == 'starting'
	assert working.ttl_ms or { -1 } == 60000
	assert working.poll_interval_ms or { -1 } == 500

	server.require_task_input(created.task_id, '{"name":{"method":"elicitation/create","params":{"message":"Your name?"}}}')!
	waiting := tasks_get(mut server, 3, created.task_id)!
	assert waiting.status == task_status_input_required
	assert waiting.input_requests.contains('"name"')

	update := tasks_dispatch(mut server, 4, 'tasks/update',
		'{"taskId":${json.encode(created.task_id)},"inputResponses":{"name":{"action":"accept","content":{"name":"Luca"}}}}',
		tasks_client_capabilities)!
	assert update.error.code == 0
	assert update.result.contains('"resultType":"complete"')
	responses := server.take_task_input_responses(created.task_id) or { '' }
	assert responses.contains('"Luca"')
	// The only outstanding request was answered, so the task runs again.
	resumed := tasks_get(mut server, 5, created.task_id)!
	assert resumed.status == task_status_working
	assert resumed.input_requests == ''

	cancel := tasks_dispatch(mut server, 6, 'tasks/cancel',
		'{"taskId":${json.encode(created.task_id)}}', tasks_client_capabilities)!
	assert cancel.error.code == 0
	assert cancel.result.contains('"resultType":"complete"')
	assert server.task_cancel_requested(created.task_id)
	cancelled := tasks_get(mut server, 7, created.task_id)!
	assert cancelled.status == task_status_cancelled
}

fn test_task_terminal_states_are_inlined() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	completed := server.create_task(TaskConfig{})!
	// No TTL is advertised as the required null.
	get := tasks_dispatch(mut server, 2, 'tasks/get', '{"taskId":${json.encode(completed.task_id)}}',
		tasks_client_capabilities)!
	assert get.result.contains('"ttlMs":null')
	server.complete_task(completed.task_id, '{"content":[{"type":"text","text":"done"}],"isError":false}')!
	result := tasks_get(mut server, 3, completed.task_id)!
	assert result.status == task_status_completed
	assert result.result.contains('"text":"done"')

	failed := server.create_task(TaskConfig{})!
	server.fail_task(failed.task_id, '{"code":-32603,"message":"boom"}')!
	failure := tasks_get(mut server, 4, failed.task_id)!
	assert failure.status == task_status_failed
	assert failure.error.contains('"message":"boom"')
}

fn test_tasks_unknown_id_is_invalid_params() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	for method in ['tasks/get', 'tasks/update', 'tasks/cancel'] {
		fields := if method == 'tasks/update' {
			'{"taskId":"missing","inputResponses":{}}'
		} else {
			'{"taskId":"missing"}'
		}
		response := tasks_dispatch(mut server, 2, method, fields, tasks_client_capabilities)!
		assert response.error.code == invalid_params.code
		assert response.error.message.contains('Task not found')
	}
}

fn test_tasks_methods_require_client_capability() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	task := server.create_task(TaskConfig{})!
	response := tasks_dispatch(mut server, 2, 'tasks/get', '{"taskId":${json.encode(task.task_id)}}',
		'{}')!
	assert response.error.code == missing_required_client_capability.code
	assert response.error.data.contains('"requiredCapabilities"')
	assert response.error.data.contains(tasks_extension)
}

fn test_tasks_methods_are_not_2025_methods() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	tasks_initialize(mut server)!
	response := decode_response(server.dispatch_message(new_request(2, 'tasks/get', TaskIdParams{
		task_id: 'any'
	}).encode(), stdio_session_id, .stdio)!.response)!
	assert response.error.code == method_not_found.code
}

fn test_tasks_are_not_served_when_disabled() {
	mut server := new_server(name: 'plain', version: '1.0.0')
	response := tasks_dispatch(mut server, 2, 'tasks/get', '{"taskId":"any"}',
		tasks_client_capabilities)!
	assert response.error.code == method_not_found.code
	if _ := server.create_task(TaskConfig{}) {
		assert false, 'create_task must fail when tasks are disabled'
	}
}

fn test_tasks_notifications_flow_through_listen() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	first := server.create_task(TaskConfig{})!
	second := server.create_task(TaskConfig{})!
	listen := Request{
		id:     encode_id(7)
		method: 'subscriptions/listen'
		params: '{"notifications":{"taskIds":[${json.encode(first.task_id)}]},"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":${tasks_client_capabilities}}}'
	}
	dispatch := server.dispatch_message(listen.encode(), stdio_session_id, .stdio)!
	// The stdio listen stream stays open, so the request itself gets no response.
	assert !dispatch.has_response
	acknowledgements := server.drain_session_notifications(stdio_session_id)
	assert acknowledgements.len == 1
	ack := decode_notification(acknowledgements[0])!
	assert ack.method == listen_acknowledged_method
	assert ack.params.contains('"taskIds":[${json.encode(first.task_id)}]')

	server.complete_task(first.task_id, '{"content":[{"type":"text","text":"done"}],"isError":false}')!
	events := server.drain_session_notifications(stdio_session_id)
	assert events.len == 1
	notification := decode_notification(events[0])!
	assert notification.method == 'notifications/tasks'
	assert notification.params.contains('"taskId":${json.encode(first.task_id)}')
	assert notification.params.contains('"status":"completed"')
	assert notification.params.contains('"result":')
	assert notification.params.contains(meta_subscription_id_key)
	assert notification.params.contains('"resultType"') == false

	// A task the subscription did not name never reaches its stream.
	server.complete_task(second.task_id, '{}')!
	assert server.drain_session_notifications(stdio_session_id).len == 0
}

fn test_task_notifications_require_client_capability() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	listen := Request{
		id:     encode_id(7)
		method: 'subscriptions/listen'
		params: '{"notifications":{"taskIds":["t1"]},"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":{}}}'
	}
	dispatch := server.dispatch_message(listen.encode(), stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == missing_required_client_capability.code
	assert response.error.data.contains(tasks_extension)
}

// tasks_task_returning_handler creates a task and returns it instead of a
// tool result.
fn tasks_task_returning_handler(ctx Context, _ string) !ToolResult {
	mut server := ctx.server
	task := server.create_task(TaskConfig{
		status_message: 'queued'
	})!
	return ToolResult{
		task: task
	}
}

fn test_tools_call_can_return_a_task() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	server.add_tool(Tool{ name: 'slow' }, tasks_task_returning_handler)!
	response := tasks_dispatch(mut server, 2, 'tools/call', '{"name":"slow","arguments":{}}',
		tasks_client_capabilities)!
	assert response.error.code == 0
	assert response.result.contains('"resultType":"task"')
	created := json.decode[Task](response.result)!
	assert created.status == task_status_working
	assert created.status_message == 'queued'
	assert created.task_id != ''
	fetched := tasks_get(mut server, 3, created.task_id)!
	assert fetched.task_id == created.task_id

	// Without the client capability the call is refused with -32021.
	refused := tasks_dispatch(mut server, 4, 'tools/call', '{"name":"slow","arguments":{}}',
		'{}')!
	assert refused.error.code == missing_required_client_capability.code
	assert refused.error.data.contains(tasks_extension)
}

fn test_task_required_tool_support_is_checked_before_running() {
	mut server := new_server(
		name:         'tasks-server'
		version:      '1.0.0'
		enable_tasks: true
	)
	server.add_tool(Tool{
		name:      'must-task'
		execution: ToolExecution{
			task_support: 'required'
		}
	}, tasks_task_returning_handler)!
	refused := tasks_dispatch(mut server, 2, 'tools/call', '{"name":"must-task","arguments":{}}',
		'{}')!
	assert refused.error.code == missing_required_client_capability.code
	accepted := tasks_dispatch(mut server, 3, 'tools/call',
		'{"name":"must-task","arguments":{}}', tasks_client_capabilities)!
	assert accepted.error.code == 0
	assert accepted.result.contains('"resultType":"task"')
}

fn test_tasks_methods_address_a_task_in_http_headers() {
	assert method_target_field('tasks/get') == 'taskId'
	assert method_target_field('tasks/update') == 'taskId'
	assert method_target_field('tasks/cancel') == 'taskId'
}

// TasksMockTransport is a scripted transport for client-side tests.
struct TasksMockTransport {
mut:
	incoming []string
	sent     []string
}

fn (mut transport TasksMockTransport) send(message string) ! {
	transport.sent << message
}

fn (mut transport TasksMockTransport) receive() !string {
	if transport.incoming.len == 0 {
		return error('no messages queued in TasksMockTransport')
	}
	message := transport.incoming[0]
	transport.incoming = transport.incoming[1..].clone()
	return message
}

fn (mut transport TasksMockTransport) close() {}

fn test_client_task_helpers() {
	mut transport := &TasksMockTransport{
		incoming: [
			// The handshake frame is written by hand: capabilities are raw JSON
			// on the wire.
			'{"jsonrpc":"2.0","id":1,"result":{"protocolVersion":"${protocol_version}","capabilities":{"extensions":{"io.modelcontextprotocol/tasks":{}}},"serverInfo":{"name":"mock-server","version":"1.0.0"}}}',
			new_response(2, Task{
				task_id:         't1'
				status:          task_status_working
				created_at:      '2025-01-01T00:00:00Z'
				last_updated_at: '2025-01-01T00:00:00Z'
			}, ResponseError{}).encode(),
			new_response(3, TaskAck{
				result_type: 'complete'
			}, ResponseError{}).encode(),
			new_response(4, TaskAck{
				result_type: 'complete'
			}, ResponseError{}).encode(),
		]
	}
	mut client := new_client(transport, ClientConfig{})
	client.initialize()!
	assert client.supports_tasks()

	task := client.get_task('t1')!
	assert task.task_id == 't1'
	assert task.status == task_status_working
	assert decode_request(transport.sent[2])!.method == 'tasks/get'

	ack := client.update_task('t1', '{"name":{"action":"accept"}}')!
	assert ack.result_type == 'complete'
	assert decode_request(transport.sent[3])!.params.contains('"inputResponses"')

	cancel := client.cancel_task('t1')!
	assert cancel.result_type == 'complete'
	assert decode_request(transport.sent[4])!.method == 'tasks/cancel'
}
