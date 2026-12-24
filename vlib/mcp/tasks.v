module mcp

import json2 as json
import rand
import time

// tasks_extension is the identifier of the MCP Tasks extension.
pub const tasks_extension = 'io.modelcontextprotocol/tasks'

// task_status_working marks a task whose request is being processed.
pub const task_status_working = 'working'
// task_status_input_required marks a task waiting for input from the client.
pub const task_status_input_required = 'input_required'
// task_status_completed marks a task whose request finished, with the result.
pub const task_status_completed = 'completed'
// task_status_cancelled marks a task that was cancelled.
pub const task_status_cancelled = 'cancelled'
// task_status_failed marks a task whose request hit a JSON-RPC error.
pub const task_status_failed = 'failed'

// Task is the operational metadata of one task-augmented request. `result`
// carries the raw JSON of the final result of a completed task, `error` the
// raw JSON-RPC error of a failed one, and `input_requests` the raw JSON object
// of outstanding server-to-client requests of a task that needs input.
pub struct Task {
pub mut:
	task_id          string @[json: taskId]
	status           string
	status_message   string @[json: statusMessage; omitempty]
	created_at       string @[json: createdAt]
	last_updated_at  string @[json: lastUpdatedAt]
	ttl_ms           ?int   @[json: ttlMs]
	poll_interval_ms ?int   @[json: pollIntervalMs]
	input_requests   string @[json: inputRequests; omitempty; raw]
	result           string @[omitempty; raw]
	error            string @[omitempty; raw]
}

// is_terminal reports whether the task status is terminal: completed, failed
// or cancelled tasks can no longer transition, except for a cancelled task
// whose work finished first.
pub fn (task Task) is_terminal() bool {
	return task.status in [task_status_completed, task_status_failed, task_status_cancelled]
}

// TaskAck is the empty acknowledgement `tasks/update` and `tasks/cancel`
// answer with. `resultType` is always `complete`.
pub struct TaskAck {
pub:
	result_type string @[json: resultType]
}

// TaskConfig configures a task registered by `Server.create_task`.
@[params]
pub struct TaskConfig {
pub:
	// status_message describes the initial state.
	status_message string
	// ttl_ms is the time-to-live from creation in milliseconds; none means
	// no limit (the wire value null).
	ttl_ms ?int
	// poll_interval_ms is the polling interval suggested to the client.
	poll_interval_ms ?int
}

// TaskUpdate carries the fields `Server.set_task_status` changes. Empty
// strings leave the matching field untouched; `input_requests`, `result` and
// `error` are raw JSON.
@[params]
pub struct TaskUpdate {
pub:
	status         string
	status_message string
	input_requests string @[raw]
	result         string @[raw]
	error          string @[raw]
}

// TaskIdParams is the payload of a `tasks/get` or `tasks/cancel` request.
struct TaskIdParams {
	task_id string @[json: taskId]
}

// UpdateTaskParams is the payload of a `tasks/update` request.
struct UpdateTaskParams {
	task_id         string @[json: taskId]
	input_responses string @[json: inputResponses; raw]
}

// RegisteredTask is the server state kept for one task.
struct RegisteredTask {
mut:
	task Task
	// input_responses is the raw JSON of the responses delivered by the last
	// `tasks/update`, waiting for the task owner to collect them.
	input_responses string
	// cancel_requested records that the client asked to cancel the task.
	cancel_requested bool
}

// get_task calls `tasks/get` for the task `task_id`.
pub fn (mut c Client) get_task(task_id string) !Task {
	return c.request[TaskIdParams, Task]('tasks/get', TaskIdParams{
		task_id: task_id
	})
}

// update_task delivers responses to outstanding input requests of a task.
// `input_responses` is the raw JSON object mapping input request keys to the
// responses the server asked for.
pub fn (mut c Client) update_task(task_id string, input_responses string) !TaskAck {
	return c.request[UpdateTaskParams, TaskAck]('tasks/update', UpdateTaskParams{
		task_id:         task_id
		input_responses: input_responses
	})
}

// cancel_task asks the server to cancel the task `task_id`.
pub fn (mut c Client) cancel_task(task_id string) !TaskAck {
	return c.request[TaskIdParams, TaskAck]('tasks/cancel', TaskIdParams{
		task_id: task_id
	})
}

// supports_tasks reports whether the server declared the Tasks extension in
// its capabilities.
pub fn (c &Client) supports_tasks() bool {
	return (c.extension(tasks_extension) or { '' }) != ''
}

// create_task registers a new task in the `working` state and returns it. It
// is how a tool handler starts asynchronous work: return the task through
// `ToolResult.task` and the dispatcher answers the call with a
// CreateTaskResult.
pub fn (mut s Server) create_task(config TaskConfig) !Task {
	if !s.enable_tasks {
		return error('mcp.Server.create_task: tasks are not enabled')
	}
	now := task_timestamp()
	task := Task{
		task_id:          rand.hex(32)
		status:           task_status_working
		status_message:   config.status_message
		created_at:       now
		last_updated_at:  now
		ttl_ms:           config.ttl_ms
		poll_interval_ms: config.poll_interval_ms
	}
	lock s.state {
		s.state.tasks[task.task_id] = RegisteredTask{
			task: task
		}
	}
	return task
}

// set_task_status applies `update` to a registered task, refreshes its
// timestamp and notifies the subscriptions listening for it.
pub fn (mut s Server) set_task_status(task_id string, update TaskUpdate) !Task {
	mut updated := Task{}
	mut found := false
	lock s.state {
		if task_id in s.state.tasks {
			mut entry := s.state.tasks[task_id]
			mut task := entry.task
			if update.status != '' {
				task.status = update.status
			}
			if update.status_message != '' {
				task.status_message = update.status_message
			}
			if update.input_requests != '' {
				task.input_requests = update.input_requests
			}
			if task.status != task_status_input_required {
				// Outstanding input requests only exist while the task waits
				// for the responses.
				task.input_requests = ''
			}
			if update.result != '' {
				task.result = update.result
			}
			if update.error != '' {
				task.error = update.error
			}
			task.last_updated_at = task_timestamp()
			entry.task = task
			s.state.tasks[task_id] = entry
			updated = task
			found = true
		}
	}
	if !found {
		return error('mcp.Server.set_task_status: unknown task `${task_id}`')
	}
	s.fan_out_task_notification(updated)
	return updated
}

// complete_task marks a task completed with the raw JSON `result`.
pub fn (mut s Server) complete_task(task_id string, result string) !Task {
	return s.set_task_status(task_id, TaskUpdate{
		status: task_status_completed
		result: result
	})
}

// fail_task marks a task failed with the raw JSON-RPC error `error`.
pub fn (mut s Server) fail_task(task_id string, error string) !Task {
	return s.set_task_status(task_id, TaskUpdate{
		status: task_status_failed
		error:  error
	})
}

// require_task_input moves a task to `input_required` with the raw JSON object
// `input_requests` of outstanding server-to-client requests.
pub fn (mut s Server) require_task_input(task_id string, input_requests string) !Task {
	return s.set_task_status(task_id, TaskUpdate{
		status:         task_status_input_required
		input_requests: input_requests
	})
}

// task returns the current state of a registered task, if any.
pub fn (s &Server) task(task_id string) ?Task {
	rlock s.state {
		entry := s.state.tasks[task_id] or { return none }
		return entry.task
	}
}

// take_task_input_responses returns and clears the input responses delivered
// by `tasks/update` since the last call, as raw JSON.
pub fn (mut s Server) take_task_input_responses(task_id string) ?string {
	mut responses := ''
	lock s.state {
		if task_id in s.state.tasks {
			mut entry := s.state.tasks[task_id]
			responses = entry.input_responses
			entry.input_responses = ''
			s.state.tasks[task_id] = entry
		}
	}
	if responses == '' {
		return none
	}
	return responses
}

// task_cancel_requested reports whether the client asked to cancel a task.
pub fn (mut s Server) task_cancel_requested(task_id string) bool {
	rlock s.state {
		entry := s.state.tasks[task_id] or { return false }
		return entry.cancel_requested
	}
}

// notify_task_status pushes the current state of a task to the
// `subscriptions/listen` streams that opted into its id.
pub fn (mut s Server) notify_task_status(task_id string) {
	task := s.task(task_id) or { return }
	s.fan_out_task_notification(task)
}

// fan_out_task_notification sends one `notifications/tasks` notification with
// the full task state to every subscription that opted into the task id.
fn (mut s Server) fan_out_task_notification(task Task) {
	s.fan_out_listen_notification('notifications/tasks', encode_task_object(task), task.task_id)
}

// handle_tasks_get serves `tasks/get`.
fn (mut s Server) handle_tasks_get(req Request, ctx Context, scope RequestScope) !HandledRequest {
	request_error := s.tasks_request_error(ctx, scope)
	if request_error.code != 0 {
		return ProtocolError{
			response_error: request_error
			request_id:     req.id
		}
	}
	params := req.decode_params[TaskIdParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	task := s.task(params.task_id) or {
		return ProtocolError{
			response_error: ResponseError{
				code:    invalid_params.code
				message: 'Failed to retrieve task: Task not found'
			}
			request_id:     req.id
		}
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_task_detail(task))
	}
}

// handle_tasks_update serves `tasks/update`: it records the responses for the
// task owner and drops the answered keys from the outstanding requests.
fn (mut s Server) handle_tasks_update(req Request, ctx Context, scope RequestScope) !HandledRequest {
	request_error := s.tasks_request_error(ctx, scope)
	if request_error.code != 0 {
		return ProtocolError{
			response_error: request_error
			request_id:     req.id
		}
	}
	params := req.decode_params[UpdateTaskParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	mut updated := Task{}
	mut found := false
	lock s.state {
		if params.task_id in s.state.tasks {
			mut entry := s.state.tasks[params.task_id]
			entry.input_responses = params.input_responses
			mut task := entry.task
			if task.status == task_status_input_required {
				responses := decode_json_object(params.input_responses)
				mut remaining := decode_json_object(task.input_requests)
				// Unknown or already answered keys are ignored: only
				// outstanding requests are removed.
				for key in responses.keys() {
					remaining.delete(key)
				}
				if remaining.len == 0 {
					task.input_requests = ''
					task.status = task_status_working
				} else {
					task.input_requests = json.encode(remaining)
				}
				task.last_updated_at = task_timestamp()
			}
			entry.task = task
			s.state.tasks[params.task_id] = entry
			updated = task
			found = true
		}
	}
	if !found {
		return ProtocolError{
			response_error: ResponseError{
				code:    invalid_params.code
				message: 'Failed to update task: Task not found'
			}
			request_id:     req.id
		}
	}
	s.fan_out_task_notification(updated)
	return HandledRequest{
		response: response_with_json(req.id, encode_task_ack())
	}
}

// handle_tasks_cancel serves `tasks/cancel`: it records the cancellation
// request and moves a non-terminal task to `cancelled`. Cancellation stays
// cooperative: a worker that finishes first may still complete the task.
fn (mut s Server) handle_tasks_cancel(req Request, ctx Context, scope RequestScope) !HandledRequest {
	request_error := s.tasks_request_error(ctx, scope)
	if request_error.code != 0 {
		return ProtocolError{
			response_error: request_error
			request_id:     req.id
		}
	}
	params := req.decode_params[TaskIdParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	mut updated := Task{}
	mut found := false
	lock s.state {
		if params.task_id in s.state.tasks {
			mut entry := s.state.tasks[params.task_id]
			entry.cancel_requested = true
			mut task := entry.task
			if !task.is_terminal() {
				task.status = task_status_cancelled
				task.input_requests = ''
				task.last_updated_at = task_timestamp()
				entry.task = task
			}
			s.state.tasks[params.task_id] = entry
			updated = entry.task
			found = true
		}
	}
	if !found {
		return ProtocolError{
			response_error: ResponseError{
				code:    invalid_params.code
				message: 'Failed to cancel task: Task not found'
			}
			request_id:     req.id
		}
	}
	s.fan_out_task_notification(updated)
	return HandledRequest{
		response: response_with_json(req.id, encode_task_ack())
	}
}

// tasks_request_error validates that a tasks method may run. A zero code
// means the request may proceed. The extension only exists in 2026-07-28, and
// the client must have declared it on the request.
fn (s &Server) tasks_request_error(ctx Context, scope RequestScope) ResponseError {
	if !s.enable_tasks || !scope.is_2026() {
		return method_not_found
	}
	if !client_declares_extension(ctx.client_capabilities, tasks_extension) {
		return missing_task_capability_error()
	}
	return ResponseError{}
}

// task_required_error reports why a `tools/call` cannot answer with a
// CreateTaskResult. A zero code means it may.
fn (s &Server) task_required_error(ctx Context) ResponseError {
	if ctx.protocol_version != protocol_version_2026_07_28 {
		return ResponseError{
			code:    internal_error.code
			message: 'Tasks require the 2026-07-28 protocol revision.'
		}
	}
	if !s.enable_tasks {
		return ResponseError{
			code:    internal_error.code
			message: 'Tasks are not enabled on this server.'
		}
	}
	if !client_declares_extension(ctx.client_capabilities, tasks_extension) {
		return missing_task_capability_error()
	}
	return ResponseError{}
}

// missing_task_capability_error renders the -32021 error a client that did
// not declare the Tasks extension receives.
fn missing_task_capability_error() ResponseError {
	return ResponseError{
		code:    missing_required_client_capability.code
		message: missing_required_client_capability.message
		data:    '{"requiredCapabilities":{"extensions":{"${tasks_extension}":{}}}}'
	}
}

// client_declares_extension reports whether a capabilities object declares
// the MCP extension `name` under its `extensions` field.
fn client_declares_extension(capabilities string, name string) bool {
	trimmed := capabilities.trim_space()
	if trimmed.len == 0 || trimmed == '{}' {
		return false
	}
	envelope := json.decode_standard[ExtensionCapabilities](trimmed) or { return false }
	return name in envelope.extensions
}

// task_timestamp renders the current time as an ISO 8601 UTC timestamp.
fn task_timestamp() string {
	return time.now().strftime('%Y-%m-%dT%H:%M:%SZ')
}

// decode_json_object decodes `raw` as a JSON object. Anything else, including
// an empty string, yields an empty map.
fn decode_json_object(raw string) map[string]json.Any {
	trimmed := raw.trim_space()
	if trimmed.len < 2 || trimmed[0] != `{` {
		return map[string]json.Any{}
	}
	return json.decode_standard[map[string]json.Any](trimmed) or {
		map[string]json.Any{}
	}
}

// encode_task_fields renders the fields every Task variant carries.
fn encode_task_fields(task Task) []string {
	mut fields := [
		'"taskId":${json.encode(task.task_id)}',
		'"status":${json.encode(task.status)}',
		'"createdAt":${json.encode(task.created_at)}',
		'"lastUpdatedAt":${json.encode(task.last_updated_at)}',
	]
	if task.status_message != '' {
		fields << '"statusMessage":${json.encode(task.status_message)}'
	}
	if ttl := task.ttl_ms {
		fields << '"ttlMs":${ttl}'
	} else {
		// ttlMs is required: null advertises no time limit.
		fields << '"ttlMs":null'
	}
	if interval := task.poll_interval_ms {
		fields << '"pollIntervalMs":${interval}'
	}
	if task.input_requests.trim_space() != '' {
		fields << '"inputRequests":${task.input_requests.trim_space()}'
	} else if task.status == task_status_input_required {
		// The InputRequiredTask variant requires the field, even when empty.
		fields << '"inputRequests":{}'
	}
	if task.result.trim_space() != '' {
		fields << '"result":${task.result.trim_space()}'
	}
	if task.error.trim_space() != '' {
		fields << '"error":${task.error.trim_space()}'
	}
	return fields
}

// encode_task_object renders a DetailedTask, the shape of `notifications/tasks`
// params.
fn encode_task_object(task Task) string {
	return '{${encode_task_fields(task).join(',')}}'
}

// encode_task_detail renders a `tasks/get` result: a DetailedTask tagged with
// `resultType` "complete".
fn encode_task_detail(task Task) string {
	return '{"resultType":"complete",${encode_task_fields(task).join(',')}}'
}

// encode_create_task_result renders the CreateTaskResult a task-augmented
// request answers with, discriminated by `resultType` "task".
fn encode_create_task_result(task Task) string {
	return '{"resultType":"task",${encode_task_fields(task).join(',')}}'
}

// encode_task_ack renders the empty acknowledgement of `tasks/update` and
// `tasks/cancel`.
fn encode_task_ack() string {
	return '{"resultType":"complete"}'
}
