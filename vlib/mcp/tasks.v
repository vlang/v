module mcp

import crypto.rand
import encoding.hex
import json2 as json
import time

// tasks_extension is the identifier of the MCP Tasks extension (SEP-2663).
pub const tasks_extension = 'io.modelcontextprotocol/tasks'

// task_methods are the methods of the Tasks extension. `tasks/result` and
// `tasks/list` belonged to the experimental 2025-11-25 tasks and are gone.
const task_methods = ['tasks/get', 'tasks/update', 'tasks/cancel']

// removed_task_methods are the methods of the 2025-11-25 tasks that the Tasks
// extension removed. A request for one answers -32601 whatever its headers.
const removed_task_methods = ['tasks/result', 'tasks/list']

// default_task_ttl_ms is the `ttlMs` of a new task when
// `ServerConfig.task_ttl_ms` is left alone: one hour.
const default_task_ttl_ms = 3_600_000

// default_task_poll_interval_ms is the `pollIntervalMs` hint of a new task
// when `ServerConfig.task_poll_interval_ms` is left alone.
const default_task_poll_interval_ms = 500

// task_id_attempts bounds how many fresh ids a new task draws before giving up
// on an id that no stored task already holds.
const task_id_attempts = 8

// task_supports are the values `ToolExecution.task_support` accepts.
const task_supports = ['', 'forbidden', 'optional', 'required']

// TaskStatus is the status of a task of the Tasks extension.
pub enum TaskStatus {
	working
	input_required
	completed
	failed
	cancelled
}

// str returns the wire name of a task status.
pub fn (status TaskStatus) str() string {
	return match status {
		.working { 'working' }
		.input_required { 'input_required' }
		.completed { 'completed' }
		.failed { 'failed' }
		.cancelled { 'cancelled' }
	}
}

// is_terminal reports whether a task in this status can no longer change:
// `completed`, `failed` and `cancelled`.
pub fn (status TaskStatus) is_terminal() bool {
	return status in [.completed, .failed, .cancelled]
}

// parse_task_status decodes the wire name of a task status.
pub fn parse_task_status(value string) ?TaskStatus {
	return match value {
		'working' { TaskStatus.working }
		'input_required' { TaskStatus.input_required }
		'completed' { TaskStatus.completed }
		'failed' { TaskStatus.failed }
		'cancelled' { TaskStatus.cancelled }
		else { none }
	}
}

// RunAsTask is the sentinel a tool handler returns, usually through
// `Context.run_as_task`, to answer a 2026-07-28 `tools/call` with a task
// instead of a result. The server creates the task, answers the request with a
// CreateTaskResult and calls the handler again in the background, with
// `Context.task_id` set. It only works when `Context.can_run_as_task` holds.
pub struct RunAsTask {
pub:
	// status_message is the `statusMessage` of the new task; empty omits it.
	status_message string
	// ttl_ms overrides `ServerConfig.task_ttl_ms` for this task when positive.
	ttl_ms int
	// poll_interval_ms overrides `ServerConfig.task_poll_interval_ms` for this
	// task when positive.
	poll_interval_ms int
}

fn (err RunAsTask) msg() string {
	return 'mcp: this request must run as a task'
}

fn (err RunAsTask) code() int {
	return 0
}

// can_run_as_task reports whether the handler may answer this request with a
// task through `run_as_task`: the server enables tasks, the tool's
// `execution.task_support` is `optional` or `required`, the 2026-07-28 request
// declares the Tasks extension in its client capabilities, and the handler is
// not already running inside a task.
pub fn (ctx Context) can_run_as_task() bool {
	return ctx.task_capable && ctx.task_id == ''
}

// run_as_task returns the sentinel that turns this request into a task (see
// `RunAsTask`). A handler returns it when `can_run_as_task` holds, typically
// after gathering its input through MRTR, and does the work when it is called
// again inside the task:
//
// ```v ignore
// if ctx.can_run_as_task() {
// 	return ctx.run_as_task()
// }
// ```
pub fn (ctx Context) run_as_task() RunAsTask {
	return RunAsTask{}
}

// set_task_message sets the `statusMessage` a client sees on `tasks/get` while
// the task of this handler is working, e.g. to describe its progress. It does
// nothing outside a task, or once the task has ended.
pub fn (ctx Context) set_task_message(message string) {
	if isnil(ctx.server) || ctx.task_id == '' {
		return
	}
	mut server := ctx.server
	server.update_task_message(ctx.task_id, message)
}

// TaskInvocation is what a task needs to call its tool handler again.
struct TaskInvocation {
	tool                string
	arguments           string
	request_id          string
	transport           SessionTransport
	protocol_version    string
	client_info         Implementation
	client_capabilities string
	traceparent         string
	tracestate          string
	baggage             string
	// caller is the identity of the request that created the task, the only
	// one that can reach it (see `ServerConfig.caller_identity`).
	caller string
}

// TaskRecord is the server state of one task.
struct TaskRecord {
mut:
	id               string
	status           TaskStatus
	status_message   string
	created_at       time.Time
	updated_at       time.Time
	ttl_ms           int
	poll_interval_ms int
	// result is the raw CallToolResult of a completed task.
	result string
	// error is the JSON-RPC error of a failed task.
	error ResponseError
	// input_requests holds the outstanding requests of an input_required task.
	input_requests map[string]string
	// answered marks every `inputRequests` key the client answered: a key is
	// never asked for again.
	answered map[string]bool
	// responses holds every answer the handler reads back through the
	// `take_*` helpers: those of the MRTR rounds before the task, then those
	// of `tasks/update`.
	responses map[string]string
	// request_state is the `requestState` the handler sees when it is called
	// again: that of the MRTR retry that created the task, then the one its
	// last request for input carried.
	request_state string
	invocation    TaskInvocation
	// revision counts the changes of the task. A `notifications/tasks` built
	// at an older revision than the stored one is stale.
	revision u64
}

// TaskNotice is a `notifications/tasks` to send: the `DetailedTask` of a task
// as one change left it.
struct TaskNotice {
	task_id  string
	revision u64
	detailed string
}

// changed counts a change of the task and returns the notice to send about
// it. The caller holds the state lock, and stores the record afterwards.
fn (mut record TaskRecord) changed() TaskNotice {
	record.revision++
	return TaskNotice{
		task_id:  record.id
		revision: record.revision
		detailed: record.encode_detailed()
	}
}

// is_expired reports whether the task outlived its TTL at `now`.
fn (record TaskRecord) is_expired(now time.Time) bool {
	return record.ttl_ms > 0 && (now - record.created_at).milliseconds() >= record.ttl_ms
}

// encode_task_fields renders the members of the schema's `Task`.
fn (record TaskRecord) encode_task_fields() []string {
	mut fields := ['"taskId":${json.encode(record.id)}', '"status":"${record.status}"']
	if record.status_message != '' {
		fields << '"statusMessage":${json.encode(record.status_message)}'
	}
	fields << '"createdAt":${json.encode(record.created_at.format_rfc3339())}'
	fields << '"lastUpdatedAt":${json.encode(record.updated_at.format_rfc3339())}'
	fields << if record.ttl_ms > 0 { '"ttlMs":${record.ttl_ms}' } else { '"ttlMs":null' }
	if record.poll_interval_ms > 0 {
		fields << '"pollIntervalMs":${record.poll_interval_ms}'
	}
	return fields
}

// encode_create_task_result renders the CreateTaskResult answering the request
// that created the task.
fn (record TaskRecord) encode_create_task_result() string {
	mut fields := ['"resultType":"${result_type_task}"']
	fields << record.encode_task_fields()
	return '{${fields.join(',')}}'
}

// encode_detailed renders the schema's `DetailedTask`: the task plus the
// result, error or outstanding requests of its status.
fn (record TaskRecord) encode_detailed() string {
	mut fields := record.encode_task_fields()
	match record.status {
		.completed {
			fields << '"result":${record.result}'
		}
		.failed {
			fields << '"error":${encode_response_error(record.error)}'
		}
		.input_required {
			mut entries := []string{cap: record.input_requests.len}
			for key, request in record.input_requests {
				entries << '${json.encode(key)}:${request}'
			}
			fields << '"inputRequests":{${entries.join(',')}}'
		}
		else {}
	}
	return '{${fields.join(',')}}'
}

// declares_tasks reports whether client capabilities declare the Tasks
// extension.
fn declares_tasks(client_capabilities string) bool {
	trimmed := client_capabilities.trim_space()
	if trimmed.len == 0 {
		return false
	}
	capabilities := json.decode_standard[ExtensionCapabilities](trimmed) or { return false }
	return tasks_extension in capabilities.extensions
}

// missing_tasks_capability is the -32021 error answering a client that needs
// the Tasks extension but did not declare it.
fn missing_tasks_capability(request_id string) ProtocolError {
	return ProtocolError{
		response_error: ResponseError{
			code:    missing_required_client_capability.code
			message: missing_required_client_capability.message
			data:    '{"requiredCapabilities":{"extensions":{"${tasks_extension}":{}}}}'
		}
		request_id:     request_id
	}
}

// task_not_found is the -32602 error for a `taskId` the server does not know,
// or no longer knows because its TTL elapsed.
fn task_not_found(request_id string, action string) ProtocolError {
	return ProtocolError{
		response_error: ResponseError{
			code:    invalid_params.code
			message: 'Failed to ${action} task: Task not found'
		}
		request_id:     request_id
	}
}

// check_task_support validates `ToolExecution.task_support`.
fn check_task_support(tool Tool) ! {
	if tool.execution.task_support !in task_supports {
		return error('mcp.Server.add_tool: `${tool.name}` has an unknown task_support `${tool.execution.task_support}`')
	}
}

// task_capable reports whether a `tools/call` of `tool` may run as a task:
// tasks are enabled, the request runs on 2026-07-28 and declares the
// extension, and the tool supports tasks.
fn (s &Server) task_capable(tool Tool, ctx Context) bool {
	return s.tasks_apply(ctx) && tool.execution.task_support in ['optional', 'required']
		&& declares_tasks(ctx.client_capabilities)
}

// tasks_apply reports whether the Tasks extension applies to a request: it is
// enabled and the request runs on 2026-07-28, the only revision defining it.
fn (s &Server) tasks_apply(ctx Context) bool {
	return s.enable_tasks && ctx.protocol_version == protocol_version_2026_07_28
}

// create_tool_task stores a new working task for a `tools/call` whose handler
// returned `spec`, starts the handler again inside it, and answers with the
// CreateTaskResult. The task is stored before the answer is built, so a
// `tasks/get` sent as soon as the client reads the answer finds it.
fn (mut s Server) create_tool_task(req Request, ctx Context, tool string, arguments string, spec RunAsTask) !HandledRequest {
	now := time.utc()
	mut record := TaskRecord{
		status:           .working
		status_message:   spec.status_message
		created_at:       now
		updated_at:       now
		ttl_ms:           if spec.ttl_ms > 0 { spec.ttl_ms } else { s.task_ttl_ms }
		poll_interval_ms: if spec.poll_interval_ms > 0 {
			spec.poll_interval_ms
		} else {
			s.task_poll_interval_ms
		}
		responses:        ctx.input_responses.clone()
		request_state:    ctx.request_state
		answered:         map[string]bool{}
		input_requests:   map[string]string{}
		invocation:       TaskInvocation{
			tool:                tool
			arguments:           arguments
			request_id:          req.id
			transport:           ctx.transport
			protocol_version:    ctx.protocol_version
			client_info:         ctx.client_info
			client_capabilities: ctx.client_capabilities
			traceparent:         ctx.traceparent
			tracestate:          ctx.tracestate
			baggage:             ctx.baggage
			caller:              ctx.caller
		}
	}
	lock s.state {
		purge_expired_tasks(mut s.state, now)
		store_new_task(mut s.state, mut record, new_task_id)!
	}
	spawn s.run_task(record.id)
	return HandledRequest{
		response: response_with_json(req.id, record.encode_create_task_result())
	}
}

// new_task_id returns a random UUIDv4 whose 122 random bits come from
// `crypto.rand`, so that a third party can neither guess nor enumerate the id
// of a task, as SEP-2663 requires.
fn new_task_id() !string {
	mut b := rand.bytes(16)!
	b[6] = (b[6] & 0x0f) | 0x40
	b[8] = (b[8] & 0x3f) | 0x80
	h := hex.encode(b)
	return '${h[0..8]}-${h[8..12]}-${h[12..16]}-${h[16..20]}-${h[20..32]}'
}

// store_new_task gives `record` an id drawn from `next_id` that no stored task
// holds, and stores it. It never replaces a stored task: it fails when
// `task_id_attempts` draws all hit one.
fn store_new_task(mut state ServerState, mut record TaskRecord, next_id fn () !string) ! {
	for _ in 0 .. task_id_attempts {
		id := next_id()!
		if id !in state.tasks {
			record.id = id
			state.tasks[id] = record
			return
		}
	}
	return error('mcp: could not draw an unused task id')
}

// purge_expired_tasks forgets the tasks whose TTL elapsed. A handler still
// running for one of them sees `is_cancelled` turn true.
fn purge_expired_tasks(mut state ServerState, now time.Time) {
	mut expired := []string{}
	for id, record in state.tasks {
		if record.is_expired(now) {
			expired << id
		}
	}
	for id in expired {
		state.tasks.delete(id)
	}
}

// run_task calls the tool handler of a working task, and settles the task with
// what it returns. It runs on a thread of its own: once when the task is
// created, then again each time `tasks/update` answers every outstanding
// request of an input_required task.
fn (mut s Server) run_task(task_id string) {
	mut invocation := TaskInvocation{}
	mut responses := map[string]string{}
	mut request_state := ''
	lock s.state {
		record := s.state.tasks[task_id] or { return }
		if record.status != .working {
			return
		}
		invocation = record.invocation
		responses = record.responses.clone()
		request_state = record.request_state
	}
	entry := s.tools[invocation.tool] or {
		s.settle_task_error(task_id, invocation, internal_error_with('tool `${invocation.tool}` is gone'))
		return
	}
	ctx := Context{
		request_id:          invocation.request_id
		method:              'tools/call'
		transport:           invocation.transport
		protocol_version:    invocation.protocol_version
		client_info:         invocation.client_info
		client_capabilities: invocation.client_capabilities
		traceparent:         invocation.traceparent
		tracestate:          invocation.tracestate
		baggage:             invocation.baggage
		input_responses:     responses
		request_state:       request_state
		task_id:             task_id
		caller:              invocation.caller
		server:              unsafe { s }
	}
	result := entry.handler(ctx, invocation.arguments) or {
		s.settle_task_error(task_id, invocation, err)
		return
	}
	s.settle_task(task_id, fn [result] (mut record TaskRecord) {
		record.status = .completed
		record.result = '{"resultType":"complete",${encode_tool_result(result)[1..]}'
	})
}

// settle_task_error settles a task whose handler failed with `err`, the way
// the request itself would have been answered: a JSON-RPC error fails the
// task, a request for input parks it in input_required, and any other error is
// a tool error, so the task completes with `isError` set.
fn (mut s Server) settle_task_error(task_id string, invocation TaskInvocation, err IError) {
	if err is InputRequired {
		input := err as InputRequired
		if input.input_requests.len == 0 {
			s.fail_task(task_id, internal_error_with('a task asks for input through `inputRequests` only'))
			return
		}
		check_input_required(input, 'tools/call', invocation.client_capabilities) or {
			s.fail_task(task_id, normalize_response_error(err))
			return
		}
		s.park_task(task_id, input.input_requests, input.request_state)
		return
	}
	if err is RunAsTask {
		s.fail_task(task_id, internal_error_with('`${invocation.tool}` already runs as a task'))
		return
	}
	if err is ProtocolError || err is ResponseError {
		s.fail_task(task_id, normalize_response_error(err))
		return
	}
	message := err.msg()
	s.settle_task(task_id, fn [message] (mut record TaskRecord) {
		record.status = .completed
		record.result = '{"resultType":"complete",${encode_tool_result(tool_error_result(message))[1..]}'
	})
}

// fail_task settles a task as failed with a JSON-RPC error.
fn (mut s Server) fail_task(task_id string, failure ResponseError) {
	s.settle_task(task_id, fn [failure] (mut record TaskRecord) {
		record.status = .failed
		record.error = failure
		record.status_message = failure.message
	})
}

// park_task moves a working task to input_required with the requests its
// handler asked for, and keeps `request_state` for the next call of the
// handler. A key the client already answered cannot be asked for again, so
// asking for one fails the task.
fn (mut s Server) park_task(task_id string, input_requests map[string]string, request_state string) {
	requests := input_requests.clone()
	s.settle_task(task_id, fn [requests, request_state] (mut record TaskRecord) {
		for key, _ in requests {
			if key in record.answered {
				record.status = .failed
				record.error = internal_error_with('input request `${key}` was already answered')
				record.status_message = record.error.message
				return
			}
		}
		record.status = .input_required
		record.input_requests = requests.clone()
		record.request_state = request_state
	})
}

// settle_task applies `change` to a working task. A task that ended meanwhile,
// cancelled or expired, keeps its state: the outcome of its handler is dropped.
fn (mut s Server) settle_task(task_id string, change fn (mut record TaskRecord)) {
	mut notice := TaskNotice{}
	lock s.state {
		mut record := s.state.tasks[task_id] or { return }
		if record.status != .working {
			return
		}
		change(mut record)
		record.updated_at = time.utc()
		notice = record.changed()
		s.state.tasks[task_id] = record
	}
	s.notify_task(notice)
}

// notify_task sends `notifications/tasks` with the `DetailedTask` of a task
// that changed to the listen subscriptions that asked for it. It must be
// called without holding the state lock. The notice is built under the lock,
// but sent after it, so a newer change of the task can overtake it: each
// stream then gets it only while the task is still at its revision (see
// `is_current_task_notice`), and never a state older than one it already got.
fn (mut s Server) notify_task(notice TaskNotice) {
	if notice.detailed == '' {
		return
	}
	s.fan_out_listen_notification('notifications/tasks', notice.detailed, notice.task_id,
		notice.revision)
}

// is_current_task_notice reports whether the `notifications/tasks` of task
// `task_id` built at `revision` still shows the stored task: no change came
// after it, and the task did not expire. The caller holds the state lock.
fn is_current_task_notice(mut state ServerState, task_id string, revision u64) bool {
	record := state.tasks[task_id] or { return false }
	return record.revision == revision
}

// known_task_ids keeps the ids of `task_ids` that name a task of the server
// that `caller` can reach.
fn (s &Server) known_task_ids(task_ids []string, caller string) []string {
	if !s.enable_tasks || task_ids.len == 0 {
		return []string{}
	}
	now := time.utc()
	mut known := []string{cap: task_ids.len}
	rlock s.state {
		for id in task_ids {
			if record := s.state.tasks[id] {
				if !record.is_expired(now) && record.invocation.caller == caller
					&& id !in known {
					known << id
				}
			}
		}
	}
	return known
}

// update_task_message sets the `statusMessage` of a working task.
fn (mut s Server) update_task_message(task_id string, message string) {
	s.settle_task(task_id, fn [message] (mut record TaskRecord) {
		record.status_message = message
	})
}

// is_task_cancelled reports whether a task was cancelled, or is gone.
fn (s &Server) is_task_cancelled(task_id string) bool {
	rlock s.state {
		record := s.state.tasks[task_id] or { return true }
		return record.status == .cancelled
	}
	return true
}

// cancel_all_tasks cancels every task that has not ended, so that their
// handlers see `is_cancelled` turn true.
fn (mut s Server) cancel_all_tasks() {
	mut notices := []TaskNotice{}
	lock s.state {
		now := time.utc()
		for _, mut record in s.state.tasks {
			if !record.status.is_terminal() {
				record.status = .cancelled
				record.status_message = 'The server shut down.'
				record.input_requests = map[string]string{}
				record.updated_at = now
				notices << record.changed()
			}
		}
	}
	for notice in notices {
		s.notify_task(notice)
	}
}

// TaskRequestParams reads the params of a `tasks/*` request raw, so that a
// value of the wrong type is told apart from an absent one.
struct TaskRequestParams {
	task_id         string @[json: taskId; raw]
	input_responses string @[json: inputResponses; raw]
}

// decode_task_params reads `params.taskId`, which every `tasks/*` request
// needs, and `params.inputResponses` raw.
fn decode_task_params(req Request) !TaskRequestParams {
	params := decode_optional_params[TaskRequestParams](req.params) or {
		return invalid_params_error(req.id, 'params must be an object')
	}
	raw_id := params.task_id.trim_space()
	if raw_id.len < 2 || raw_id[0] != `"` {
		return invalid_params_error(req.id, '`taskId` must be a string')
	}
	task_id := json.decode_standard[string](raw_id) or {
		return invalid_params_error(req.id, '`taskId` must be a string')
	}
	return TaskRequestParams{
		task_id:         task_id
		input_responses: params.input_responses.trim_space()
	}
}

// handle_task_request serves `tasks/get`, `tasks/update` and `tasks/cancel`.
// They exist only on 2026-07-28 when tasks are enabled, and only for a request
// declaring the extension.
fn (mut s Server) handle_task_request(req Request, ctx Context) !HandledRequest {
	if !s.tasks_apply(ctx) {
		return ProtocolError{
			response_error: method_not_found
			request_id:     req.id
		}
	}
	if !declares_tasks(ctx.client_capabilities) {
		return missing_tasks_capability(req.id)
	}
	params := decode_task_params(req)!
	action := match req.method {
		'tasks/get' { 'retrieve' }
		'tasks/update' { 'update' }
		else { 'cancel' }
	}
	if !s.task_reachable_by(params.task_id, ctx.caller) {
		// Another caller's task is not found either, so that its existence
		// does not leak.
		return task_not_found(req.id, action)
	}
	return match req.method {
		'tasks/get' { s.handle_tasks_get(req, params.task_id) }
		'tasks/update' { s.handle_tasks_update(req, params) }
		else { s.handle_tasks_cancel(req, params.task_id) }
	}
}

// task_reachable_by reports whether `caller` may reach the task `task_id`:
// the task was created by that caller, or does not exist.
fn (s &Server) task_reachable_by(task_id string, caller string) bool {
	rlock s.state {
		record := s.state.tasks[task_id] or { return true }
		return record.invocation.caller == caller
	}
	return false
}

// handle_tasks_get answers the current `DetailedTask`.
fn (mut s Server) handle_tasks_get(req Request, task_id string) !HandledRequest {
	now := time.utc()
	mut detailed := ''
	lock s.state {
		purge_expired_tasks(mut s.state, now)
		record := s.state.tasks[task_id] or { return task_not_found(req.id, 'retrieve') }
		detailed = record.encode_detailed()
	}
	return HandledRequest{
		response: response_with_json(req.id, detailed)
	}
}

// input_response_kind names the answer an outstanding input request calls
// for, by its method: an ElicitResult for `elicitation/create`, a
// CreateMessageResult for `sampling/createMessage` and a ListRootsResult for
// `roots/list`, the only methods a stored request can have.
fn input_response_kind(request string) (InputResponseKind, string) {
	probe := json.decode_standard[InputRequestProbe](request) or { InputRequestProbe{} }
	return match probe.method {
		'sampling/createMessage' { InputResponseKind.sampling, 'CreateMessageResult' }
		'roots/list' { InputResponseKind.roots, 'ListRootsResult' }
		else { InputResponseKind.elicit, 'ElicitResult' }
	}
}

// handle_tasks_update hands answers to the outstanding requests of a task.
// Answers to keys that are not outstanding are ignored, so an update that
// answers none of them changes nothing. Once every outstanding request is
// answered, the task works again and its handler is called with all the
// answers.
fn (mut s Server) handle_tasks_update(req Request, params TaskRequestParams) !HandledRequest {
	if params.input_responses == '' || params.input_responses == null.str() {
		return invalid_params_error(req.id, '`inputResponses` is required')
	}
	answers := json.decode_standard[json.Any](params.input_responses) or {
		return invalid_params_error(req.id, '`inputResponses` is not valid JSON')
	}
	if answers !is map[string]json.Any {
		return invalid_params_error(req.id, '`inputResponses` must be an object')
	}
	now := time.utc()
	mut resume := false
	mut notice := TaskNotice{}
	lock s.state {
		purge_expired_tasks(mut s.state, now)
		mut record := s.state.tasks[params.task_id] or {
			return task_not_found(req.id, 'update')
		}
		if record.status == .input_required
			&& answers.as_map().keys().any(it in record.input_requests) {
			// Every outstanding answer is checked before any is kept: the
			// maps of `record` are shared with the stored task, so a
			// rejected update must not reach them.
			for key, answer in answers.as_map() {
				request := record.input_requests[key] or { continue }
				kind, expected := input_response_kind(request)
				if !is_input_response(answer, kind) {
					return invalid_params_error(req.id, '`inputResponses.${key}` is not the ${expected} its request calls for')
				}
			}
			for key, answer in answers.as_map() {
				if key !in record.input_requests {
					continue
				}
				record.responses[key] = json.encode(answer)
				record.answered[key] = true
				record.input_requests.delete(key)
			}
			if record.input_requests.len == 0 {
				record.status = .working
				resume = true
			}
			record.updated_at = time.utc()
			notice = record.changed()
			s.state.tasks[params.task_id] = record
		}
	}
	s.notify_task(notice)
	if resume {
		spawn s.run_task(params.task_id)
	}
	return HandledRequest{
		response: response_with_json(req.id, empty_object.str())
	}
}

// handle_tasks_cancel cancels a task that has not ended. Cancelling an ended
// task is acknowledged too, and changes nothing. The handler of a working task
// sees `is_cancelled` turn true, and what it returns is dropped.
fn (mut s Server) handle_tasks_cancel(req Request, task_id string) !HandledRequest {
	now := time.utc()
	mut notice := TaskNotice{}
	lock s.state {
		purge_expired_tasks(mut s.state, now)
		mut record := s.state.tasks[task_id] or { return task_not_found(req.id, 'cancel') }
		if !record.status.is_terminal() {
			record.status = .cancelled
			record.status_message = 'The task was cancelled by the client.'
			record.input_requests = map[string]string{}
			record.updated_at = time.utc()
			notice = record.changed()
			s.state.tasks[task_id] = record
		}
	}
	s.notify_task(notice)
	return HandledRequest{
		response: response_with_json(req.id, empty_object.str())
	}
}
