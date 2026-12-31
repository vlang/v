module mcp

import json2 as json
import time

// default_client_task_poll_interval is how long `Client.wait_task` waits
// between two `tasks/get` when the task suggests no `pollIntervalMs`.
const default_client_task_poll_interval = time.second

// Task is a task of the Tasks extension, as a CreateTaskResult or `tasks/get`
// describes it.
pub struct Task {
pub:
	task_id         string
	status          TaskStatus
	status_message  string
	created_at      string
	last_updated_at string
	// ttl_ms is how long after its creation the server keeps the task, none
	// when it keeps it forever.
	ttl_ms ?int
	// poll_interval_ms is the delay between two polls the server suggests, 0
	// when it suggests none.
	poll_interval_ms int
	// result is the raw result of a completed task: what the request that
	// created it would have returned, such as a CallToolResult.
	result string
	// error is the JSON-RPC error of a failed task.
	error ResponseError
	// input_requests maps each key of an input_required task to the raw
	// request (method and params) the client must answer with `update_task`.
	input_requests map[string]string
}

// RawTask reads a task with its optional and polymorphic members raw.
struct RawTask {
	task_id          string @[json: taskId]
	status           string
	status_message   string @[json: statusMessage]
	created_at       string @[json: createdAt]
	last_updated_at  string @[json: lastUpdatedAt]
	ttl_ms           string @[json: ttlMs; raw]
	poll_interval_ms string @[json: pollIntervalMs; raw]
	result           string @[raw]
	error            ResponseError
	input_requests   map[string]json.Any @[json: inputRequests]
}

// decode_task decodes a CreateTaskResult, a `tasks/get` result or the params
// of `notifications/tasks`.
pub fn decode_task(task_json string) !Task {
	raw := json.decode_standard[RawTask](task_json.trim_space()) or {
		return error('mcp: malformed task: ${err.msg()}')
	}
	if raw.task_id == '' {
		return error('mcp: malformed task: no `taskId`')
	}
	status := parse_task_status(raw.status) or {
		return error('mcp: malformed task: unknown status `${raw.status}`')
	}
	ttl := raw.ttl_ms.trim_space()
	mut input_requests := map[string]string{}
	for key, request in raw.input_requests {
		input_requests[key] = json.encode(request)
	}
	return Task{
		task_id:          raw.task_id
		status:           status
		status_message:   raw.status_message
		created_at:       raw.created_at
		last_updated_at:  raw.last_updated_at
		ttl_ms:           if ttl == '' || ttl == null.str() { none } else { ttl.int() }
		poll_interval_ms: raw.poll_interval_ms.trim_space().int()
		result:           raw.result.trim_space()
		error:            raw.error
		input_requests:   input_requests
	}
}

// task returns the task a CreateTaskResult answer describes, or none when the
// response is not one, or is a malformed one: `decode_task` tells why.
pub fn (resp Response) task() ?Task {
	if resp.error.code != 0 || result_type_of(resp.result) != result_type_task {
		return none
	}
	return decode_task(resp.result) or { none }
}

// TaskIdParams are the params of `tasks/get` and `tasks/cancel`.
struct TaskIdParams {
	task_id string @[json: taskId]
}

// check_tasks fails unless the client can send `tasks/*` requests: it speaks
// 2026-07-28 and declares the Tasks extension.
fn (mut c Client) check_tasks() ! {
	c.ensure_initialized()!
	if !c.is_stateless_2026() {
		return error('mcp.Client: tasks need the 2026-07-28 protocol')
	}
	if !c.declares_extension(tasks_extension) {
		return error('mcp.Client: tasks need the `${tasks_extension}` extension (ClientConfig.enable_tasks)')
	}
}

// get_task calls `tasks/get` and returns the current state of a task.
pub fn (mut c Client) get_task(task_id string) !Task {
	return c.get_task_with(task_id, RequestOptions{})
}

fn (mut c Client) get_task_with(task_id string, opts RequestOptions) !Task {
	c.check_tasks()!
	response := c.request_message('tasks/get', TaskIdParams{ task_id: task_id }, opts)!
	if response.error.code != 0 {
		return response.error.err()
	}
	return decode_task(response.result)
}

// update_task calls `tasks/update` with answers to outstanding input requests
// of a task. `input_responses` maps each key of `Task.input_requests` to the
// raw JSON result answering it (an ElicitResult, a CreateMessageResult or a
// ListRootsResult). The server may apply them after it acknowledges.
pub fn (mut c Client) update_task(task_id string, input_responses map[string]string) ! {
	c.update_task_with(task_id, input_responses, RequestOptions{})!
}

fn (mut c Client) update_task_with(task_id string, input_responses map[string]string, opts RequestOptions) ! {
	c.check_tasks()!
	mut entries := []string{cap: input_responses.len}
	for key, answer in input_responses {
		entries << '${json.encode(key)}:${answer}'
	}
	params := '{"taskId":${json.encode(task_id)},"inputResponses":{${entries.join(',')}}}'
	response := c.send_request(Request{
		id:     encode_id(c.next_request_id())
		method: 'tasks/update'
		params: params
	}, opts)!
	if response.error.code != 0 {
		return response.error.err()
	}
}

// cancel_task calls `tasks/cancel`. Cancellation is cooperative: the task may
// still end otherwise, which a later `get_task` shows.
pub fn (mut c Client) cancel_task(task_id string) ! {
	c.cancel_task_with(task_id, RequestOptions{})!
}

fn (mut c Client) cancel_task_with(task_id string, opts RequestOptions) ! {
	c.check_tasks()!
	response := c.request_message('tasks/cancel', TaskIdParams{ task_id: task_id }, opts)!
	if response.error.code != 0 {
		return response.error.err()
	}
}

// TaskWaitOptions tunes `Client.wait_task`.
@[params]
pub struct TaskWaitOptions {
pub:
	// timeout bounds the whole wait when positive: every poll, update and
	// pause between two polls included.
	timeout time.Duration
}

// TaskTimeoutError reports a task that did not end within the timeout of
// `Client.wait_task` or `Client.call_tool`.
pub struct TaskTimeoutError {
	Error
pub:
	task_id string
	timeout time.Duration
	// cancelled tells that the client sent `tasks/cancel` for the task, as
	// `call_tool` does.
	cancelled bool
}

// msg returns the error message.
pub fn (err TaskTimeoutError) msg() string {
	cancelled := if err.cancelled { ', and was cancelled' } else { '' }
	return 'mcp.Client: task ${err.task_id} did not end within ${err.timeout}${cancelled}'
}

// wait_task polls `tasks/get` until the task ends, and returns its final
// state. It waits the `pollIntervalMs` the task suggests between two polls
// (one second when it suggests none), and answers the requests of an
// input_required task through `tasks/update` with the handlers of
// `ClientConfig` (`elicitation_handler`, `sampling_handler`,
// `roots_handler`), each key once. It fails when a request has no handler,
// when the task outlives its `ttlMs`, and with a `TaskTimeoutError` when
// `opts.timeout` expires. The task keeps running then: cancel it with
// `cancel_task` if its result is no longer wanted.
pub fn (mut c Client) wait_task(task_id string, opts TaskWaitOptions) !Task {
	return c.wait_task_since(task_id, opts.timeout, time.now())
}

// Compute the remaining budget afresh before each request. A poll and
// the input handler can consume the entire budget before tasks/update.
fn task_round_trip(task_id string, configured time.Duration, timeout time.Duration, started time.Time) !RequestOptions {
	if timeout <= 0 {
		return RequestOptions{}
	}
	left := timeout - time.since(started)
	if left <= 0 {
		return TaskTimeoutError{
			task_id: task_id
			timeout: timeout
		}
	}
	return RequestOptions{
		timeout: if configured > 0 && configured < left { configured } else { left }
	}
}

// wait_task_since is `wait_task` with a `timeout` that runs since `started`.
// Each round trip is bounded by the time left, when it is shorter than
// `ClientConfig.request_timeout`.
fn (mut c Client) wait_task_since(task_id string, timeout time.Duration, started time.Time) !Task {
	bounded := timeout > 0
	mut answered := map[string]bool{}
	for {
		round_trip := task_round_trip(task_id, c.config.request_timeout, timeout, started)!
		task := c.get_task_with(task_id, round_trip) or {
			return task_wait_error(err, task_id, timeout, started)
		}
		if task.status.is_terminal() {
			return task
		}
		if task.status == .input_required {
			mut responses := map[string]string{}
			for key, request in task.input_requests {
				if key in answered {
					continue
				}
				responses[key] = c.answer_input_request(request) or {
					return error('mcp.Client: no handler registered for the task input request `${key}`')
				}
			}
			if responses.len != 0 {
				update := task_round_trip(task_id, c.config.request_timeout, timeout, started)!
				c.update_task_with(task_id, responses, update) or {
					return task_wait_error(err, task_id, timeout, started)
				}
				for key, _ in responses {
					answered[key] = true
				}
			}
		}
		elapsed := time.since(started)
		if ttl := task.ttl_ms {
			if ttl > 0 && elapsed.milliseconds() >= ttl {
				return error('mcp.Client: task ${task_id} outlived its ttl of ${ttl} ms')
			}
		}
		mut pause := if task.poll_interval_ms > 0 {
			task.poll_interval_ms * time.millisecond
		} else {
			default_client_task_poll_interval
		}
		if bounded && pause > timeout - elapsed {
			// The next loop then reports the timeout without overshooting it.
			pause = timeout - elapsed
		}
		if pause > 0 {
			time.sleep(pause)
		}
	}
	return error('mcp.Client: task loop exited unexpectedly')
}

// task_wait_error turns the timeout of a round trip that used up the time left
// to wait for a task into a TaskTimeoutError, and passes any other error
// through.
fn task_wait_error(err IError, task_id string, timeout time.Duration, started time.Time) IError {
	if err is RequestTimeoutError && timeout > 0 && time.since(started) >= timeout {
		return TaskTimeoutError{
			task_id: task_id
			timeout: timeout
		}
	}
	return err
}

// call_tool calls `tools/call` and returns the tool's result. MRTR input
// requests are answered as for any request, and when the server answers with a
// task, the call waits for it through `wait_task` and returns the result it
// completed with. A malformed task, a failed task (with its JSON-RPC error) and
// a cancelled one are errors. A positive `opts.timeout` bounds the whole call,
// the wait for the task included, and fails it with a `TaskTimeoutError`. When
// the wait fails, the call cancels the task, whose id the caller never sees.
pub fn (mut c Client) call_tool(name string, arguments string, opts RequestOptions) !ToolResult {
	started := time.now()
	args := if arguments.trim_space() == '' { '{}' } else { arguments.trim_space() }
	response := c.send_request(Request{
		id:     encode_id(c.next_request_id())
		method: 'tools/call'
		params: '{"name":${json.encode(name)},"arguments":${args}}'
	}, opts)!
	if response.error.code != 0 {
		return response.error.err()
	}
	// send_request only returns a task to a 2026-07-28 client that declared the
	// extension.
	if !c.is_stateless_2026() || result_type_of(response.result) != result_type_task {
		return decode_value[ToolResult](response.result)
	}
	created := decode_task(response.result)!
	timeout := if opts.timeout > 0 { opts.timeout } else { time.Duration(0) }
	task := c.wait_task_since(created.task_id, timeout, started) or {
		mut cancelled := true
		c.cancel_task_with(created.task_id, RequestOptions{ timeout: cancel_timeout }) or {
			cancelled = false
		}
		if err is TaskTimeoutError {
			return TaskTimeoutError{
				task_id:   err.task_id
				timeout:   err.timeout
				cancelled: cancelled
			}
		}
		return err
	}
	match task.status {
		.completed {
			return decode_value[ToolResult](task.result)
		}
		.failed {
			return task.error.err()
		}
		else {
			return error('mcp.Client: task ${task.task_id} was cancelled')
		}
	}
}
