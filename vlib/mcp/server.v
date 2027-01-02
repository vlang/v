module mcp

import json2 as json
import io
import net.http
import os
import sync
import time
import uuid

const default_server_name = 'v.mcp.server'
const default_server_version = 'dev'
const default_http_path = '/mcp'
const default_list_page_size = 50
const default_max_sessions = 4096
const default_session_ttl_ms = 30 * 60 * 1000
const completion_values_limit = 100
const stdio_session_id = 'stdio'
const event_log_capacity = 1024
// default_supported_versions are the protocol revisions a server speaks when
// `ServerConfig.supported_versions` is left empty.
const default_supported_versions = [protocol_version_2025_11_25, protocol_version_2026_07_28]
// Request headers introduced by 2026-07-28. A Streamable HTTP POST MUST carry
// `Mcp-Method` (the JSON-RPC method) and, for the methods that address a named
// tool, resource or prompt, `Mcp-Name`.
const mcp_method_header = 'Mcp-Method'
const mcp_name_header = 'Mcp-Name'
// Reserved `_meta` keys carrying the per-request protocol state in 2026-07-28.
// `MetaPayload` decodes them with tags spelled out literally, because a struct
// tag cannot reference a constant.
const meta_protocol_version_key = 'io.modelcontextprotocol/protocolVersion'
const meta_client_info_key = 'io.modelcontextprotocol/clientInfo'
const meta_client_capabilities_key = 'io.modelcontextprotocol/clientCapabilities'
const meta_log_level_key = 'io.modelcontextprotocol/logLevel'
// stateless_cacheable_methods are the methods whose results are CacheableResult
// in 2026-07-28 and therefore carry `ttlMs` and `cacheScope`.
const stateless_cacheable_methods = ['tools/list', 'prompts/list', 'resources/list', 'resources/read',
	'resources/templates/list', 'skills/list', 'skills/get', 'resources/directory/read']
// stateless_removed_methods are the methods that no longer exist in
// 2026-07-28. A request declaring that revision gets `method_not_found`.
const stateless_removed_methods = ['ping', 'logging/setLevel', 'resources/subscribe',
	'resources/unsubscribe', 'initialize', 'notifications/initialized']
// Reserved `_meta` key binding a notification to the listen request that asked
// for it, and naming the subscription on the stream.
const meta_subscription_id_key = 'io.modelcontextprotocol/subscriptionId'
const listen_acknowledged_method = 'notifications/subscriptions/acknowledged'
// Reserved `_meta` key naming the server behind a 2026-07-28 result.
const meta_server_info_key = 'io.modelcontextprotocol/serverInfo'

// SessionTransport identifies how an MCP session is connected.
pub enum SessionTransport {
	stdio
	http
}

// LogLevel is the RFC 5424 severity used by `notifications/message`.
pub enum LogLevel {
	debug
	info
	notice
	warning
	error
	critical
	alert
	emergency
}

// str returns the wire string for a log level (lowercase per spec).
pub fn (l LogLevel) str() string {
	return match l {
		.debug { 'debug' }
		.info { 'info' }
		.notice { 'notice' }
		.warning { 'warning' }
		.error { 'error' }
		.critical { 'critical' }
		.alert { 'alert' }
		.emergency { 'emergency' }
	}
}

// parse_log_level decodes the wire string for a log level.
pub fn parse_log_level(value string) ?LogLevel {
	return match value {
		'debug' { LogLevel.debug }
		'info' { LogLevel.info }
		'notice' { LogLevel.notice }
		'warning' { LogLevel.warning }
		'error' { LogLevel.error }
		'critical' { LogLevel.critical }
		'alert' { LogLevel.alert }
		'emergency' { LogLevel.emergency }
		else { none }
	}
}

// Context provides request-scoped server metadata to handlers.
pub struct Context {
pub:
	session_id          string @[json: sessionId]
	request_id          string @[json: requestId]
	method              string
	transport           SessionTransport
	protocol_version    string         @[json: protocolVersion]
	client_info         Implementation @[json: clientInfo]
	client_capabilities string         @[json: clientCapabilities; raw]
	progress_token      string         @[json: progressToken; raw]
	// traceparent, tracestate and baggage are the W3C trace context members
	// propagated in `_meta` (SEP-414), empty when the request carried none.
	traceparent string
	tracestate  string
	baggage     string
	// input_responses carries the `params.inputResponses` of a 2026-07-28 MRTR
	// retry: the key a `require_*` helper asked for, mapped to the raw JSON
	// result the client returned. Empty on the first attempt.
	input_responses map[string]string
	// request_state echoes the opaque `params.requestState` of the retry so a
	// handler can hand it straight back to the client.
	request_state string
	// task_id is the id of the task the handler runs in, empty outside a task
	// (see `RunAsTask`).
	task_id string @[json: taskId]
	// caller is the identity `ServerConfig.caller_identity` gave the HTTP
	// request, empty when it is not set and over stdio.
	caller string
mut:
	server &Server = unsafe { nil } @[skip]
	// task_capable reports whether this `tools/call` may run as a task.
	task_capable bool @[skip]
}

// InputRequired is the sentinel a 2026-07-28 handler returns to ask the client
// for input instead of returning a result. It is not a wire error: on the
// 2026-07-28 path the dispatcher turns it into a successful InputRequiredResult
// and re-invokes the handler when the client retries the original request.
pub struct InputRequired {
pub:
	// input_requests maps a caller-chosen key to a full JSON-RPC request object
	// (method plus params) that the client must answer. At least one of
	// `input_requests` or `request_state` is set.
	input_requests map[string]string
	// request_state is an opaque token echoed back by the client on retry.
	request_state string
}

fn (err InputRequired) msg() string {
	return 'mcp: the client must supply the requested input before this request can complete'
}

fn (err InputRequired) code() int {
	return 0
}

// encode_input_required_result renders the 2026-07-28 MRTR result that asks the
// client for input.
fn encode_input_required_result(input InputRequired) string {
	mut fields := ['"resultType":"input_required"']
	if input.input_requests.len != 0 {
		mut entries := []string{}
		for key, request in input.input_requests {
			entries << '${json.encode(key)}:${request}'
		}
		fields << '"inputRequests":{${entries.join(',')}}'
	}
	if input.request_state != '' {
		fields << '"requestState":${json.encode(input.request_state)}'
	}
	return '{${fields.join(',')}}'
}

// take_input_response returns the raw JSON result the client supplied for
// `key`, or none when this request has not been retried with that answer yet.
pub fn (ctx Context) take_input_response(key string) ?string {
	value := ctx.input_responses[key] or { return none }
	trimmed := value.trim_space()
	if trimmed.len == 0 {
		return none
	}
	return trimmed
}

// take_elicit_result returns the elicitation answer the client supplied for
// `key`, or none when the client sent none or answered with another kind of
// result.
pub fn (ctx Context) take_elicit_result(key string) ?ElicitResult {
	raw := ctx.take_input_response_of(key, .elicit)?
	return json.decode_standard[ElicitResult](raw) or { none }
}

// take_roots_result returns the roots answer the client supplied for `key`, or
// none when the client sent none or answered with another kind of result.
pub fn (ctx Context) take_roots_result(key string) ?ListRootsResult {
	raw := ctx.take_input_response_of(key, .roots)?
	return json.decode_standard[ListRootsResult](raw) or { none }
}

// take_sampling_result returns the sampling answer the client supplied for
// `key`, or none when the client sent none or answered with another kind of
// result.
pub fn (ctx Context) take_sampling_result(key string) ?CreateMessageResult {
	raw := ctx.take_input_response_of(key, .sampling)?
	return json.decode_standard[CreateMessageResult](raw) or { none }
}

// take_input_response_of returns the answer for `key` when it is a result of
// `kind`. An answer of another kind reads as missing, so the handler asks again.
fn (ctx Context) take_input_response_of(key string, kind InputResponseKind) ?string {
	raw := ctx.take_input_response(key)?
	value := json.decode_standard[json.Any](raw) or { return none }
	if !is_input_response(value, kind) {
		return none
	}
	return raw
}

// require_elicit signals that this request cannot finish without an
// elicitation answer. The dispatcher turns it into an InputRequiredResult and
// re-invokes the handler when the client retries, so a handler pairs it with
// `take_elicit_result` for the take-or-require pattern. When the client did not
// declare the `elicitation` capability (or the URL mode a `url` request needs),
// the client gets a -32021 error instead.
pub fn (ctx Context) require_elicit(key string, params ElicitParams) InputRequired {
	return ctx.require_input(key, 'elicitation/create', encode_elicit_params(params))
}

// require_roots signals that this request cannot finish without the client's
// roots. Pair it with `take_roots_result`. It needs the `roots` capability.
pub fn (ctx Context) require_roots(key string) InputRequired {
	return ctx.require_input(key, 'roots/list', '{}')
}

// require_sampling signals that this request cannot finish without a sampling
// answer. Pair it with `take_sampling_result`. It needs the `sampling`
// capability, plus `sampling.tools` when `params.tools` is set.
pub fn (ctx Context) require_sampling(key string, params CreateMessageParams) InputRequired {
	return ctx.require_input(key, 'sampling/createMessage', json.encode(params))
}

// require_input builds the InputRequired sentinel for one embedded request
// object, echoing any `requestState` the client already sent. `method` must be
// `elicitation/create`, `sampling/createMessage` or `roots/list`, and
// `params_json` a JSON object: the dispatcher answers anything else with an
// internal error.
pub fn (ctx Context) require_input(key string, method string, params_json string) InputRequired {
	return InputRequired{
		input_requests: {
			key: '{"method":${json.encode(method)},"params":${params_json}}'
		}
		request_state:  ctx.request_state
	}
}

// input_required_methods are the only requests a 2026-07-28 server may answer
// with an InputRequiredResult.
const input_required_methods = ['tools/call', 'prompts/get', 'resources/read']

// InputRequestProbe reads what an `inputRequests` entry needs from the client.
struct InputRequestProbe {
	method string
	params InputRequestProbeParams
}

struct InputRequestProbeParams {
	mode            string
	tools           string @[raw]
	include_context string @[json: includeContext]
}

// check_input_required enforces the MRTR server rules on the InputRequired a
// 2026-07-28 handler returned for `method`. A handler mistake (a method that
// cannot ask for input, an empty result, an entry the client cannot answer) is
// an internal error. An entry whose capability the client did not declare in
// `client_capabilities` is a -32021 error listing the missing capabilities.
fn check_input_required(input InputRequired, method string, client_capabilities string) ! {
	if method !in input_required_methods {
		return internal_error_with('`${method}` cannot ask the client for input')
	}
	if input.input_requests.len == 0 && input.request_state == '' {
		return internal_error_with('an input_required result needs `inputRequests` or `requestState`')
	}
	if input.input_requests.len == 0 {
		return
	}
	caps := json.decode_standard[map[string]json.Any](client_capabilities) or {
		map[string]json.Any{}
	}
	// required maps each missing capability to its missing sub-capabilities.
	mut required := map[string][]string{}
	for key, request in input.input_requests {
		probe := json.decode_standard[InputRequestProbe](request) or {
			return internal_error_with('input request `${key}` is not a JSON request object')
		}
		match probe.method {
			'elicitation/create' {
				mode := if probe.params.mode == '' { 'form' } else { probe.params.mode }
				if mode !in ['form', 'url'] {
					return internal_error_with('input request `${key}` has an unknown elicitation mode `${mode}`')
				}
				declared := caps['elicitation'] or {
					// An empty `elicitation` object declares form mode.
					required_capability(mut required, 'elicitation', if mode == 'url' {
						'url'
					} else {
						''
					})
					continue
				}
				modes := if declared is map[string]json.Any {
					declared
				} else {
					map[string]json.Any{}
				}
				if !(mode in modes || (mode == 'form' && modes.len == 0)) {
					required_capability(mut required, 'elicitation', mode)
				}
			}
			'sampling/createMessage' {
				needs_tools := probe.params.tools !in ['', '[]', null.str()]
				needs_context := probe.params.include_context in ['thisServer', 'allServers']
				declared := caps['sampling'] or {
					required_capability(mut required, 'sampling', '')
					if needs_tools {
						required_capability(mut required, 'sampling', 'tools')
					}
					if needs_context {
						required_capability(mut required, 'sampling', 'context')
					}
					continue
				}
				features := if declared is map[string]json.Any {
					declared
				} else {
					map[string]json.Any{}
				}
				if needs_tools && 'tools' !in features {
					required_capability(mut required, 'sampling', 'tools')
				}
				if needs_context && 'context' !in features {
					required_capability(mut required, 'sampling', 'context')
				}
			}
			'roots/list' {
				if 'roots' !in caps {
					required_capability(mut required, 'roots', '')
				}
			}
			else {
				return internal_error_with('input request `${key}` uses `${probe.method}`, which a client cannot answer')
			}
		}
	}
	if required.len == 0 {
		return
	}
	mut members := []string{cap: required.len}
	for capability, features in required {
		members << '${json.encode(capability)}:{${features.map('${json.encode(it)}:{}').join(',')}}'
	}
	return ResponseError{
		code:    missing_required_client_capability.code
		message: missing_required_client_capability.message
		data:    '{"requiredCapabilities":{${members.join(',')}}}'
	}
}

// required_capability records that `capability` (and its `feature`, when not
// empty) is missing.
fn required_capability(mut required map[string][]string, capability string, feature string) {
	mut features := required[capability] or { []string{} }
	if feature != '' && feature !in features {
		features << feature
	}
	required[capability] = features
}

// internal_error_with is an internal error that explains a handler mistake.
fn internal_error_with(message string) ResponseError {
	return ResponseError{
		code:    internal_error.code
		message: 'mcp: ${message}'
	}
}

// InputResponseKind names the variants of the schema's `InputResponse`.
enum InputResponseKind {
	elicit
	sampling
	roots
}

// is_input_response reports whether `value` is a valid `InputResponse` of
// `kind`: an `ElicitResult`, a `CreateMessageResult` or a `ListRootsResult`.
fn is_input_response(value json.Any, kind InputResponseKind) bool {
	fields := if value is map[string]json.Any { value } else { return false }
	match kind {
		.elicit {
			action := fields['action'] or { return false }
			if action !is string || action.str() !in ['accept', 'decline', 'cancel'] {
				return false
			}
			content := fields['content'] or { return true }
			return content is map[string]json.Any
		}
		.sampling {
			role := fields['role'] or { return false }
			model := fields['model'] or { return false }
			content := fields['content'] or { return false }
			return role is string && role.str() in ['user', 'assistant'] && model is string
				&& (content is map[string]json.Any || content is []json.Any)
		}
		.roots {
			roots := fields['roots'] or { return false }
			if roots !is []json.Any {
				return false
			}
			for root in roots.as_array() {
				if root !is map[string]json.Any {
					return false
				}
				uri := root.as_map()['uri'] or { return false }
				if uri !is string {
					return false
				}
			}
			return true
		}
	}
}

// RetryParams are the 2026-07-28 MRTR fields a client adds when it retries the
// original request, read raw so a value of the wrong type is not mistaken for
// an absent one.
struct RetryParams {
	input_responses string @[json: inputResponses; raw]
	request_state   string @[json: requestState; raw]
}

// RetryInput is the decoded MRTR retry data of a request.
struct RetryInput {
	responses map[string]string
	state     string
}

// decode_retry_input decodes `params.inputResponses` and `params.requestState`
// of a 2026-07-28 request. A null value reads as absent. A value of the wrong
// type, or an answer that is not an `InputResponse`, is an error.
fn decode_retry_input(params string) !RetryInput {
	trimmed := params.trim_space()
	if trimmed.len == 0 || trimmed == null.str() {
		return RetryInput{}
	}
	// Params that are not an object are rejected by the method's own decoding.
	raw := json.decode_standard[RetryParams](trimmed) or { return RetryInput{} }
	mut responses := map[string]string{}
	if raw.input_responses != '' && raw.input_responses != null.str() {
		answers := json.decode_standard[json.Any](raw.input_responses) or {
			return error('`inputResponses` is not valid JSON')
		}
		if answers !is map[string]json.Any {
			return error('`inputResponses` must be an object')
		}
		for key, answer in answers.as_map() {
			if !is_input_response(answer, .elicit) && !is_input_response(answer, .sampling)
				&& !is_input_response(answer, .roots) {
				return error('`inputResponses.${key}` is not an ElicitResult, a CreateMessageResult or a ListRootsResult')
			}
			responses[key] = json.encode(answer)
		}
	}
	mut state := ''
	if raw.request_state != '' && raw.request_state != null.str() {
		if raw.request_state[0] != `"` {
			return error('`requestState` must be a string')
		}
		state = json.decode_standard[string](raw.request_state) or {
			return error('`requestState` must be a string')
		}
	}
	return RetryInput{
		responses: responses
		state:     state
	}
}

// is_cancelled reports whether the client has cancelled this request: sent
// `notifications/cancelled` for it, or closed the SSE stream of a 2026-07-28
// HTTP/1.1 request, which the server notices within about two seconds. A
// request answered with JSON cannot see its client go away. Handlers should
// poll this for cooperative cancellation.
pub fn (ctx Context) is_cancelled() bool {
	if isnil(ctx.server) {
		return false
	}
	return ctx.server.is_context_cancelled(ctx)
}

// notify_progress sends `notifications/progress` for this request when the
// client included a `_meta.progressToken`. `total` and `message` are optional
// (pass 0 / '' to omit). Nothing is sent once the request is cancelled, nor
// inside a task, which has no progress (see `set_task_message`).
pub fn (ctx Context) notify_progress(progress f64, total f64, message string) {
	if isnil(ctx.server) || ctx.task_id != '' || ctx.progress_token.trim_space() == ''
		|| ctx.is_cancelled() {
		return
	}
	ctx.server.notify_progress_for(ctx.session_id, ctx.request_id, ctx.progress_token, progress,
		total, message)
}

// log sends `notifications/message` for this request only. A 2026-07-28 request
// gets it when its `_meta` set `io.modelcontextprotocol/logLevel` and `level`
// reaches that level; a 2025-11-25 session when `level` reaches the one its
// `logging/setLevel` chose, if any. Nothing is sent unless
// `ServerConfig.enable_logging` is set, nor once the request is cancelled, nor
// inside a task, which has no logs. `data_json` MUST be a JSON value; `logger`
// is optional.
pub fn (ctx Context) log(level LogLevel, logger string, data_json string) {
	if isnil(ctx.server) || ctx.task_id != '' || !ctx.server.enable_logging || ctx.is_cancelled() {
		return
	}
	ctx.server.queue_log(ctx.session_id, ctx.request_id, level, logger, data_json)
}

// list_roots asks the client of this context's session for its roots, as
// `Server.list_roots` does. It blocks until the answer comes, so on stdio call
// it from another thread, e.g. `spawn` it from a `NotificationHandler`. On a
// 2026-07-28 request it fails at once: use `require_roots` instead.
pub fn (ctx Context) list_roots(timeout time.Duration) !ListRootsResult {
	if isnil(ctx.server) {
		return error('mcp.Context.list_roots: no server')
	}
	mut server := ctx.server
	return server.list_roots(ctx.session_id, timeout)
}

// ToolAnnotations exposes the optional behavioural hints described by the
// MCP spec (`tools/list` Annotations object).
pub struct ToolAnnotations {
pub:
	title            string @[omitempty]
	read_only_hint   ?bool  @[json: readOnlyHint]
	destructive_hint ?bool  @[json: destructiveHint]
	idempotent_hint  ?bool  @[json: idempotentHint]
	open_world_hint  ?bool  @[json: openWorldHint]
}

// ToolExecution carries optional execution metadata for a tool. Set
// `task_support` to one of `'forbidden'`, `'optional'` or `'required'` to
// advertise task support to 2025-11-25 clients; the default (empty) omits the
// field on the wire. The 2026-07-28 `Tool` has no `execution` member, so it is
// never sent there. With `ServerConfig.enable_tasks`, `optional` and `required`
// also let the handler of a 2026-07-28 request run as a task (see
// `RunAsTask`), and `required` makes a request that does not declare the Tasks
// extension fail with -32021.
pub struct ToolExecution {
pub:
	task_support string @[json: taskSupport; omitempty]
}

// Annotations are the optional rendering hints attached to resources, resource
// templates and content blocks. `audience` is a list of MCP `Role` values
// (e.g. `'user'`, `'assistant'`); `priority` is in the `[0.0, 1.0]` range with
// higher meaning more important; `last_modified` is an ISO 8601 timestamp.
pub struct Annotations {
pub:
	audience      []string @[omitempty]
	priority      ?f64
	last_modified string @[json: lastModified; omitempty]
}

// Tool describes an MCP tool exposed by the server.
pub struct Tool {
pub:
	name          string
	title         string @[omitempty]
	description   string @[omitempty]
	input_schema  string = default_tool_input_schema @[json: inputSchema; raw]
	output_schema string @[json: outputSchema; omitempty; raw]
	annotations   ToolAnnotations
	icons         []Icon @[omitempty]
	execution     ToolExecution
pub mut:
	// meta is the tool's `_meta` object as raw JSON. The MCP Apps extension
	// puts its metadata under the `ui` member (see `Tool.attach_ui_meta`).
	meta string @[json: '_meta'; omitempty; raw]
}

// Resource describes a concrete MCP resource exposed by the server.
pub struct Resource {
pub:
	uri         string
	name        string
	title       string @[omitempty]
	description string @[omitempty]
	mime_type   string @[json: mimeType; omitempty]
	size        ?int
	icons       []Icon @[omitempty]
	annotations Annotations
pub mut:
	// meta is the resource's `_meta` object as raw JSON. The MCP Apps
	// extension puts its metadata under the `ui` member (see
	// `Resource.attach_ui_meta`).
	meta string @[json: '_meta'; omitempty; raw]
}

// ResourceTemplate describes a parameterized MCP resource URI template.
pub struct ResourceTemplate {
pub:
	uri_template string @[json: uriTemplate]
	name         string
	title        string @[omitempty]
	description  string @[omitempty]
	mime_type    string @[json: mimeType; omitempty]
	icons        []Icon @[omitempty]
	annotations  Annotations
}

// ResourceContents contains the result of `resources/read`. It is sent as
// `BlobResourceContents` when `blob` is set, and as `TextResourceContents`
// otherwise, so an empty resource still carries `"text":""`.
pub struct ResourceContents {
pub:
	uri       string
	mime_type string @[json: mimeType; omitempty]
	text      string @[omitempty]
	blob      string @[omitempty]
	// meta is the contents `_meta` object as raw JSON. A UI resource repeats
	// its `_meta.ui` (CSP, permissions) here so the host can sandbox it.
	meta string @[json: '_meta'; omitempty; raw]
}

// to_json encodes the contents with `text` or `blob` always present, as the
// schema requires one of them even for an empty resource.
pub fn (c ResourceContents) to_json() string {
	mime_type := if c.mime_type == '' { '' } else { ',"mimeType":${json.encode(c.mime_type)}' }
	text := if c.text != '' || c.blob == '' { ',"text":${json.encode(c.text)}' } else { '' }
	blob := if c.blob == '' { '' } else { ',"blob":${json.encode(c.blob)}' }
	meta := if c.meta.trim_space() == '' { '' } else { ',"_meta":${c.meta.trim_space()}' }
	return '{"uri":${json.encode(c.uri)}${mime_type}${text}${blob}${meta}}'
}

// ReadResourceResult is returned by `resources/read`.
pub struct ReadResourceResult {
pub:
	contents []ResourceContents
}

// PromptArgument describes one prompt argument.
pub struct PromptArgument {
pub:
	name        string
	description string @[omitempty]
	required    bool
}

// Prompt describes an MCP prompt exposed by the server.
pub struct Prompt {
pub:
	name        string
	title       string @[omitempty]
	description string @[omitempty]
	arguments   []PromptArgument
	icons       []Icon @[omitempty]
}

// PromptMessage is one message returned by `prompts/get`.
pub struct PromptMessage {
pub:
	role    string
	content string @[raw]
}

// GetPromptResult is returned by `prompts/get`.
pub struct GetPromptResult {
pub:
	description string @[omitempty]
	messages    []PromptMessage
}

// ToolResult is returned by `tools/call`.
pub struct ToolResult {
pub:
	content            string @[omitempty; raw]
	structured_content string @[json: structuredContent; omitempty; raw]
	is_error           bool   @[json: isError]
}

// ToolHandler handles `tools/call` for a registered tool.
pub type ToolHandler = fn (ctx Context, arguments string) !ToolResult

// NotificationHandler is called for every notification a client sends, after
// the server has handled it: `method` is its method and `params` its raw JSON
// params, '' when it has none. It runs on the transport's read loop, so it
// must not wait for the client: to ask the client something in response (e.g.
// `list_roots` after `notifications/initialized` or
// `notifications/roots/list_changed`), `spawn` the call.
pub type NotificationHandler = fn (ctx Context, method string, params string)

// ResourceHandler handles `resources/read` for a registered resource URI.
pub type ResourceHandler = fn (ctx Context, uri string) !ReadResourceResult

// ResourceTemplateHandler serves a concrete URI that matched a registered
// resource template, for resources that are not enumerated up front.
pub type ResourceTemplateHandler = fn (ctx Context, uri string) !ReadResourceResult

// PromptHandler handles `prompts/get` for a registered prompt.
pub type PromptHandler = fn (ctx Context, arguments string) !GetPromptResult

// CompletionRef identifies the prompt or resource template a completion
// targets. Prompt refs set `name`; resource refs set `uri`.
pub struct CompletionRef {
pub:
	ref_type string @[json: type] // 'ref/prompt' or 'ref/resource'
	name     string @[omitempty]
	uri      string @[omitempty]
}

// CompletionResult is the payload returned by `completion/complete`.
pub struct CompletionResult {
pub:
	values   []string
	total    ?int
	has_more ?bool
}

// CompletionHandler returns candidate values for a partial argument value.
// `arguments_json` is the JSON object of already-supplied sibling arguments
// (the spec's `context.arguments`).
pub type CompletionHandler = fn (ctx Context, current_value string, arguments_json string) !CompletionResult

// CallerIdentity names the caller of an HTTP request (see
// `ServerConfig.caller_identity`). An empty string is the anonymous caller.
pub type CallerIdentity = fn (req http.Request) string

// ServerConfig configures an MCP server instance.
@[params]
pub struct ServerConfig {
pub:
	name             string
	version          string
	title            string
	description      string
	website_url      string
	icons            []Icon
	protocol_version string = protocol_version
	// supported_versions lists every protocol revision the server can speak.
	// When empty it defaults to `default_supported_versions`. The preferred
	// `protocol_version` must be part of this list, otherwise `new_server`
	// panics.
	supported_versions []string
	// cache_ttl_ms is the `ttlMs` a `server/discover` result advertises on
	// sessions negotiated to 2026-07-28. `new_server` panics when it is negative.
	cache_ttl_ms int = 300_000
	// cache_scope is the `cacheScope` a `server/discover` result advertises on
	// sessions negotiated to 2026-07-28: `public` or `private`, otherwise
	// `new_server` panics.
	cache_scope  string = 'private'
	capabilities string
	instructions string
	http_path    string = default_http_path
	// max_stdio_frame_bytes limits inbound stdio bytes before the LF delimiter.
	// Nonpositive values use the default.
	max_stdio_frame_bytes int = default_max_stdio_frame_bytes
	// enable_logging declares the `logging` capability and lets clients call
	// `logging/setLevel`. Disabled by default — turn on when the server emits
	// `notifications/message` payloads.
	enable_logging bool
	// enable_skills declares the MCP Skills extension and lets clients call
	// `skills/list` and `skills/get`. Disabled by default.
	enable_skills bool
	// enable_directory_read declares the `directoryRead` setting of the
	// Skills extension and lets clients call `resources/directory/read`.
	// Disabled by default.
	enable_directory_read bool
	// enable_ui advertises the MCP Apps extension for tools with ui:// views.
	enable_ui bool
	// enable_tasks declares the Tasks extension (`tasks_extension`) on
	// 2026-07-28, lets tool handlers run as tasks, and serves `tasks/get`,
	// `tasks/update` and `tasks/cancel`. Disabled by default.
	enable_tasks bool
	// task_ttl_ms is the `ttlMs` of a new task: how long after its creation
	// the server keeps it. 0 keeps it forever (`ttlMs: null`); `new_server`
	// panics when it is negative.
	task_ttl_ms int = default_task_ttl_ms
	// task_poll_interval_ms is the `pollIntervalMs` a new task suggests to
	// its client; 0 omits it. `new_server` panics when it is negative.
	task_poll_interval_ms int = default_task_poll_interval_ms
	// caller_identity names the caller of an HTTP request, e.g. from the
	// `Authorization` header the host authenticated. Handlers read it as
	// `Context.caller`, and each task is bound to the caller that created it:
	// for another caller, `tasks/get`, `tasks/update`, `tasks/cancel` and the
	// `taskIds` of `subscriptions/listen` find no such task. When it is nil,
	// and over stdio, every caller is the same anonymous one.
	caller_identity CallerIdentity = unsafe { nil }
	// allowed_origins lists the Origin header values accepted on Streamable
	// HTTP. Use `*` to accept any origin (NOT recommended). When empty the
	// server only accepts requests without an Origin header or from the
	// loopback addresses (`http://localhost[:port]`, `http://127.0.0.1[:port]`,
	// `http://[::1][:port]`, or the literal string `null`).
	allowed_origins []string
	// notification_handler, when set, is called for every notification a
	// client sends (see `NotificationHandler`).
	notification_handler NotificationHandler = unsafe { nil }
	// http_workers is the number of worker threads of the listener
	// `serve_http` starts. An open SSE response holds one until it ends, so
	// `subscriptions/listen` streams may take at most half of them.
	// Nonpositive values use 64.
	http_workers int
	// max_sessions caps the number of live HTTP sessions that `initialize` may
	// create. Nonpositive values use `default_max_sessions` (4096). New
	// initialize requests are rejected with HTTP 503 once the cap is reached.
	max_sessions int = default_max_sessions
	// session_ttl_ms is the idle lifetime of an HTTP session in milliseconds.
	// Expired sessions are reaped before a new session is allocated. 0 disables
	// idle expiry; negative values panic in `new_server`.
	session_ttl_ms int = default_session_ttl_ms
}

struct RegisteredTool {
	tool    Tool
	handler ToolHandler = unsafe { nil }
	// param_headers are the `x-mcp-header` annotations of the input schema,
	// checked against the `Mcp-Param-*` headers of 2026-07-28 HTTP calls.
	param_headers []ParamHeader
}

struct RegisteredResource {
	resource Resource
	handler  ResourceHandler = unsafe { nil }
}

struct RegisteredPrompt {
	prompt  Prompt
	handler PromptHandler = unsafe { nil }
}

struct RegisteredCompletion {
	ref      CompletionRef
	argument string
	handler  CompletionHandler = unsafe { nil }
}

// Root identifies a filesystem-or-URI boundary advertised by the client in
// response to `roots/list`.
pub struct Root {
pub:
	uri  string
	name string @[omitempty]
}

// ListRootsResult is the typed payload returned by the client to a server
// `roots/list` request.
pub struct ListRootsResult {
pub:
	roots []Root
}

// SamplingMessage is one message of a sampling/createMessage exchange.
pub struct SamplingMessage {
pub:
	role    string
	content string @[raw]
}

// ModelHint is a name hint for sampling/createMessage model selection.
pub struct ModelHint {
pub:
	name string
}

// ModelPreferences expresses sampling/createMessage routing weights.
pub struct ModelPreferences {
pub:
	hints                 []ModelHint
	cost_priority         f64 @[json: costPriority; omitempty]
	speed_priority        f64 @[json: speedPriority; omitempty]
	intelligence_priority f64 @[json: intelligencePriority; omitempty]
}

// ToolChoice configures `sampling/createMessage` tool-use behaviour. `mode`
// is one of `'auto'` (default), `'required'`, or `'none'`.
pub struct ToolChoice {
pub:
	mode string
}

// CreateMessageParams are the typed parameters for sampling/createMessage.
pub struct CreateMessageParams {
pub:
	messages          []SamplingMessage
	model_preferences ModelPreferences @[json: modelPreferences]
	system_prompt     string           @[json: systemPrompt; omitempty]
	max_tokens        int              @[json: maxTokens]
	temperature       ?f64
	stop_sequences    []string   @[json: stopSequences; omitempty]
	metadata          string     @[omitempty; raw]
	tools             []Tool     @[omitempty]
	tool_choice       ToolChoice @[json: toolChoice; omitempty]
	include_context   string     @[json: includeContext; omitempty]
}

// CreateMessageResult is the typed payload returned by the client.
pub struct CreateMessageResult {
pub:
	role        string
	content     string @[raw]
	model       string
	stop_reason string @[json: stopReason]
}

// ElicitSchema is the requested object schema sent to the client for elicitation.
pub struct ElicitSchema {
pub:
	type_      string = 'object' @[json: type]
	properties string            @[raw]
	required   []string          @[omitempty]
}

// ElicitParams are the typed parameters for elicitation/create. Set `mode`
// to `'url'` and supply `url` + `elicitation_id` to send a URL-mode request;
// otherwise the call defaults to form mode and `requested_schema` is
// expected to describe the form fields.
pub struct ElicitParams {
pub:
	mode             string @[omitempty]
	message          string
	requested_schema ElicitSchema @[json: requestedSchema; omitempty]
	url              string       @[omitempty]
	elicitation_id   string       @[json: elicitationId; omitempty]
}

// ElicitResult is the typed payload returned by the client.
pub struct ElicitResult {
pub:
	action  string
	content string @[omitempty; raw]
}

struct LoggedEvent {
	id   int
	body string
}

struct Session {
mut:
	id                  string
	transport           SessionTransport
	protocol_version    string
	client_info         Implementation
	client_capabilities string
	initialize_complete bool
	initialized         bool
	notification_queue  []string
	subscribed_uris     []string
	log_level           LogLevel = .debug
	log_level_set       bool
	cancelled_requests  []string
	event_log           []LoggedEvent
	next_event_id       int = 1
	next_request_seq    int = 1
	pending_responses   map[string]Response
	// Track strictly increasing progress by active request ID. A later
	// request can reuse the same progress token and start over.
	progress_seen map[string]f64
	// ephemeral marks the synthetic per-request session of the 2026-07-28
	// stateless path. It is never handed to a client and never outlives the
	// request that created it.
	ephemeral bool
	// last_active_ms is the epoch millisecond of the last request or state
	// update for this session, used for idle session expiry.
	last_active_ms i64
}

struct ServerState {
mut:
	sessions map[string]Session
	// listen_subscriptions holds the live stdio 2026-07-28
	// `subscriptions/listen` registrations, keyed by the JSON-RPC id of the
	// listen request. HTTP ones live on their SSE stream, in `sse_streams`.
	listen_subscriptions map[string]ListenSubscription
	// sse_streams maps the per-request session of every 2026-07-28 HTTP
	// request whose response may be streamed to its SSE stream, for as long as
	// the request runs, or the subscription of a listen request lasts.
	sse_streams map[string]&SseStream
	// sse_listen_slots counts the streamed listens that hold one of the
	// `Server.max_sse_listeners` slots.
	sse_listen_slots int
	// response_signals carries one semaphore per in-flight server-initiated
	// request, keyed by `pending_signal_key(session_id, request_id)`.
	// `wait_for_response` blocks on it (with a deadline) and
	// `deliver_response` / `delete_session` post it so we never burn CPU
	// polling for a response that may take seconds to arrive. Kept outside
	// `Session` to avoid V's pointer-in-shared-map access warnings.
	response_signals map[string]&sync.Semaphore
	// stdio_output is the output of the running stdio transport, if any. A
	// message queued for the stdio session outside its read loop is written
	// through it at once (`flush_stdio`). Kept in the shared state so that
	// every copy of the Server sees it.
	stdio_output &StdioOutput = unsafe { nil }
	// stdio_requests maps the raw JSON id of every client request the running
	// stdio transport has read and not answered yet to whether the client
	// cancelled it. It is keyed by the connection, not by a session, because a
	// 2026-07-28 request runs on a session of its own.
	stdio_requests map[string]bool
	// tasks holds the tasks of the Tasks extension, keyed by task id. They
	// belong to no session: their id is their only handle.
	tasks map[string]TaskRecord
}

fn pending_signal_key(session_id string, request_id string) string {
	return '${session_id}\x00${request_id}'
}

struct DispatchResult {
mut:
	has_response bool
	response     string
	// error_code is the JSON-RPC error code of `response`, or 0 for a result.
	error_code int
	session_id string
	// events carries the request-scoped notifications of a 2026-07-28
	// stateless request. They are drained before the ephemeral session is
	// dropped and are only put on the wire when the client accepted SSE.
	events []LoggedEvent
	// open_events carries notification bodies that must precede the response on
	// a finite response stream, such as the acknowledgement of an HTTP
	// `subscriptions/listen`.
	open_events []string
}

struct HandledRequest {
mut:
	response   Response
	session_id string
	// no_response marks a request that deliberately answers nothing on the
	// wire, such as a stdio `subscriptions/listen` whose stream stays open.
	no_response bool
	// open_events carries notification bodies to put on a finite response
	// stream ahead of the response itself, such as the mandatory
	// acknowledgement of an HTTP `subscriptions/listen`.
	open_events []string
}

struct ProtocolError {
	response_error ResponseError
	request_id     string
}

// RequestScope is the per-request state a handler resolves against. On the
// 2025-11-25 stateful path `session` is the stored session looked up by
// `session_id` and shared across requests. On the 2026-07-28 stateless path it
// is a synthetic session that is created and dropped inside a single request,
// and `stateless` switches the handlers to sessionless semantics.
struct RequestScope {
mut:
	session_id string
	transport  SessionTransport
	session    ?Session
	stateless  bool
	// caller is the identity of the HTTP request (see `Context.caller`).
	caller string
	// rejected carries an error that must be answered before dispatching, such
	// as an unsupported `_meta` protocol version. A zero code means "no
	// rejection".
	rejected ResponseError
}

// is_2026 reports whether the request runs the 2026-07-28 stateless rules:
// sessionless dispatch plus the wire fields that only exist in that revision.
// A request that declares another supported revision through `_meta` is
// dispatched sessionlessly too, but keeps that revision's wire behaviour.
fn (scope RequestScope) is_2026() bool {
	if !scope.stateless {
		return false
	}
	session := scope.session or { return false }
	return session.protocol_version == protocol_version_2026_07_28
}

fn (err ProtocolError) msg() string {
	return err.response_error.message
}

fn (err ProtocolError) code() int {
	return err.response_error.code
}

struct CursorParams {
	cursor string
}

struct ToolCallParams {
	name      string
	arguments string @[raw]
}

struct ReadResourceParams {
	uri string
}

struct SubscribeParams {
	uri string
}

struct GetPromptParams {
	name      string
	arguments string @[raw]
}

struct ListToolsResult {
	tools       []Tool
	next_cursor string @[json: nextCursor; omitempty]
}

struct ListResourcesResult {
	resources   []Resource
	next_cursor string @[json: nextCursor; omitempty]
}

struct ListResourceTemplatesResult {
	resource_templates []ResourceTemplate @[json: resourceTemplates]
	next_cursor        string             @[json: nextCursor; omitempty]
}

struct ListPromptsResult {
	prompts     []Prompt
	next_cursor string @[json: nextCursor; omitempty]
}

const default_tool_input_schema = '{"type":"object","additionalProperties":false}'

// Server handles MCP protocol requests for stdio and HTTP transports.
@[heap]
pub struct Server {
mut:
	server_info        Implementation
	protocol_version   string
	supported_versions []string
	// legacy_version is the pre-2026-07-28 revision `initialize` falls back to,
	// empty on a modern-only server, which has no handshake at all.
	legacy_version        string
	cache_ttl_ms          int
	cache_scope           string
	capabilities_override string
	instructions          string
	http_path             string
	has_server_card       bool
	server_card           ServerCard
	max_stdio_frame_bytes int
	allowed_origins       []string
	enable_logging        bool
	enable_skills         bool
	enable_directory_read bool
	enable_ui             bool
	enable_tasks          bool
	task_ttl_ms           int
	task_poll_interval_ms int
	caller_identity       CallerIdentity      = unsafe { nil }
	notification_handler  NotificationHandler = unsafe { nil }
	skills                map[string]RegisteredSkill
	skill_uris            []string
	skill_dirs            map[string]bool
	skill_file_digests    map[string]string
	http_server           &http.Server = unsafe { nil }
	http_workers          int
	tools                 map[string]RegisteredTool
	tool_names            []string
	resources             map[string]RegisteredResource
	resource_uris         []string
	resource_templates    map[string]ResourceTemplate
	// resource_template_handlers serves URIs matched by a template instead of
	// an enumerated resource.
	resource_template_handlers map[string]ResourceTemplateHandler
	resource_template_ids      []string
	prompts                    map[string]RegisteredPrompt
	prompt_names               []string
	completions                map[string]RegisteredCompletion
	// max_sse_listeners caps the open HTTP listen streams when `serve_http`
	// owns the listener, 0 otherwise.
	max_sse_listeners int
	max_sessions      int
	session_ttl_ms    int
	state             shared ServerState
}

// SessionLimitError signals that the server cannot allocate another HTTP
// session because `ServerConfig.max_sessions` has been reached.
struct SessionLimitError {
	Error
}

fn (err SessionLimitError) msg() string {
	return 'Too many active MCP sessions.'
}

// new_server constructs a new MCP server.
pub fn new_server(config ServerConfig) Server {
	preferred_version := normalize_protocol_version(config.protocol_version)
	supported_versions := normalize_supported_versions(config.supported_versions)
	if preferred_version !in supported_versions {
		panic('mcp.new_server: protocol_version `${preferred_version}` is not listed in supported_versions (${supported_versions})')
	}
	check_cache_hints(config.cache_ttl_ms, config.cache_scope) or { panic(err) }
	if config.task_ttl_ms < 0 || config.task_poll_interval_ms < 0 {
		panic('mcp.new_server: task_ttl_ms and task_poll_interval_ms must be >= 0')
	}
	if config.session_ttl_ms < 0 {
		panic('mcp.new_server: session_ttl_ms must be >= 0')
	}
	return Server{
		server_info:                normalize_server_info(config)
		protocol_version:           preferred_version
		supported_versions:         supported_versions
		legacy_version:             fallback_legacy_version(preferred_version, supported_versions)
		cache_ttl_ms:               config.cache_ttl_ms
		cache_scope:                config.cache_scope
		capabilities_override:      config.capabilities.trim_space()
		instructions:               config.instructions
		http_path:                  normalize_http_path(config.http_path)
		max_stdio_frame_bytes:      config.max_stdio_frame_bytes
		allowed_origins:            config.allowed_origins.clone()
		enable_logging:             config.enable_logging
		enable_skills:              config.enable_skills
		enable_directory_read:      config.enable_directory_read
		enable_ui:                  config.enable_ui
		enable_tasks:               config.enable_tasks
		task_ttl_ms:                config.task_ttl_ms
		task_poll_interval_ms:      config.task_poll_interval_ms
		caller_identity:            config.caller_identity
		notification_handler:       config.notification_handler
		http_workers:               if config.http_workers > 0 {
			config.http_workers
		} else {
			default_http_workers
		}
		max_sessions:               if config.max_sessions > 0 {
			config.max_sessions
		} else {
			default_max_sessions
		}
		session_ttl_ms:             config.session_ttl_ms
		tools:                      map[string]RegisteredTool{}
		resources:                  map[string]RegisteredResource{}
		resource_templates:         map[string]ResourceTemplate{}
		resource_template_handlers: map[string]ResourceTemplateHandler{}
		prompts:                    map[string]RegisteredPrompt{}
		completions:                map[string]RegisteredCompletion{}
		skills:                     map[string]RegisteredSkill{}
		skill_dirs:                 map[string]bool{}
		skill_file_digests:         map[string]string{}
		state:                      ServerState{
			sessions:             map[string]Session{}
			listen_subscriptions: map[string]ListenSubscription{}
		}
	}
}

// check_cache_hints validates the `ttlMs` and `cacheScope` every cacheable
// 2026-07-28 result carries.
fn check_cache_hints(ttl_ms int, scope string) ! {
	if ttl_ms < 0 {
		return error('mcp.new_server: cache_ttl_ms must be >= 0, got ${ttl_ms}')
	}
	if scope !in ['public', 'private'] {
		return error('mcp.new_server: cache_scope must be `public` or `private`, got `${scope}`')
	}
}

// add_tool registers a tool and its handler. It fails when the name is not a
// valid tool name, when `input_schema` is set but is not a JSON object whose
// `type` is `object`, when an `x-mcp-header` annotation is invalid, when
// `output_schema` is set but is not a JSON object, or when
// `execution.task_support` is not one of the values the spec defines.
pub fn (mut s Server) add_tool(tool Tool, handler ToolHandler) ! {
	validate_tool_name(tool.name)!
	check_task_support(tool)!
	if tool.name in s.tools {
		return error('mcp.Server.add_tool: duplicate tool `${tool.name}`')
	}
	input_schema := normalize_tool_input_schema(tool.input_schema)
	validate_tool_schema(tool.name, 'input_schema', input_schema, true)!
	param_headers := parse_param_headers(input_schema) or {
		return error('mcp.Server.add_tool: tool `${tool.name}`: ${err.msg()}')
	}
	output_schema := tool.output_schema.trim_space()
	if output_schema != '' {
		validate_tool_schema(tool.name, 'output_schema', output_schema, false)!
	}
	normalized := Tool{
		name:          tool.name
		title:         tool.title
		description:   tool.description
		input_schema:  input_schema
		output_schema: output_schema
		annotations:   tool.annotations
		icons:         tool.icons
		execution:     tool.execution
		meta:          tool.meta
	}
	s.tools[tool.name] = RegisteredTool{
		tool:          normalized
		handler:       handler
		param_headers: param_headers
	}
	s.tool_names << tool.name
	s.broadcast_notification('notifications/tools/list_changed', empty_object.str())
}

// add_resource registers a concrete resource and its read handler.
pub fn (mut s Server) add_resource(resource Resource, handler ResourceHandler) ! {
	if resource.uri.trim_space() == '' {
		return error('mcp.Server.add_resource: empty uri')
	}
	if resource.uri in s.resources {
		return error('mcp.Server.add_resource: duplicate resource `${resource.uri}`')
	}
	s.resources[resource.uri] = RegisteredResource{
		resource: resource
		handler:  handler
	}
	s.resource_uris << resource.uri
	s.broadcast_notification('notifications/resources/list_changed', empty_object.str())
}

// add_resource_template registers a resource template exposed by `resources/templates/list`.
pub fn (mut s Server) add_resource_template(template ResourceTemplate) ! {
	if template.uri_template.trim_space() == '' {
		return error('mcp.Server.add_resource_template: empty uri template')
	}
	if template.uri_template in s.resource_templates {
		return error('mcp.Server.add_resource_template: duplicate resource template `${template.uri_template}`')
	}
	s.resource_templates[template.uri_template] = template
	s.resource_template_ids << template.uri_template
	s.broadcast_notification('notifications/resources/list_changed', empty_object.str())
}

// add_resource_template_handler registers a resource template together with
// the handler that serves the concrete URIs matching it. A URI that is not an
// enumerated resource still reads through the template, so a filesystem that
// creates files after registration stays readable.
pub fn (mut s Server) add_resource_template_handler(template ResourceTemplate, handler ResourceTemplateHandler) ! {
	if isnil(handler) {
		return error('mcp.Server.add_resource_template_handler: nil handler')
	}
	s.add_resource_template(template)!
	s.resource_template_handlers[template.uri_template] = handler
}

// add_prompt registers a prompt and its handler.
pub fn (mut s Server) add_prompt(prompt Prompt, handler PromptHandler) ! {
	if prompt.name.trim_space() == '' {
		return error('mcp.Server.add_prompt: empty prompt name')
	}
	if prompt.name in s.prompts {
		return error('mcp.Server.add_prompt: duplicate prompt `${prompt.name}`')
	}
	s.prompts[prompt.name] = RegisteredPrompt{
		prompt:  prompt
		handler: handler
	}
	s.prompt_names << prompt.name
	s.broadcast_notification('notifications/prompts/list_changed', empty_object.str())
}

// add_completion registers a completion handler for one argument of a prompt
// or resource template. `argument` is the argument name being completed.
pub fn (mut s Server) add_completion(ref CompletionRef, argument string, handler CompletionHandler) ! {
	if argument.trim_space() == '' {
		return error('mcp.Server.add_completion: empty argument name')
	}
	key := completion_key(ref, argument) or {
		return error('mcp.Server.add_completion: ${err.msg()}')
	}
	if key in s.completions {
		return error('mcp.Server.add_completion: duplicate completion `${key}`')
	}
	s.completions[key] = RegisteredCompletion{
		ref:      ref
		argument: argument
		handler:  handler
	}
}

fn completion_key(ref CompletionRef, argument string) !string {
	match ref.ref_type {
		'ref/prompt' {
			if ref.name.trim_space() == '' {
				return error('ref/prompt requires a `name`')
			}
			return 'prompt|${ref.name}|${argument}'
		}
		'ref/resource' {
			if ref.uri.trim_space() == '' {
				return error('ref/resource requires a `uri`')
			}
			return 'resource|${ref.uri}|${argument}'
		}
		else {
			return error('unsupported ref type `${ref.ref_type}`')
		}
	}
}

// notify_tools_list_changed broadcasts the tool catalog change notification.
pub fn (mut s Server) notify_tools_list_changed() {
	s.broadcast_notification('notifications/tools/list_changed', empty_object.str())
}

// notify_resources_list_changed broadcasts the resource catalog change notification.
pub fn (mut s Server) notify_resources_list_changed() {
	s.broadcast_notification('notifications/resources/list_changed', empty_object.str())
}

// notify_prompts_list_changed broadcasts the prompt catalog change notification.
pub fn (mut s Server) notify_prompts_list_changed() {
	s.broadcast_notification('notifications/prompts/list_changed', empty_object.str())
}

// notify_log broadcasts a `notifications/message` payload at `level` to every
// 2025-11-25 session, filtered per session by its latest `logging/setLevel`.
// 2026-07-28 logs are request-scoped, so they never get it: a handler logs for
// its own request with `Context.log`. `data_json` MUST be a valid JSON value
// (object preferred per spec). `logger` is optional.
pub fn (mut s Server) notify_log(level LogLevel, logger string, data_json string) {
	if !s.enable_logging {
		return
	}
	message := encode_log_message(level, logger, data_json)
	lock s.state {
		for id in s.state.sessions.keys() {
			mut session := s.state.sessions[id]
			if session.ephemeral || !session.accepts_log(level) {
				continue
			}
			session.notification_queue << message
			s.state.sessions[id] = session
		}
	}
	s.flush_stdio()
}

// queue_log queues a `notifications/message` of request `request_id` on one
// session when that session accepts `level`. On the running stdio transport it
// is written at once instead, unless the client cancelled the request, and on
// the SSE stream of an HTTP request it is sent at once.
fn (s &Server) queue_log(session_id string, request_id string, level LogLevel, logger string, data_json string) {
	mut output := s.lock_stdio_output()
	defer {
		if !isnil(output) {
			output.mutex.unlock()
		}
	}
	mut messages := []string{}
	lock s.state {
		mut session := s.state.sessions[session_id] or { return }
		if !session.accepts_log(level) {
			return
		}
		message := encode_log_message(level, logger, data_json)
		if session.transport == .stdio && !isnil(output) {
			messages = take_stdio_request_messages(mut s.state, session_id, request_id,
				message)
		} else if !push_to_sse_stream(mut s.state, session_id, message) {
			session.notification_queue << message
			s.state.sessions[session_id] = session
		}
	}
	write_locked(mut output, messages)
}

// accepts_log reports whether a log at `level` may go to this session. A
// 2026-07-28 request that set no `logLevel` gets none: there is no default.
fn (session Session) accepts_log(level LogLevel) bool {
	if !session.initialized || (session.ephemeral && !session.log_level_set) {
		return false
	}
	return !session.log_level_set || int(level) >= int(session.log_level)
}

fn encode_log_message(level LogLevel, logger string, data_json string) string {
	mut fields := ['"level":${json.encode(level.str())}']
	if logger != '' {
		fields << '"logger":${json.encode(logger)}'
	}
	payload := if data_json.trim_space() == '' { 'null' } else { data_json.trim_space() }
	fields << '"data":${payload}'
	return build_notification_message('notifications/message', '{${fields.join(',')}}')
}

// list_roots issues `roots/list` to the session and waits for the response.
// It fails at once on the per-request session of a 2026-07-28 request, which
// asks with `Context.require_roots` instead.
pub fn (mut s Server) list_roots(session_id string, timeout time.Duration) !ListRootsResult {
	response := s.send_server_request(session_id, 'roots/list', empty_object.str(), timeout)!
	return response.decode_result[ListRootsResult]()
}

// sample issues `sampling/createMessage` and waits for the LLM result. It fails
// at once on a 2026-07-28 request, which uses `Context.require_sampling`.
pub fn (mut s Server) sample(session_id string, params CreateMessageParams, timeout time.Duration) !CreateMessageResult {
	encoded := json.encode(params)
	response := s.send_server_request(session_id, 'sampling/createMessage', encoded, timeout)!
	return response.decode_result[CreateMessageResult]()
}

// elicit issues `elicitation/create` and waits for the user-supplied content.
// It fails at once on a 2026-07-28 request, which uses `Context.require_elicit`.
pub fn (mut s Server) elicit(session_id string, params ElicitParams, timeout time.Duration) !ElicitResult {
	encoded := encode_elicit_params(params)
	response := s.send_server_request(session_id, 'elicitation/create', encoded, timeout)!
	return response.decode_result[ElicitResult]()
}

fn encode_elicit_params(params ElicitParams) string {
	mut fields := []string{}
	if params.mode != '' {
		fields << '"mode":${json.encode(params.mode)}'
	}
	fields << '"message":${json.encode(params.message)}'
	if params.url != '' {
		fields << '"url":${json.encode(params.url)}'
	}
	if params.elicitation_id != '' {
		fields << '"elicitationId":${json.encode(params.elicitation_id)}'
	}
	if params.mode != 'url' {
		fields << '"requestedSchema":${encode_elicit_schema(params.requested_schema)}'
	}
	return '{${fields.join(',')}}'
}

fn encode_elicit_schema(schema ElicitSchema) string {
	type_value := if schema.type_.trim_space() == '' { 'object' } else { schema.type_ }
	mut fields := ['"type":${json.encode(type_value)}']
	properties := schema.properties.trim_space()
	fields << '"properties":${if properties == '' { '{}' } else { properties }}'
	if schema.required.len > 0 {
		fields << '"required":[${schema.required.map(json.encode(it)).join(',')}]'
	}
	return '{${fields.join(',')}}'
}

fn (mut s Server) send_server_request(session_id string, method string, params_json string, timeout time.Duration) !Response {
	request_id_quoted := s.allocate_server_request_id(session_id, method)!
	encoded := Request{
		id:     request_id_quoted
		method: method
		params: params_json
	}.encode()
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			session.notification_queue << encoded
			s.state.sessions[session_id] = session
		}
	}
	s.flush_stdio()
	return s.wait_for_response(session_id, request_id_quoted, timeout)
}

// allocate_server_request_id reserves the id of a server-initiated request.
// The per-request session of a 2026-07-28 request has no channel to the client
// for it, so that fails at once instead of waiting for the timeout.
fn (mut s Server) allocate_server_request_id(session_id string, method string) !string {
	mut request_id := ''
	mut sessionless_version := ''
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			if session.ephemeral {
				sessionless_version = session.protocol_version
			} else {
				request_id = '"server-${session.next_request_seq}"'
				session.next_request_seq++
				s.state.sessions[session_id] = session
				s.state.response_signals[pending_signal_key(session_id, request_id)] =
					sync.new_semaphore()
			}
		}
	}
	if sessionless_version != '' {
		return error('mcp.Server.send_server_request: a sessionless ${sessionless_version} request cannot send `${method}`; return `Context.require_roots`, `require_elicit` or `require_sampling` instead')
	}
	if request_id == '' {
		return error('mcp.Server.send_server_request: unknown session `${session_id}`')
	}
	return request_id
}

fn (mut s Server) deliver_response(session_id string, response Response) {
	key := pending_signal_key(session_id, response.id)
	mut signal := unsafe { &sync.Semaphore(nil) }
	lock s.state {
		// Only stash the reply if a waiter is still listening on this id.
		// `wait_for_response` removes its semaphore entry on timeout, so a
		// missing signal means the request has been abandoned and any late
		// reply must be dropped instead of accumulating in `pending_responses`.
		signal = s.state.response_signals[key] or { unsafe { nil } }
		if !isnil(signal) && session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			session.pending_responses[response.id] = response
			s.state.sessions[session_id] = session
		}
	}
	if !isnil(signal) {
		signal.post()
	}
}

fn (mut s Server) wait_for_response(session_id string, request_id string, timeout time.Duration) !Response {
	key := pending_signal_key(session_id, request_id)
	mut signal := unsafe { &sync.Semaphore(nil) }
	rlock s.state {
		signal = s.state.response_signals[key] or { unsafe { nil } }
	}
	if isnil(signal) {
		return error('mcp.Server.wait_for_response: no pending request `${request_id}`')
	}
	signaled := signal.timed_wait(timeout)
	mut response := Response{}
	mut found := false
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			if request_id in session.pending_responses {
				response = session.pending_responses[request_id]
				session.pending_responses.delete(request_id)
				found = true
			}
			s.state.sessions[session_id] = session
		}
		s.state.response_signals.delete(key)
	}
	if found {
		return response
	}
	if !signaled {
		return error('mcp.Server.wait_for_response: timeout waiting for ${request_id}')
	}
	return error('mcp.Server.wait_for_response: session `${session_id}` closed while waiting for ${request_id}')
}

// notify_elicitation_complete emits a `notifications/elicitation/complete`
// notification for the session that initiated a URL-mode elicitation. Pass
// the same `elicitation_id` that was supplied to `elicit()` so the client
// can correlate the out-of-band interaction with its pending request.
pub fn (mut s Server) notify_elicitation_complete(session_id string, elicitation_id string) {
	params := '{"elicitationId":${json.encode(elicitation_id)}}'
	message := build_notification_message('notifications/elicitation/complete', params)
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			session.notification_queue << message
			s.state.sessions[session_id] = session
		}
	}
	s.flush_stdio()
}

// notify_resource_updated emits notifications/resources/updated to every
// session that has subscribed to `uri`.
pub fn (mut s Server) notify_resource_updated(uri string) {
	params := '{"uri":${json.encode(uri)}}'
	message := build_notification_message('notifications/resources/updated', params)
	lock s.state {
		for id in s.state.sessions.keys() {
			mut session := s.state.sessions[id]
			if !session.initialized {
				continue
			}
			if uri !in session.subscribed_uris {
				continue
			}
			session.notification_queue << message
			s.state.sessions[id] = session
		}
	}
	// In 2026-07-28 the opted-in resource subscriptions replace
	// `resources/subscribe`, so a live listen stream carries this too.
	s.fan_out_listen_notification('notifications/resources/updated', params, uri, 0)
	s.flush_stdio()
}

fn (mut s Server) subscribe(session_id string, uri string) {
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			if uri !in session.subscribed_uris {
				session.subscribed_uris << uri
				s.state.sessions[session_id] = session
			}
		}
	}
}

fn (mut s Server) unsubscribe(session_id string, uri string) {
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			session.subscribed_uris = session.subscribed_uris.filter(it != uri)
			s.state.sessions[session_id] = session
		}
	}
}

fn build_notification_message(method string, params_json string) string {
	return Notification{
		method: method
		params: params_json
	}.encode()
}

fn (mut s Server) broadcast_notification(method string, params_json string) {
	message := build_notification_message(method, params_json)
	lock s.state {
		for id in s.state.sessions.keys() {
			mut session := s.state.sessions[id]
			if !session.initialized {
				continue
			}
			// A 2026-07-28 stateless session only carries the notifications of
			// its own request, never a server-wide broadcast.
			if session.ephemeral {
				continue
			}
			session.notification_queue << message
			s.state.sessions[id] = session
		}
	}
	// Live 2026-07-28 listen subscriptions get the same notification, tagged
	// per subscription and filtered by what they opted into.
	s.fan_out_listen_notification(method, params_json, '', 0)
	s.flush_stdio()
}

fn (mut s Server) drain_session_notifications(session_id string) []string {
	mut messages := []string{}
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			messages = session.notification_queue.clone()
			session.notification_queue = []string{}
			s.state.sessions[session_id] = session
		}
	}
	return messages
}

// drain_to_event_log moves queued notifications into the session's bounded
// event log and returns the assigned (id, body) pairs ready for SSE framing.
fn (mut s Server) drain_to_event_log(session_id string) []LoggedEvent {
	return s.drain_matching_to_event_log(session_id, '')
}

// progress_message_prefix is how every `notifications/progress` message for
// the raw token `progress_token` starts, as notify_progress_for encodes it.
fn progress_message_prefix(progress_token string) string {
	// Encoded the same way, then cut before the closing brace of the message.
	message := build_notification_message('notifications/progress',
		'{"progressToken":${progress_token},"progress":')
	return message[..message.len - 1]
}

// drain_matching_to_event_log works as drain_to_event_log, but only takes the
// queued messages that start with `prefix`, when it is not empty, and leaves
// the others queued.
fn (mut s Server) drain_matching_to_event_log(session_id string, prefix string) []LoggedEvent {
	mut events := []LoggedEvent{}
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			mut kept := []string{}
			for body in session.notification_queue {
				if prefix != '' && !body.starts_with(prefix) {
					kept << body
					continue
				}
				event := LoggedEvent{
					id:   session.next_event_id
					body: body
				}
				session.next_event_id++
				session.event_log << event
				events << event
			}
			session.notification_queue = kept
			if session.event_log.len > event_log_capacity {
				session.event_log =
					session.event_log[session.event_log.len - event_log_capacity..].clone()
			}
			s.state.sessions[session_id] = session
		}
	}
	return events
}

fn (s &Server) replay_events_after(session_id string, last_event_id int) []LoggedEvent {
	mut events := []LoggedEvent{}
	rlock s.state {
		if session_id in s.state.sessions {
			session := s.state.sessions[session_id]
			for event in session.event_log {
				if event.id > last_event_id {
					events << event
				}
			}
		}
	}
	return events
}

// serve_stdio starts serving MCP messages over stdio using newline framing.
// The newline framing of stdio messages is unchanged by 2026-07-28 - that
// revision removes sessions, not the transport - so the same rule still holds:
// messages are delimited by newlines and MUST NOT contain embedded newlines. We
// bypass libc stdio buffering on the way in (raw `read()` on fd 0) and flush
// stdout after every frame on the way out, so peers behind a pipe see responses
// immediately and the server reacts to each line as soon as it arrives. This is
// also the only transport that can push notifications for a live
// `subscriptions/listen` stream.
pub fn (mut s Server) serve_stdio() ! {
	$if windows {
		set_stdin_binary_mode()
	}
	mut stdout := os.stdout()
	mut source := StdinReader{}
	mut sink := StdioWriter{
		file: &stdout
	}
	s.serve_stdio_transport(mut source, mut sink, stdio_session_id, .stdio)!
}

struct StdinReader {}

fn (mut r StdinReader) read(mut buf []u8) !int {
	if buf.len == 0 {
		return io.Eof{}
	}
	n := unsafe { C.read(0, buf.data, buf.len) }
	if n == 0 {
		return io.Eof{}
	}
	if n < 0 {
		return error('mcp.stdio: read(0) failed')
	}
	return int(n)
}

struct StdioWriter {
mut:
	file &os.File = unsafe { nil }
}

fn (mut w StdioWriter) write(buf []u8) !int {
	n := w.file.write(buf)!
	w.file.flush()
	return n
}

// serve_http starts serving MCP over a single HTTP endpoint.
pub fn (mut s Server) serve_http(addr string) ! {
	if addr.trim_space() == '' {
		return error('mcp.Server.serve_http: empty address')
	}
	mut handler := HttpHandler{
		server: s
	}
	mut http_server := &http.Server{
		addr:                 addr
		handler:              handler
		accept_timeout:       100 * time.millisecond
		worker_num:           s.http_workers
		show_startup_message: false
	}
	// Listen streams stay open, so they must leave workers for the requests.
	s.max_sse_listeners = if s.http_workers > 1 { s.http_workers / 2 } else { 1 }
	s.http_server = http_server
	http_server.listen_and_serve()
}

// http_handler returns an `http.Handler` that serves MCP requests, so the
// endpoint can be mounted on an existing `http.Server` that owns the port.
// The request URL must match `ServerConfig.http_path`, the same as it must
// when `serve_http` owns the listener. `close()` stops only a listener started
// by `serve_http`, never the host's; it still ends the open listen streams.
pub fn (mut s Server) http_handler() http.Handler {
	return HttpHandler{
		server: s
	}
}

// close cancels the tasks that have not ended, ends the open HTTP
// `subscriptions/listen` streams, each with the result that closes its
// subscription, and stops the HTTP server if it is running.
pub fn (mut s Server) close() {
	s.cancel_all_tasks()
	s.end_sse_listeners()
	if !isnil(s.http_server) {
		s.http_server.close()
	}
}

// wait_till_running waits until the HTTP server transitions to the running state.
pub fn (mut s Server) wait_till_running(params http.WaitTillRunningParams) !int {
	mut retries := 0
	for isnil(s.http_server) && retries < params.max_retries {
		time.sleep(params.retry_period_ms * time.millisecond)
		retries++
	}
	if isnil(s.http_server) {
		return error('mcp.Server.wait_till_running: HTTP server is not running')
	}
	remaining_retries := if params.max_retries > retries { params.max_retries - retries } else { 0 }
	if remaining_retries == 0 {
		return error('mcp.Server.wait_till_running: HTTP server is not running')
	}
	retry_count := s.http_server.wait_till_running(
		max_retries:     remaining_retries
		retry_period_ms: params.retry_period_ms
	)!
	return retries + retry_count
}

// text_content creates a raw MCP text content item.
pub fn text_content(text string) string {
	return text_content_with_annotations(text, Annotations{})
}

// text_content_with_annotations behaves like `text_content` but attaches the
// provided `annotations` (audience, priority, lastModified) to the block.
pub fn text_content_with_annotations(text string, annotations Annotations) string {
	mut fields := ['"type":"text"', '"text":${json.encode(text)}']
	if encoded := encode_annotations(annotations) {
		fields << '"annotations":${encoded}'
	}
	return '{${fields.join(',')}}'
}

// image_content creates a raw MCP image content block. `data` must be the
// base64-encoded payload and `mime_type` the IANA media type (e.g. `image/png`).
pub fn image_content(data string, mime_type string) string {
	return image_content_with_annotations(data, mime_type, Annotations{})
}

// image_content_with_annotations behaves like `image_content` but attaches
// the provided `annotations` to the block.
pub fn image_content_with_annotations(data string, mime_type string, annotations Annotations) string {
	mut fields := ['"type":"image"', '"data":${json.encode(data)}',
		'"mimeType":${json.encode(mime_type)}']
	if encoded := encode_annotations(annotations) {
		fields << '"annotations":${encoded}'
	}
	return '{${fields.join(',')}}'
}

// audio_content creates a raw MCP audio content block. `data` must be the
// base64-encoded payload and `mime_type` the IANA media type (e.g. `audio/wav`).
pub fn audio_content(data string, mime_type string) string {
	return audio_content_with_annotations(data, mime_type, Annotations{})
}

// audio_content_with_annotations behaves like `audio_content` but attaches
// the provided `annotations` to the block.
pub fn audio_content_with_annotations(data string, mime_type string, annotations Annotations) string {
	mut fields := ['"type":"audio"', '"data":${json.encode(data)}',
		'"mimeType":${json.encode(mime_type)}']
	if encoded := encode_annotations(annotations) {
		fields << '"annotations":${encoded}'
	}
	return '{${fields.join(',')}}'
}

// resource_link_content creates a raw MCP `resource_link` content block from
// a `Resource` description. The block carries the resource's metadata —
// including any `annotations` set on the resource — so the host can render
// or read it later.
pub fn resource_link_content(resource Resource) string {
	encoded := json.encode(resource)
	if encoded.len <= 2 {
		return '{"type":"resource_link"}'
	}
	return '{"type":"resource_link",${encoded[1..]}'
}

// embedded_text_resource creates an embedded MCP text resource content block.
pub fn embedded_text_resource(uri string, mime_type string, text string) string {
	return embedded_text_resource_with_annotations(uri, mime_type, text, Annotations{})
}

// embedded_text_resource_with_annotations behaves like `embedded_text_resource`
// but attaches the provided `annotations` to the outer `EmbeddedResource`.
pub fn embedded_text_resource_with_annotations(uri string, mime_type string, text string, annotations Annotations) string {
	inner := encode_resource_text_payload(uri, mime_type, text)
	return wrap_embedded_resource(inner, annotations)
}

// embedded_blob_resource creates an embedded MCP binary resource content
// block. `blob` must be the base64-encoded payload.
pub fn embedded_blob_resource(uri string, mime_type string, blob string) string {
	return embedded_blob_resource_with_annotations(uri, mime_type, blob, Annotations{})
}

// embedded_blob_resource_with_annotations behaves like `embedded_blob_resource`
// but attaches the provided `annotations` to the outer `EmbeddedResource`.
pub fn embedded_blob_resource_with_annotations(uri string, mime_type string, blob string, annotations Annotations) string {
	inner := encode_resource_blob_payload(uri, mime_type, blob)
	return wrap_embedded_resource(inner, annotations)
}

fn encode_resource_text_payload(uri string, mime_type string, text string) string {
	encoded_uri := json.encode(uri)
	encoded_text := json.encode(text)
	if mime_type == '' {
		return '{"uri":${encoded_uri},"text":${encoded_text}}'
	}
	encoded_mime := json.encode(mime_type)
	return '{"uri":${encoded_uri},"mimeType":${encoded_mime},"text":${encoded_text}}'
}

fn encode_resource_blob_payload(uri string, mime_type string, blob string) string {
	encoded_uri := json.encode(uri)
	encoded_blob := json.encode(blob)
	if mime_type == '' {
		return '{"uri":${encoded_uri},"blob":${encoded_blob}}'
	}
	encoded_mime := json.encode(mime_type)
	return '{"uri":${encoded_uri},"mimeType":${encoded_mime},"blob":${encoded_blob}}'
}

fn wrap_embedded_resource(inner string, annotations Annotations) string {
	mut fields := ['"type":"resource"', '"resource":${inner}']
	if encoded := encode_annotations(annotations) {
		fields << '"annotations":${encoded}'
	}
	return '{${fields.join(',')}}'
}

// encode_annotations renders an `Annotations` value as JSON, omitting the
// whole object when no field is populated (returns `none`).
fn encode_annotations(annotations Annotations) ?string {
	mut fields := []string{}
	if annotations.audience.len > 0 {
		fields << '"audience":[${annotations.audience.map(json.encode(it)).join(',')}]'
	}
	if priority := annotations.priority {
		fields << '"priority":${format_number(priority)}'
	}
	if annotations.last_modified != '' {
		fields << '"lastModified":${json.encode(annotations.last_modified)}'
	}
	if fields.len == 0 {
		return none
	}
	return '{${fields.join(',')}}'
}

// prompt_text_message creates a prompt message with text content.
pub fn prompt_text_message(role string, text string) PromptMessage {
	return PromptMessage{
		role:    role
		content: text_content(text)
	}
}

// tool_text_result wraps plain text in an MCP tool result.
pub fn tool_text_result(text string) ToolResult {
	return ToolResult{
		content: '[${text_content(text)}]'
	}
}

fn tool_error_result(text string) ToolResult {
	return ToolResult{
		content:  '[${text_content(text)}]'
		is_error: true
	}
}

fn response_with_json(request_id string, result_json string) Response {
	return Response{
		id:     request_id
		result: result_json
	}
}

fn encode_initialize_result(result InitializeResult) string {
	mut fields := [
		'"protocolVersion":${json.encode(result.protocol_version)}',
		'"capabilities":${normalize_capabilities(result.capabilities)}',
		'"serverInfo":${json.encode(result.server_info)}',
	]
	if result.instructions != '' {
		fields << '"instructions":${json.encode(result.instructions)}'
	}
	return '{${fields.join(',')}}'
}

fn encode_tools_list_result(result ListToolsResult) string {
	mut fields := ['"tools":[${result.tools.map(encode_tool).join(',')}]']
	if result.next_cursor != '' {
		fields << '"nextCursor":${json.encode(result.next_cursor)}'
	}
	return '{${fields.join(',')}}'
}

fn encode_tool(tool Tool) string {
	mut fields := ['"name":${json.encode(tool.name)}',
		'"inputSchema":${normalize_tool_input_schema(tool.input_schema)}']
	if tool.title != '' {
		fields << '"title":${json.encode(tool.title)}'
	}
	if tool.description != '' {
		fields << '"description":${json.encode(tool.description)}'
	}
	if tool.output_schema.trim_space() != '' {
		fields << '"outputSchema":${tool.output_schema.trim_space()}'
	}
	if encoded_annotations := encode_tool_annotations(tool.annotations) {
		fields << '"annotations":${encoded_annotations}'
	}
	if tool.icons.len > 0 {
		fields << '"icons":${json.encode(tool.icons)}'
	}
	if tool.execution.task_support != '' {
		fields << '"execution":{"taskSupport":${json.encode(tool.execution.task_support)}}'
	}
	if tool.meta.trim_space() != '' {
		fields << '"_meta":${tool.meta.trim_space()}'
	}
	return '{${fields.join(',')}}'
}

fn encode_tool_annotations(annotations ToolAnnotations) ?string {
	mut fields := []string{}
	if annotations.title != '' {
		fields << '"title":${json.encode(annotations.title)}'
	}
	if hint := annotations.read_only_hint {
		fields << '"readOnlyHint":${hint.str()}'
	}
	if hint := annotations.destructive_hint {
		fields << '"destructiveHint":${hint.str()}'
	}
	if hint := annotations.idempotent_hint {
		fields << '"idempotentHint":${hint.str()}'
	}
	if hint := annotations.open_world_hint {
		fields << '"openWorldHint":${hint.str()}'
	}
	if fields.len == 0 {
		return none
	}
	return '{${fields.join(',')}}'
}

fn encode_tool_result(result ToolResult) string {
	// `content` is REQUIRED by the 2025-11-25 schema (CallToolResult.content),
	// so always emit at least an empty array; clients reading the result MUST
	// be able to find `content` whether or not the tool produced output.
	content_payload := if result.content.trim_space() == '' {
		'[]'
	} else {
		result.content.trim_space()
	}
	mut fields := ['"content":${content_payload}', '"isError":${result.is_error.str()}']
	if result.structured_content.trim_space() != '' {
		fields << '"structuredContent":${result.structured_content.trim_space()}'
	}
	return '{${fields.join(',')}}'
}

fn encode_prompt_result(result GetPromptResult) string {
	mut fields := [
		'"messages":[${result.messages.map(encode_prompt_message).join(',')}]',
	]
	if result.description != '' {
		fields << '"description":${json.encode(result.description)}'
	}
	return '{${fields.join(',')}}'
}

fn encode_prompt_message(message PromptMessage) string {
	return '{"role":${json.encode(message.role)},"content":${message.content}}'
}

fn (mut s Server) serve_stdio_transport(mut reader io.Reader, mut writer io.Writer, session_id string, transport SessionTransport) ! {
	mut output := &StdioOutput{
		writer: writer
	}
	s.set_stdio_output(output)
	defer {
		s.set_stdio_output(unsafe { nil })
	}
	// The client's requests and notifications are handled in order on a thread of
	// their own, so that this loop goes on reading while a handler runs: a handler
	// that asks the client (list_roots, sampling, elicitation) waits for an answer
	// only this loop can read, and it delivers it.
	work := chan StdioWork{cap: 64}
	handler := spawn s.handle_stdio_messages(work, mut output, session_id, transport)
	mut framer := new_stdio_framer(s.max_stdio_frame_bytes)
	mut chunk := []u8{len: 4096}
	for {
		message := framer.next() or {
			error_response := Response{
				error: normalize_response_error(err)
			}.encode()
			output.write(mut s, session_id, error_response) or {
				work.close()
				handler.wait()!
				return err
			}
			continue
		}
		if message != '' {
			s.route_stdio_message(message, session_id, work)
			continue
		}
		bytes_read := reader.read(mut chunk) or {
			if err is os.Eof || err is io.Eof {
				s.flush_stdio_framer(mut framer, work, session_id)
				work.close()
				handler.wait()!
				return s.finish_stdio_stream(mut output)
			}
			work.close()
			handler.wait()!
			return err
		}
		if bytes_read == 0 {
			s.flush_stdio_framer(mut framer, work, session_id)
			work.close()
			handler.wait()!
			return s.finish_stdio_stream(mut output)
		}
		framer.chunk = chunk[..bytes_read]
	}
}

// flush_stdio_framer hands the frame the stream ended without a delimiter for
// to the handler, so a client that writes its last message and closes the pipe
// still gets an answer. It must run before the work channel is closed.
fn (mut s Server) flush_stdio_framer(mut framer StdioFramer, work chan StdioWork, session_id string) {
	final := framer.flush()
	if final == '' {
		return
	}
	s.route_stdio_message(final, session_id, work)
}

// StdioWork is a client message for the stdio handler thread, with the raw
// JSON id it was recorded under when it is a request.
struct StdioWork {
	raw        string
	request_id string
}

// handle_stdio_messages handles the client's messages that serve_stdio_transport
// reads, in the order it reads them, and writes the answers, until `work` is closed.
// A failed write ends the transport: the rest are read and dropped, and the error is
// returned.
// A request the client cancelled is answered with nothing, and skipped when it
// was cancelled before it started.
fn (mut s Server) handle_stdio_messages(work chan StdioWork, mut output StdioOutput, session_id string, transport SessionTransport) ! {
	for {
		item := <-work or { return }
		if item.request_id != '' && s.is_stdio_request_cancelled(item.request_id) {
			s.finish_stdio_request(item.request_id)
			continue
		}
		mut messages := []string{}
		if dispatch_result := s.dispatch_message(item.raw, session_id, transport) {
			// What a 2026-07-28 request queued on its own session and was not
			// written yet goes out before its response.
			for event in dispatch_result.events {
				messages << event.body
			}
			messages << if dispatch_result.has_response { dispatch_result.response } else { '' }
		} else {
			messages << Response{
				error: normalize_response_error(err)
			}.encode()
		}
		output.write_answer(mut s, session_id, item.request_id, messages) or {
			drain_stdio_messages(work)
			return err
		}
	}
}

// drain_stdio_messages reads `work` until it is closed, so that the read loop that
// fills it never waits on a handler that has stopped.
fn drain_stdio_messages(work chan StdioWork) {
	for {
		_ := <-work or { return }
	}
}

// route_stdio_message does in the read loop what must not wait behind a running
// handler (handle_stdio_messages), and hands the rest of `raw` to `work`. The
// client's answer to a server request is delivered at once, as a handler may be
// waiting for it. A `notifications/cancelled` cancels its request at once, and
// still goes on to the notification handler. A request is recorded as in
// flight, so that it can be cancelled.
fn (mut s Server) route_stdio_message(raw string, session_id string, work chan StdioWork) {
	trimmed := raw.trim_space()
	if trimmed.len == 0 || trimmed[0] != `{` {
		work <- StdioWork{
			raw: raw
		}
		return
	}
	envelope := decode_envelope(trimmed) or {
		work <- StdioWork{
			raw: raw
		}
		return
	}
	if _ := check_envelope(envelope) {
		// dispatch_message reports the malformed message.
		work <- StdioWork{
			raw: raw
		}
		return
	}
	if envelope.method.len == 0 {
		if is_notification_id(envelope.id) {
			work <- StdioWork{
				raw: raw
			}
			return
		}
		s.deliver_response(session_id, Response{
			id:     envelope.id
			result: envelope.result
			error:  envelope.error
		})
		return
	}
	if is_notification_id(envelope.id) {
		if envelope.method == 'notifications/cancelled' {
			if params := decode_value[CancelledParams](envelope.params) {
				s.cancel_stdio_request(params.request_id)
			}
		}
		work <- StdioWork{
			raw: raw
		}
		return
	}
	request_id := envelope.id.trim_space()
	lock s.state {
		s.state.stdio_requests[request_id] = false
	}
	work <- StdioWork{
		raw:        raw
		request_id: request_id
	}
}

// cancel_stdio_request applies a `notifications/cancelled` the running stdio
// transport received: the request it names, if still in flight, is marked
// cancelled, and a live listen subscription it names ends, so that nothing more
// is sent for either. It holds the output lock, as every writer of a request's
// messages does from its cancel check to its write, so none goes out once it
// returns; a listen request cancelled before it registered never registers.
fn (mut s Server) cancel_stdio_request(request_id string) {
	id := request_id.trim_space()
	mut output := s.lock_stdio_output()
	if isnil(output) {
		return
	}
	defer {
		output.mutex.unlock()
	}
	lock s.state {
		if id in s.state.stdio_requests {
			s.state.stdio_requests[id] = true
		}
		s.state.listen_subscriptions.delete(id)
	}
}

// is_stdio_running reports whether a stdio transport runs.
fn (s &Server) is_stdio_running() bool {
	rlock s.state {
		return !isnil(s.state.stdio_output)
	}
	return false
}

// is_stdio_request_cancelled reports whether the client cancelled an in-flight
// stdio request.
fn (s &Server) is_stdio_request_cancelled(request_id string) bool {
	rlock s.state {
		return s.state.stdio_requests[request_id] or { false }
	}
	return false
}

// finish_stdio_request forgets an in-flight stdio request and reports whether
// the client cancelled it.
fn (mut s Server) finish_stdio_request(request_id string) bool {
	if request_id == '' {
		return false
	}
	mut cancelled := false
	lock s.state {
		cancelled = s.state.stdio_requests[request_id] or { false }
		s.state.stdio_requests.delete(request_id)
	}
	return cancelled
}

// finish_stdio_stream closes the transport and terminates any listen stream
// still open on it. A 2026-07-28 listen stream has no SubscriptionsListenResult
// to send at this point - the channel itself is gone - so the spec's
// `notifications/cancelled` is what the client sees.
fn (mut s Server) finish_stdio_stream(mut output StdioOutput) ! {
	output.mutex.lock()
	defer {
		output.mutex.unlock()
	}
	for message in s.terminate_listen_subscriptions() {
		output.writer.write(encode_stdio_message(message).bytes())!
	}
}

// StdioOutput is the output of a running stdio transport. Its read loop and
// any other thread that sends the client a message (a server-initiated
// request, a notification) write through it, one at a time.
@[heap]
struct StdioOutput {
mut:
	writer io.Writer
	mutex  &sync.Mutex = sync.new_mutex()
}

// write writes `message`, unless it is empty, and then what is queued for the
// session, in that order.
fn (mut o StdioOutput) write(mut s Server, session_id string, message string) ! {
	o.mutex.lock()
	defer {
		o.mutex.unlock()
	}
	if message != '' {
		o.writer.write(encode_stdio_message(message).bytes())!
	}
	for queued in s.drain_session_notifications(session_id) {
		o.writer.write(encode_stdio_message(queued).bytes())!
	}
}

// write_answer writes each of `messages` that is not empty, each followed by
// what is queued for the session, unless the client cancelled stdio request
// `request_id`, which it forgets. The cancel check and the writes happen under
// the output lock, which cancel_stdio_request holds to apply a cancel, so that
// no answer goes out once the read loop has applied one.
fn (mut o StdioOutput) write_answer(mut s Server, session_id string, request_id string, messages []string) ! {
	o.mutex.lock()
	defer {
		o.mutex.unlock()
	}
	if s.finish_stdio_request(request_id) {
		return
	}
	for message in messages {
		if message != '' {
			o.writer.write(encode_stdio_message(message).bytes())!
		}
		for queued in s.drain_session_notifications(session_id) {
			o.writer.write(encode_stdio_message(queued).bytes())!
		}
	}
}

// write_locked writes `messages` on `output`, if any; the caller holds its
// lock (lock_stdio_output). A write error is left to the read loop, whose next
// write meets it too.
fn write_locked(mut output StdioOutput, messages []string) {
	if isnil(output) {
		return
	}
	for message in messages {
		output.writer.write(encode_stdio_message(message).bytes()) or { return }
	}
}

// lock_stdio_output locks the output of the running stdio transport and
// returns it, or returns nil when none runs. cancel_stdio_request holds it to
// apply a cancel, so a writer that holds it from its cancel check to its write
// sends nothing once the read loop has applied the cancel.
fn (s &Server) lock_stdio_output() &StdioOutput {
	mut output := unsafe { &StdioOutput(nil) }
	rlock s.state {
		output = s.state.stdio_output
	}
	if !isnil(output) {
		output.mutex.lock()
	}
	return output
}

// take_stdio_request_messages empties the queue of `session_id` and returns
// it followed by `message`, unless the client cancelled stdio request
// `request_id`. The caller holds the state lock.
fn take_stdio_request_messages(mut state ServerState, session_id string, request_id string, message string) []string {
	mut messages := []string{}
	if session_id in state.sessions {
		mut session := state.sessions[session_id]
		if session.notification_queue.len > 0 {
			messages = session.notification_queue
			session.notification_queue = []string{}
			state.sessions[session_id] = session
		}
	}
	if !(state.stdio_requests[request_id] or { false }) {
		messages << message
	}
	return messages
}

fn (mut s Server) set_stdio_output(output &StdioOutput) {
	lock s.state {
		s.state.stdio_output = output
		s.state.stdio_requests.clear()
	}
}

// flush_stdio writes what is queued for the stdio session while a stdio
// transport is running, so that a message queued outside its read loop goes
// out now: otherwise it would wait until the read loop had answered the
// client's next message, and a server-initiated request would wait for an
// answer the client had not been asked for. A write error is left to the read
// loop, whose next write meets it too.
fn (s &Server) flush_stdio() {
	s.flush_stdio_session(stdio_session_id)
}

// flush_stdio_session writes what is queued for a stdio session, which is the
// per-request session of a 2026-07-28 stdio request too, so that its progress
// and log notifications go out while the handler runs.
fn (s &Server) flush_stdio_session(session_id string) {
	mut output := unsafe { &StdioOutput(nil) }
	rlock s.state {
		output = s.state.stdio_output
	}
	if isnil(output) {
		return
	}
	mut server := unsafe { s }
	output.write(mut server, session_id, '') or {}
}

fn (mut s Server) dispatch_message(raw string, session_id string, transport SessionTransport) !DispatchResult {
	trimmed := raw.trim_space()
	if trimmed.len == 0 || trimmed[0] == `[` {
		return ProtocolError{
			response_error: invalid_request
		}
	}
	envelope := decode_envelope(trimmed) or {
		decode_error, id := envelope_decode_error(trimmed)
		if decode_error.code == parse_error.code {
			return ProtocolError{
				response_error: parse_error
			}
		}
		return DispatchResult{
			has_response: true
			response:     Response{
				id:    id
				error: decode_error
			}.encode()
			error_code:   decode_error.code
		}
	}
	if err := check_envelope(envelope) {
		return DispatchResult{
			has_response: true
			response:     Response{
				id:    envelope.reply_id()
				error: err
			}.encode()
			error_code:   err.code
		}
	}
	return s.dispatch_envelope(envelope, session_id, transport)
}

// resolve_scope decides whether a request runs on the 2025-11-25 stateful path
// or the 2026-07-28 stateless one. 2026-07-28 declares the protocol version in
// `params._meta` on every request, so the `_meta` value alone is authoritative
// for the stdio transport and is cross-checked against the
// `MCP-Protocol-Version` header by the HTTP layer. A 2026-07-28 HTTP
// notification need not carry `_meta`: `header_version`, the version of its
// header, then stands for it, so that it runs in a 2026-07-28 scope too.
fn (mut s Server) resolve_scope(envelope MessageEnvelope, session_id string, transport SessionTransport, header_version string) RequestScope {
	mut scope := RequestScope{
		session_id: session_id
		transport:  transport
	}
	mut meta := extract_stateless_meta(envelope.params)
	if meta.protocol_version == '' {
		meta = StatelessMeta{
			...meta
			protocol_version: header_version
		}
	}
	requested := meta.protocol_version
	// `RequestMetaObject` only binds requests: a notification's `_meta` is a
	// `NotificationMetaObject`, which has none of its required keys.
	is_request := envelope.method.len != 0 && !is_notification_id(envelope.id)
	if requested == '' {
		if is_request && s.is_modern_only() {
			// Without a legacy revision there is no session to fall back to:
			// the request is a malformed 2026-07-28 one, never an
			// uninitialized legacy one, and `initialize` is no exception.
			scope.rejected = s.modern_only_error(check_request_meta(meta) or { invalid_params })
			return scope
		}
		scope.session = s.session_for_request(session_id, transport)
		if scope.session == none && meta.reserved && is_request && transport == .stdio
			&& envelope.method != 'initialize' {
			// stdio has no header to tell the revisions apart: reserved
			// 2026-07-28 keys without a usable protocol version make a malformed
			// 2026-07-28 request, not an uninitialized 2025-11-25 one. On HTTP
			// the headers decide, and `initialize` is always the legacy handshake.
			scope.rejected = check_request_meta(meta) or { invalid_params }
		}
		return scope
	}
	if requested !in s.supported_versions {
		scope.rejected = s.unsupported_version_error(requested)
		return scope
	}
	if requested != protocol_version_2026_07_28 {
		// Only 2026-07-28 defines the reserved `_meta` namespace, so any other
		// known revision keeps using the stateful session when there is one.
		if existing := s.session_for_request(session_id, transport) {
			scope.session = existing
			return scope
		}
		// A request that names a revision but has no session is still
		// sessionless; it simply keeps that revision's wire behaviour, which
		// `scope.is_2026()` reads off the synthetic session.
		return s.stateless_scope(mut scope, s.create_ephemeral_session(meta, transport))
	}
	if is_request {
		if err := check_request_meta(meta) {
			scope.rejected = err
			return scope
		}
	}
	return s.stateless_scope(mut scope, s.create_ephemeral_session(meta, transport))
}

// check_request_meta enforces the 2026-07-28 `RequestMetaObject` requirements:
// the reserved `_meta` must name both the protocol version and the client's
// capabilities, and every reserved key must have its schema type. A request
// that breaks them is malformed, which the spec answers with invalid_params.
fn check_request_meta(meta StatelessMeta) ?ResponseError {
	if meta.mistyped != '' {
		return ResponseError{
			code:    invalid_params.code
			message: '`_meta.${meta.mistyped}` has the wrong type.'
		}
	}
	if meta.protocol_version == '' {
		return ResponseError{
			code:    invalid_params.code
			message: 'A 2026-07-28 request must set `_meta.${meta_protocol_version_key}`.'
		}
	}
	if meta.client_capabilities == '' {
		return ResponseError{
			code:    invalid_params.code
			message: 'A 2026-07-28 request must set `_meta.${meta_client_capabilities_key}`.'
		}
	}
	if meta.log_level != '' {
		parse_log_level(meta.log_level) or {
			return ResponseError{
				code:    invalid_params.code
				message: 'Unknown `_meta.${meta_log_level_key}` `${meta.log_level}`.'
			}
		}
	}
	return none
}

// stateless_scope points a scope at a synthetic per-request session.
fn (s &Server) stateless_scope(mut scope RequestScope, ephemeral Session) RequestScope {
	scope.session_id = ephemeral.id
	scope.session = ephemeral
	scope.stateless = true
	return scope
}

// release_scope drops the synthetic session of a stateless request. The
// 2025-11-25 path never owns its session here and is left untouched.
fn (mut s Server) release_scope(scope RequestScope) {
	if scope.stateless {
		s.delete_session(scope.session_id)
	}
}

// unsupported_version_error renders the 2026-07-28
// UnsupportedProtocolVersionError payload.
fn (s &Server) unsupported_version_error(requested string) ResponseError {
	return ResponseError{
		code:    unsupported_protocol_version.code
		message: unsupported_protocol_version.message
		data:    '{"supported":${json.encode(s.supported_versions)},"requested":${json.encode(requested)}}'
	}
}

// create_ephemeral_session builds the per-request session of the 2026-07-28
// stateless path: no handshake ran, so the lifecycle gates are already
// satisfied and every piece of state comes from the request's `_meta`. It is
// stored only for the duration of the request so that the request-scoped
// notifier APIs (`notify_log`, `notify_progress_for`) can reach the response
// stream, and `release_scope` drops it before the request completes.
fn (mut s Server) create_ephemeral_session(meta StatelessMeta, transport SessionTransport) Session {
	mut session := Session{
		id:                  'stateless-${uuid.new_v7()}'
		transport:           transport
		protocol_version:    meta.protocol_version
		client_info:         normalize_client_info(decode_client_info(meta.client_info))
		client_capabilities: normalize_capabilities(meta.client_capabilities)
		initialize_complete: true
		initialized:         true
		ephemeral:           true
		notification_queue:  []string{}
		pending_responses:   map[string]Response{}
		progress_seen:       map[string]f64{}
	}
	// 2026-07-28 has no `logging/setLevel`; the log level of a request is the
	// one its `_meta` asked for, and without it no log is delivered at all.
	if level := parse_log_level(meta.log_level) {
		session.log_level = level
		session.log_level_set = true
	}
	s.store_session(session)
	return session
}

fn (mut s Server) dispatch_envelope(envelope MessageEnvelope, session_id string, transport SessionTransport) !DispatchResult {
	return s.dispatch_envelope_on(envelope, session_id, transport, unsafe { nil }, '', '')
}

// dispatch_envelope_on dispatches `envelope`, and sends the notifications of a
// stateless request on `stream` as they come, when it is not nil.
// `header_version` is the `MCP-Protocol-Version` of a stateless HTTP POST,
// empty elsewhere (see resolve_scope). `caller` is the identity of an HTTP
// request (see `Context.caller`).
fn (mut s Server) dispatch_envelope_on(envelope MessageEnvelope, session_id string, transport SessionTransport, stream &SseStream, header_version string, caller string) !DispatchResult {
	mut scope := s.resolve_scope(envelope, session_id, transport, header_version)
	scope.caller = caller
	bound := !isnil(stream) && scope.stateless
	if bound {
		mut sse := unsafe { stream }
		s.bind_sse_stream(scope.session_id, mut sse)
	}
	defer {
		if bound {
			s.unbind_sse_stream(stream)
		}
		s.release_scope(scope)
	}
	if scope.rejected.code != 0 {
		if transport == .stdio && envelope.method.len != 0 && is_notification_id(envelope.id) {
			// JSON-RPC forbids replying to a notification; only HTTP can
			// report it, through its status code.
			return DispatchResult{}
		}
		return DispatchResult{
			has_response: true
			response:     error_response_for(envelope.id, scope.rejected).encode()
			error_code:   scope.rejected.code
		}
	}
	if envelope.method.len == 0 {
		if !is_notification_id(envelope.id) {
			s.deliver_response(scope.session_id, Response{
				id:     envelope.id
				result: envelope.result
				error:  envelope.error
			})
		}
		return DispatchResult{}
	}
	if is_notification_id(envelope.id) {
		s.handle_notification(Notification{
			method: envelope.method
			params: envelope.params
		}, scope)!
		return DispatchResult{}
	}
	req := Request{
		id:     envelope.id
		method: envelope.method
		params: envelope.params
	}
	mut handled := s.handle_request(req, scope)!
	if handled.no_response {
		// A stdio `subscriptions/listen` keeps its stream open: the
		// acknowledgement is queued on the shared outbox instead.
		return DispatchResult{}
	}
	mut response := handled.response
	if scope.is_2026() {
		response = s.apply_stateless_result_fields(req, response)
	}
	mut result := DispatchResult{
		has_response: true
		response:     response.encode()
		error_code:   response.error.code
		session_id:   handled.session_id
		open_events:  handled.open_events
	}
	if scope.stateless {
		// Drain before the deferred release drops the ephemeral session; the
		// HTTP layer only writes these onto the wire for an SSE-accepted POST.
		result.events = s.drain_to_event_log(scope.session_id)
	}
	return result
}

fn (mut s Server) handle_request(req Request, scope RequestScope) !HandledRequest {
	defer {
		s.clear_request_state(scope.session_id, req.id)
	}
	return s.handle_request_impl(req, scope) or {
		// Session exhaustion is a server capacity failure, not a JSON-RPC
		// method error: let the HTTP layer answer 503 with a clear message.
		if err is SessionLimitError {
			return err
		}
		if scope.is_2026() && err is InputRequired {
			// 2026-07-28 replaces server-initiated requests with a result that
			// asks for input, so this is a success, not a failure, once the
			// MRTR rules hold.
			input := err as InputRequired
			session := scope.session or { Session{} }
			check_input_required(input, req.method, session.client_capabilities) or {
				return HandledRequest{
					response: error_response_for(req.id, err)
				}
			}
			return HandledRequest{
				response: response_with_json(req.id, encode_input_required_result(input))
			}
		}
		// On 2025-11-25 a handler cannot ask the client for input through the
		// result, so it stays an internal error.
		return HandledRequest{
			response: error_response_for(req.id, err)
		}
	}
}

fn (mut s Server) handle_request_impl(req Request, scope RequestScope) !HandledRequest {
	if scope.is_2026() && req.method in stateless_removed_methods {
		// 2026-07-28 dropped the handshake and the session-bound methods.
		return ProtocolError{
			response_error: method_not_found
			request_id:     req.id
		}
	}
	if req.method == 'ping' {
		return HandledRequest{
			response: response_with_json(req.id, empty_object.str())
		}
	}
	if req.method == 'initialize' {
		return s.handle_initialize(req, scope.session_id, scope.transport)
	}
	if scope.is_2026() && req.method == 'subscriptions/listen' {
		return s.handle_subscriptions_listen(req, scope)
	}
	if req.method == 'server/discover' {
		// `server/discover` is callable before `initialize`, so it bypasses the
		// initialized gate and tolerates a missing session, exactly like `ping`.
		mut version := s.protocol_version
		if session := scope.session {
			version = session.protocol_version
		}
		return s.discover_response(req, version)
	}
	session := scope.session or {
		return ProtocolError{
			response_error: server_not_initialized
			request_id:     req.id
		}
	}
	if !scope.stateless && (!session.initialize_complete || !session.initialized) {
		return ProtocolError{
			response_error: server_not_initialized
			request_id:     req.id
		}
	}
	// Only 2026-07-28 has MRTR retries, and only the methods that may answer
	// input_required can be retried, so only those requests carry answers.
	retry := if scope.is_2026() && req.method in input_required_methods {
		decode_retry_input(req.params) or { return invalid_params_error(req.id, err.msg()) }
	} else {
		RetryInput{}
	}
	ctx := s.context_from_session(req, session, retry, scope.caller)
	match req.method {
		'tools/list' {
			return s.handle_tools_list(req, ctx.protocol_version)
		}
		'tools/call' {
			return s.handle_tools_call(req, ctx)
		}
		'resources/list' {
			return s.handle_resources_list(req)
		}
		'resources/read' {
			return s.handle_resources_read(req, ctx)
		}
		'resources/directory/read' {
			if !s.enable_directory_read {
				return ProtocolError{
					response_error: method_not_found
					request_id:     req.id
				}
			}
			return s.handle_directory_read(req)
		}
		'skills/list' {
			if !s.enable_skills {
				return ProtocolError{
					response_error: method_not_found
					request_id:     req.id
				}
			}
			return s.handle_skills_list(req)
		}
		'skills/get' {
			if !s.enable_skills {
				return ProtocolError{
					response_error: method_not_found
					request_id:     req.id
				}
			}
			return s.handle_skills_get(req)
		}
		'resources/templates/list' {
			return s.handle_resource_templates_list(req)
		}
		'resources/subscribe' {
			return s.handle_resources_subscribe(req, scope.session_id)
		}
		'resources/unsubscribe' {
			return s.handle_resources_unsubscribe(req, scope.session_id)
		}
		'logging/setLevel' {
			return s.handle_logging_set_level(req, scope.session_id)
		}
		'completion/complete' {
			return s.handle_completion_complete(req, ctx)
		}
		'prompts/list' {
			return s.handle_prompts_list(req)
		}
		'prompts/get' {
			return s.handle_prompts_get(req, ctx)
		}
		'tasks/get', 'tasks/update', 'tasks/cancel' {
			return s.handle_task_request(req, ctx)
		}
		else {
			return ProtocolError{
				response_error: method_not_found
				request_id:     req.id
			}
		}
	}
}

fn (mut s Server) handle_initialize(req Request, session_id string, transport SessionTransport) !HandledRequest {
	params := req.decode_params[InitializeParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if s.is_modern_only() {
		// Reached only through a `_meta` naming a modern revision other than
		// 2026-07-28: no modern revision has a handshake.
		return ProtocolError{
			response_error: method_not_found
			request_id:     req.id
		}
	}
	mut session := s.ensure_session_for_initialize(session_id, transport)!
	if session.initialize_complete {
		return ProtocolError{
			response_error: invalid_request
			request_id:     req.id
		}
	}
	// Per MCP lifecycle: the server echoes the requested version when it
	// supports it, and offers another one otherwise; the client decides
	// whether to proceed or disconnect on a mismatch. The session runs on the
	// version the server answered with.
	session.protocol_version = s.negotiated_protocol_version(params.protocol_version)
	session.client_info = normalize_client_info(params.client_info)
	session.client_capabilities = normalize_capabilities(params.capabilities)
	session.initialize_complete = true
	session.initialized = false
	s.store_session(session)
	result := InitializeResult{
		protocol_version: session.protocol_version
		capabilities:     s.capabilities_json(session.protocol_version)
		server_info:      s.server_info
		instructions:     s.instructions
	}
	return HandledRequest{
		response:   response_with_json(req.id, encode_initialize_result(result))
		session_id: if transport == .http { session.id } else { '' }
	}
}

// handle_tools_list answers `tools/list`. The 2026-07-28 `Tool` has no
// `execution` member, so `task_support` stays a server-side setting there.
fn (mut s Server) handle_tools_list(req Request, version string) !HandledRequest {
	params := decode_optional_params[CursorParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	start, end, next_cursor := paginate_bounds(s.tool_names.len, params.cursor)!
	mut tools := []Tool{cap: end - start}
	for name in s.tool_names[start..end] {
		tool := s.tools[name].tool
		tools << if version == protocol_version_2026_07_28 {
			Tool{
				...tool
				execution: ToolExecution{}
			}
		} else {
			tool
		}
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_tools_list_result(ListToolsResult{
			tools:       tools
			next_cursor: next_cursor
		}))
	}
}

fn (mut s Server) handle_tools_call(req Request, ctx Context) !HandledRequest {
	params := decode_optional_params[ToolCallParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if params.name !in s.tools {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	arguments_json := json_object_or_empty(params.arguments)
	if arguments_json[0] != json_open_brace {
		return invalid_params_error(req.id, '`arguments` must be an object')
	}
	entry := s.tools[params.name]
	mut call_ctx := ctx
	call_ctx.task_capable = s.task_capable(entry.tool, ctx)
	if !call_ctx.task_capable && entry.tool.execution.task_support == 'required'
		&& s.tasks_apply(ctx) {
		// The tool cannot serve a client that cannot receive a task.
		return missing_tasks_capability(req.id)
	}
	result := entry.handler(call_ctx, arguments_json) or {
		if err is ProtocolError {
			return err
		}
		if err is ResponseError {
			return err
		}
		if err is InputRequired {
			// 2026-07-28 asks the client for input through the result, so the
			// sentinel must reach the dispatcher instead of being reported as a
			// tool failure.
			return err
		}
		if err is RunAsTask {
			if !call_ctx.can_run_as_task() {
				return internal_error_with('`${params.name}` cannot run as a task for this request')
			}
			return s.create_tool_task(req, call_ctx, params.name, arguments_json, err as RunAsTask)
		}
		return HandledRequest{
			response: response_with_json(req.id, encode_tool_result(tool_error_result(err.msg())))
		}
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_tool_result(result))
	}
}

fn (mut s Server) handle_resources_list(req Request) !HandledRequest {
	params := decode_optional_params[CursorParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	start, end, next_cursor := paginate_bounds(s.resource_uris.len, params.cursor)!
	mut resources := []Resource{cap: end - start}
	for uri in s.resource_uris[start..end] {
		resources << s.resources[uri].resource
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_value(ListResourcesResult{
			resources:   resources
			next_cursor: next_cursor
		}))
	}
}

// resource_not_found_error is the error for a `resources/read` URI the server
// does not serve. 2026-07-28 renumbered resource-not-found from -32002 to
// -32602 (Invalid Params); earlier revisions keep the old code, so the
// negotiated revision of the request decides which one is sent.
fn resource_not_found_error(uri string, protocol_version string) ResponseError {
	code := if protocol_version == protocol_version_2026_07_28 {
		invalid_params.code
	} else {
		resource_not_found.code
	}
	return ResponseError{
		code:    code
		message: 'Resource not found.'
		data:    '{"uri":${json.encode(uri)}}'
	}
}

fn (mut s Server) handle_resources_read(req Request, ctx Context) !HandledRequest {
	params := req.decode_params[ReadResourceParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if params.uri in s.resources {
		entry := s.resources[params.uri]
		if !isnil(entry.handler) {
			result := entry.handler(ctx, params.uri) or { return err }
			return HandledRequest{
				response: response_with_json(req.id, encode_value(result))
			}
		}
	}
	if skill_uri := s.skill_uri_for_resource(params.uri) {
		return s.read_skill_resource(req, ctx, skill_uri, params.uri)
	}
	if template_handler := s.template_handler_for(params.uri) {
		result := template_handler(ctx, params.uri) or { return err }
		return HandledRequest{
			response: response_with_json(req.id, encode_value(result))
		}
	}
	return ProtocolError{
		response_error: resource_not_found_error(params.uri, ctx.protocol_version)
		request_id:     req.id
	}
}

// template_handler_for returns the handler of the first registered template
// that matches `uri`, in uri_template order.
fn (s &Server) template_handler_for(uri string) ?ResourceTemplateHandler {
	mut templates := s.resource_template_handlers.keys()
	templates.sort()
	for template in templates {
		if uri_matches_template(template, uri) {
			if handler := s.resource_template_handlers[template] {
				return handler
			}
		}
	}
	return none
}

// uri_matches_template reports whether `uri` fills `template`. A `{name}`
// expression matches one non-empty segment without `/`; a `{+name}` expression
// matches anything, slashes included (RFC 6570 levels 1 and 2).
fn uri_matches_template(template string, uri string) bool {
	// Track the reachable URI offsets after each literal or expression.
	// Adjacent variables can have many equivalent splits. Visit each offset once per step.
	mut reachable := []bool{len: uri.len + 1}
	reachable[0] = true
	mut i := 0
	for i < template.len {
		if template[i] == `{` {
			end := template[i..].index_u8(`}`)
			if end < 0 {
				return false
			}
			allow_slash := template[i + 1] == `+`
			mut active := false
			for j in 0 .. uri.len {
				start := reachable[j]
				reachable[j] = active
				active = (active || start) && (allow_slash || uri[j] != `/`)
			}
			reachable[uri.len] = active
			i += end + 1
		} else {
			for j := uri.len; j > 0; j-- {
				reachable[j] = reachable[j - 1] && uri[j - 1] == template[i]
			}
			reachable[0] = false
			i++
		}
	}
	return reachable[uri.len]
}

struct SetLevelParams {
	level string
}

struct CompletionRequestArgument {
	name  string
	value string
}

struct CompletionRequestContext {
	arguments string @[raw]
}

struct CompletionRequestParams {
	ref      CompletionRef
	argument CompletionRequestArgument
	context  CompletionRequestContext
}

fn (mut s Server) handle_completion_complete(req Request, ctx Context) !HandledRequest {
	if s.completions.len == 0 {
		return ProtocolError{
			response_error: method_not_found
			request_id:     req.id
		}
	}
	params := req.decode_params[CompletionRequestParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	key := completion_key(params.ref, params.argument.name) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if params.argument.name == '' {
		return invalid_params_error(req.id, '`argument.name` is required')
	}
	entry := s.completions[key] or {
		// An argument without a completer gets an empty list, but only on a
		// prompt the server knows.
		if params.ref.ref_type == 'ref/prompt' && params.ref.name !in s.prompts {
			return invalid_params_error(req.id, 'unknown prompt `${params.ref.name}`')
		}
		return HandledRequest{
			response: response_with_json(req.id, encode_completion_result(CompletionResult{}))
		}
	}
	arguments_json := json_object_or_empty(params.context.arguments)
	result := entry.handler(ctx, params.argument.value, arguments_json) or {
		if err is ProtocolError {
			return err
		}
		if err is ResponseError {
			return err
		}
		return ProtocolError{
			response_error: ResponseError{
				code:    internal_error.code
				message: err.msg()
			}
			request_id:     req.id
		}
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_completion_result(result))
	}
}

fn encode_completion_result(result CompletionResult) string {
	// MCP 2025-11-25 caps completion responses at 100 values. We clamp here
	// and surface the truncation through `hasMore: true` so clients keep
	// requesting refinements instead of silently losing options.
	clamped := if result.values.len > completion_values_limit {
		result.values[..completion_values_limit]
	} else {
		result.values
	}
	mut completion_fields := [
		'"values":[${clamped.map(json.encode(it)).join(',')}]',
	]
	if total := result.total {
		completion_fields << '"total":${total}'
	}
	mut has_more_value := result.values.len > completion_values_limit
	if explicit := result.has_more {
		has_more_value = explicit || has_more_value
	}
	if result.has_more != none || has_more_value {
		completion_fields << '"hasMore":${has_more_value.str()}'
	}
	return '{"completion":{${completion_fields.join(',')}}}'
}

fn (mut s Server) handle_logging_set_level(req Request, session_id string) !HandledRequest {
	if !s.enable_logging {
		return ProtocolError{
			response_error: method_not_found
			request_id:     req.id
		}
	}
	params := req.decode_params[SetLevelParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	level := parse_log_level(params.level) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	s.set_session_log_level(session_id, level)
	return HandledRequest{
		response: response_with_json(req.id, empty_object.str())
	}
}

fn (mut s Server) set_session_log_level(session_id string, level LogLevel) {
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			session.log_level = level
			session.log_level_set = true
			s.state.sessions[session_id] = session
		}
	}
}

fn (mut s Server) handle_resources_subscribe(req Request, session_id string) !HandledRequest {
	params := req.decode_params[SubscribeParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if params.uri.trim_space() == '' {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	s.subscribe(session_id, params.uri)
	return HandledRequest{
		response: response_with_json(req.id, empty_object.str())
	}
}

fn (mut s Server) handle_resources_unsubscribe(req Request, session_id string) !HandledRequest {
	params := req.decode_params[SubscribeParams]() or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	s.unsubscribe(session_id, params.uri)
	return HandledRequest{
		response: response_with_json(req.id, empty_object.str())
	}
}

fn (mut s Server) handle_resource_templates_list(req Request) !HandledRequest {
	params := decode_optional_params[CursorParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	start, end, next_cursor := paginate_bounds(s.resource_template_ids.len, params.cursor)!
	mut templates := []ResourceTemplate{cap: end - start}
	for uri_template in s.resource_template_ids[start..end] {
		templates << s.resource_templates[uri_template]
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_value(ListResourceTemplatesResult{
			resource_templates: templates
			next_cursor:        next_cursor
		}))
	}
}

fn (mut s Server) handle_prompts_list(req Request) !HandledRequest {
	params := decode_optional_params[CursorParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	start, end, next_cursor := paginate_bounds(s.prompt_names.len, params.cursor)!
	mut prompts := []Prompt{cap: end - start}
	for name in s.prompt_names[start..end] {
		prompts << s.prompts[name].prompt
	}
	return HandledRequest{
		response: response_with_json(req.id, encode_value(ListPromptsResult{
			prompts:     prompts
			next_cursor: next_cursor
		}))
	}
}

fn (mut s Server) handle_prompts_get(req Request, ctx Context) !HandledRequest {
	params := decode_optional_params[GetPromptParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	if params.name !in s.prompts {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	entry := s.prompts[params.name]
	arguments_json := json_object_or_empty(params.arguments)
	check_prompt_arguments(entry.prompt, arguments_json) or {
		return invalid_params_error(req.id, err.msg())
	}
	result := entry.handler(ctx, arguments_json) or { return err }
	return HandledRequest{
		response: response_with_json(req.id, encode_prompt_result(result))
	}
}

fn (mut s Server) handle_notification(notification Notification, scope RequestScope) ! {
	if (scope.is_2026() || s.is_modern_only())
		&& notification.method in stateless_removed_methods {
		// 2026-07-28 dropped the handshake, so there is nothing to confirm.
		return ProtocolError{
			response_error: method_not_found
		}
	}
	match notification.method {
		'notifications/initialized' {
			mut session := scope.session or {
				return ProtocolError{
					response_error: server_not_initialized
				}
			}
			if !session.initialize_complete {
				return ProtocolError{
					response_error: server_not_initialized
				}
			}
			session.initialized = true
			s.store_session(session)
		}
		'notifications/cancelled' {
			if params := notification.decode_params[CancelledParams]() {
				// The stdio read loop already applied it to the connection when
				// it read it. Applying it again here, behind the read loop, could
				// cancel a later request that reuses the id.
				if scope.transport != .stdio || !s.is_stdio_running() {
					s.mark_cancelled(scope.session_id, params.request_id)
				}
			}
		}
		else {}
	}
	s.call_notification_handler(notification, scope)
}

// call_notification_handler passes a client notification on to the server's
// `notification_handler`, with the context of the session it came in on.
fn (mut s Server) call_notification_handler(notification Notification, scope RequestScope) {
	if isnil(s.notification_handler) {
		return
	}
	request := Request{
		method: notification.method
		params: notification.params
	}
	ctx := if session := scope.session {
		s.context_from_session(request, session, RetryInput{}, scope.caller)
	} else {
		Context{
			session_id: scope.session_id
			method:     notification.method
			transport:  scope.transport
			server:     unsafe { s }
		}
	}
	s.notification_handler(ctx, notification.method, notification.params)
}

struct CancelledParams {
	request_id string @[json: requestId; raw]
	reason     string @[omitempty]
}

fn (mut s Server) mark_cancelled(session_id string, request_id string) {
	id := request_id.trim_space()
	if id.len == 0 {
		return
	}
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			if id !in session.cancelled_requests {
				session.cancelled_requests << id
				s.state.sessions[session_id] = session
			}
		}
	}
}

// is_context_cancelled reports whether the request of `ctx` was cancelled: on
// the running stdio transport by its connection, on HTTP by closing its SSE
// stream, else by its session.
fn (s &Server) is_context_cancelled(ctx Context) bool {
	if ctx.task_id != '' {
		return s.is_task_cancelled(ctx.task_id)
	}
	rlock s.state {
		if ctx.transport == .stdio && !isnil(s.state.stdio_output) {
			if cancelled := s.state.stdio_requests[ctx.request_id] {
				return cancelled
			}
		}
		if stream := s.state.sse_streams[ctx.session_id] {
			if stream.closed {
				return true
			}
		}
		if session := s.state.sessions[ctx.session_id] {
			return ctx.request_id in session.cancelled_requests
		}
	}
	return false
}

fn (s &Server) is_request_cancelled(session_id string, request_id string) bool {
	mut cancelled := false
	rlock s.state {
		if session_id in s.state.sessions {
			cancelled = request_id in s.state.sessions[session_id].cancelled_requests
		}
	}
	return cancelled
}

fn (mut s Server) clear_request_state(session_id string, request_id string) {
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			session.cancelled_requests = session.cancelled_requests.filter(it != request_id)
			session.progress_seen.delete(request_id)
			s.state.sessions[session_id] = session
		}
	}
}

// notify_progress_for queues a `notifications/progress` of request `request_id`
// on its session. On the running stdio transport it is written at once
// instead, unless the client cancelled the request, and on the SSE stream of an
// HTTP request it is sent at once.
fn (s &Server) notify_progress_for(session_id string, request_id string, progress_token string, progress f64, total f64, message string) {
	mut fields := [
		'"progressToken":${progress_token}',
		'"progress":${format_number(progress)}',
	]
	if total != 0 {
		fields << '"total":${format_number(total)}'
	}
	if message != '' {
		fields << '"message":${json.encode(message)}'
	}
	params := '{${fields.join(',')}}'
	notification := build_notification_message('notifications/progress', params)
	mut output := s.lock_stdio_output()
	defer {
		if !isnil(output) {
			output.mutex.unlock()
		}
	}
	mut messages := []string{}
	lock s.state {
		mut session := s.state.sessions[session_id] or { return }
		// MCP 2025-11-25 mandates `progress` strictly increases per token.
		if last := session.progress_seen[request_id] {
			if progress <= last {
				return
			}
		}
		session.progress_seen[request_id] = progress
		if session.transport == .stdio && !isnil(output) {
			s.state.sessions[session_id] = session
			messages = take_stdio_request_messages(mut s.state, session_id, request_id,
				notification)
		} else if push_to_sse_stream(mut s.state, session_id, notification) {
			s.state.sessions[session_id] = session
		} else {
			session.notification_queue << notification
			s.state.sessions[session_id] = session
		}
	}
	write_locked(mut output, messages)
}

fn format_number(value f64) string {
	if value == f64(i64(value)) {
		return i64(value).str()
	}
	return value.str()
}

fn (s &Server) capabilities_json(version string) string {
	if s.capabilities_override != '' {
		return normalize_capabilities(s.capabilities_override)
	}
	mut parts := []string{}
	if s.tool_names.len != 0 {
		parts << '"tools":{"listChanged":true}'
	}
	if s.resource_uris.len != 0 || s.resource_template_ids.len != 0 || s.enable_skills
		|| s.skills.len != 0 || s.enable_ui {
		// Skills and MCP Apps both require resources.
		parts << '"resources":{"listChanged":true,"subscribe":true}'
	}
	if s.prompt_names.len != 0 {
		parts << '"prompts":{"listChanged":true}'
	}
	if s.enable_logging {
		parts << '"logging":{}'
	}
	if s.completions.len != 0 {
		parts << '"completions":{}'
	}
	// Skills and Tasks target 2026-07-28. Apps also supports the legacy handshake.
	mut extensions := []string{}
	if s.enable_skills && version == protocol_version_2026_07_28 {
		// Directory reads are a setting of the extension, so they are
		// advertised only with it.
		settings := if s.enable_directory_read { '{"directoryRead":true}' } else { '{}' }
		extensions << '"${skills_extension}":${settings}'
	}
	if s.enable_tasks && version == protocol_version_2026_07_28 {
		extensions << '"${tasks_extension}":{}'
	}
	if s.enable_ui {
		extensions << '"${ui_extension}":{}'
	}
	if extensions.len != 0 {
		parts << '"extensions":{${extensions.join(',')}}'
	}
	return '{${parts.join(',')}}'
}

// encode_discover_result renders a `server/discover` result. The CacheableResult
// fields (`resultType`, `ttlMs`, `cacheScope`) only exist in 2026-07-28, so
// they are emitted for sessions negotiated to that revision and omitted
// otherwise.
fn encode_discover_result(
	capabilities string,
	versions []string,
	instructions string,
	version string,
	ttl_ms int,
	cache_scope string
) string {
	mut encoded_versions := []string{}
	for supported in versions {
		encoded_versions << json.encode(supported)
	}
	mut fields := [
		'"supportedVersions":[${encoded_versions.join(',')}]',
		'"capabilities":${normalize_capabilities(capabilities)}',
	]
	if instructions != '' {
		fields << '"instructions":${json.encode(instructions)}'
	}
	if version == protocol_version_2026_07_28 {
		fields << '"resultType":"complete"'
		fields << '"ttlMs":${ttl_ms.str()}'
		fields << '"cacheScope":${json.encode(cache_scope)}'
	}
	return '{${fields.join(',')}}'
}

// apply_stateless_result_fields returns `response` with the top-level fields
// every 2026-07-28 stateless result must carry: `resultType` on every result,
// plus `ttlMs` and `cacheScope` on the CacheableResult methods. Injecting here
// rather than in each encoder keeps the 2025-11-25 results untouched by
// construction - the function is only reached when `scope.is_2026()` holds.
// A result that already declares its own `resultType` keeps it: that is the
// MRTR `input_required` result and the listen result.
fn (s &Server) apply_stateless_result_fields(req Request, response Response) Response {
	if response.error.code != 0 || response.result.len == 0 {
		return response
	}
	mut result := response.result
	body := json_object_body(result) or { return response }
	if !has_top_level_result_type(result) {
		mut fields := ['"resultType":"complete"']
		if req.method in stateless_cacheable_methods {
			fields << '"ttlMs":${s.cache_ttl_ms.str()}'
			fields << '"cacheScope":${json.encode(s.cache_scope)}'
		}
		// An empty result, such as the acknowledgement of `tasks/cancel`,
		// takes the fields alone.
		separator := if body.trim_space() == '' { '' } else { ',' }
		result = '{${fields.join(',')}${separator}${body}}'
	}
	// 2026-07-28 removed the handshake, so the result `_meta` is the only place
	// a client can learn which server answered it.
	result = with_result_meta_member(result, meta_server_info_key, s.server_info_json())
	return Response{
		jsonrpc: response.jsonrpc
		id:      response.id
		result:  result
		error:   response.error
	}
}

// server_info_json renders the `Implementation` that identifies the server in a
// 2026-07-28 result `_meta`. The schema requires `name` and `version`.
fn (s &Server) server_info_json() string {
	name := json.encode(s.server_info.name)
	version := json.encode(s.server_info.version)
	return '{"name":${name},"version":${version}}'
}

// JSON byte values, spelled numerically so the scanners below stay readable
// without escape sequences.
const json_colon = u8(0x3a)
const json_comma = u8(0x2c)
const json_quote = u8(0x22)
const json_backslash = u8(0x5c)
const json_open_brace = u8(0x7b)
const json_close_brace = u8(0x7d)
const json_open_bracket = u8(0x5b)
const json_close_bracket = u8(0x5d)
const json_space = u8(0x20)
const json_tab = u8(0x09)
const json_newline = u8(0x0a)
const json_carriage_return = u8(0x0d)

// JsonSpan locates one member of a JSON object body.
struct JsonSpan {
	// key_start is the index just past the member's key, where `:` follows.
	key_start int
	// obj_start is the index of the `{` opening the member's object value.
	obj_start int
	// obj_end is the index of the `}` closing it.
	obj_end int
}

// json_object_body returns the body of a JSON object string, or none when the
// value is not an object.
fn json_object_body(value string) ?string {
	trimmed := value.trim_space()
	if trimmed.len < 2 || trimmed[0] != json_open_brace
		|| trimmed[trimmed.len - 1] != json_close_brace {
		return none
	}
	return trimmed[1..trimmed.len - 1]
}

// skip_json_space returns the first index at or after `from` that is not JSON
// whitespace.
fn skip_json_space(body string, from int) int {
	mut i := from
	for i < body.len {
		ch := body[i]
		if ch != json_space && ch != json_tab && ch != json_newline
			&& ch != json_carriage_return {
			return i
		}
		i++
	}
	return i
}

// find_top_level_key locates a member key at the top level of a JSON object
// body, ignoring keys nested inside other values and every string that is a
// value: only a string where a member name can appear, at the start of the
// body or after a top-level comma, is a key. It returns the index just past
// the key, or -1 when the key is absent.
fn find_top_level_key(body string, key string) int {
	quoted := json.encode(key)
	mut depth := 0
	mut in_string := false
	mut escaped := false
	mut expect_key := true
	for i := 0; i < body.len; i++ {
		ch := body[i]
		if in_string {
			if escaped {
				escaped = false
			} else if ch == json_backslash {
				escaped = true
			} else if ch == json_quote {
				in_string = false
			}
			continue
		}
		if ch == json_quote {
			if depth == 0 {
				if expect_key && body[i..].starts_with(quoted) {
					return i + quoted.len
				}
				expect_key = false
			}
			in_string = true
			continue
		}
		if ch == json_open_brace || ch == json_open_bracket {
			depth++
		} else if ch == json_close_brace || ch == json_close_bracket {
			depth--
		} else if ch == json_comma && depth == 0 {
			expect_key = true
		}
	}
	return -1
}

// find_top_level_object_member locates a member whose value is an object.
fn find_top_level_object_member(body string, key string) ?JsonSpan {
	key_end := find_top_level_key(body, key)
	if key_end < 0 {
		return none
	}
	return object_member_span(body, key_end)
}

// object_member_span finishes the scan started just past a member's key: it
// expects a colon followed by an object value and reports where that value is.
fn object_member_span(body string, key_end int) ?JsonSpan {
	mut i := skip_json_space(body, key_end)
	if i >= body.len || body[i] != json_colon {
		return none
	}
	i = skip_json_space(body, i + 1)
	if i >= body.len || body[i] != json_open_brace {
		return none
	}
	mut depth := 0
	mut in_string := false
	mut escaped := false
	for j := i; j < body.len; j++ {
		ch := body[j]
		if in_string {
			if escaped {
				escaped = false
			} else if ch == json_backslash {
				escaped = true
			} else if ch == json_quote {
				in_string = false
			}
			continue
		}
		if ch == json_quote {
			in_string = true
			continue
		}
		if ch == json_open_brace {
			depth++
		} else if ch == json_close_brace {
			depth--
			if depth == 0 {
				return JsonSpan{
					key_start: key_end
					obj_start: i
					obj_end:   j
				}
			}
		}
	}
	return none
}

// with_result_meta_member adds a `"key":value` member to a result's `_meta`,
// creating the object when the result has none and merging into it when it
// already has one, so a reserved key is never duplicated.
fn with_result_meta_member(result_json string, key string, value_json string) string {
	body := json_object_body(result_json) or { return result_json }
	member := '${json.encode(key)}:${value_json}'
	mut fields := []string{}
	mut meta_fields := []string{}
	if span := find_top_level_object_member(body, '_meta') {
		// JsonSpan.key_start is just past the key, so step back over it to
		// exclude the existing `"_meta"` member from the kept fields.
		key_begin := span.key_start - json.encode('_meta').len
		before := body[..key_begin].trim_space().trim_right(',')
		if before.len != 0 {
			fields << before
		}
		inner := body[span.obj_start + 1..span.obj_end].trim_space()
		if inner.len != 0 {
			meta_fields << inner
		}
		after := body[span.obj_end + 1..].trim_space().trim_left(',')
		if after.len != 0 {
			fields << after
		}
	} else {
		trimmed := body.trim_space()
		if trimmed.len != 0 {
			fields << trimmed
		}
	}
	meta_fields << member
	fields << '"_meta":{${meta_fields.join(',')}}'
	return '{${fields.join(',')}}'
}

// has_top_level_result_type reports whether a result already declares its own
// `resultType`, as the MRTR `input_required` and listen results do.
fn has_top_level_result_type(result_json string) bool {
	body := json_object_body(result_json) or { return false }
	return find_top_level_key(body, 'resultType') >= 0
}

// discover_response answers `server/discover` for the protocol revision in
// effect on this request.
fn (s &Server) discover_response(req Request, version string) HandledRequest {
	result_json := encode_discover_result(s.capabilities_json(version), s.supported_versions,
		s.instructions, version, s.cache_ttl_ms, s.cache_scope)
	return HandledRequest{
		response: response_with_json(req.id, result_json)
	}
}

// SubscriptionFilter is the set of notifications a `subscriptions/listen`
// request opts into. Every field is opt-in: the server MUST NOT send a type
// that was not asked for.
pub struct SubscriptionFilter {
pub:
	tools_list_changed     bool     @[json: toolsListChanged]
	prompts_list_changed   bool     @[json: promptsListChanged]
	resources_list_changed bool     @[json: resourcesListChanged]
	resource_uris          []string @[json: resourceSubscriptions]
	// task_ids asks for the `notifications/tasks` of these tasks of the Tasks
	// extension.
	task_ids []string @[json: taskIds]
}

// SubscriptionListenParams is the payload of a `subscriptions/listen` request.
pub struct SubscriptionListenParams {
pub mut:
	notifications SubscriptionFilter
}

// ListenSubscription is one live 2026-07-28 registration: what the client asked
// for, and the subset the server agreed to send.
struct ListenSubscription {
mut:
	id      string
	filter  SubscriptionFilter
	honored SubscriptionFilter
}

// is_empty reports whether a filter asks for nothing at all.
fn (f SubscriptionFilter) is_empty() bool {
	return !f.tools_list_changed && !f.prompts_list_changed
		&& !f.resources_list_changed && f.resource_uris.len == 0 && f.task_ids.len == 0
}

// wants reports whether a notification kind belongs on this subscription's
// stream. `uri` is only meaningful for `notifications/resources/updated`, and
// holds the task id for `notifications/tasks`.
fn (f SubscriptionFilter) wants(method string, uri string) bool {
	return match method {
		'notifications/tools/list_changed' { f.tools_list_changed }
		'notifications/prompts/list_changed' { f.prompts_list_changed }
		'notifications/resources/list_changed' { f.resources_list_changed }
		'notifications/resources/updated' { uri in f.resource_uris }
		'notifications/tasks' { uri in f.task_ids }
		else { false }
	}
}

// encode_subscription_filter renders a filter, emitting only the opted-in
// types.
fn encode_subscription_filter(filter SubscriptionFilter) string {
	mut fields := []string{}
	if filter.tools_list_changed {
		fields << '"toolsListChanged":true'
	}
	if filter.prompts_list_changed {
		fields << '"promptsListChanged":true'
	}
	if filter.resources_list_changed {
		fields << '"resourcesListChanged":true'
	}
	if filter.resource_uris.len != 0 {
		fields << '"resourceSubscriptions":${json.encode(filter.resource_uris)}'
	}
	if filter.task_ids.len != 0 {
		fields << '"taskIds":${json.encode(filter.task_ids)}'
	}
	if fields.len == 0 {
		return '{}'
	}
	return '{${fields.join(',')}}'
}

// tag_subscription_params injects the reserved subscriptionId `_meta` key that
// every notification on a listen stream must carry. `params_json` MUST be a
// JSON object; anything else is wrapped rather than mangled. `subscription_id`
// is the raw JSON request ID, including its numeric or string type.
fn tag_subscription_params(params_json string, subscription_id string) string {
	meta := '"_meta":{"${meta_subscription_id_key}":${subscription_id}}'
	trimmed := params_json.trim_space()
	if trimmed.len < 2 || trimmed[0] != `{` || trimmed[trimmed.len - 1] != `}` {
		return '{${meta}}'
	}
	inner := trimmed[1..trimmed.len - 1].trim_space()
	if inner.len == 0 {
		return '{${meta}}'
	}
	return '{${inner},${meta}}'
}

// encode_listen_acknowledged renders the mandatory first message of a
// subscription stream: the notification types the server honors, tagged with
// the raw JSON subscription id.
fn encode_listen_acknowledged(filter SubscriptionFilter, subscription_id string) string {
	id_meta := '"_meta":{"${meta_subscription_id_key}":${subscription_id}}'
	params := '{"notifications":${encode_subscription_filter(filter)},${id_meta}}'
	return build_notification_message(listen_acknowledged_method, params)
}

// encode_listen_result renders the SubscriptionsListenResult that closes a
// listen stream: an empty result object carrying the subscription id.
// encode_listen_result renders the SubscriptionsListenResult that closes a
// listen stream. The schema requires both `resultType` and a `_meta` carrying
// the raw JSON subscription id, so both are always present.
fn encode_listen_result(subscription_id string) string {
	return '{"resultType":"complete","_meta":{"${meta_subscription_id_key}":${subscription_id}}}'
}

// handle_subscriptions_listen opens a 2026-07-28 subscription stream. stdio
// keeps the stream open on the shared stdout channel and answers the listen
// request with nothing, and so does HTTP on the SSE stream of the request.
// Without one (HTTP/2) the stream is finite: the acknowledgement and the
// closing SubscriptionsListenResult are the whole response.
fn (mut s Server) handle_subscriptions_listen(req Request, scope RequestScope) !HandledRequest {
	params := decode_optional_params[SubscriptionListenParams](req.params) or {
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	filter := params.notifications
	if filter.task_ids.len != 0 && s.enable_tasks {
		session := scope.session or { Session{} }
		if !declares_tasks(session.client_capabilities) {
			return missing_tasks_capability(req.id)
		}
	}
	if filter.is_empty() {
		// Nothing was opted into, so there is no stream to open.
		return ProtocolError{
			response_error: invalid_params
			request_id:     req.id
		}
	}
	// The acknowledgement names only what this server can actually produce: a
	// list-changed kind with nothing in the registry is omitted, as the schema
	// specifies. Resource URIs are dynamic, so those are honored as requested.
	honored := s.honored_subscription_filter(filter, scope.caller)
	if scope.transport == .http {
		if s.open_sse_listen(scope.session_id, ListenSubscription{
			id:      req.id
			filter:  filter
			honored: honored
		})
		{
			return HandledRequest{
				no_response: true
			}
		}
		return HandledRequest{
			response:    response_with_json(req.id, encode_listen_result(req.id))
			open_events: [encode_listen_acknowledged(honored, req.id)]
		}
	}
	s.ensure_session(stdio_session_id, .stdio)
	s.open_listen_subscription(req.id, filter, honored)
	return HandledRequest{
		no_response: true
	}
}

// honored_subscription_filter intersects a requested filter with what this
// server can actually notify about. A list-changed kind whose registry is
// empty is dropped, because the acknowledgement is specified to name the
// subset the server agreed to honor, and so is a task the server does not know
// or `caller` cannot reach.
fn (s &Server) honored_subscription_filter(filter SubscriptionFilter, caller string) SubscriptionFilter {
	return SubscriptionFilter{
		task_ids:               s.known_task_ids(filter.task_ids, caller)
		tools_list_changed:     filter.tools_list_changed && s.tool_names.len != 0
		prompts_list_changed:   filter.prompts_list_changed && s.prompt_names.len != 0
		resources_list_changed: filter.resources_list_changed
			&& (s.resource_uris.len != 0 || s.resource_template_ids.len != 0)
		resource_uris:          filter.resource_uris.clone()
	}
}

// open_listen_subscription records a live stdio listen registration and
// acknowledges it. On the running stdio transport the acknowledgement is
// written at once, and a listen request the client already cancelled neither
// registers nor is acknowledged.
fn (mut s Server) open_listen_subscription(id string, filter SubscriptionFilter, honored SubscriptionFilter) {
	ack := encode_listen_acknowledged(honored, id)
	mut output := s.lock_stdio_output()
	defer {
		if !isnil(output) {
			output.mutex.unlock()
		}
	}
	mut messages := []string{}
	lock s.state {
		if s.state.stdio_requests[id] or { false } {
			return
		}
		s.state.listen_subscriptions[id] = ListenSubscription{
			id:      id
			filter:  filter
			honored: honored
		}
		if isnil(output) {
			mut session := s.state.sessions[stdio_session_id] or { return }
			session.notification_queue << ack
			s.state.sessions[stdio_session_id] = session
		} else {
			messages = take_stdio_request_messages(mut s.state, stdio_session_id, id, ack)
		}
	}
	write_locked(mut output, messages)
}

// fan_out_listen_notification pushes a notification to every live listen
// subscription that asked for it, tagged with that subscription's id. It only
// reaches subscriptions that opted in, and never carries a request-scoped
// notification (progress, log message) which belongs to a single request.
// A non-zero `task_revision` marks the `notifications/tasks` of task `uri` at
// that revision, which goes nowhere once a newer change of the task came.
fn (mut s Server) fan_out_listen_notification(method string, params_json string, uri string, task_revision u64) {
	s.fan_out_sse_listeners(method, params_json, uri, task_revision)
	rlock s.state {
		if s.state.listen_subscriptions.len == 0 {
			return
		}
	}
	// On the running transport the tagged messages are written at once, under
	// the output lock, so a subscription cancelled before gets none.
	mut output := s.lock_stdio_output()
	defer {
		if !isnil(output) {
			output.mutex.unlock()
		}
	}
	mut messages := []string{}
	lock s.state {
		if task_revision != 0 && !is_current_task_notice(mut s.state, uri, task_revision) {
			return
		}
		mut session := s.state.sessions[stdio_session_id] or { return }
		for _, subscription in s.state.listen_subscriptions {
			if !subscription.honored.wants(method, uri) {
				continue
			}
			messages << build_notification_message(method,
				tag_subscription_params(params_json, subscription.id))
		}
		if messages.len == 0 {
			return
		}
		session.notification_queue << messages
		if !isnil(output) {
			messages = session.notification_queue
			session.notification_queue = []string{}
		}
		s.state.sessions[stdio_session_id] = session
	}
	write_locked(mut output, messages)
}

// terminate_listen_subscriptions drops every live listen registration and
// returns the `notifications/cancelled` bodies the transport should write to
// close their streams. This is the only server-initiated use of
// `notifications/cancelled` on stdio.
fn (mut s Server) terminate_listen_subscriptions() []string {
	lock s.state {
		mut messages := []string{}
		for id, _ in s.state.listen_subscriptions {
			messages << build_notification_message('notifications/cancelled',
				'{"requestId":${id}}')
		}
		s.state.listen_subscriptions.clear()
		return messages
	}
}

// negotiated_protocol_version picks the revision an `initialize` handshake
// settles on: the legacy version the client asked for when the server supports
// it, the server's fallback legacy version otherwise. 2026-07-28 and later have
// no handshake, so `initialize` never negotiates them.
fn (s &Server) negotiated_protocol_version(requested string) string {
	trimmed := requested.trim_space()
	if is_legacy_version(trimmed) && trimmed in s.supported_versions {
		return trimmed
	}
	return s.legacy_version
}

// is_legacy_version reports whether `version` predates 2026-07-28, the first
// revision without the `initialize` handshake. Revisions are ISO dates, so
// they compare as strings.
fn is_legacy_version(version string) bool {
	return version != '' && version < protocol_version_2026_07_28
}

// fallback_legacy_version is the legacy revision `initialize` falls back to:
// the preferred one when it is legacy, the latest supported legacy one
// otherwise, and none on a modern-only server.
fn fallback_legacy_version(preferred string, supported []string) string {
	if is_legacy_version(preferred) {
		return preferred
	}
	mut latest := ''
	for version in supported {
		if is_legacy_version(version) && version > latest {
			latest = version
		}
	}
	return latest
}

// is_modern_only reports whether the server speaks no revision older than
// 2026-07-28, and so neither runs the handshake nor keeps sessions.
fn (s &Server) is_modern_only() bool {
	return s.legacy_version == ''
}

// modern_only_error appends the supported revisions to `err`, as a
// modern-only server should when it turns down a request that names no
// protocol version: a legacy client has no other way to learn them.
fn (s &Server) modern_only_error(err ResponseError) ResponseError {
	return ResponseError{
		code:    err.code
		message: '${err.message} This server supports only protocol versions ${s.supported_versions.join(', ')}.'
		data:    '{"supported":${json.encode(s.supported_versions)}}'
	}
}

// negotiated_version_for returns the revision in effect for a request: the
// session's negotiated one, or the server preference when the request arrives
// before a session exists.
fn (s &Server) negotiated_version_for(session_id string, transport SessionTransport) string {
	if session := s.session_for_request(session_id, transport) {
		return session.protocol_version
	}
	return s.protocol_version
}

fn (mut s Server) ensure_session_for_initialize(session_id string, transport SessionTransport) !Session {
	if transport == .stdio {
		return s.ensure_session(stdio_session_id, .stdio)
	}
	if session_id != '' {
		return s.ensure_session(session_id, .http)
	}
	return s.create_http_session()!
}

fn (mut s Server) ensure_session(session_id string, transport SessionTransport) Session {
	if session := s.get_session(session_id) {
		return session
	}
	session := Session{
		id:               session_id
		transport:        transport
		protocol_version: s.protocol_version
	}
	s.store_session(session)
	return session
}

// reap_expired_sessions removes idle HTTP sessions older than `session_ttl_ms`.
// Callers must hold `lock s.state`.
fn reap_expired_sessions(mut state ServerState, session_ttl_ms int, now_ms i64) {
	if session_ttl_ms <= 0 {
		return
	}
	mut expired := []string{}
	for id, session in state.sessions {
		if session.transport != .http || session.ephemeral {
			continue
		}
		if now_ms - session.last_active_ms < session_ttl_ms {
			continue
		}
		// Sessions with an open SSE stream or an in-flight server request
		// are still active even if no new request has updated them.
		if id in state.sse_streams || session.pending_responses.len > 0 {
			continue
		}
		expired << id
	}
	for id in expired {
		state.sessions.delete(id)
	}
}

fn (mut s Server) create_http_session() !Session {
	now_ms := time.now().unix_milli()
	for tries := 0; tries < 8; tries++ {
		session := Session{
			id:               uuid.new_v7().str()
			transport:        .http
			protocol_version: s.protocol_version
			last_active_ms:   now_ms
		}
		mut limited := false
		mut stored := false
		lock s.state {
			// The expiry sweep, the cap check, the existence check and the
			// insert share one lock section, so concurrent requests can never
			// exceed the cap or receive the same session id.
			reap_expired_sessions(mut s.state, s.session_ttl_ms, now_ms)
			if s.max_sessions > 0 && s.state.sessions.len >= s.max_sessions {
				limited = true
			} else if session.id !in s.state.sessions {
				s.state.sessions[session.id] = session
				stored = true
			}
		}
		if limited {
			return SessionLimitError{}
		}
		if stored {
			return session
		}
	}
	return error('mcp.Server: could not allocate a unique session id')
}

fn (mut s Server) touch_session(session_id string) {
	if session_id == '' {
		return
	}
	now_ms := time.now().unix_milli()
	lock s.state {
		if session_id in s.state.sessions {
			mut session := s.state.sessions[session_id]
			session.last_active_ms = now_ms
			s.state.sessions[session_id] = session
		}
	}
}

fn (s &Server) session_for_request(session_id string, transport SessionTransport) ?Session {
	if transport == .stdio {
		return s.get_session(stdio_session_id)
	}
	if session_id == '' {
		return none
	}
	return s.get_session(session_id)
}

fn (mut s Server) store_session(session Session) {
	mut updated := session
	updated.last_active_ms = time.now().unix_milli()
	lock s.state {
		s.state.sessions[updated.id] = updated
	}
}

fn (s &Server) get_session(session_id string) ?Session {
	mut session := Session{}
	mut found := false
	rlock s.state {
		if session_id in s.state.sessions {
			session = s.state.sessions[session_id]
			found = true
		}
	}
	if !found {
		return none
	}
	return session
}

fn (s &Server) session_exists(session_id string) bool {
	mut found := false
	rlock s.state {
		found = session_id in s.state.sessions
	}
	return found
}

fn (mut s Server) delete_session(session_id string) bool {
	mut deleted := false
	mut orphaned_signals := []&sync.Semaphore{}
	prefix := pending_signal_key(session_id, '')
	lock s.state {
		if session_id in s.state.sessions {
			s.state.sessions.delete(session_id)
			deleted = true
		}
		for key, signal in s.state.response_signals {
			if key.starts_with(prefix) {
				orphaned_signals << signal
			}
		}
	}
	for mut signal in orphaned_signals {
		signal.post()
	}
	return deleted
}

fn (s &Server) context_from_session(req Request, session Session, retry RetryInput, caller string) Context {
	traceparent, tracestate, baggage := extract_trace_meta(req.params)
	return Context{
		session_id:          session.id
		request_id:          req.id
		method:              req.method
		transport:           session.transport
		protocol_version:    session.protocol_version
		client_info:         session.client_info
		client_capabilities: session.client_capabilities
		progress_token:      extract_progress_token(req.params)
		traceparent:         traceparent
		tracestate:          tracestate
		baggage:             baggage
		input_responses:     retry.responses
		request_state:       retry.state
		caller:              caller
		server:              unsafe { s }
	}
}

// caller_of returns the identity `ServerConfig.caller_identity` gives an HTTP
// request, empty when it is not set.
fn (s &Server) caller_of(req http.Request) string {
	return if isnil(s.caller_identity) { '' } else { s.caller_identity(req) }
}

// MetaParams wraps the optional MCP `_meta` request field for JSON decoding.
pub struct MetaParams {
pub:
	meta MetaPayload @[json: '_meta']
}

// MetaPayload contains metadata extracted from an MCP request.
pub struct MetaPayload {
pub:
	progress_token string @[json: progressToken; raw]
	// The reserved 2026-07-28 keys. The scalar fields decode to plain values;
	// the object fields stay raw so they can be re-used verbatim.
	protocol_version    string @[json: 'io.modelcontextprotocol/protocolVersion']
	client_info         string @[json: 'io.modelcontextprotocol/clientInfo'; raw]
	client_capabilities string @[json: 'io.modelcontextprotocol/clientCapabilities'; raw]
	log_level           string @[json: 'io.modelcontextprotocol/logLevel']
	// The W3C trace context members are plain `_meta` keys (SEP-414).
	traceparent string
	tracestate  string
	baggage     string
}

// extract_trace_meta reads the W3C trace context members of a request's
// `_meta`. A malformed or absent `_meta` yields empty fields.
fn extract_trace_meta(params string) (string, string, string) {
	trimmed := params.trim_space()
	if trimmed.len == 0 || trimmed == null.str() {
		return '', '', ''
	}
	wrapper := json.decode_standard[MetaParams](trimmed) or { return '', '', '' }
	return wrapper.meta.traceparent.trim_space(), wrapper.meta.tracestate.trim_space(), wrapper.meta.baggage.trim_space()
}

fn extract_progress_token(params string) string {
	trimmed := params.trim_space()
	if trimmed.len == 0 || trimmed == null.str() {
		return ''
	}
	wrapper := json.decode_standard[MetaParams](trimmed) or { return '' }
	return wrapper.meta.progress_token.trim_space()
}

// StatelessMeta carries the reserved 2026-07-28 `_meta` keys of a single
// request. There is no session to hold this state, so it travels with the
// request itself. A null key reads as absent.
struct StatelessMeta {
	protocol_version    string
	client_info         string
	client_capabilities string
	log_level           string
	// progress_token is the raw `_meta.progressToken`, empty when absent.
	progress_token string
	// reserved reports whether `_meta` holds any reserved key at all.
	reserved bool
	// mistyped names the first reserved key whose value has the wrong JSON
	// type; that key reads as absent.
	mistyped string
}

// RawStatelessMetaParams reads the reserved `_meta` keys as raw JSON, so that
// one key of the wrong type does not hide the others.
struct RawStatelessMetaParams {
	meta RawStatelessMeta @[json: '_meta']
}

struct RawStatelessMeta {
	protocol_version    string @[json: 'io.modelcontextprotocol/protocolVersion'; raw]
	client_info         string @[json: 'io.modelcontextprotocol/clientInfo'; raw]
	client_capabilities string @[json: 'io.modelcontextprotocol/clientCapabilities'; raw]
	log_level           string @[json: 'io.modelcontextprotocol/logLevel'; raw]
	progress_token      string @[json: progressToken; raw]
}

// extract_stateless_meta decodes the reserved `_meta` keys of a request. A
// malformed or absent `_meta` simply yields empty fields, matching the tolerant
// behaviour of `extract_progress_token`.
fn extract_stateless_meta(params string) StatelessMeta {
	trimmed := params.trim_space()
	if trimmed.len == 0 || trimmed == null.str() {
		return StatelessMeta{}
	}
	wrapper := json.decode_standard[RawStatelessMetaParams](trimmed) or {
		return StatelessMeta{}
	}
	raw := wrapper.meta
	mut mistyped := ''
	version := raw_meta_string(raw.protocol_version) or {
		mistyped = meta_protocol_version_key
		''
	}
	client_info := raw_meta_object(raw.client_info) or {
		if mistyped == '' {
			mistyped = meta_client_info_key
		}
		''
	}
	client_capabilities := raw_meta_object(raw.client_capabilities) or {
		if mistyped == '' {
			mistyped = meta_client_capabilities_key
		}
		''
	}
	log_level := raw_meta_string(raw.log_level) or {
		if mistyped == '' {
			mistyped = meta_log_level_key
		}
		''
	}
	return StatelessMeta{
		protocol_version:    version
		client_info:         client_info
		client_capabilities: client_capabilities
		log_level:           log_level
		progress_token:      raw.progress_token.trim_space()
		reserved:            raw.protocol_version != '' || raw.client_info != ''
			|| raw.client_capabilities != '' || raw.log_level != ''
		mistyped:            mistyped
	}
}

// raw_meta_string decodes a raw `_meta` value that must be a JSON string. An
// absent or null value gives an empty string; any other type gives none.
fn raw_meta_string(raw string) ?string {
	if raw == '' || raw == null.str() {
		return ''
	}
	if raw[0] != `"` {
		return none
	}
	if !raw.contains_u8(`\\`) {
		// Nothing to unescape: skip the decoder.
		return raw[1..raw.len - 1].trim_space()
	}
	value := json.decode_standard[string](raw) or { return none }
	return value.trim_space()
}

// raw_meta_object checks a raw `_meta` value that must be a JSON object. An
// absent or null value gives an empty string; any other type gives none.
fn raw_meta_object(raw string) ?string {
	if raw == '' || raw == null.str() {
		return ''
	}
	if raw[0] != `{` {
		return none
	}
	return raw
}

// decode_client_info parses the raw `_meta` clientInfo object. Anything that
// does not decode leaves the field empty, which `normalize_client_info` then
// fills with the defaults.
fn decode_client_info(raw string) Implementation {
	trimmed := raw.trim_space()
	if trimmed.len == 0 || trimmed == null.str() {
		return Implementation{}
	}
	return json.decode_standard[Implementation](trimmed) or { Implementation{} }
}

fn decode_optional_params[T](raw string) !T {
	trimmed := raw.trim_space()
	if trimmed.len == 0 || trimmed == null.str() {
		return T{}
	}
	return decode_value[T](trimmed)
}

// invalid_params_error is a -32602 error for `request_id` that says what is wrong.
fn invalid_params_error(request_id string, reason string) ProtocolError {
	return ProtocolError{
		response_error: ResponseError{
			code:    invalid_params.code
			message: 'Invalid params: ${reason}.'
		}
		request_id:     request_id
	}
}

// check_prompt_arguments checks `prompts/get` arguments against the prompt:
// an object of strings that holds every required argument.
fn check_prompt_arguments(prompt Prompt, arguments_json string) ! {
	if arguments_json[0] != json_open_brace {
		return error('`arguments` must be an object')
	}
	if arguments_json == empty_object.str() && prompt.arguments.len == 0 {
		return
	}
	values := json.decode_standard[map[string]json.Any](arguments_json) or {
		return error('`arguments` must be an object')
	}
	for name, value in values {
		if value !is string {
			return error('argument `${name}` must be a string')
		}
	}
	for argument in prompt.arguments {
		if argument.required && argument.name !in values {
			return error('missing required argument `${argument.name}`')
		}
	}
}

fn json_object_or_empty(raw string) string {
	trimmed := raw.trim_space()
	if trimmed.len == 0 || trimmed == null.str() {
		return '{}'
	}
	return trimmed
}

fn paginate_bounds(total int, cursor string) !(int, int, string) {
	mut start := 0
	if cursor.trim_space() != '' {
		start = cursor.int()
		if start < 0 || start > total || (start == 0 && cursor != '0') {
			return ProtocolError{
				response_error: invalid_params
			}
		}
	}
	mut end := start + default_list_page_size
	if end > total {
		end = total
	}
	next_cursor := if end < total { end.str() } else { '' }
	return start, end, next_cursor
}

// validate_tool_name checks the name exactly as it is advertised, so
// surrounding whitespace is rejected like any other space.
fn validate_tool_name(name string) ! {
	if name.len == 0 || name.len > 128 {
		return error('mcp.Server.add_tool: invalid tool name `${name}`')
	}
	for ch in name {
		if ch.is_letter() || ch.is_digit() || ch in [`_`, `-`, `.`] {
			continue
		}
		return error('mcp.Server.add_tool: invalid tool name `${name}`')
	}
}

// validate_tool_schema checks that a tool schema is a JSON object, whose root
// `type` is `object` when `object_type` is set. The schema is spliced verbatim
// into `tools/list`, so anything else would break or falsify that result.
fn validate_tool_schema(tool_name string, field string, schema string, object_type bool) ! {
	value := json.decode_standard[json.Any](schema) or {
		return error('mcp.Server.add_tool: `${field}` of tool `${tool_name}` is not valid JSON')
	}
	if value !is map[string]json.Any {
		return error('mcp.Server.add_tool: `${field}` of tool `${tool_name}` must be a JSON object')
	}
	if object_type {
		schema_type := value.as_map()['type'] or { json.Any('') }
		if schema_type !is string || schema_type.str() != 'object' {
			return error('mcp.Server.add_tool: `${field}` of tool `${tool_name}` must have `"type":"object"`')
		}
	}
}

fn normalize_tool_input_schema(input_schema string) string {
	trimmed := input_schema.trim_space()
	return if trimmed.len == 0 { default_tool_input_schema } else { trimmed }
}

fn normalize_server_info(config ServerConfig) Implementation {
	return Implementation{
		name:        if config.name.trim_space() == '' {
			default_server_name
		} else {
			config.name.trim_space()
		}
		version:     if config.version.trim_space() == '' {
			default_server_version
		} else {
			config.version.trim_space()
		}
		title:       config.title.trim_space()
		description: config.description.trim_space()
		website_url: config.website_url.trim_space()
		icons:       config.icons.clone()
	}
}

fn normalize_http_path(path string) string {
	trimmed := path.trim_space()
	if trimmed == '' {
		return default_http_path
	}
	return if trimmed.starts_with('/') { trimmed } else { '/' + trimmed }
}

// normalize_supported_versions trims, drops blanks and de-duplicates the
// configured revisions, falling back to `default_supported_versions` when the
// list is left empty.
fn normalize_supported_versions(versions []string) []string {
	mut result := []string{}
	for version in versions {
		trimmed := version.trim_space()
		if trimmed != '' && trimmed !in result {
			result << trimmed
		}
	}
	if result.len == 0 {
		return default_supported_versions.clone()
	}
	return result
}

fn error_response_for(request_id string, err IError) Response {
	mut response_id := request_id
	response_error := normalize_response_error(err)
	if err is ProtocolError && err.request_id != '' {
		response_id = err.request_id
	}
	return Response{
		id:    response_id
		error: response_error
	}
}

fn normalize_response_error(err IError) ResponseError {
	if err is ProtocolError {
		return err.response_error
	}
	if err is ResponseError {
		return err
	}
	return ResponseError{
		code:    internal_error.code
		message: err.msg()
	}
}

fn build_sse_response(message string) string {
	return http.SSEEvent{
		data: message
	}.encode()
}

fn build_sse_event(event LoggedEvent) string {
	return http.SSEEvent{
		id:   event.id.str()
		data: event.body
	}.encode()
}

fn build_sse_stream(events []LoggedEvent) string {
	mut chunks := []string{cap: events.len}
	for event in events {
		chunks << build_sse_event(event)
	}
	return chunks.join('')
}

// AcceptModes describes which response Content-Types the client tolerates.
// A type is tolerated when its best matching q-value is above zero; the
// q-values also decide which tolerated type is preferred.
struct AcceptModes {
	json   bool
	sse    bool
	json_q f64
	sse_q  f64
}

// prefers_sse reports whether an SSE response should be chosen: SSE is
// accepted, and it either is the only accepted type or has the higher q-value.
fn (a AcceptModes) prefers_sse() bool {
	return a.sse && (!a.json || a.sse_q > a.json_q)
}

// AcceptMatch keeps the q-value of the most specific Accept media range seen
// for one supported media type. specificity is -1 until a range matches.
struct AcceptMatch {
mut:
	specificity int = -1
	q           f64
}

fn (mut m AcceptMatch) offer(specificity int, q f64) {
	if specificity > m.specificity || (specificity == m.specificity && q > m.q) {
		m.specificity = specificity
		m.q = q
	}
}

// accept_q returns the q-value of one media range, defaulting to 1.
fn accept_q(params []string) f64 {
	mut q := f64(1)
	for param in params {
		p := param.trim_space().to_lower()
		if p.starts_with('q=') {
			q = p[2..].trim_space().f64()
		}
	}
	return q
}

// parse_accept extracts JSON/SSE acceptance from a comma-separated Accept header.
// `*/*` and `application/*` / `text/*` wildcards match the corresponding type;
// the most specific matching range decides its q-value, and q=0 refuses it.
fn parse_accept(header http.Header) AcceptModes {
	accept := header.get(.accept) or { '' }
	if accept.trim_space() == '' {
		return AcceptModes{
			json:   true
			sse:    true
			json_q: 1
			sse_q:  1
		}
	}
	mut json_match := AcceptMatch{}
	mut sse_match := AcceptMatch{}
	for raw in accept.split(',') {
		parts := raw.split(';')
		entry := parts[0].trim_space().to_lower()
		q := accept_q(parts[1..])
		match entry {
			'*/*', '' {
				json_match.offer(0, q)
				sse_match.offer(0, q)
			}
			'application/json' { json_match.offer(2, q) }
			'application/*' { json_match.offer(1, q) }
			'text/event-stream' { sse_match.offer(2, q) }
			'text/*' { sse_match.offer(1, q) }
			else {}
		}
	}
	return AcceptModes{
		json:   json_match.q > 0
		sse:    sse_match.q > 0
		json_q: json_match.q
		sse_q:  sse_match.q
	}
}

// origin_is_allowed enforces the spec MUST: validate Origin to prevent DNS rebinding.
fn (s &Server) origin_is_allowed(origin string) bool {
	if origin == '' {
		return true
	}
	for allowed in s.allowed_origins {
		if allowed == '*' || allowed == origin {
			return true
		}
	}
	if s.allowed_origins.len != 0 {
		return false
	}
	return is_loopback_origin(origin)
}

fn is_loopback_origin(origin string) bool {
	if origin == 'null' {
		return true
	}
	mut without_scheme := origin
	for prefix in ['http://', 'https://'] {
		if origin.starts_with(prefix) {
			without_scheme = origin[prefix.len..]
			break
		}
	}
	host := without_scheme.all_before('/').all_before(':').to_lower()
	bracketed := without_scheme.all_before('/')
	return host in ['localhost', '127.0.0.1', '::1'] || bracketed.starts_with('[::1]')
}

// supports_protocol_version applies spec rules: missing header defaults to
// 2025-03-26 (back-compat), otherwise the value MUST match the version
// negotiated for the session, or the server preference when there is no
// session yet.
fn (s &Server) supports_protocol_version(value string, session_id string) bool {
	has_session := session_id != ''
	negotiated := s.negotiated_version_for(session_id, .http)
	if value == '' {
		return !has_session || negotiated == default_protocol_version
			|| negotiated == protocol_version_2025_11_25
			|| negotiated == protocol_version_2026_07_28
	}
	return value == negotiated
}

fn json_http_response(status http.Status, body string, content_type string) http.Response {
	mut header := http.new_header()
	if content_type != '' {
		header.set(.content_type, content_type)
		if content_type == event_stream_content_type {
			// Ask reverse proxies not to buffer the stream.
			header.set_custom('X-Accel-Buffering', 'no') or {}
		}
	}
	mut response := http.Response{
		body:   body
		header: header
	}
	response.set_status(status)
	return response
}

// error_http_response answers with the JSON-RPC error `err` for the request
// `id`; an empty id, for a request that could not be read, encodes as `null`.
fn error_http_response(status http.Status, id string, err ResponseError) http.Response {
	body := Response{
		id:    id
		error: err
	}.encode()
	return json_http_response(status, body, default_content_type)
}

struct HttpHandler {
mut:
	server &Server = unsafe { nil }
}

fn (mut h HttpHandler) handle(req http.Request) http.Response {
	// net.http writes `Response.stream`, so this handler may stream.
	return h.server.serve_http_request(req, true)
}

fn (mut s Server) handle_http_get(req http.Request, session_id string) http.Response {
	if session_id == '' {
		return error_http_response(.bad_request, '', ResponseError{
			code:    invalid_request.code
			message: 'GET requires an active MCP-Session-Id.'
		})
	}
	if !s.session_exists(session_id) {
		return json_http_response(.not_found, '', '')
	}
	s.touch_session(session_id)
	accept := parse_accept(req.header)
	if !accept.sse {
		return error_http_response(.not_acceptable, '', ResponseError{
			code:    invalid_request.code
			message: 'GET requires Accept: text/event-stream.'
		})
	}
	last_event_id_text := req.header.get_custom(last_event_id_header) or { '' }
	last_event_id := last_event_id_text.int()
	mut events := []LoggedEvent{}
	if last_event_id_text != '' {
		// Flush anything generated while the client was disconnected into the
		// event log first, so the replay covers the whole gap. Without this
		// step the resume only sees what was already drained before the drop,
		// which defeats the point of `Last-Event-ID`.
		s.drain_to_event_log(session_id)
		events = s.replay_events_after(session_id, last_event_id)
	} else {
		events = s.drain_to_event_log(session_id)
	}
	body := build_sse_stream(events)
	mut response := json_http_response(.ok, body, event_stream_content_type)
	response.header.set_custom(mcp_session_id_header, session_id) or {}
	return response
}

// handle_http_request serves one MCP request received by a host HTTP server,
// letting an existing server own the port instead of `serve_http`. The
// response always carries its whole body and never sets `stream`, since a
// host may only copy `body`: a 2026-07-28 request answered with SSE is sent
// once it ends, and a `subscriptions/listen` is a finite stream that ends
// with its result. Use `http_handler()` to stream on a `net.http` server.
pub fn (mut s Server) handle_http_request(req http.Request) http.Response {
	return s.serve_http_request(req, false)
}

// serve_http_request serves one MCP request. `streaming` tells whether the
// host writes `http.Response.stream`, so that a 2026-07-28 SSE answer may be
// streamed.
fn (mut s Server) serve_http_request(req http.Request, streaming bool) http.Response {
	// Only explicitly published metadata is public. Other paths keep their
	// original origin and protocol checks.
	if s.has_server_card && req.method == .get
		&& req.url.all_before('?').trim_right('/') == s.server_card_path() {
		mut response := json_http_response(.ok, s.server_card_json(), default_content_type)
		response.header.set_custom('Access-Control-Allow-Origin', '*') or {}
		return response
	}
	if req.url.all_before('?') != s.http_path {
		return json_http_response(.not_found, '', '')
	}
	origin := req.header.get_custom('Origin') or { '' }
	if !s.origin_is_allowed(origin) {
		return error_http_response(.forbidden, '', ResponseError{
			code:    invalid_request.code
			message: 'Origin not allowed.'
		})
	}
	modern_only := s.is_modern_only()
	if modern_only && req.method != .post {
		// Sessions and the standalone GET stream are gone in 2026-07-28.
		mut response := json_http_response(.method_not_allowed, '', '')
		response.header.set(.allow, 'POST')
		return response
	}
	session_id := req.header.get_custom(mcp_session_id_header) or { '' }
	match req.method {
		.delete {
			if session_id == '' {
				return json_http_response(.bad_request, '', '')
			}
			if !s.delete_session(session_id) {
				return json_http_response(.not_found, '', '')
			}
			return json_http_response(.ok, '', '')
		}
		.get {
			return s.handle_http_get(req, session_id)
		}
		.post {}
		else {
			return json_http_response(.method_not_allowed, '', '')
		}
	}

	protocol_value := req.header.get_custom(mcp_protocol_version_header) or { '' }
	// 2026-07-28 declares the protocol version per request in `params._meta`,
	// so peek at the body first. The peek never fails a request: a body that
	// does not decode simply leaves the 2025-11-25 path below to report it.
	peeked, decoded := peek_envelope(req.data)
	if decoded {
		if err := check_envelope(peeked) {
			return error_http_response(.bad_request, peeked.reply_id(), err)
		}
	}
	// peek_envelope validated the id, so an error can echo it as is.
	id := peeked.id
	declared := if decoded {
		extract_stateless_meta(peeked.params).protocol_version
	} else {
		''
	}
	// A modern-only server ignores `MCP-Session-Id`, and lets the stateless
	// checks reject a request without `MCP-Protocol-Version`.
	if modern_only || is_stateless_request(protocol_value, declared) {
		if !decoded {
			body_error, body_id := undecodable_body_error(req.data)
			return error_http_response(.bad_request, body_id, body_error)
		}
		return s.handle_http_stateless(req, peeked, parse_accept(req.header), streaming)
	}
	if !s.supports_protocol_version(protocol_value, session_id) {
		if protocol_value != '' && protocol_value !in s.supported_versions {
			return error_http_response(.bad_request, id, s.unsupported_version_error(protocol_value))
		}
		return error_http_response(.bad_request, id, ResponseError{
			code:    invalid_request.code
			message: 'Unsupported MCP-Protocol-Version `${protocol_value}`.'
		})
	}

	accept := parse_accept(req.header)
	if !accept.json && !accept.sse {
		return error_http_response(.not_acceptable, id, ResponseError{
			code:    invalid_request.code
			message: 'Accept must include application/json or text/event-stream.'
		})
	}

	if !decoded {
		body_error, body_id := undecodable_body_error(req.data)
		return error_http_response(.bad_request, body_id, body_error)
	}
	envelope := peeked
	if session_id != '' && !s.session_exists(session_id) {
		return json_http_response(.not_found, '', '')
	}
	if envelope.method != 'initialize' && envelope.method.len != 0 && session_id == '' {
		return error_http_response(.bad_request, id, server_not_initialized)
	}
	dispatch_result := s.dispatch_envelope_on(envelope, session_id, .http, unsafe { nil }, '',
		s.caller_of(req)) or {
		if err is SessionLimitError {
			return error_http_response(.service_unavailable, id, ResponseError{
				code:    internal_error.code
				message: err.msg()
			})
		}
		return error_http_response(.bad_request, id, normalize_response_error(err))
	}
	s.touch_session(session_id)
	if !dispatch_result.has_response {
		return json_http_response(.accepted, '', '')
	}
	// A request with a progressToken gets SSE whenever it is allowed, so its
	// progress notifications reach the client with the response. Only those
	// go out on it: the rest of the queue waits for the GET stream.
	// The substring test spares a second decode of params to most requests.
	progress_token := if !accept.prefers_sse() && accept.sse
		&& envelope.params.contains('progressToken') {
		extract_progress_token(envelope.params)
	} else {
		''
	}
	use_sse := accept.prefers_sse() || progress_token != ''
	mut body := ''
	mut content_type := default_content_type
	if use_sse {
		drain_session := session_for_drain(session_id, dispatch_result.session_id)
		notifications := if progress_token != '' {
			s.drain_matching_to_event_log(drain_session, progress_message_prefix(progress_token))
		} else {
			s.drain_to_event_log(drain_session)
		}
		body = build_sse_stream(notifications) + build_sse_response(dispatch_result.response)
		content_type = event_stream_content_type
	} else {
		body = dispatch_result.response
	}
	mut response := json_http_response(.ok, body, content_type)
	if dispatch_result.session_id != '' {
		response.header.set_custom(mcp_session_id_header, dispatch_result.session_id) or {}
	}
	return response
}

fn session_for_drain(request_session string, dispatch_session string) string {
	if request_session != '' {
		return request_session
	}
	return dispatch_session
}

// peek_envelope decodes the request body without reporting failures, so the
// 2026-07-28 branch can be selected before the stateful path runs its own
// validation. undecodable_body_error tells why a body did not decode.
fn peek_envelope(data string) (MessageEnvelope, bool) {
	trimmed := data.trim_space()
	if trimmed.len == 0 || trimmed[0] == `[` {
		return MessageEnvelope{}, false
	}
	envelope := decode_envelope(trimmed) or { return MessageEnvelope{}, false }
	return envelope, true
}

// is_stateless_request reports whether a Streamable HTTP POST must take the
// 2026-07-28 sessionless path: the header declares 2026-07-28, the `_meta`
// does, or both agree on some other version whose support is then decided by
// the stateless checks themselves.
fn is_stateless_request(header_version string, meta_version string) bool {
	if header_version == protocol_version_2026_07_28
		|| meta_version == protocol_version_2026_07_28 {
		return true
	}
	return meta_version != '' && meta_version == header_version
}

// undecodable_body_error is the JSON-RPC error for a POST body that
// peek_envelope could not decode, and the id it echoes: a batch or an empty
// body is an invalid request, and so is JSON that is not a well-typed message;
// only text that is not JSON is a parse error.
fn undecodable_body_error(data string) (ResponseError, string) {
	trimmed := data.trim_space()
	if trimmed.len == 0 || trimmed[0] == `[` {
		return invalid_request, ''
	}
	return envelope_decode_error(trimmed)
}

fn header_mismatch_error(message string) ResponseError {
	return ResponseError{
		code:    header_mismatch.code
		message: message
	}
}

// handle_http_stateless serves a 2026-07-28 request. No session is required or
// created, and no `MCP-Session-Id` is handed back. An SSE answer is streamed
// only when `streaming` tells that the host writes `http.Response.stream`.
fn (mut s Server) handle_http_stateless(req http.Request, envelope MessageEnvelope, accept AcceptModes, streaming bool) http.Response {
	// handle_http_request validated the envelope, so its id can be echoed.
	id := envelope.id
	if envelope.method.len == 0 {
		return error_http_response(.bad_request, id, ResponseError{
			code:    invalid_request.code
			message: 'A 2026-07-28 POST body must be a request or a notification.'
		})
	}
	meta := extract_stateless_meta(envelope.params)
	header_version := req.header.get_custom(mcp_protocol_version_header) or { '' }
	if header_version == '' {
		mut err := header_mismatch_error('Missing the `${mcp_protocol_version_header}` header.')
		if s.is_modern_only() {
			err = s.modern_only_error(err)
		}
		return error_http_response(.bad_request, id, err)
	}
	if meta.protocol_version != '' && header_version != meta.protocol_version {
		return error_http_response(.bad_request, id, header_mismatch_error('`${mcp_protocol_version_header}` contradicts `_meta` ${meta_protocol_version_key}.'))
	}
	if header_version !in s.supported_versions {
		return error_http_response(.bad_request, id, s.unsupported_version_error(header_version))
	}
	// A missing or mistyped `_meta` key is a malformed request (-32602), not a
	// header mismatch. Notifications carry no `RequestMetaObject`.
	if !is_notification_id(id) {
		if err := check_request_meta(meta) {
			return error_http_response(.bad_request, id, err)
		}
	}
	if mismatch := validate_stateless_headers(req, envelope) {
		return error_http_response(.bad_request, id, mismatch)
	}
	if mismatch := s.validate_param_headers(req, envelope) {
		return error_http_response(.bad_request, id, mismatch)
	}
	listen := envelope.method == 'subscriptions/listen'
	if listen && !accept.sse {
		// A listen stream only exists as an SSE response.
		return error_http_response(.not_acceptable, id, ResponseError{
			code:    invalid_request.code
			message: 'subscriptions/listen requires an Accept header that allows text/event-stream.'
		})
	}
	if !accept.json && !accept.sse {
		return error_http_response(.not_acceptable, id, ResponseError{
			code:    invalid_request.code
			message: 'Accept must include application/json or text/event-stream.'
		})
	}
	// A listen, or a request that asked for progress or logs, may send
	// notifications before its response: they need SSE whenever it is allowed.
	notifying := listen || (!is_notification_id(id) && (meta.progress_token != ''
		|| (s.enable_logging && meta.log_level != '')))
	caller := s.caller_of(req)
	// A request answered with SSE is streamed when the host writes streams, so
	// that closing it cancels the request. The HTTP/2 path of net.http cannot
	// stream a response.
	if streaming && req.version != .v2_0 && accept.sse
		&& (notifying || (!is_notification_id(id) && accept.prefers_sse())) {
		// An open listen stream holds a worker thread, so it needs a slot.
		reserved := listen && s.max_sse_listeners > 0
		if reserved && !s.reserve_sse_listen() {
			return error_http_response(.service_unavailable, id, ResponseError{
				code:    internal_error.code
				message: 'Too many open subscriptions/listen streams.'
			})
		}
		return s.serve_sse_stream(envelope, accept, reserved, caller)
	}
	dispatch_result := s.dispatch_envelope_on(envelope, '', .http, unsafe { nil }, header_version,
		caller) or {
		return error_http_response(.bad_request, id, normalize_response_error(err))
	}
	return s.stateless_http_response(dispatch_result, accept, accept.prefers_sse()
		|| (notifying && accept.sse))
}

// stateless_http_response answers a dispatched 2026-07-28 request at once: as
// JSON, or as an SSE body when `use_sse` is set. An error that maps to an HTTP
// status other than 200 goes out as JSON whenever JSON is accepted.
fn (s &Server) stateless_http_response(dispatch_result DispatchResult, accept AcceptModes, use_sse bool) http.Response {
	if !dispatch_result.has_response {
		return json_http_response(.accepted, '', '')
	}
	status := stateless_error_status(dispatch_result.error_code)
	if !use_sse || (status != .ok && accept.json) {
		return json_http_response(status, dispatch_result.response, default_content_type)
	}
	// The notifications of this request ride the same stream as its
	// response; there is no session left to buffer them for later.
	mut chunks := []string{cap: dispatch_result.events.len + dispatch_result.open_events.len + 1}
	for event in dispatch_result.events {
		chunks << build_sse_event(event)
	}
	for event in dispatch_result.open_events {
		chunks << build_sse_response(event)
	}
	chunks << build_sse_response(dispatch_result.response)
	return json_http_response(status, chunks.join(''), event_stream_content_type)
}

// stateless_error_status maps the JSON-RPC error code of a 2026-07-28 response
// to the HTTP status the transport requires for it: 404 for an unimplemented
// method, 400 for a missing client capability, and 200 otherwise.
fn stateless_error_status(code int) http.Status {
	if code == method_not_found.code {
		return .not_found
	}
	if code == missing_required_client_capability.code {
		return .bad_request
	}
	return .ok
}

// NamedTargetParams reads the tool, resource, prompt or task identifier of a
// request whose `Mcp-Name` header must agree with the body.
struct NamedTargetParams {
	name    string
	uri     string
	task_id string @[json: taskId]
}

// target returns the value of the params field `field`.
fn (target NamedTargetParams) target(field string) string {
	return match field {
		'uri' { target.uri }
		'taskId' { target.task_id }
		else { target.name }
	}
}

// method_target_field names the params field holding the tool, resource,
// prompt or task a method addresses, or an empty string when the method
// addresses none.
fn method_target_field(method string) string {
	return match method {
		'tools/call' { 'name' }
		'resources/read' { 'uri' }
		'prompts/get' { 'name' }
		else {
			if method in task_methods { 'taskId' } else { '' }
		}
	}
}

// ToolCallTarget reads the tool a `tools/call` names and its raw arguments.
struct ToolCallTarget {
	name      string
	arguments string @[raw]
}

// validate_param_headers checks the `Mcp-Param-*` headers of a 2026-07-28
// `tools/call` against the arguments that the `x-mcp-header` annotations of
// the tool designate. A call to an unknown tool is left to the dispatcher.
fn (s &Server) validate_param_headers(req http.Request, envelope MessageEnvelope) ?ResponseError {
	if envelope.method != 'tools/call' {
		return none
	}
	target := decode_optional_params[ToolCallTarget](envelope.params) or { return none }
	entry := s.tools[target.name] or { return none }
	if entry.param_headers.len == 0 {
		return none
	}
	// Arguments that are not an object are invalid params, which the
	// dispatcher reports.
	call_arguments := decode_tool_arguments(target.arguments) or { return none }
	if call_arguments !is map[string]json.Any {
		return none
	}
	for param in entry.param_headers {
		if reason := param_header_mismatch(param, call_arguments, req.header.custom_values(param.header())) {
			return header_mismatch_error(reason + '.')
		}
	}
	return none
}

// validate_stateless_headers enforces the 2026-07-28 `Mcp-Method` / `Mcp-Name`
// request headers against the JSON-RPC body, after decoding a Base64-encoded
// `Mcp-Name`.
fn validate_stateless_headers(req http.Request, envelope MessageEnvelope) ?ResponseError {
	method := (single_header_line(req.header, mcp_method_header) or {
		return header_mismatch_error('${err.msg()}.')
	}).trim_space()
	if method == '' {
		return header_mismatch_error('Missing the `${mcp_method_header}` header.')
	}
	if method != envelope.method {
		return header_mismatch_error('`${mcp_method_header}` contradicts the request body.')
	}
	raw_name := trim_header_ows(single_header_line(req.header, mcp_name_header) or {
		return header_mismatch_error('${err.msg()}.')
	})
	field := method_target_field(envelope.method)
	if field == '' {
		// A removed tasks method answers -32601, whatever `Mcp-Name` says.
		if raw_name != '' && envelope.method !in removed_task_methods {
			return header_mismatch_error('`${mcp_name_header}` does not apply to `${envelope.method}`.')
		}
		return none
	}
	if raw_name == '' {
		return header_mismatch_error('`${mcp_name_header}` is required for `${envelope.method}`.')
	}
	// A name outside plain ASCII travels Base64-encoded: decode it before the
	// comparison.
	name := decode_header_value(raw_name) or {
		return header_mismatch_error('`${mcp_name_header}` ${err.msg()}.')
	}
	target := decode_optional_params[NamedTargetParams](envelope.params) or {
		NamedTargetParams{}
	}
	if name != target.target(field) {
		return header_mismatch_error('`${mcp_name_header}` contradicts the request body.')
	}
	return none
}

// single_header_line returns the value of the header `name`, empty when the
// request lacks it. A header sent on several field lines is an error: RFC 9110
// reads them as one comma-joined value, which an intermediary may route on
// differently from the value the server compares with the body.
fn single_header_line(header http.Header, name string) !string {
	values := header.custom_values(name)
	if values.len > 1 {
		return error('`${name}` is sent more than once')
	}
	return if values.len == 1 { values[0] } else { '' }
}
