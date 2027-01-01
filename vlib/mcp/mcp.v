module mcp

import json2 as json
import net
import net.http
import os
import sync.stdatomic
import time

pub const jsonrpc_version = '2.0'
// protocol_version is the revision a server speaks by default. It stays on
// 2025-11-25 so clients that never negotiate keep the current wire behaviour.
pub const protocol_version = '2025-11-25'
// protocol_version_2025_11_25 and protocol_version_2026_07_28 name the
// revisions a server can speak; latest_protocol_version is the newest one.
// The 2025-11-25 constant aliases protocol_version so the default and the
// named revision can never drift apart.
pub const protocol_version_2025_11_25 = protocol_version
pub const protocol_version_2026_07_28 = '2026-07-28'
pub const latest_protocol_version = protocol_version_2026_07_28
pub const parse_error = ResponseError{
	code:    -32700
	message: 'Invalid JSON.'
}
pub const invalid_request = ResponseError{
	code:    -32600
	message: 'Invalid request.'
}
pub const method_not_found = ResponseError{
	code:    -32601
	message: 'Method not found.'
}
pub const invalid_params = ResponseError{
	code:    -32602
	message: 'Invalid params.'
}
pub const internal_error = ResponseError{
	code:    -32603
	message: 'Internal error.'
}
pub const server_not_initialized = ResponseError{
	code:    -32002
	message: 'Server not initialized.'
}
pub const resource_not_found = ResponseError{
	code:    -32002
	message: 'Resource not found.'
}
pub const url_elicitation_required = ResponseError{
	code:    -32042
	message: 'URL mode elicitation required.'
}
pub const header_mismatch = ResponseError{
	code:    -32020
	message: 'Header mismatch.'
}
pub const missing_required_client_capability = ResponseError{
	code:    -32021
	message: 'Missing required client capability.'
}
pub const unsupported_protocol_version = ResponseError{
	code:    -32022
	message: 'Unsupported protocol version.'
}

const default_content_type = 'application/json'
const event_stream_content_type = 'text/event-stream'
const streamable_http_accept = '${default_content_type}, ${event_stream_content_type}'
const mcp_session_id_header = 'MCP-Session-Id'
const mcp_protocol_version_header = 'MCP-Protocol-Version'
const last_event_id_header = 'Last-Event-ID'
const default_protocol_version = '2025-03-26'
const process_poll_interval = 5 * time.millisecond
const stderr_tail_bytes = 4096
// POSIX guarantees at least 512 bytes of pipe capacity.
const short_write_limit = 512
const default_client_name = 'v.mcp'
const default_client_version = 'dev'
// stdio_shutdown_grace is how long `close` waits for a stdio server to exit
// after its input is closed, and then after SIGTERM, before forcing it.
const stdio_shutdown_grace = time.second

// http_default_read_timeout is the read timeout of net.http, kept for the
// requests the client sends without a timeout of their own.
const http_default_read_timeout = i64(30 * time.second)

// cancel_timeout bounds the delivery of the cancellation of a timed-out request.
const cancel_timeout = 5 * time.second

// max_timed_out_ids bounds `Client.timed_out`.
const max_timed_out_ids = 64

// default_request_timeout is the default of `ClientConfig.request_timeout`.
pub const default_request_timeout = 60 * time.second

// default_max_stdio_frame_bytes is the default inbound stdio frame limit (16 MiB).
pub const default_max_stdio_frame_bytes = 16 * 1024 * 1024

// ResponseError is the JSON-RPC error payload used by MCP responses.
pub struct ResponseError {
pub:
	code    int
	message string
	data    string @[raw]
}

// code returns the JSON-RPC error code.
pub fn (err ResponseError) code() int {
	return err.code
}

// msg returns the JSON-RPC error message.
pub fn (err ResponseError) msg() string {
	return err.message
}

// err casts the response error to `IError`.
pub fn (err ResponseError) err() IError {
	return IError(err)
}

// Null represents the JSON `null` literal.
pub struct Null {}

// str returns the JSON `null` literal.
pub fn (n Null) str() string {
	return 'null'
}

pub const null = Null{}

// Empty omits a JSON-RPC field when used with MCP helpers.
pub struct Empty {}

// str returns the empty string.
pub fn (e Empty) str() string {
	return ''
}

pub const empty = Empty{}

// EmptyObject encodes to an empty JSON object.
pub struct EmptyObject {}

// str returns the JSON empty object literal.
pub fn (e EmptyObject) str() string {
	return '{}'
}

pub const empty_object = EmptyObject{}

// Icon describes a UI icon advertised by an MCP implementation, tool,
// resource, resource template or prompt. `src` is required; `mime_type`,
// `sizes` and `theme` are optional metadata mirroring the spec's `Icon` shape.
pub struct Icon {
pub:
	src       string
	mime_type string   @[json: mimeType; omitempty]
	sizes     []string @[omitempty]
	theme     string   @[omitempty]
}

// Implementation identifies an MCP client or server implementation. `name`
// and `version` are required; `title`, `description`, `website_url` and
// `icons` are optional 2025-11-25 metadata extensions (BaseMetadata + Icons).
pub struct Implementation {
pub:
	name        string
	version     string
	title       string @[omitempty]
	description string @[omitempty]
	website_url string @[json: websiteUrl; omitempty]
	icons       []Icon @[omitempty]
}

// InitializeParams is the typed payload for the `initialize` request.
pub struct InitializeParams {
pub:
	protocol_version string         @[json: protocolVersion]
	capabilities     string         @[raw]
	client_info      Implementation @[json: clientInfo]
}

// InitializeResult is the typed result returned by an MCP server after initialization.
pub struct InitializeResult {
pub:
	protocol_version string         @[json: protocolVersion]
	capabilities     string         @[raw]
	server_info      Implementation @[json: serverInfo]
	instructions     string
}

// Request is a JSON-RPC request message encoded for MCP.
pub struct Request {
pub:
	jsonrpc string = jsonrpc_version
	id      string @[raw]
	method  string
	params  string @[omitempty; raw]
}

// new_request constructs an MCP request with a typed id and params payload.
pub fn new_request[I, P](id I, method string, params P) Request {
	return Request{
		id:     encode_id(id)
		method: method
		params: encode_value(params)
	}
}

// encode serializes the request to JSON.
pub fn (req Request) encode() string {
	params_payload := if req.params.len == 0 { '' } else { ',"params":${req.params}' }
	id_payload := if req.id.len == 0 { null.str() } else { req.id }
	return '{"jsonrpc":"${jsonrpc_version}","id":${id_payload},"method":${json.encode(req.method)}${params_payload}}'
}

// decode_params decodes the raw request params into `T`.
pub fn (req Request) decode_params[T]() !T {
	return decode_value[T](req.params)
}

// Notification is a JSON-RPC notification encoded for MCP.
pub struct Notification {
pub:
	jsonrpc string = jsonrpc_version
	method  string
	params  string @[omitempty; raw]
}

// new_notification constructs an MCP notification with a typed params payload.
pub fn new_notification[P](method string, params P) Notification {
	return Notification{
		method: method
		params: encode_value(params)
	}
}

// encode serializes the notification to JSON.
pub fn (notification Notification) encode() string {
	params_payload := if notification.params.len == 0 {
		''
	} else {
		',"params":${notification.params}'
	}
	return '{"jsonrpc":"${jsonrpc_version}","method":${json.encode(notification.method)}${params_payload}}'
}

// decode_params decodes the raw notification params into `T`.
pub fn (notification Notification) decode_params[T]() !T {
	return decode_value[T](notification.params)
}

// Response is a JSON-RPC response message encoded for MCP.
pub struct Response {
pub:
	jsonrpc string = jsonrpc_version
	id      string @[raw]
	result  string @[raw]
	error   ResponseError
}

// new_response constructs an MCP response with a typed id and result payload.
pub fn new_response[I, R](id I, result R, err ResponseError) Response {
	return Response{
		id:     encode_id(id)
		result: if err.code != 0 { '' } else { encode_value(result) }
		error:  err
	}
}

// encode serializes the response to JSON.
pub fn (resp Response) encode() string {
	mut payload := '{"jsonrpc":"${jsonrpc_version}"'
	if resp.error.code != 0 {
		payload += ',"error":' + encode_response_error(resp.error)
	} else {
		result_payload := if resp.result.len == 0 { null.str() } else { resp.result }
		payload += ',"result":' + result_payload
	}
	id_payload := if resp.id.len == 0 { null.str() } else { resp.id }
	return payload + ',"id":${id_payload}}'
}

// encode_response_error renders a ResponseError as JSON, preserving the
// `data` payload as raw JSON. V's `json.encode` ignores the `@[raw]` tag on
// encode, so a hand-rolled writer is required to keep the wire shape spec
// compliant (the `data` field MAY be any JSON value per JSON-RPC 2.0).
fn encode_response_error(err ResponseError) string {
	mut fields := ['"code":${err.code}', '"message":${json.encode(err.message)}']
	if err.data.trim_space() != '' {
		fields << '"data":${err.data}'
	}
	return '{${fields.join(',')}}'
}

// decode_result decodes the response result into `T`.
pub fn (resp Response) decode_result[T]() !T {
	if resp.error.code != 0 {
		return resp.error.err()
	}
	return decode_value[T](resp.result)
}

// decode_request decodes a JSON payload into an MCP request.
pub fn decode_request(raw string) !Request {
	return json.decode_standard[Request](raw) or { return err }
}

// decode_notification decodes a JSON payload into an MCP notification.
pub fn decode_notification(raw string) !Notification {
	return json.decode_standard[Notification](raw) or { return err }
}

// decode_response decodes a JSON payload into an MCP response.
pub fn decode_response(raw string) !Response {
	return json.decode_standard[Response](raw) or { return err }
}

// MessageEnvelope is the shared wire representation used while decoding MCP messages.
pub struct MessageEnvelope {
pub:
	jsonrpc string
	id      string @[raw]
	method  string
	params  string @[raw]
	result  string @[raw]
	error   ResponseError
}

// is_notification_id reports whether a JSON-RPC `id` field is absent or null.
// Servers reject a request with a null id first (check_envelope), so for them
// only an absent id marks a notification.
fn is_notification_id(id string) bool {
	return id == '' || id == null.str()
}

// is_request_id reports whether a raw JSON-RPC `id` is a string or an integer,
// the only forms an MCP request id may take.
fn is_request_id(id string) bool {
	if id.len == 0 {
		return false
	}
	if id[0] == `"` {
		return true
	}
	start := if id[0] == `-` { 1 } else { 0 }
	if start == id.len {
		return false
	}
	for i in start .. id.len {
		if !id[i].is_digit() {
			return false
		}
	}
	return true
}

// reply_id returns the id an error about `env` must carry: its own id when it
// is usable, and the empty id (encoded as `null`) otherwise.
fn (env MessageEnvelope) reply_id() string {
	return if is_request_id(env.id) { env.id } else { '' }
}

// invalid_message_text is the message of the invalid request error answering
// something that is neither a request, a notification nor a response.
const invalid_message_text = 'A message must be a request, a notification or a response.'

// check_envelope validates the JSON-RPC 2.0 framing of a message received by a
// server: `jsonrpc` must be "2.0", a request id must be a string or an integer
// (never `null`), `params` must be an object or an array (`null` is taken as
// absent), and a message without a method must be a response: it has an id
// and a `result` or an `error`.
fn check_envelope(env MessageEnvelope) ?ResponseError {
	if env.jsonrpc != jsonrpc_version {
		return ResponseError{
			code:    invalid_request.code
			message: 'The `jsonrpc` member must be "${jsonrpc_version}".'
		}
	}
	if env.method.len == 0 {
		// A response may carry a null id when the request id was unreadable.
		if (env.id == null.str() || is_request_id(env.id))
			&& (env.result != '' || env.error.code != 0 || env.error.message != '') {
			return none
		}
		return ResponseError{
			code:    invalid_request.code
			message: invalid_message_text
		}
	}
	params := env.params.trim_space()
	if params != '' && params[0] != `{` && params[0] != `[` && params != null.str() {
		return ResponseError{
			code:    invalid_request.code
			message: 'The `params` member must be an object or an array.'
		}
	}
	if env.id == '' || is_request_id(env.id) {
		return none
	}
	return ResponseError{
		code:    invalid_request.code
		message: 'A request id must be a string or an integer.'
	}
}

fn (env MessageEnvelope) encode() string {
	if env.method.len != 0 {
		if is_notification_id(env.id) {
			return Notification{
				method: env.method
				params: env.params
			}.encode()
		}
		return Request{
			id:     env.id
			method: env.method
			params: env.params
		}.encode()
	}
	return Response{
		id:     env.id
		result: env.result
		error:  env.error
	}.encode()
}

fn decode_envelope(raw string) !MessageEnvelope {
	envelope := json.decode_standard[MessageEnvelope](raw) or { return err }
	if envelope.method.len != 0 && envelope.method[0] in [`[`, `{`] {
		// decode_standard reads an array or an object into a string field as
		// its raw text, so look at the raw member to tell it from a string.
		member := json.decode_standard[EnvelopeMethod](raw) or { return err }
		if !member.method.starts_with('"') {
			return error('The `method` member must be a string.')
		}
	}
	return envelope
}

// EnvelopeMethod reads the raw `method` member of a message.
struct EnvelopeMethod {
	method string @[raw]
}

// EnvelopeId reads only the `id` of a message, whatever its other members hold.
struct EnvelopeId {
	id string @[raw]
}

// envelope_decode_error tells why `raw` did not decode as a MessageEnvelope,
// and the id an answer must echo. JSON-RPC keeps the parse error for text that
// is not JSON: valid JSON that is not a well-typed message, such as a numeric
// `jsonrpc` or `method`, is an invalid request, which echoes a readable id.
fn envelope_decode_error(raw string) (ResponseError, string) {
	json.decode[json.Any](raw) or { return parse_error, '' }
	envelope := json.decode_standard[EnvelopeId](raw) or { EnvelopeId{} }
	id := if is_request_id(envelope.id) { envelope.id } else { '' }
	return ResponseError{
		code:    invalid_request.code
		message: invalid_message_text
	}, id
}

// Transport is the boundary between MCP messages and the wire format.
pub interface Transport {
mut:
	send(message string) !
	receive() !string
	close()
}

@[params]
pub struct ClientConfig {
pub mut:
	protocol_version string         = protocol_version
	client_info      Implementation = Implementation{
		name:    default_client_name
		version: default_client_version
	}
	capabilities     string = '{}'
	headers          map[string]string
	// max_stdio_frame_bytes limits inbound stdio bytes before the LF delimiter.
	// Nonpositive values use the default.
	max_stdio_frame_bytes int = default_max_stdio_frame_bytes
	// request_timeout bounds the wait for each response on the stdio and HTTP
	// transports, streamed notifications included; `RequestOptions.timeout`
	// overrides it per request. When it expires, the call returns a
	// `RequestTimeoutError` and the request is cancelled: over HTTP the
	// response stream is dropped, and stdio and 2025-11-25 HTTP sessions also
	// get `notifications/cancelled`, except for `initialize`. Nonpositive
	// values wait forever.
	request_timeout time.Duration = default_request_timeout
	// stateless_2026 selects the sessionless 2026-07-28 client: no initialize
	// handshake, every request carries its version in `_meta`, and the HTTP
	// transport adds the `MCP-Protocol-Version`, `Mcp-Method` and `Mcp-Name`
	// headers. It is also implied by asking for the 2026-07-28 revision.
	stateless_2026 bool
	// supported_versions is the fallback order used when a server rejects the
	// 2026-07-28 revision with UnsupportedProtocolVersionError, or does not
	// implement `server/discover`. The latter needs an entry older than
	// 2026-07-28; without one the discover error is returned.
	supported_versions []string = [protocol_version_2025_11_25, protocol_version_2026_07_28]
	// log_level, when set, is sent as the reserved `_meta` logLevel key of
	// every 2026-07-28 request, which is what opts that request into log
	// notifications.
	log_level string
	// traceparent, tracestate and baggage are the W3C trace context members a
	// 2026-07-28 request carries in `_meta` for OpenTelemetry propagation
	// (SEP-414). Empty values are omitted.
	traceparent string
	tracestate  string
	baggage     string
	// roots_handler answers a `roots/list` request embedded in a 2026-07-28
	// MRTR result. It returns the raw JSON of a ListRootsResult. Setting this
	// handler or the two below declares its capability (`roots`, `sampling`,
	// `elicitation`) as `{}` in 2026-07-28 requests unless `capabilities`
	// already names it: declare sub-capabilities such as `elicitation.url` there.
	roots_handler ?fn () string
	// sampling_handler answers a `sampling/createMessage` request embedded in a
	// 2026-07-28 MRTR result. It takes the raw params and returns the raw JSON
	// of a CreateMessageResult.
	sampling_handler ?fn (string) string
	// elicitation_handler answers an `elicitation/create` request embedded in a
	// 2026-07-28 MRTR result. It takes the raw params and returns the raw JSON
	// of an ElicitResult.
	elicitation_handler ?fn (string) string
	// on_invalid_tool is told the name of each tool that a 2026-07-28 HTTP
	// client drops from a `tools/list` result because of an invalid
	// `x-mcp-header` annotation, and why. Without it, the client prints that
	// warning to stderr, since the specification asks clients to log one; a
	// hook that does nothing silences it. Like the other fields, it is read
	// when the client is created.
	on_invalid_tool ?fn (name string, reason string)
	// enable_tasks declares the Tasks extension (`tasks_extension`) in the
	// client capabilities of 2026-07-28 requests, unless `capabilities`
	// already does. A server may then answer a `tools/call` with a task:
	// `call_tool` waits for it, `request_message` returns its CreateTaskResult
	// (see `Response.task`), and `get_task`, `update_task`, `cancel_task` and
	// `wait_task` drive it. The handlers above also answer its input requests.
	enable_tasks bool
}

// max_mrtr_rounds bounds the automatic MRTR retry loop of a 2026-07-28 client.
const max_mrtr_rounds = 8

// RequestOptions tunes a single client request.
@[params]
pub struct RequestOptions {
pub:
	// timeout overrides `ClientConfig.request_timeout` when it is not zero. A
	// negative value waits forever.
	timeout time.Duration
}

// RequestTimeoutError reports a request that got no response in time.
pub struct RequestTimeoutError {
	Error
pub:
	// request_id is the raw JSON-RPC id of the request that timed out.
	request_id string
	timeout    time.Duration
}

// msg returns the error message.
pub fn (err RequestTimeoutError) msg() string {
	return 'mcp.Client: request ${err.request_id} got no response within ${err.timeout}'
}

// HttpStatusError reports an HTTP error status that carried no JSON-RPC
// message, or an authorization failure (401 or 403), whatever its body held.
// For 401 and 403, `www_authenticate` holds the challenge the server sent,
// which tells what credentials it expects (see `ClientConfig.headers`), and
// `rpc_error` the JSON-RPC error of the body, if any.
pub struct HttpStatusError {
	Error
pub:
	status           int
	www_authenticate string
	rpc_error        ResponseError
}

// msg returns the error message.
pub fn (err HttpStatusError) msg() string {
	mut message := if err.rpc_error.code != 0 || err.rpc_error.message != '' {
		'mcp.http: server returned HTTP ${err.status}: ${err.rpc_error.message} (${err.rpc_error.code})'
	} else {
		'mcp.http: server returned HTTP ${err.status} without an MCP payload'
	}
	if err.www_authenticate != '' {
		message += ' (WWW-Authenticate: ${err.www_authenticate})'
	}
	return message
}

// code returns the HTTP status.
pub fn (err HttpStatusError) code() int {
	return err.status
}

// TransportTimeoutError is what a built-in transport returns when the deadline
// the client armed for a request expires.
struct TransportTimeoutError {
	Error
}

fn (err TransportTimeoutError) msg() string {
	return 'mcp: the request deadline expired before the transport got an answer'
}

fn (err TransportTimeoutError) code() int {
	return net.err_timed_out_code
}

pub struct Client {
mut:
	transport         Transport
	config            ClientConfig
	next_id           int = 1
	initialized       bool
	init_result       InitializeResult
	pending_responses map[string]Response
	notifications     []Notification
	server_requests   []Request
	// meta_capabilities caches the clientCapabilities sent in the `_meta` of
	// 2026-07-28 requests; empty means not computed yet.
	meta_capabilities string
	// timed_out holds the ids of the last `max_timed_out_ids` stdio requests
	// that timed out, in insertion order, whose late responses are dropped.
	timed_out map[string]bool
}

// new_client constructs an MCP client on top of a custom transport.
pub fn new_client(transport Transport, config ClientConfig) Client {
	return Client{
		transport:         transport
		config:            config
		pending_responses: map[string]Response{}
	}
}

// connect creates an MCP client for a streamable HTTP endpoint.
pub fn connect(url string) !Client {
	return connect_http(url, ClientConfig{})
}

// connect_http creates an MCP client for a streamable HTTP endpoint.
pub fn connect_http(url string, config ClientConfig) !Client {
	transport := new_http_transport(url, config)!
	return new_client(transport, config)
}

// connect_stdio creates an MCP client that talks to a local stdio server process.
pub fn connect_stdio(command string, args []string, config ClientConfig) !Client {
	transport := new_process_transport(command, args, config.max_stdio_frame_bytes)!
	return new_client(transport, config)
}

// connect_2026 creates a sessionless 2026-07-28 client for a streamable HTTP
// endpoint. It never runs the initialize handshake.
pub fn connect_2026(url string, config ClientConfig) !Client {
	mut config_2026 := config
	config_2026.stateless_2026 = true
	config_2026.protocol_version = protocol_version_2026_07_28
	return connect_http(url, config_2026)
}

// is_stateless_2026 reports whether this client speaks the sessionless
// 2026-07-28 protocol rather than the 2025-11-25 handshake.
pub fn (c &Client) is_stateless_2026() bool {
	if c.config.stateless_2026 {
		return true
	}
	return normalize_protocol_version(c.config.protocol_version) == protocol_version_2026_07_28
}

// initialize starts the MCP initialization handshake using the client's config.
pub fn (mut c Client) initialize() !InitializeResult {
	return c.initialize_with_raw(c.config.capabilities, c.config.client_info)
}

// initialize_with starts the MCP initialization handshake using typed capabilities.
pub fn (mut c Client) initialize_with[X](capabilities X, client_info Implementation) !InitializeResult {
	return c.initialize_with_raw(encode_value(capabilities), client_info)
}

// send_request sends a typed request and waits for its response. On the
// 2026-07-28 protocol it answers MRTR input requests and retries, and falls
// back to a mutually supported revision on UnsupportedProtocolVersionError.
// Over HTTP, a `tools/call` rejected with HeaderMismatch is retried once after
// `tools/list` has refreshed the `x-mcp-header` annotations of the tool. Each
// retry is a new request with an id of its own, which the returned response
// carries.
pub fn (mut c Client) send_request(request Request, opts RequestOptions) !Response {
	if request.method == 'initialize' {
		return error('mcp.Client.initialize must be used for the MCP handshake')
	}
	c.ensure_initialized()!
	timeout := c.timeout_of(opts)
	mut current := request
	mut round := 0
	mut downgraded := false
	mut relisted := false
	for {
		stateless := c.is_stateless_2026()
		outgoing := if stateless { c.inject_stateless_meta(current) } else { current }
		response := c.exchange(outgoing, timeout)!
		if !stateless {
			return response
		}
		if response.error.code != 0 {
			// A server that does not speak the requested revision names the ones
			// it does: switch to one the client supports, once, and resend.
			if response.error.code == unsupported_protocol_version.code && !downgraded
				&& c.downgrade_to_supported(response) {
				downgraded = true
				// The new revision may need the legacy handshake before the
				// request can be sent again.
				c.ensure_initialized()!
				current = c.renew_request(request, request.params)
				continue
			}
			// The headers the call carried may come from an outdated schema,
			// or from none at all.
			if response.error.code == header_mismatch.code && request.method == 'tools/call'
				&& !relisted {
				relisted = true
				if c.relist_tool(current, timeout) {
					current = c.renew_request(current, current.params)
					continue
				}
			}
			return response
		}
		kind := result_type_of(response.result)
		match kind {
			result_type_complete {
				return response
			}
			result_type_input_required {
				if round >= max_mrtr_rounds {
					return error('mcp.Client: gave up after ${max_mrtr_rounds} input rounds')
				}
				round++
				current = c.build_input_retry(request, response)!
			}
			else {
				// Only a `tools/call` may be answered with a task, and only for a
				// client that declared the extension.
				if kind == result_type_task && request.method == 'tools/call'
					&& c.declares_extension(tasks_extension) {
					return response
				}
				return error('mcp.Client: unrecognized resultType `${kind}`')
			}
		}
	}
	return error('mcp.Client: request loop exited unexpectedly')
}

// request_message sends a method call and returns the raw MCP response.
pub fn (mut c Client) request_message[P](method string, params P, opts RequestOptions) !Response {
	request := new_request(c.next_request_id(), method, params)
	return c.send_request(request, opts)
}

// request sends a method call and decodes its result into `Result`.
pub fn (mut c Client) request[P, R](method string, params P, opts RequestOptions) !R {
	response := c.request_message(method, params, opts)!
	result := response.decode_result[R]()!
	return result
}

// max_relist_pages bounds the `tools/list` pages a client reads to find the
// schema of a tool whose call was rejected with HeaderMismatch.
const max_relist_pages = 32

// relist_tool reads `tools/list` until it finds the tool that `call` names,
// so that the HTTP transport mirrors its arguments into `Mcp-Param-*` headers
// from the current schema. It reports whether the tool was found.
fn (mut c Client) relist_tool(call Request, timeout time.Duration) bool {
	if !c.is_stateless_http() {
		return false
	}
	target := decode_optional_params[ToolCallTarget](call.params) or { return false }
	c.forget_tool(target.name)
	mut cursor := ''
	for _ in 0 .. max_relist_pages {
		params := if cursor == '' { '{}' } else { '{"cursor":${json.encode(cursor)}}' }
		listing := c.inject_stateless_meta(Request{
			id:     encode_id(c.next_request_id())
			method: 'tools/list'
			params: params
		})
		response := c.exchange(listing, timeout) or { return false }
		if response.error.code != 0 {
			return false
		}
		if c.knows_tool(target.name) {
			return true
		}
		page := json.decode_standard[ListedToolsPage](response.result) or { return false }
		if page.next_cursor == '' {
			return false
		}
		cursor = page.next_cursor
	}
	return false
}

// is_stateless_http reports whether the client speaks 2026-07-28 over HTTP.
fn (mut c Client) is_stateless_http() bool {
	if mut c.transport is HttpTransport {
		return c.transport.stateless_2026
	}
	return false
}

// forget_tool drops the recorded `x-mcp-header` annotations of a tool.
fn (mut c Client) forget_tool(name string) {
	if mut c.transport is HttpTransport {
		c.transport.tool_headers.delete(name)
	}
}

// knows_tool reports whether the HTTP transport holds the annotations of a
// tool from a `tools/list` result.
fn (mut c Client) knows_tool(name string) bool {
	if mut c.transport is HttpTransport {
		return name in c.transport.tool_headers
	}
	return false
}

// timeout_of returns the response timeout of a request; nonpositive means none.
fn (c &Client) timeout_of(opts RequestOptions) time.Duration {
	return if opts.timeout != 0 { opts.timeout } else { c.config.request_timeout }
}

// renew_request rebuilds `request` with `params` and a fresh id: a retry is an
// independent request.
fn (mut c Client) renew_request(request Request, params string) Request {
	return Request{
		id:     encode_id(c.next_request_id())
		method: request.method
		params: params
	}
}

// send_message invalidates the cached handshake even when an expired session
// returns a JSON-RPC answer instead of a transport error.
fn (mut c Client) send_message(message string) ! {
	if mut c.transport is HttpTransport {
		had_session := c.transport.session_id != ''
		defer {
			if had_session && c.transport.session_id == '' {
				c.initialized = false
			}
		}
		return c.transport.send(message)
	}
	return c.transport.send(message)
}

// exchange sends `request` and waits for its response. On the built-in
// transports the wait is bounded by `timeout`, after which the request is
// cancelled (see `timeout_error`).
fn (mut c Client) exchange(request Request, timeout time.Duration) !Response {
	c.arm_timeout(timeout)
	defer {
		c.disarm_timeout()
	}
	c.send_message(request.encode()) or { return c.timeout_error(err, request, timeout) }
	return c.wait_for_response(request.id) or { return c.timeout_error(err, request, timeout) }
}

fn (mut c Client) arm_timeout(timeout time.Duration) {
	if mut c.transport is ProcessTransport {
		c.transport.deadline = if timeout > 0 { time.sys_mono_now() + u64(timeout) } else { 0 }
	} else if mut c.transport is HttpTransport {
		c.transport.timeout = if timeout > 0 { timeout } else { time.infinite }
	}
}

fn (mut c Client) disarm_timeout() {
	if mut c.transport is ProcessTransport {
		c.transport.deadline = 0
	} else if mut c.transport is HttpTransport {
		c.transport.timeout = 0
	}
}

// timeout_error turns the timeout of a transport into a RequestTimeoutError
// and passes any other error through. A timed-out request is cancelled with
// `notifications/cancelled`, except `initialize`, which clients must never
// cancel, and a sessionless 2026-07-28 HTTP request, which the dropped
// connection already cancelled.
fn (mut c Client) timeout_error(err IError, request Request, timeout time.Duration) IError {
	if err !is TransportTimeoutError {
		return err
	}
	mut cancel := request.method != 'initialize'
	if mut c.transport is HttpTransport {
		cancel = cancel && !c.transport.stateless_2026
	}
	if cancel {
		// The cancellation gets a deadline of its own.
		c.arm_timeout(cancel_timeout)
		c.send_message(Notification{
			method: 'notifications/cancelled'
			params: '{"requestId":${request.id},"reason":"Request timed out"}'
		}.encode()) or {}
	}
	if c.transport is ProcessTransport {
		// Only stdio can still deliver the late answer, which is then dropped.
		// A server that honours the cancellation never sends it, so only the
		// most recent ids are kept.
		if c.timed_out.len >= max_timed_out_ids {
			mut oldest := ''
			for id, _ in c.timed_out {
				oldest = id
				break
			}
			c.timed_out.delete(oldest)
		}
		c.timed_out[request.id] = true
	}
	return RequestTimeoutError{
		request_id: request.id
		timeout:    timeout
	}
}

// send_notification sends a typed notification message.
pub fn (mut c Client) send_notification(notification Notification) ! {
	if notification.method == 'notifications/initialized' {
		return error('notifications/initialized is sent automatically after initialization')
	}
	c.ensure_initialized()!
	c.send_message(notification.encode())!
}

// notify sends a method notification with a typed params payload.
pub fn (mut c Client) notify[P](method string, params P) ! {
	c.send_notification(new_notification(method, params))!
}

// take_notifications drains notifications queued while waiting for responses,
// and those the open HTTP listen streams received.
pub fn (mut c Client) take_notifications() []Notification {
	c.collect_listen_messages()
	if c.notifications.len == 0 {
		return []Notification{}
	}
	drained := c.notifications.clone()
	c.notifications = []Notification{}
	return drained
}

// collect_listen_messages queues what the open HTTP listen streams received.
// The result that ends a subscription is dropped.
fn (mut c Client) collect_listen_messages() {
	if mut c.transport is HttpTransport {
		if c.transport.listen_streams.len == 0 {
			return
		}
		messages, request_ids := c.transport.take_listen_messages()
		for i, raw in messages {
			envelope := decode_envelope(raw) or { continue }
			if envelope.method.len == 0 {
				if envelope.id != request_ids[i] {
					c.pending_responses[envelope.id] = Response{
						id:     envelope.id
						result: envelope.result
						error:  envelope.error
					}
				}
			} else if is_notification_id(envelope.id) {
				c.notifications << Notification{
					method: envelope.method
					params: envelope.params
				}
			} else {
				c.server_requests << Request{
					id:     envelope.id
					method: envelope.method
					params: envelope.params
				}
			}
		}
	}
}

// take_requests drains server initiated requests queued while waiting for responses.
pub fn (mut c Client) take_requests() []Request {
	if c.server_requests.len == 0 {
		return []Request{}
	}
	drained := c.server_requests.clone()
	c.server_requests = []Request{}
	return drained
}

// close releases the underlying transport.
pub fn (mut c Client) close() {
	c.transport.close()
}

fn (mut c Client) initialize_with_raw(capabilities string, client_info Implementation) !InitializeResult {
	if c.initialized {
		return c.init_result
	}
	c.config.capabilities = normalize_capabilities(capabilities)
	c.meta_capabilities = ''
	c.config.client_info = normalize_client_info(client_info)
	if c.is_stateless_2026() {
		// 2026-07-28 has no handshake: `server/discover` is how a client learns
		// what the server speaks, and the InitializeResult is synthesized from
		// it so callers of `initialize()` keep working.
		c.config.protocol_version = protocol_version_2026_07_28
		return c.discover_as_initialize()
	}
	params := InitializeParams{
		protocol_version: normalize_protocol_version(c.config.protocol_version)
		capabilities:     c.config.capabilities
		client_info:      c.config.client_info
	}
	request := Request{
		id:     encode_id(c.next_request_id())
		method: 'initialize'
		params: encode_initialize_params(params)
	}
	response := c.exchange(request, c.config.request_timeout)!
	result := response.decode_result[InitializeResult]()!
	if mut c.transport is HttpTransport {
		// Every request after the handshake carries the version the server
		// negotiated, whether or not the server uses sessions.
		c.transport.protocol_version = normalize_protocol_version(result.protocol_version)
	}
	c.send_message(new_notification('notifications/initialized', empty).encode())!
	c.initialized = true
	c.init_result = result
	return result
}

// discover_as_initialize asks `server/discover` and maps its answer onto an
// InitializeResult, which is all a 2026-07-28 client can know before its first
// real request. A server that answers with anything but a DiscoverResult or a
// modern error, or not at all, is legacy: the client then runs the initialize
// handshake with a legacy revision it supports.
fn (mut c Client) discover_as_initialize() !InitializeResult {
	mut retried := false
	for {
		request := c.inject_stateless_meta(new_request(c.next_request_id(), 'server/discover',
			empty))
		response := c.exchange(request, c.config.request_timeout) or {
			if is_legacy_probe_failure(err) && c.fall_back_to_legacy() {
				return c.initialize_with_raw(c.config.capabilities, c.config.client_info)
			}
			return err
		}
		code := response.error.code
		if code == 0 {
			return c.finish_discover(response)
		}
		if code == unsupported_protocol_version.code {
			// The server is modern but rejected the version: use one it named,
			// once. A revision with a handshake goes through initialize.
			if !retried && c.downgrade_to_supported(response) {
				if !c.is_stateless_2026() {
					return c.initialize_with_raw(c.config.capabilities, c.config.client_info)
				}
				retried = true
				continue
			}
		} else if !is_modern_error_code(code) && c.fall_back_to_legacy() {
			return c.initialize_with_raw(c.config.capabilities, c.config.client_info)
		}
		return response.error.err()
	}
	return error('mcp.Client: discover loop exited unexpectedly')
}

// finish_discover maps a DiscoverResult onto the InitializeResult the client
// reports.
fn (mut c Client) finish_discover(response Response) !InitializeResult {
	discovery := response.decode_result[DiscoverResult]()!
	c.initialized = true
	c.init_result = InitializeResult{
		protocol_version: normalize_protocol_version(c.config.protocol_version)
		capabilities:     discovery.capabilities
		server_info:      server_info_from_discover(response.result)
		instructions:     discovery.instructions
	}
	return c.init_result
}

// server_info_from_discover returns the server identity a discover result
// carries: the reserved `_meta` key, or else a top-level `serverInfo` some
// servers send. It returns an empty implementation when there is none.
fn server_info_from_discover(result_json string) Implementation {
	// The two are decoded apart, so that a malformed one does not hide the other.
	reserved := json.decode_standard[DiscoverMetaIdentity](result_json) or {
		DiscoverMetaIdentity{}
	}
	if reserved.meta.server_info.name != '' {
		return reserved.meta.server_info
	}
	top_level := json.decode_standard[DiscoverIdentity](result_json) or { DiscoverIdentity{} }
	return top_level.server_info
}

struct DiscoverMetaIdentity {
	meta DiscoverMeta @[json: '_meta']
}

struct DiscoverMeta {
	server_info Implementation @[json: 'io.modelcontextprotocol/serverInfo']
}

struct DiscoverIdentity {
	server_info Implementation @[json: serverInfo]
}

// is_modern_error_code reports whether a JSON-RPC error code is one of the
// range modern (2026-07-28 and later) servers use for protocol errors, such as
// UnsupportedProtocolVersionError. Legacy servers answer an unknown
// pre-initialize request with other codes, commonly -32601 or -32602.
fn is_modern_error_code(code int) bool {
	return code <= header_mismatch.code && code >= -32099
}

// is_legacy_probe_failure reports whether a transport error on the
// `server/discover` probe marks a legacy server: no answer in time, or an HTTP
// error status without a JSON-RPC body other than an authorization failure.
fn is_legacy_probe_failure(err IError) bool {
	if err is RequestTimeoutError {
		return true
	}
	if err is HttpStatusError {
		return err.status != 401 && err.status != 403
	}
	return false
}

// fall_back_to_legacy switches the client to the first revision with an
// initialize handshake in `ClientConfig.supported_versions`. It returns false
// when the client supports none.
fn (mut c Client) fall_back_to_legacy() bool {
	for candidate in c.config.supported_versions {
		version := candidate.trim_space()
		if version != '' && !is_modern_version(version) {
			c.use_version(version)
			return true
		}
	}
	return false
}

fn (mut c Client) ensure_initialized() ! {
	if !c.initialized {
		c.initialize()!
	}
}

// inject_stateless_meta stamps a 2026-07-28 request with the reserved `_meta`
// keys. Every such request MUST declare its protocol version this way; the
// client info and the optional log level travel with it. When the params
// already carry a `_meta` object, the keys are merged into it, and a key the
// caller set is kept as is.
fn (mut c Client) inject_stateless_meta(request Request) Request {
	mut params := request.params.trim_space()
	mut body := json_object_body(params) or { '' }
	span := find_top_level_object_member(body, '_meta') or { JsonSpan{} }
	if span.obj_end == 0 && find_top_level_key(body, '_meta') >= 0 {
		// A `_meta` that is not an object, such as null, carries nothing: the
		// reserved keys replace it rather than follow it as a second `_meta`.
		body = without_top_level_member(body, '_meta')
		params = '{${body}}'
	}
	caller_meta := if span.obj_end > 0 { body[span.obj_start + 1..span.obj_end] } else { '' }
	if c.meta_capabilities == '' {
		c.meta_capabilities = handler_capabilities(c.config)
	}
	mut fields := []string{cap: 7}
	add_meta_member(mut fields, caller_meta, meta_protocol_version_key, json.encode(normalize_protocol_version(c.config.protocol_version)))
	add_meta_member(mut fields, caller_meta, meta_client_info_key, json.encode(c.config.client_info))
	add_meta_member(mut fields, caller_meta, meta_client_capabilities_key, c.meta_capabilities)
	add_meta_text(mut fields, caller_meta, meta_log_level_key, c.config.log_level)
	// The trace context keys are the plain W3C names, not prefixed with
	// `io.modelcontextprotocol/`.
	add_meta_text(mut fields, caller_meta, 'traceparent', c.config.traceparent)
	add_meta_text(mut fields, caller_meta, 'tracestate', c.config.tracestate)
	add_meta_text(mut fields, caller_meta, 'baggage', c.config.baggage)
	members := fields.join(',')
	merged := if span.obj_end == 0 {
		merge_params(params, '"_meta":{${members}}')
	} else if members == '' {
		params
	} else {
		// Splice the members at the end of the caller's own `_meta` object.
		separator := if caller_meta.trim_space() == '' { '' } else { ',' }
		'{${body[..span.obj_end]}${separator}${members}${body[span.obj_end..]}}'
	}
	return Request{
		jsonrpc: request.jsonrpc
		id:      request.id
		method:  request.method
		params:  merged
	}
}

// without_top_level_member returns a JSON object body without its top-level
// member `key`, and as is when it has none.
fn without_top_level_member(body string, key string) string {
	key_end := find_top_level_key(body, key)
	if key_end < 0 {
		return body
	}
	key_start := key_end - json.encode(key).len
	// The value ends at the first comma outside strings and nested values.
	mut depth := 0
	mut in_string := false
	mut escaped := false
	mut value_end := body.len
	for i := key_end; i < body.len; i++ {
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
			in_string = true
		} else if ch == json_open_brace || ch == json_open_bracket {
			depth++
		} else if ch == json_close_brace || ch == json_close_bracket {
			depth--
		} else if ch == json_comma && depth == 0 {
			value_end = i
			break
		}
	}
	before := body[..key_start].trim_space()
	if value_end < body.len {
		// Drop the member and the comma after it.
		after := body[value_end + 1..].trim_space()
		return if before == '' { after } else { '${before}${after}' }
	}
	// The last member: drop the comma before it.
	return before.trim_right(',').trim_space()
}

// add_meta_text adds a string member to `fields` when `value` is not blank.
fn add_meta_text(mut fields []string, caller_meta string, key string, value string) {
	trimmed := value.trim_space()
	if trimmed != '' {
		add_meta_member(mut fields, caller_meta, key, json.encode(trimmed))
	}
}

// add_meta_member appends a `"key":value` member to `fields` unless the
// caller's `_meta` members already set that key.
fn add_meta_member(mut fields []string, caller_meta string, key string, value_json string) {
	if caller_meta != '' && find_top_level_key(caller_meta, key) >= 0 {
		return
	}
	fields << '${json.encode(key)}:${value_json}'
}

// merge_params splices a set of `"key":value` members into a request's params
// object. The extras are members, never a nested object, so a caller can merge
// several at once without producing invalid JSON.
fn merge_params(params_json string, extra_members string) string {
	trimmed := params_json.trim_space()
	mut parts := []string{}
	if trimmed.len >= 2 && trimmed[0] == `{` && trimmed[trimmed.len - 1] == `}` {
		inner := trimmed[1..trimmed.len - 1].trim_space()
		if inner.len != 0 {
			parts << inner
		}
	}
	if extra_members.trim_space().len != 0 {
		parts << extra_members.trim_space()
	}
	if parts.len == 0 {
		return '{}'
	}
	return '{${parts.join(',')}}'
}

// ResultTypeInputRequired marks a 2026-07-28 result that needs client input.
const result_type_input_required = 'input_required'

// result_type_task marks a CreateTaskResult of the tasks extension, which a
// client only accepts when it declares `tasks_extension`.
const result_type_task = 'task'

// ResultTypeComplete marks a finished 2026-07-28 result. A result without a
// `resultType` is treated as complete, as the spec requires.
const result_type_complete = 'complete'

// result_type_of reads the top-level `resultType` of a result object. Only a
// missing member means complete: a value that is not a string is returned as
// its raw JSON, which no known kind matches.
fn result_type_of(result_json string) string {
	trimmed := result_json.trim_space()
	wrapper := json.decode_standard[ResultTypeEnvelope](trimmed) or { return result_type_complete }
	raw := wrapper.result_type
	if raw == '' {
		return result_type_complete
	}
	if raw.len >= 2 && raw[0] == `"` && raw[raw.len - 1] == `"` && !raw.contains('\\') {
		return raw[1..raw.len - 1]
	}
	return json.decode[string](raw) or { raw }
}

struct ResultTypeEnvelope {
	// result_type is the raw JSON value, so that a non-string is caught.
	result_type string @[json: resultType; raw]
}

// InputRequestsEnvelope is the MRTR part of a 2026-07-28 result. The embedded
// requests are arbitrary JSON objects, so they are captured dynamically and
// re-encoded verbatim. `request_state` is an option so that an empty state is
// still echoed.
struct InputRequestsEnvelope {
	input_requests map[string]json.Any @[json: inputRequests]
	request_state  ?string             @[json: requestState]
}

// build_input_retry answers an `input_required` result by running the
// registered handlers for every embedded request, and rebuilds the original
// request with a new id, `params.inputResponses` and the `requestState` to
// echo. A result with only `requestState` is retried with just that state.
fn (mut c Client) build_input_retry(original Request, response Response) !Request {
	wrapper := json.decode_standard[InputRequestsEnvelope](response.result.trim_space()) or {
		return error('mcp.Client: malformed input_required result: ${err.msg()}')
	}
	mut extra_fields := []string{cap: 2}
	if wrapper.input_requests.len != 0 {
		mut responses := []string{cap: wrapper.input_requests.len}
		for key, raw in wrapper.input_requests {
			answer := c.answer_input_request(json.encode(raw)) or {
				return error('mcp.Client: no handler registered for the embedded request `${key}`')
			}
			responses << '${json.encode(key)}:${answer}'
		}
		extra_fields << '"inputResponses":{${responses.join(',')}}'
	}
	if state := wrapper.request_state {
		extra_fields << '"requestState":${json.encode(state)}'
	}
	if extra_fields.len == 0 {
		return error('mcp.Client: input_required result without inputRequests or requestState')
	}
	return c.renew_request(original, merge_params(original.params, extra_fields.join(',')))
}

// answer_input_request dispatches one embedded MRTR request object to the
// handler registered for its method.
fn (c &Client) answer_input_request(request_json string) ?string {
	trimmed := request_json.trim_space()
	envelope := json.decode_standard[EmbeddedRequest](trimmed) or { return none }
	return match envelope.method {
		'roots/list' {
			handler := c.config.roots_handler or { return none }
			handler()
		}
		'sampling/createMessage' {
			handler := c.config.sampling_handler or { return none }
			handler(envelope.params)
		}
		'elicitation/create' {
			handler := c.config.elicitation_handler or { return none }
			handler(envelope.params)
		}
		else { none }
	}
}

// EmbeddedRequest is one request object embedded in an MRTR result. It keeps
// the 2025 method names and shapes but is never sent as a JSON-RPC request.
struct EmbeddedRequest {
	method string
	params string @[raw]
}

// downgrade_to_supported switches the client to the first revision of
// `ClientConfig.supported_versions` that the server named in an
// UnsupportedProtocolVersionError payload, preferring one other than the
// rejected revision, which is only retried when the server lists it anyway.
// It returns false when there is no such revision the client can speak.
fn (mut c Client) downgrade_to_supported(response Response) bool {
	payload := json.decode_standard[UnsupportedVersionEnvelope](response.error.data.trim_space()) or {
		return false
	}
	offered := payload.supported.map(it.trim_space())
	current := normalize_protocol_version(c.config.protocol_version)
	mut retry_current := false
	for candidate in c.config.supported_versions {
		version := candidate.trim_space()
		// The only modern revision this client speaks is 2026-07-28.
		if version == '' || version !in offered
			|| (is_modern_version(version) && version != protocol_version_2026_07_28) {
			continue
		}
		if version == current {
			retry_current = true
			continue
		}
		c.use_version(version)
		return true
	}
	return retry_current
}

// use_version switches the client, and its HTTP transport, to `version`. A
// revision with an initialize handshake starts over with that handshake.
fn (mut c Client) use_version(version string) {
	if version == normalize_protocol_version(c.config.protocol_version)
		&& is_modern_version(version) == c.is_stateless_2026() {
		return
	}
	c.config.protocol_version = version
	c.config.stateless_2026 = is_modern_version(version)
	c.initialized = false
	if mut c.transport is HttpTransport {
		c.transport.stateless_2026 = c.config.stateless_2026
		c.transport.session_id = ''
		c.transport.protocol_version = ''
	}
}

// is_modern_version reports whether a revision carries its version in each
// request (2026-07-28 and later) rather than in an initialize handshake. The
// revisions are dates, so they compare as strings.
fn is_modern_version(version string) bool {
	return version >= protocol_version_2026_07_28
}

// declares_extension reports whether the client capabilities sent in `_meta`
// declare the extension `name`.
fn (mut c Client) declares_extension(name string) bool {
	if c.meta_capabilities == '' {
		c.meta_capabilities = handler_capabilities(c.config)
	}
	capabilities := json.decode_standard[ExtensionCapabilities](c.meta_capabilities) or {
		return false
	}
	return name in capabilities.extensions
}

// UnsupportedVersionEnvelope is the data payload of
// UnsupportedProtocolVersionError.
struct UnsupportedVersionEnvelope {
	supported []string
	requested string
}

// listen subscribes to notifications and returns the subset the server
// acknowledged. A 2026-07-28 client only: the notifications themselves are
// queued for `take_notifications`, tagged with the subscription id. It returns
// after the matching acknowledgment without waiting for the subscription to
// end; over HTTP its stream is read on a thread of its own until it ends or
// `close` is called.
pub fn (mut c Client) listen[P](filter P) !SubscriptionFilter {
	if !c.is_stateless_2026() {
		return error('mcp.Client.listen: subscriptions/listen requires the 2026-07-28 protocol')
	}
	c.ensure_initialized()!
	if !c.is_stateless_2026() {
		return error('mcp.Client.listen: subscriptions/listen requires the 2026-07-28 protocol')
	}
	request := c.inject_stateless_meta(new_request(c.next_request_id(), 'subscriptions/listen',
		filter))
	timeout := c.config.request_timeout
	c.arm_timeout(timeout)
	defer {
		c.disarm_timeout()
		if mut c.transport is HttpTransport {
			c.transport.awaiting = unsafe { nil }
		}
	}
	c.send_message(request.encode()) or { return c.timeout_error(err, request, timeout) }
	return c.wait_for_listen_ack(request.id) or {
		if mut c.transport is HttpTransport {
			if !isnil(c.transport.awaiting) {
				c.transport.awaiting.give_up()
			}
		}
		return c.timeout_error(err, request, timeout)
	}
}

// wait_for_listen_ack receives until the server acknowledges a
// `subscriptions/listen` request. A live subscription stays open and only
// answers the request when it ends, so the acknowledgment notification is the
// success signal.
fn (mut c Client) wait_for_listen_ack(request_id string) !SubscriptionFilter {
	expected_subscription_id := if request_id.starts_with('"') {
		json.encode(json.decode_standard[string](request_id)!)
	} else {
		request_id
	}
	mut acknowledged := SubscriptionFilter{}
	for {
		raw_message := c.transport.receive()!
		envelope := decode_envelope(raw_message)!
		if envelope.method.len != 0 {
			just_acknowledged := is_notification_id(envelope.id)
				&& envelope.method == listen_acknowledged_method
				&& (subscription_request_id_of(Notification{
					method: envelope.method
					params: envelope.params
				}) or { '' }) == expected_subscription_id
			if just_acknowledged {
				ack := json.decode_standard[ListenAcknowledgement](envelope.params.trim_space()) or {
					return error('mcp.Client.listen: malformed subscription acknowledgment')
				}
				acknowledged = ack.notifications
			}
			if is_notification_id(envelope.id) {
				c.notifications << Notification{
					method: envelope.method
					params: envelope.params
				}
			} else {
				c.server_requests << Request{
					id:     envelope.id
					method: envelope.method
					params: envelope.params
				}
			}
			if just_acknowledged {
				return acknowledged
			}
			continue
		}
		response := Response{
			id:     envelope.id
			result: envelope.result
			error:  envelope.error
		}
		if response.id == request_id {
			if response.error.code != 0 {
				return response.error.err()
			}
			// The closing result arrived before the acknowledgment; keep
			// waiting for the acknowledgment.
			continue
		}
		if is_notification_id(response.id) && response.error.code != 0 {
			// A transport level rejection, such as an HTTP 406, is reported
			// under a null id.
			return response.error.err()
		}
		c.pending_responses[response.id] = response
	}
	return error('mcp.Client.listen: response loop exited unexpectedly')
}

// ListenAcknowledgement is the first message of a 2026-07-28 subscription
// stream: the notification types the server honors.
struct ListenAcknowledgement {
	notifications SubscriptionFilter
}

// subscription_id_of returns the reserved subscriptionId `_meta` value of a
// notification that arrived on a listen stream. String IDs are decoded, and
// numeric IDs are returned as text for display.
pub fn subscription_id_of(notification Notification) ?string {
	request_id := subscription_request_id_of(notification) or { return none }
	if request_id.starts_with('"') {
		return json.decode_standard[string](request_id) or { return none }
	}
	return request_id
}

// subscription_request_id_of preserves the JSON type for acknowledgment
// matching, normalizing string escapes while keeping numeric tokens intact.
fn subscription_request_id_of(notification Notification) ?string {
	wrapper := json.decode_standard[SubscriptionIdEnvelope](notification.params.trim_space()) or {
		return none
	}
	raw_id := wrapper.meta.subscription_id.trim_space()
	if raw_id.len == 0 {
		return none
	}
	id := json.decode_standard[json.Any](raw_id) or { return none }
	return match id {
		string { json.encode(id) }
		i64, u64, f64 { raw_id }
		else { none }
	}
}

struct SubscriptionIdEnvelope {
	meta SubscriptionIdMeta @[json: '_meta']
}

struct SubscriptionIdMeta {
	subscription_id string @[json: 'io.modelcontextprotocol/subscriptionId'; raw]
}

fn (mut c Client) next_request_id() int {
	request_id := c.next_id
	c.next_id++
	return request_id
}

fn (mut c Client) wait_for_response(expected_id string) !Response {
	if expected_id in c.pending_responses {
		response := c.pending_responses[expected_id]
		c.pending_responses.delete(expected_id)
		return response
	}
	for {
		raw_message := c.transport.receive()!
		envelope := decode_envelope(raw_message)!
		if envelope.method.len != 0 {
			if is_notification_id(envelope.id) {
				c.notifications << Notification{
					method: envelope.method
					params: envelope.params
				}
			} else {
				c.server_requests << Request{
					id:     envelope.id
					method: envelope.method
					params: envelope.params
				}
			}
			continue
		}
		response := Response{
			id:     envelope.id
			result: envelope.result
			error:  envelope.error
		}
		if response.id == expected_id {
			// A matching response confirms the server consumed our request.
			if mut c.transport is ProcessTransport {
				c.transport.sent_bytes = 0
			}
			return response
		}
		if response.id in c.timed_out {
			// The late answer of a request that timed out: nobody waits for it.
			c.timed_out.delete(response.id)
			continue
		}
		c.pending_responses[response.id] = response
	}
	return error('mcp: response loop exited unexpectedly')
}

fn encode_initialize_params(params InitializeParams) string {
	return '{"protocolVersion":${json.encode(params.protocol_version)},"capabilities":${normalize_capabilities(params.capabilities)},"clientInfo":${json.encode(params.client_info)}}'
}

// DiscoverResult is what `server/discover` answers with: the revisions the
// server speaks and the capabilities it offers.
pub struct DiscoverResult {
pub:
	supported_versions []string @[json: supportedVersions]
	capabilities       string   @[raw]
	instructions       string
	ttl_ms             int    @[json: ttlMs]
	cache_scope        string @[json: cacheScope]
	result_type        string @[json: resultType]
}

struct HttpTransport {
mut:
	url              string
	header           http.Header
	session_id       string
	protocol_version string
	// stateless_2026 switches the transport to the sessionless 2026-07-28
	// request shape: the per-request `Mcp-Method` / `Mcp-Name` headers and no
	// MCP-Session-Id.
	stateless_2026 bool
	pending        []string
	// listen_streams are the open `subscriptions/listen` streams, read on
	// threads of their own.
	listen_streams []&HttpListenStream
	// awaiting is the listen stream whose acknowledgement `receive` waits for,
	// until `awaiting_deadline`.
	awaiting          &HttpListenStream = unsafe { nil }
	awaiting_deadline time.Time
	// timeout bounds the wait for the response of the next POST, armed by the
	// client for each request: zero keeps the net.http read timeout, and
	// `time.infinite` waits forever.
	timeout time.Duration
	// tool_headers holds the `x-mcp-header` annotations of every valid tool
	// that a 2026-07-28 `tools/list` returned, by tool name: a `tools/call`
	// mirrors the arguments they designate into `Mcp-Param-*` headers.
	tool_headers    map[string][]ParamHeader
	on_invalid_tool ?fn (string, string)
}

fn new_http_transport(url string, config ClientConfig) !HttpTransport {
	if url == '' {
		return error('mcp.connect_http: empty url')
	}
	if !url.starts_with('http://') && !url.starts_with('https://') {
		return error('mcp.connect_http: expected an http:// or https:// MCP endpoint')
	}
	mut header := http.new_header()
	header.set(.user_agent, default_client_name)
	if config.headers.len != 0 {
		header.add_custom_map(config.headers)!
	}
	mut stateless_2026 := config.stateless_2026
	if normalize_protocol_version(config.protocol_version) == protocol_version_2026_07_28 {
		stateless_2026 = true
	}
	return HttpTransport{
		url:             url
		header:          header
		stateless_2026:  stateless_2026
		on_invalid_tool: config.on_invalid_tool
	}
}

fn (mut transport HttpTransport) send(message string) ! {
	mut header := transport.header
	header.set(.content_type, default_content_type)
	header.set(.accept, streamable_http_accept)
	envelope := decode_envelope(message) or { MessageEnvelope{} }
	method := envelope.method
	if transport.stateless_2026 {
		// The 2026-07-28 headers mirror the body, so a mismatch is impossible
		// by construction. The version comes from the `_meta` the client just
		// injected rather than from a field that could drift.
		header.set_custom(mcp_protocol_version_header, extract_stateless_meta(envelope.params).protocol_version)!
		header.set_custom(mcp_method_header, method)!
		name := request_target(envelope)
		if name != '' {
			// A name that is not plain ASCII goes Base64-encoded.
			header.set_custom(mcp_name_header, encode_header_value(name))!
		}
		if method == 'tools/call' {
			transport.add_param_headers(mut header, envelope.params)!
		}
		if method == 'subscriptions/listen' {
			// The stream stays open: read it on a thread of its own, and let
			// `receive` wait for its acknowledgement.
			stream := start_listen_stream(transport.url, header, message, envelope.id)
			transport.listen_streams << stream
			transport.awaiting = stream
			transport.awaiting_deadline = if transport.timeout == time.infinite {
				time.Time{}
			} else {
				time.now().add(if transport.timeout == 0 {
					default_request_timeout
				} else {
					transport.timeout
				})
			}
			return
		}
	} else {
		if transport.session_id != '' {
			header.set_custom(mcp_session_id_header, transport.session_id)!
		}
		if transport.protocol_version != '' {
			header.set_custom(mcp_protocol_version_header, transport.protocol_version)!
		}
	}
	response := transport.post(message, header)!
	if response.status_code == 404 && !transport.stateless_2026 && transport.session_id != '' {
		transport.session_id = ''
		transport.protocol_version = ''
		if is_notification_id(envelope.id) {
			return HttpStatusError{ status: 404 }
		}
	} else if session_id := response.header.get_custom(mcp_session_id_header) {
		transport.session_id = session_id
	}
	if transport.protocol_version == '' && transport.session_id != '' {
		// First handshake response: capture the negotiated version so all
		// subsequent requests carry MCP-Protocol-Version per spec §Transports.
		transport.protocol_version = read_negotiated_version(response.body)
	}
	if response.status_code >= 400 {
		// Servers may answer with a JSON-RPC error under a 4xx status. Any other
		// body, such as an OAuth error, is not a message.
		mut messages := parse_http_response_messages(response) or { []string{} }
		www_authenticate := response.header.get(.www_authenticate) or { '' }
		if response.status_code == 401 || response.status_code == 403 {
			// An authorization failure is the transport's: filed as the
			// answer, a JSON-RPC error would lose the challenge, and a
			// `server/discover` probe would take it for a legacy server.
			return HttpStatusError{
				status:           response.status_code
				www_authenticate: www_authenticate
				rpc_error:        first_response_error(messages)
			}
		}
		request_id := if method != '' && !is_notification_id(envelope.id) {
			envelope.id
		} else {
			''
		}
		if messages.len != 0 && bind_http_error_answer(mut messages, request_id) {
			transport.pending << messages
			return
		}
		return HttpStatusError{
			status:           response.status_code
			www_authenticate: www_authenticate
		}
	}
	mut messages := parse_http_response_messages(response)!
	if transport.stateless_2026 && method == 'tools/list' {
		transport.screen_tools_list(mut messages, envelope.id)
	}
	transport.pending << messages
}

// add_param_headers mirrors the arguments of a `tools/call` that the
// `x-mcp-header` annotations of the tool designate into `Mcp-Param-*`
// headers, encoded when they are not plain ASCII. An argument that is absent
// or null gets no header, and neither does a tool the client has not listed.
// An integer outside ±(2^53 - 1) fails the call before it is sent: no header
// may carry it, so the server could only reject it.
fn (transport &HttpTransport) add_param_headers(mut header http.Header, params string) ! {
	target := decode_optional_params[ToolCallTarget](params) or { return }
	params_headers := transport.tool_headers[target.name] or { return }
	if params_headers.len == 0 {
		return
	}
	call_arguments := decode_tool_arguments(target.arguments) or { return }
	for param in params_headers {
		value := argument_at(call_arguments, param.path) or { continue }
		if is_unsafe_integer(value) {
			return error('mcp.Client: tools/call `${target.name}`: argument `${param.path.join('.')}` is outside the safe integer range of `${param.header()}`')
		}
		text := param_header_text(value) or { continue }
		header.set_custom(param.header(), encode_header_value(text))!
	}
}

// screen_tools_list drops from the `tools/list` result answering `request_id`
// every tool whose `x-mcp-header` annotations are invalid, as a 2026-07-28
// HTTP client must, and records the annotations of the others.
fn (mut transport HttpTransport) screen_tools_list(mut messages []string, request_id string) {
	for i, raw in messages {
		envelope := decode_envelope(raw) or { continue }
		if envelope.method.len != 0 || envelope.id != request_id || envelope.error.code != 0
			|| envelope.result == '' {
			continue
		}
		result := transport.screen_tools_result(envelope.result)
		if result != envelope.result {
			messages[i] = Response{
				id:     envelope.id
				result: result
			}.encode()
		}
	}
}

// screen_tools_result returns a `tools/list` result without its invalid
// tools, unchanged when all are valid.
fn (mut transport HttpTransport) screen_tools_result(result string) string {
	page := json.decode_standard[ListedToolsPage](result) or { return result }
	elements := split_json_array(page.tools) or { return result }
	mut kept := []string{cap: elements.len}
	for element in elements {
		tool := json.decode_standard[ListedTool](element) or {
			kept << element
			continue
		}
		transport.tool_headers[tool.name] = tool_param_headers(tool) or {
			transport.tool_headers.delete(tool.name)
			if warn := transport.on_invalid_tool {
				warn(tool.name, err.msg())
			} else {
				eprintln('mcp: warning: dropped tool `${tool.name}` from tools/list: ${err.msg()}')
			}
			continue
		}
		kept << element
	}
	if kept.len == elements.len {
		return result
	}
	body := json_object_body(result) or { return result }
	return merge_params('{${without_top_level_member(body, 'tools')}}', '"tools":[${kept.join(',')}]')
}

// first_response_error returns the first JSON-RPC error among `messages`.
fn first_response_error(messages []string) ResponseError {
	for raw in messages {
		envelope := decode_envelope(raw) or { continue }
		if envelope.method.len == 0 && envelope.error.code != 0 {
			return envelope.error
		}
	}
	return ResponseError{}
}

// bind_http_error_answer reports whether the body of an HTTP error status
// holds only JSON-RPC messages. Many servers answer a POST they reject before
// reading its id with an error whose id is null (TypeScript SDK) or made up
// (Python SDK): when no message answers `request_id`, the first such error is
// filed under it, since the POST it answers is that request.
fn bind_http_error_answer(mut messages []string, request_id string) bool {
	mut answered := false
	mut foreign := -1
	mut foreign_error := ResponseError{}
	for i, raw in messages {
		envelope := decode_envelope(raw) or { return false }
		if envelope.jsonrpc != jsonrpc_version {
			return false
		}
		if envelope.method.len != 0 {
			continue
		}
		if envelope.id == request_id {
			answered = true
		} else if foreign < 0 && envelope.error.code != 0 {
			foreign = i
			foreign_error = envelope.error
		}
	}
	if request_id != '' && !answered && foreign >= 0 {
		messages[foreign] = Response{
			id:    request_id
			error: foreign_error
		}.encode()
	}
	return true
}

// HttpPostOutcome is what the thread of a POST with a deadline hands back.
struct HttpPostOutcome {
	response http.Response
	failure  ?IError
}

// HttpPostAbandoned carries the atomic flag a deadline sets to abandon a POST.
struct HttpPostAbandoned {
mut:
	value u32
}

// post sends one POST and returns its response. With a timeout armed, the
// client stops waiting at the deadline, whatever the server streams until
// then: the POST runs on a thread of its own, which drops the connection at
// its next read or when that read times out.
fn (transport &HttpTransport) post(message string, header http.Header) !http.Response {
	if transport.timeout <= 0 || transport.timeout == time.infinite {
		return http.fetch(
			method:       .post
			url:          transport.url
			data:         message
			header:       header
			read_timeout: if transport.timeout == 0 {
				http_default_read_timeout
			} else {
				i64(time.infinite)
			}
		) or { return transport.post_failure(err) }
	}
	outcome := chan HttpPostOutcome{cap: 1}
	// A deadline sets this atomic flag instead of closing `outcome`: the spawned
	// thread still pushes its outcome, and closing the channel would race with
	// that push.
	flag := &HttpPostAbandoned{}
	abandoned := &flag.value
	spawn post_until_abandoned(http.FetchConfig{
		method:       .post
		url:          transport.url
		data:         message
		header:       header
		read_timeout: i64(transport.timeout)
		on_progress:  fn [abandoned] (_ &http.Request, _ []u8, _ u64) ! {
			if stdatomic.load_u32(abandoned) != 0 {
				return error('mcp.http: the client stopped waiting')
			}
		}
	}, outcome)
	select {
		result := <-outcome {
			if failure := result.failure {
				return transport.post_failure(failure)
			}
			return result.response
		}
		transport.timeout {
		}
	}
	// Setting the flag is what tells the thread to drop the connection.
	stdatomic.store_u32(abandoned, 1)
	return TransportTimeoutError{}
}

// post_failure maps the failure of a POST. A read timeout is the expiry of the
// client's deadline only when one is armed: a POST sent without one, such as a
// notification, fails with the timeout error of net itself.
fn (transport &HttpTransport) post_failure(err IError) IError {
	if err.code() == net.err_timed_out_code && transport.timeout != 0 {
		return TransportTimeoutError{}
	}
	return err
}

// post_until_abandoned runs a POST and hands its outcome over, unless the
// client stopped waiting for it.
fn post_until_abandoned(config http.FetchConfig, outcome chan HttpPostOutcome) {
	response := http.fetch(config) or {
		outcome.try_push(HttpPostOutcome{
			failure: err
		})
		return
	}
	outcome.try_push(HttpPostOutcome{
		response: response
	})
}

// request_target reads the tool, resource or prompt a 2026-07-28 message
// addresses, or an empty string when the method addresses none.
fn request_target(envelope MessageEnvelope) string {
	field := method_target_field(envelope.method)
	if field == '' {
		return ''
	}
	target := decode_optional_params[NamedTargetParams](envelope.params) or {
		NamedTargetParams{}
	}
	return target.target(field)
}

fn read_negotiated_version(body string) string {
	envelope := decode_envelope(body) or { return '' }
	result := json.decode_standard[InitializeResult](envelope.result) or { return '' }
	return result.protocol_version
}

fn (mut transport HttpTransport) receive() !string {
	if transport.pending.len == 0 {
		if !isnil(transport.awaiting) {
			return transport.awaiting.next(transport.awaiting_deadline)
		}
		return error('mcp.http: no pending messages are available')
	}
	message := transport.pending[0]
	transport.pending = if transport.pending.len == 1 {
		[]string{}
	} else {
		transport.pending[1..].clone()
	}
	return message
}

// take_listen_messages returns what the open listen streams received, with
// the id of the listen request of each message, and forgets the streams that
// ended.
fn (mut transport HttpTransport) take_listen_messages() ([]string, []string) {
	mut messages := []string{}
	mut request_ids := []string{}
	mut open := []&HttpListenStream{cap: transport.listen_streams.len}
	for mut stream in transport.listen_streams {
		taken, ended := stream.take()
		for message in taken {
			messages << message
			request_ids << stream.request_id
		}
		if !ended {
			open << stream
		}
	}
	transport.listen_streams = open
	return messages, request_ids
}

fn (mut transport HttpTransport) close() {
	for mut stream in transport.listen_streams {
		stream.stop()
	}
	transport.listen_streams.clear()
	transport.awaiting = unsafe { nil }
	if transport.session_id == '' {
		return
	}
	mut header := transport.header
	header.set_custom(mcp_session_id_header, transport.session_id) or { return }
	http.fetch(
		method: .delete
		url:    transport.url
		header: header
	) or {}
	transport.session_id = ''
}

struct ProcessTransport {
mut:
	process     &os.Process
	framer      StdioFramer
	stderr_tail string
	sent_bytes  int
	// deadline is the time.sys_mono_now() value after which `receive` gives up
	// waiting for the current request; 0 means no deadline.
	deadline u64
}

fn new_process_transport(command string, args []string, max_frame_bytes int) !ProcessTransport {
	if command == '' {
		return error('mcp.connect_stdio: empty command')
	}
	mut process := os.new_process(command)
	process.set_args(args)
	process.set_redirect_stdio()
	process.run()
	return ProcessTransport{
		process: process
		framer:  new_stdio_framer(max_frame_bytes)
	}
}

fn (mut transport ProcessTransport) send(message string) ! {
	frame := encode_stdio_message(message)
	// A short request fits in an empty pipe. Count consecutive sends too,
	// since notifications can accumulate before the next response.
	if frame.len <= short_write_limit - transport.sent_bytes {
		transport.sent_bytes += frame.len
		transport.process.stdin_write(frame)
		return
	}
	transport.sent_bytes = short_write_limit
	// The server may be logging before it reads this frame. Use a separate
	// view that borrows the stdin handle. Only the transport closes pipes,
	// and the writer finishes before send returns.
	mut writer := &os.Process{
		...transport.process
	}
	done := chan bool{cap: 1}
	worker := spawn write_stdio_frame(mut writer, frame, done)
	for {
		wait := if transport.drain_stderr() { time.Duration(0) } else { process_poll_interval }
		select {
			_ := <-done {
				worker.wait()
				return
			}
			wait {
			}
		}
	}
}

fn write_stdio_frame(mut writer os.Process, frame string, done chan bool) {
	writer.stdin_write(frame)
	done <- true
}

// Read one available block per iteration so a busy stderr cannot starve
// stdout or delay a deadline check. Keep only the tail for exit diagnostics.
fn (mut transport ProcessTransport) drain_stderr() bool {
	chunk := transport.process.stderr_read()
	if chunk == '' {
		return false
	}
	if chunk.len >= stderr_tail_bytes {
		transport.stderr_tail = chunk[chunk.len - stderr_tail_bytes..]
	} else {
		drop := transport.stderr_tail.len + chunk.len - stderr_tail_bytes
		if drop > 0 {
			transport.stderr_tail = transport.stderr_tail[drop..] + chunk
		} else {
			transport.stderr_tail += chunk
		}
	}
	return true
}

fn (mut transport ProcessTransport) receive() !string {
	for {
		// Checked first, so that a server which keeps the pipe full of
		// notifications cannot hold the request past its deadline.
		if transport.deadline != 0 && time.sys_mono_now() >= transport.deadline {
			return TransportTimeoutError{}
		}
		read_stderr := transport.drain_stderr()
		message := transport.framer.next()!
		if message != '' {
			return message
		}
		chunk := transport.process.stdout_read()
		if chunk != '' {
			transport.framer.chunk = chunk.bytes()
			continue
		}
		if read_stderr {
			continue
		}
		if !transport.process.is_alive() {
			// A last write can land between the first read and the exit check.
			chunk_after_exit := transport.process.stdout_read()
			if chunk_after_exit != '' {
				transport.framer.chunk = chunk_after_exit.bytes()
				continue
			}
			if transport.drain_stderr() {
				continue
			}
			stderr_output := transport.stderr_tail.trim_space()
			if stderr_output.len != 0 {
				return error('mcp.stdio: process exited before a full MCP message was received: ${stderr_output}')
			}
			return error('mcp.stdio: process exited before a full MCP message was received')
		}
		time.sleep(process_poll_interval)
	}
	return error('mcp.stdio: receive loop exited unexpectedly')
}

// close shuts the server down as the stdio transport specifies: it closes the
// server's input, waits for it to exit, and only then sends SIGTERM, and
// SIGKILL as a last resort.
fn (mut transport ProcessTransport) close() {
	if transport.process.is_alive() {
		transport.process.stdin_close()
		if !transport.wait_for_exit(stdio_shutdown_grace) {
			transport.process.signal_term()
			if !transport.wait_for_exit(stdio_shutdown_grace) {
				transport.process.signal_kill()
			}
		}
		if !transport.process.is_alive() && transport.process.status in [.running, .stopped] {
			transport.process.wait()
		}
	}
	transport.process.close()
}

// wait_for_exit polls the server process for up to `grace` and reports
// whether it exited.
fn (mut transport ProcessTransport) wait_for_exit(grace time.Duration) bool {
	deadline := time.sys_mono_now() + u64(grace)
	for transport.process.is_alive() {
		if time.sys_mono_now() >= deadline {
			return false
		}
		if !transport.drain_stderr() {
			time.sleep(10 * time.millisecond)
		}
	}
	return true
}

fn parse_http_response_messages(response http.Response) ![]string {
	content_type := response.header.get(.content_type) or { '' }
	body := response.body.trim_space()
	if body.len == 0 {
		return []string{}
	}
	content_type_lower := content_type.to_lower()
	if content_type_lower.starts_with('application/json')
		|| (content_type == '' && is_json_payload(body)) {
		return split_json_payloads(body)
	}
	if content_type_lower.starts_with('text/event-stream') {
		return parse_sse_messages(body)
	}
	return error('mcp.http: unsupported content type `${content_type}`')
}

fn split_json_payloads(body string) ![]string {
	trimmed := body.trim_space()
	if trimmed.len == 0 {
		return []string{}
	}
	if trimmed[0] != `[` {
		return [trimmed]
	}
	envelopes := json.decode_standard[[]MessageEnvelope](trimmed) or { return err }
	mut messages := []string{cap: envelopes.len}
	for envelope in envelopes {
		messages << envelope.encode()
	}
	return messages
}

fn parse_sse_messages(body string) ![]string {
	mut parser := SseParser{}
	mut messages := []string{}
	parser.feed(body, mut messages)!
	parser.finish(mut messages)!
	return messages
}

fn append_sse_payload(mut messages []string, payload string) ! {
	trimmed := payload.trim_space()
	if !is_json_payload(trimmed) {
		return
	}
	payloads := split_json_payloads(trimmed)!
	for item in payloads {
		messages << item
	}
}

fn is_json_payload(payload string) bool {
	trimmed := payload.trim_space()
	if trimmed.len == 0 {
		return false
	}
	return trimmed[0] == `{` || trimmed[0] == `[`
}

// encode_stdio_message produces a newline-delimited stdio frame per MCP spec.
// The MCP spec mandates that messages are delimited by newlines and MUST NOT
// contain embedded newlines. Compact JSON encoding satisfies the latter; we
// strip stray CR/LF defensively to keep the on-wire contract.
fn encode_stdio_message(message string) string {
	return message.replace('\r', '').replace('\n', '') + '\n'
}

struct StdioFramer {
	max_frame_bytes int
mut:
	chunk       []u8
	offset      int
	pending     []u8
	frame_bytes int
	discarding  bool
}

fn new_stdio_framer(max_frame_bytes int) StdioFramer {
	return StdioFramer{
		max_frame_bytes: if max_frame_bytes > 0 {
			max_frame_bytes
		} else {
			default_max_stdio_frame_bytes
		}
	}
}

// next scans the current chunk once. An empty result means the caller can
// supply another chunk; after an oversized frame, skip through its delimiter.
fn (mut f StdioFramer) next() !string {
	for f.offset < f.chunk.len {
		mut start := f.offset
		for f.offset < f.chunk.len && f.chunk[f.offset] != `\n` {
			f.offset++
		}
		end := f.offset
		complete := end < f.chunk.len
		if complete {
			f.offset++
		}
		if f.discarding {
			f.discarding = !complete
			continue
		}
		if end - start > f.max_frame_bytes - f.frame_bytes {
			f.pending.clear()
			f.frame_bytes = 0
			f.discarding = !complete
			return ResponseError{
				code:    invalid_request.code
				message: 'mcp.stdio: frame exceeds ${f.max_frame_bytes} bytes'
			}
		}
		f.frame_bytes += end - start
		if f.pending.len == 0 {
			for start < end && is_stdio_space(f.chunk[start]) {
				start++
			}
		}
		if start < end {
			f.pending << f.chunk[start..end]
		}
		if complete {
			message := f.take_pending()
			if message != '' {
				return message
			}
		}
	}
	f.chunk = []
	f.offset = 0
	return ''
}

// take_pending returns the frame collected so far without its trailing stdio
// whitespace, and resets the frame state. An all-whitespace frame is dropped:
// it is not a message.
fn (mut f StdioFramer) take_pending() string {
	f.frame_bytes = 0
	mut trimmed_end := f.pending.len
	for trimmed_end > 0 && is_stdio_space(f.pending[trimmed_end - 1]) {
		trimmed_end--
	}
	if trimmed_end == 0 {
		f.pending.clear()
		return ''
	}
	f.pending.trim(trimmed_end)
	message := f.pending.bytestr()
	f.pending.clear()
	return message
}

// flush returns the frame still pending when the stream ends without its
// newline delimiter, and resets the frame state. A client may write its last
// message and close the pipe, so the read loop calls this once at EOF.
fn (mut f StdioFramer) flush() string {
	if f.discarding {
		return ''
	}
	return f.take_pending()
}

fn is_stdio_space(b u8) bool {
	return b == ` ` || (b >= `\t` && b <= `\r`)
}

fn encode_id[I](id I) string {
	return $if I is int {
		id.str()
	} $else {
		json.encode(id)
	}
}

fn encode_value[T](value T) string {
	return $if T is Empty {
		value.str()
	} $else $if T is EmptyObject {
		value.str()
	} $else $if T is Null {
		value.str()
	} $else {
		json.encode(value)
	}
}

fn decode_value[T](value string) !T {
	$if T is Empty {
		if value == '' || value == null.str() {
			return Empty{}
		}
		return error('mcp: expected an empty payload, got `${value}`')
	} $else $if T is EmptyObject {
		if value == '{}' {
			return EmptyObject{}
		}
		return error('mcp: expected an empty object payload, got `${value}`')
	} $else $if T is Null {
		if value == null.str() {
			return null
		}
		return error('mcp: expected null, got `${value}`')
	} $else $if T is string {
		if value.len >= 2 && value[0] == `"` && value[value.len - 1] == `"` {
			return json.decode_standard[string](value) or { return err }
		}
		return error('mcp: could not decode `${value}` into string')
	} $else $if T is bool {
		if value == 'true' {
			return true
		}
		if value == 'false' {
			return false
		}
		return error('mcp: could not decode `${value}` into bool')
	} $else {
		return json.decode_standard[T](value) or { return err }
	}
}

fn normalize_client_info(client_info Implementation) Implementation {
	return if client_info.name == '' {
		Implementation{
			name:    default_client_name
			version: if client_info.version == '' {
				default_client_version
			} else {
				client_info.version
			}
		}
	} else if client_info.version == '' {
		Implementation{
			name:    client_info.name
			version: default_client_version
		}
	} else {
		client_info
	}
}

// handler_capabilities returns the declared capabilities of `config` plus
// `roots`, `sampling` and `elicitation` for each MRTR handler it sets, unless
// the caller already declared that capability, and the Tasks extension for
// `enable_tasks`. A 2026-07-28 server only asks for input the client declared,
// so a handler without its capability would never run.
fn handler_capabilities(config ClientConfig) string {
	declared := with_tasks_extension(normalize_capabilities(config.capabilities), config.enable_tasks)
	mut missing := []string{cap: 3}
	if _ := config.roots_handler {
		missing << 'roots'
	}
	if _ := config.sampling_handler {
		missing << 'sampling'
	}
	if _ := config.elicitation_handler {
		missing << 'elicitation'
	}
	if missing.len == 0 {
		return declared
	}
	// Capabilities that are not a JSON object are sent as given.
	existing := json.decode_standard[map[string]json.Any](declared) or { return declared }
	mut extra := []string{cap: missing.len}
	for name in missing {
		if name !in existing {
			extra << '"${name}":{}'
		}
	}
	if extra.len == 0 {
		return declared
	}
	return merge_params(declared, extra.join(','))
}

// with_tasks_extension adds the Tasks extension to `capabilities` when
// `enabled`, unless they already declare it. Capabilities that are not a JSON
// object are returned as given.
fn with_tasks_extension(capabilities string, enabled bool) string {
	if !enabled {
		return capabilities
	}
	mut existing := json.decode_standard[map[string]json.Any](capabilities) or {
		return capabilities
	}
	extensions := existing['extensions'] or {
		return merge_params(capabilities, '"extensions":{"${tasks_extension}":{}}')
	}
	if extensions !is map[string]json.Any {
		return capabilities
	}
	mut declared := extensions.as_map().clone()
	if tasks_extension in declared {
		return capabilities
	}
	declared[tasks_extension] = json.Any(map[string]json.Any{})
	existing['extensions'] = json.Any(declared)
	return json.encode(existing)
}

fn normalize_capabilities(capabilities string) string {
	trimmed := capabilities.trim_space()
	return if trimmed.len == 0 { '{}' } else { trimmed }
}

fn normalize_protocol_version(version string) string {
	trimmed := version.trim_space()
	return if trimmed.len == 0 { protocol_version } else { trimmed }
}
