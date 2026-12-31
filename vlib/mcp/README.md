# `mcp`

Native [Model Context Protocol][spec] implementation for V — both client and
server, covering two revisions of the spec:

- **2025-11-25** — the stateful revision, and still the default: the
  `initialize` handshake plus `MCP-Session-Id` sessions.
- **2026-07-28** — the sessionless revision: no handshake, no session id, and
  every request declares its own revision, client info and capabilities.

Both are supported at once. A server speaks 2025-11-25 by default and switches
per request based on the version the client declares; a client picks the mode
explicitly. The wire shapes never mix: a request answered under 2025-11-25
carries no 2026-only fields, and vice versa.

[spec-2025]: https://modelcontextprotocol.io/specification/2025-11-25
[spec-2026]: https://modelcontextprotocol.io/specification/2026-07-28
[spec]: https://modelcontextprotocol.io/specification/2026-07-28

## Capabilities

| Feature                                                          | Status             |
| ---------------------------------------------------------------- | :----------------: |
| JSON-RPC 2.0 base protocol                                       | ✅                 |
| stdio transport (newline-delimited)                              | ✅                 |
| Streamable HTTP transport (POST + GET, SSE, sessions)            | ✅                 |
| `Origin` header validation (DNS rebinding protection)            | ✅                 |
| `MCP-Session-Id` and `MCP-Protocol-Version` headers              | ✅ 2025-11-25      |
| `Last-Event-ID` resumption                                       | ✅ 2025-11-25      |
| Tools (with `annotations`)                                       | ✅                 |
| Resources, resource templates                                    | ✅                 |
| `resources/subscribe` / `unsubscribe` / `resources/updated`      | ✅ 2025-11-25      |
| Prompts                                                          | ✅                 |
| `completion/complete`                                            | ✅                 |
| `notifications/message` per request (`ctx.log`)                  | ✅                 |
| `logging/setLevel`                                               | ✅ 2025-11-25      |
| `notifications/progress` + cooperative cancellation              | ✅                 |
| Client request timeouts (`RequestTimeoutError`)                  | ✅                 |
| `*/list_changed` notifications (auto on `add_*`)                 | ✅                 |
| Server-initiated `roots/list`, `sampling/createMessage`, `elicitation/create` | ✅ 2025-11-25 |
| `Icon`, `BaseMetadata` (title), `Annotations`                    | ✅                 |
| `Tool.execution.taskSupport` advertisement                       | ✅ 2025-11-25      |
| Content helpers (`text`, `image`, `audio`, embedded, link)       | ✅                 |
| `server/discover`                                                | ✅ 2026-07-28      |
| Stateless operation (no handshake, per-request `_meta`)          | ✅ 2026-07-28      |
| `subscriptions/listen`                                           | ✅ 2026-07-28      |
| Skills extension (`skills/list`, `skills/get`, `resources/directory/read`) | ✅ 2026-07-28 |
| Multi Round-Trip Requests (MRTR, `resultType: input_required`)   | ✅ 2026-07-28      |
| `resultType` on every result                                     | ✅ 2026-07-28      |
| CacheableResult `ttlMs` / `cacheScope`                           | ✅ 2026-07-28      |
| `Mcp-Method` / `Mcp-Name` request headers                        | ✅ 2026-07-28      |
| Streamed SSE responses, open `subscriptions/listen` over HTTP    | ✅ 2026-07-28      |
| MCP Apps extension (`ui://` views, `_meta.ui` metadata)          | ✅ (extension)     |
| Tasks extension (`tasks/get`, `tasks/update`, `tasks/cancel`)   | ✅ 2026-07-28      |
| OAuth Authorization                                              | ⏳ deferred (`SHOULD`)     |
| `x-mcp-header` tool parameters mirrored as `Mcp-Param-*` headers | ✅ 2026-07-28      |

A comprehensive demo server lives at
[`examples/mcp/server.v`](../../examples/mcp/server.v).

## Quick start — client

```v
import mcp

fn main() {
	mut client := mcp.connect('http://localhost:8000/mcp')!
	init := client.initialize()!
	println(init.server_info.name)
	client.close()
}
```

## Quick start — server

```v
import mcp

fn main() {
	mut server := mcp.new_server(
		name:           'my-v-mcp-server'
		version:        '1.0.0'
		enable_logging: true
	)
	server.add_tool(mcp.Tool{
		name:        'say_hello'
		description: 'Greets the caller'
		annotations: mcp.ToolAnnotations{
			read_only_hint: true
		}
	}, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.tool_text_result('Hello, user!')
	})!
	server.serve_stdio()!
}
```

`add_tool` rejects a name outside `A-Z a-z 0-9 _ - .` (or longer than 128
bytes), an `input_schema` that is not a JSON object with `"type":"object"` or
holds an invalid [`x-mcp-header`](#tool-parameters-in-headers) annotation,
and an `output_schema` that is not a JSON object. The server answers `-32602`
when `tools/call` arguments are not an object, when `prompts/get` arguments
are not an object of strings or lack a `required` one, and when
`completion/complete` has no `argument` or names an unknown prompt.

The stdio server and process client each accept frames up to 16 MiB by
default. Set `ServerConfig.max_stdio_frame_bytes` or
`ClientConfig.max_stdio_frame_bytes` to override the corresponding inbound
limit. The limit counts bytes before LF, including any CR in a CRLF delimiter.
The server returns JSON-RPC error `-32600` with `id: null` for an oversized
frame and resumes reading at the next line. The client reports the error to
its caller.

## Mounting on an existing HTTP server

`serve_http` owns its listener, so it takes the whole port. When an existing
server already owns the port, dispatch MCP requests to the server in-process
instead of starting a second listener:

- `server.handle_http_request(req)` returns the `http.Response` for one
  request, always with its whole `body` and never with `stream` set, so a host
  route can copy it. A 2026-07-28 SSE answer is then sent once its request
  ends, closing it cannot cancel the request, and a `subscriptions/listen` is
  a finite stream that ends with its result.
- `server.http_handler()` returns an `http.Handler` for hosts that take one,
  e.g. another `http.Server`. It streams 2026-07-28 SSE answers through
  `http.Response.stream`, as `serve_http` does.

Both apply the same routing rule as `serve_http`: the request URL must match
`ServerConfig.http_path` (default `/mcp`). The host server owns the listener
and its shutdown. `server.close()` ends the open `subscriptions/listen` streams
and stops a listener started by `serve_http`, never the host's listener.

```v
import mcp
import net.http

struct App {
mut:
	mcp http.Handler
}

fn (mut app App) handle(req http.Request) http.Response {
	if req.url.all_before('?') == '/mcp' {
		return app.mcp.handle(req)
	}
	mut response := http.Response{}
	response.set_status(.not_found)
	return response
}

fn main() {
	mut server := mcp.new_server(name: 'mounted', version: '1.0.0')
	mut app := App{
		mcp: server.http_handler()
	}
	mut host := &http.Server{
		addr:    '127.0.0.1:8080'
		handler: app
	}
	host.listen_and_serve()
}
```

A `veb` route can call `handle_http_request` and copy the response:

```v
import mcp
import veb

pub struct Context {
	veb.Context
}

pub struct App {
mut:
	mcp &mcp.Server = unsafe { nil }
}

@['/mcp'; delete; get; post]
pub fn (mut app App) mcp_endpoint(mut ctx Context) veb.Result {
	resp := app.mcp.handle_http_request(ctx.req)
	ctx.res.set_status(resp.status())
	for key in resp.header.keys() {
		for value in resp.header.custom_values(key) {
			ctx.res.header.add_custom(key, value) or {}
		}
	}
	return ctx.send_response_to_client(resp.header.get(.content_type) or { '' }, resp.body)
}

fn main() {
	mut server := mcp.new_server(name: 'veb-mounted', version: '1.0.0')
	mut app := &App{
		mcp: &server
	}
	veb.run[App, Context](mut app, 8080)
}
```

### Exposing veb routes as tools

A veb route handler marked with `@[McpTool(...)]` can be registered as a
tool on the server instead of hand-writing a `Tool` and handler:

```v ignore
@['/users/:id'; get; veb.McpTool('Fetch a user by id', name: 'get_user')]
pub fn (mut app App) user(mut ctx Context, id string) veb.Result {
	return ctx.json(User{id: id})
}

mut server := mcp.new_server(name: 'shop', version: '1.0.0')
veb.register_mcp_tools[App, Context](mut server, app)!
```

The tool name defaults to the handler name, the description to the
positional value, and the input schema to one required property per
non-context handler parameter. Pass JSON integers for `int`, booleans for
`bool`, and strings for string properties. Missing or mistyped arguments
produce `isError` before the handler runs. An empty string is a valid string.
The handler is invoked directly with a
zero-value context and the `tools/call` arguments bound by parameter name,
so veb middleware does not run; a handler response with status >= 400 is
reported as `isError`. Only handlers returning `veb.Result` or
`!veb.Result` are registered.

Pass `headers: 'param:Header, ...'` to annotate parameters with
`x-mcp-header` (SEP-2243), so the MCP runtime mirrors the argument into
the `Mcp-Param-{Header}` header.

Set `task_support: 'optional'` (or `'required'`) on `@[McpTool(...)]` to
advertise MCP Tasks support (SEP-2663); a handler can then return
`mcp.RunAsTask{}` (usually via `ctx.run_as_task()`) to run as a task.
Handler parameters whose V type is optional (`?T`) are advertised as
optional in the input schema and get a zero value when omitted.

### Exposing viltrum controller methods as tools

A viltrum controller method whose first parameter is `mut ctx viltrum.Ctx`
can be marked with `@[McpTool(...)]` and registered the same way:

```v ignore
@[McpTool('Fetch a user by id', name: 'get_user')]
pub fn (mut ctrl Controller) user(mut ctx viltrum.Ctx, id string) {
	ctx.json(User{id: id})
}

viltrum.register_mcp_tools[Controller, viltrum.Ctx](mut server, ctrl)!
```

The method is invoked directly (middleware does not run); a response with
status >= 400 is reported as `isError`. The same `headers`, `task_support`
and optional-parameter rules as for veb apply.

### Exposing jsonrpc methods as tools

Every method registered on a `jsonrpc.Router` can be exposed at once:

```v ignore
mut router := jsonrpc.new_router()
router.register_method('add', add_handler)
jsonrpc.register_mcp_tools(mut server, router, '')!
```

The original handler runs with a synthetic request whose `params` are the
tool arguments; its response is captured into the tool result. Pass a
non-empty `task_support` (`'optional'`/`'required'`) to advertise task
support. Input schema defaults to a generic object; register tools manually
with `mcp.Server.add_tool` when a precise schema is needed.

### Exposing a grpc procedure as a tool

Because gRPC messages are protobuf-encoded, a single procedure is exposed
with base64-encoded request/reply messages:

```v ignore
grpc.register_mcp_tool(mut server, mut svc, '/svc/Method', 'method', 'description', '', '')!
```

The tool takes an `input` string (base64-encoded request message) and
returns the base64-encoded reply. Callers needing typed JSON can register
tools manually with `mcp.Server.add_tool` and their own converters.

## Cancellation, progress and logs

Tool/resource/prompt handlers receive a `Context`. When the client supplies a
`_meta.progressToken`, the handler can call `ctx.notify_progress(progress, total, message)`.
Progress must increase within each request. A client can reuse a token after the request
finishes and start progress from a lower value.
For long-running work, poll `ctx.is_cancelled()` regularly — when the client
sends `notifications/cancelled`, the flag flips to `true` until the request
completes. On stdio the cancellation is applied as soon as it is read, even
while the handler runs; after it, nothing more is written for that request, not
even its response.

`ctx.log(level, logger, data_json)` logs for the request being served, when
`ServerConfig.enable_logging` is set. A 2026-07-28 request gets the log only
when its `_meta` set `io.modelcontextprotocol/logLevel` and `level` reaches it;
a 2025-11-25 session gets every level until `logging/setLevel` raises it.
`server.notify_log` is a 2025-11-25 broadcast to every session and never
reaches a 2026-07-28 request, whose logs are request-scoped.

## Server-initiated requests

```v oksyntax
import mcp
import time

mut server := mcp.new_server(name: 'demo', version: '0')
session_id := 'session'
roots := server.list_roots(session_id, 5 * time.second)!
sampled := server.sample(session_id, mcp.CreateMessageParams{}, 30 * time.second)!
elicited := server.elicit(session_id, mcp.ElicitParams{}, 60 * time.second)!
```

`CreateMessageParams.temperature` changed from `f64` to `?f64`. Set `temperature: 0` to
send zero or leave it unset to use the client's default. When reading this field, use
`params.temperature or { 0.0 }` to retain the previous numeric default for an unset value.

Form elicitation always includes `requestedSchema`, with empty `properties` for a
confirmation without fields. URL elicitation omits the schema.

These block until the client returns the matching JSON-RPC response (or until
the timeout fires). They are a 2025-11-25 facility; under 2026-07-28 a server
cannot originate requests at all and uses MRTR instead — see below. Called while
serving a 2026-07-28 request, they fail at once and send nothing.

On stdio, the request is written as soon as it is sent, and the answer is read
by a loop that goes on reading while handlers run, so a tool, resource or prompt
handler may call these and wait for the answer. The client's next requests are
handled in order once that handler returns. To react to the client,
`ServerConfig.notification_handler` sees every notification it sends; a server
that wants the client's roots asks once the handshake is done and again when
they change, from another thread so that the client's next requests are not held
up:

```v oksyntax
import mcp
import time

mut server := mcp.new_server(
	name:                 'demo'
	version:              '0'
	notification_handler: fn (ctx mcp.Context, method string, _ string) {
		if method in ['notifications/initialized', 'notifications/roots/list_changed'] {
			// asked from another thread, so that the client's next requests
			// are not held up while it waits
			spawn fn (ctx mcp.Context) {
				roots := ctx.list_roots(5 * time.second) or { return }
				eprintln(roots.roots.map(it.uri))
			}(ctx)
		}
	}
)
```

## Content blocks

Tool, prompt and resource handlers return arrays of MCP content blocks. The
module ships ready-made helpers — pass the result through `tool_text_result`
or compose them by hand:

```v oksyntax
import mcp

text := mcp.text_content('done')
img := mcp.image_content('AAA=', 'image/png')
audio := mcp.audio_content('BBB=', 'audio/wav')
embedded_text := mcp.embedded_text_resource('res://config', 'application/json', '{}')
embedded_blob := mcp.embedded_blob_resource('res://blob', 'image/png', 'AAA=')
resource_link := mcp.resource_link_content(mcp.Resource{
	uri:  'res://docs'
	name: 'docs'
})
```

Each helper returns a JSON string conforming to the spec's `ContentBlock`
union (`type: "text" | "image" | "audio" | "resource" | "resource_link"`).

## Skills extension

The [MCP Skills extension][skills-ext] publishes agent skills - directories of
files with a `SKILL.md` entry - alongside tools and resources, so a host can get
the instructions for using a server from the server itself.

[skills-ext]: https://skills.extensions.modelcontextprotocol.io/

Turn it on with `enable_skills`, and add directory reads with
`enable_directory_read`:

```v oksyntax
import mcp

mut server := mcp.new_server(
	name:                  'skills-demo'
	version:               '0.1.0'
	enable_skills:         true
	enable_directory_read: true
)
```

`add_skill_dir` serves one skill directory. It reads the `SKILL.md` YAML
frontmatter, digests every file with SHA-256 and serves each as a
`skill://<prefix>/<name>/<relative-path>` resource; the per-skill limits (512
files, 16 MiB) are enforced:

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'skills-demo', version: '0.1.0', enable_skills: true)
server.add_skill_dir('', 'vlib/v/skills/v-lang')!
```

`add_skill` registers an entry you built yourself, with a handler that serves its
files:

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'skills-demo', version: '0.1.0', enable_skills: true)
server.add_skill(mcp.Skill{
	uri:         'skill://demo/SKILL.md'
	frontmatter: '{"name":"demo","description":"A demo skill"}'
	resources:   '"dynamic"'
}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
	return mcp.ReadResourceResult{
		contents: [
			mcp.ResourceContents{
				uri:       uri
				mime_type: 'text/markdown'
				text:      '# Demo'
			},
		]
	}
})!
```

On the client, `list_skills`, `get_skill(uri)` and `read_resource_directory(uri)`
call the extension methods, and `extension(name)` reports what a server declared:

```v oksyntax
import mcp

fn read_skills(mut client mcp.Client) ! {
	if declared := client.extension(mcp.skills_extension) {
		println(declared)
		skills := client.list_skills()!
		println(skills.skills.len)
	}
}
```

## MCP Apps extension

Enable MCP Apps with `enable_ui: true` to advertise HTML views for tools.
A host reads `_meta.ui.resourceUri` on the tool and fetches the corresponding
`ui://` resource. The resource has MIME type `text/html;profile=mcp-app`.

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'apps-demo', version: '0.1.0', enable_ui: true)
meta := mcp.UiResourceMeta{
	prefers_border: true
}
server.add_ui_resource(mcp.Resource{
	uri:  'ui://apps-demo/weather'
	name: 'Weather dashboard'
}, meta, fn [meta] (_ mcp.Context, uri string) !mcp.ReadResourceResult {
	return mcp.ui_html_result(uri, '<!DOCTYPE html><html></html>', meta)
})!
mut tool := mcp.Tool{
	name: 'get_weather'
}
tool.attach_ui_meta(mcp.new_ui_tool_meta('ui://apps-demo/weather'))
server.add_tool(tool, fn (_ mcp.Context, _ string) !mcp.ToolResult {
	return mcp.tool_text_result('sunny')
})!
```

Pass the same `UiResourceMeta` to `add_ui_resource` and `ui_html_result` so
the host can read the view's CSP and permissions in both `resources/list`
and `resources/read`. Use `ctx.ui_capability()` to check the MIME types a
host supports. The `ui_method_*` constants and `UiInitializeParams`,
`UiInitializeResult`, and `UiHostContext` describe messages between the host
and the view. See the [MCP Apps specification](https://github.com/modelcontextprotocol/ext-apps).

## Resource templates with handlers

`add_resource_template` advertises a template in `resources/templates/list`.
When the resource does not exist up front - a file created after startup - pair
the template with a handler and the server serves matching URIs too:

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'files', version: '0.1.0')
server.add_resource_template_handler(mcp.ResourceTemplate{
	uri_template: 'file://{+path}'
	name:         'files'
}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
	return mcp.ReadResourceResult{
		contents: [
			mcp.ResourceContents{
				uri:       uri
				mime_type: 'text/plain'
				text:      'contents of ${uri}'
			},
		]
	}
})!
```

A `{name}` expression matches one non-empty path segment; `{+name}` matches the
rest of the URI, slashes included. An enumerated resource always wins over a
template.

## 2026-07-28 stateless mode

Under 2026-07-28 there is no session and no handshake. Every request carries
its own protocol state in `params._meta`. The first two are **required** by
the schema — a request missing either, or carrying a key of the wrong type or
an unknown `logLevel`, is rejected as malformed (`-32602`, HTTP 400):

- `io.modelcontextprotocol/protocolVersion` — the revision, required
- `io.modelcontextprotocol/clientCapabilities` — what the client can do, required
- `io.modelcontextprotocol/clientInfo` — who is calling
- `io.modelcontextprotocol/logLevel` — opts the request into log notifications

Every 2026-07-28 result also identifies its server in
`_meta["io.modelcontextprotocol/serverInfo"]`. With the handshake gone, that
`_meta` is the only place a client can learn who answered — which is why
`server/discover` needs no separate identity field.

### Server

`ServerConfig.supported_versions` lists the revisions a server speaks (default:
both). The preferred `protocol_version` must be in that list. A request that
names a supported revision in `_meta` is dispatched sessionlessly, and the
revision it named decides its wire shape — so one server can serve both kinds
of client at once.

```v oksyntax
import mcp

mut server := mcp.new_server(
	name:               'dual-stack'
	version:            '1.0.0'
	supported_versions: ['2025-11-25', '2026-07-28']
	cache_ttl_ms:       300_000
	cache_scope:        'private'
)
```

`cache_ttl_ms` must not be negative and `cache_scope` must be `public` or
`private`: `new_server` panics otherwise.

`initialize` only negotiates revisions older than 2026-07-28: the one the client
asked for when the server supports it, its latest legacy one otherwise. Without
any legacy revision in `supported_versions`, the server is modern-only: no
handshake and no session. Over HTTP, GET and DELETE answer 405 and every POST
goes through the 2026-07-28 header checks; over stdio, a request without the
`_meta` protocol version is invalid params (-32602). Both errors name the
supported versions.

`server/discover` tells a client what the server speaks, and is callable before
anything else:

```json
{"supportedVersions":["2025-11-25","2026-07-28"],"capabilities":{...}}
```

Over HTTP, a 2026-07-28 POST must also carry `MCP-Protocol-Version` (equal to
the `_meta` value) plus `Mcp-Method`, and `Mcp-Name` for the methods that
address a named tool, resource, prompt or task. A name that is not plain ASCII, has
leading or trailing whitespace, or looks like the sentinel travels as
`=?base64?...?=`: the client encodes it and the server decodes it before the
comparison. A mismatch, a raw value holding a character a header cannot carry, a
sentinel that is not canonical Base64, or an `Mcp-Method` or `Mcp-Name` sent on
more than one field line is a `HeaderMismatchError` (-32020); an unknown
revision is an `UnsupportedProtocolVersionError` (-32022) whose `data` names the
versions the server does speak. Both answer HTTP 400. A method the server does
not implement answers HTTP 404 with -32601, and a
`MissingRequiredClientCapabilityError` (-32021) answers HTTP 400. Errors echo
the request id whenever it could be read. No `MCP-Session-Id` is ever issued or
expected.

### Client

`mcp.connect_2026` builds a client that skips the handshake entirely. Every
request it sends carries the `_meta` block and, over HTTP, the matching
headers:

```v oksyntax
import mcp

mut client := mcp.connect_2026('http://localhost:8000/mcp', mcp.ClientConfig{
	elicitation_handler: fn (_ string) string {
		return '{"action":"accept","content":{"ok":true}}'
	}
})!
tools := client.request[mcp.ListToolsResult, mcp.ListToolsResult]('tools/list', mcp.empty)
client.close()
```

Setting `roots_handler`, `sampling_handler` or `elicitation_handler` declares
the matching capability as `{}` in the `_meta` clientCapabilities, unless
`capabilities` already names it. A server only asks for input the client
declared, so put sub-capabilities there, e.g.
`capabilities: '{"elicitation":{"form":{},"url":{}}}'` for URL elicitation.

If the server rejects the revision with -32022, the client reads
`data.supported`, switches to the first revision of
`ClientConfig.supported_versions` it lists and retries once with a new request
id; a 2025-11-25 fallback runs the handshake first, on HTTP with the session id
and `MCP-Protocol-Version` header that revision needs. With no revision in
common, the call fails. On such a client, `initialize` probes with
`server/discover`: any other error than the modern `-32020` to `-32099` range,
no answer within the timeout, or an HTTP error status other than 401 and 403
marks a legacy server, and the client falls back to the handshake with the
first legacy revision it supports. Without one in `supported_versions`, the call
returns the error of the probe.
An HTTP error whose JSON-RPC error has a null or made-up id, as the 2025 SDK
servers send before initialize, counts as the error of the request it answers.

`ClientConfig.request_timeout` (60 s by default) bounds the wait for every
response over stdio and HTTP, from the request to its response, even while the
server streams notifications; `RequestOptions.timeout` overrides it for one
call, e.g. `client.request_message('tools/call', params, timeout: 5 * time.minute)`.
An expired request returns `RequestTimeoutError`. Over HTTP the client drops
the response stream, which cancels a 2026-07-28 request; on stdio, and on a
2025-11-25 HTTP session, it also sends `notifications/cancelled`. `initialize`
is never cancelled.
An HTTP error status without a JSON-RPC body returns `HttpStatusError`, and so
does a 401 or 403 whatever its body, `listen` included: the error holds the
`WWW-Authenticate` challenge, and the JSON-RPC error of the body, if any, in
`rpc_error`. OAuth is not implemented, so pass credentials through
`ClientConfig.headers`.

If the server returns HTTP 404 for a request carrying `MCP-Session-Id`, the client
discards the expired session and returns the error without replaying the request.
The next request or explicit `initialize()` starts a fresh handshake.

The stdio client drains server logs from stderr during large writes, while
waiting for responses, and during shutdown. If the server exits before sending a
complete message, the error includes up to the last 4 KiB of stderr.
The response deadline does not interrupt a blocking write to a server that never
reads its input.

`client.close()` on a stdio client closes the server's input first and waits up
to 1 s for it to exit, then sends SIGTERM, and SIGKILL after another second.

### Tool parameters in headers

A tool can have parameters mirrored into `Mcp-Param-{Name}` headers, so that
a gateway can route on them without reading the body, by annotating them with
`x-mcp-header` in its `input_schema`:

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'sql', version: '1.0.0')
server.add_tool(mcp.Tool{
	name:         'execute_sql'
	input_schema: '{"type":"object","properties":{' +
		'"region":{"type":"string","x-mcp-header":"Region"},"query":{"type":"string"}}}'
}, fn (_ mcp.Context, arguments string) !mcp.ToolResult {
	return mcp.tool_text_result('ran ${arguments}')
})!
```

`add_tool` fails unless every annotation is a non-empty HTTP token, unique
regardless of case, on a `string`, `integer` or `boolean` property reached
from the root through `properties` keys only: not through `items`, `anyOf`
and the other compositions, `if`/`then`/`else`, `$ref` or `$defs`.

Over 2026-07-28 HTTP, the server checks each `tools/call` against those headers:
an argument that is set and not null needs its header, a header needs its
argument (absent or null `arguments` hold none), a header comes on one field
line only, and the header, decoded from `=?base64?...?=` when wrapped in it,
must equal the argument. Integers compare numerically when the header is a
JSON number (`42.0` matches `42`, `4_2` does not) and must stay within
±(2^53 - 1); booleans are `true` or `false`. Any failure is a
`HeaderMismatchError` (-32020) with HTTP 400, as is a raw value holding a
character a header cannot carry or a sentinel that is not canonical Base64.
Headers that no annotation names are ignored. Over stdio, and on 2025-11-25
sessions, annotations change nothing.

A 2026-07-28 HTTP client reads the annotations from `tools/list` results. It
drops from the result every tool with an invalid annotation, and reports it to
`ClientConfig.on_invalid_tool`, or as a warning on stderr when that is unset (a
hook that does nothing silences it). Each `tools/call` of a listed tool then
carries one `Mcp-Param-{Name}` header per annotated argument that is set and not
null: a string as is, an integer in decimal, a boolean as `true` or `false`,
wrapped in `=?base64?...?=` when the text is not plain ASCII, has leading or
trailing whitespace, or looks like the sentinel. An integer beyond ±(2^53 - 1)
fails the call before it is sent. A call rejected with `HeaderMismatchError`,
such as the call of a tool not listed yet, is retried once after `tools/list`
has been read up to that tool, with a new request id.

### Listening for notifications

`client.listen` opens a subscription and returns the subset the server agreed
to honor; the notifications themselves arrive in `client.take_notifications()`,
each tagged with `_meta["io.modelcontextprotocol/subscriptionId"]`.
Subscription metadata preserves the originating request ID's JSON type and value:
numeric `7` and string `"7"` identify different streams. Acknowledgment matching
keeps that distinction. `subscription_id_of` returns decoded string IDs and
numeric IDs as text for display.
The call returns when its matching acknowledgment arrives, without waiting for
the subscription to close; over HTTP it fails when none comes within 30 s. An
acknowledged HTTP stream is read on a thread of its own, over an HTTP/1.1
connection of its own that does not follow redirects, so later notifications
reach `take_notifications` while the caller goes on. `client.close()` closes
that connection within 250 ms, even when the server sends no keep-alive.
Notifications read while awaiting later responses remain available
through `take_notifications`. Every HTTP request, listen included, sends
`Accept: application/json, text/event-stream`.

```v oksyntax
import mcp

filter := client.listen(mcp.SubscriptionListenParams{
	notifications: mcp.SubscriptionFilter{
		tools_list_changed: true
		resource_uris:      ['res://config']
	}
})!
if filter.tools_list_changed {
	for notification in client.take_notifications() {
		if mcp.subscription_id_of(notification) or { '' } == '7' {
			println(notification.method)
		}
	}
}
```

**Transports.** Over HTTP, `subscriptions/listen` is answered with an SSE
stream that stays open: the `acknowledged` notification, then each change the
client opted into, as it happens. The subscription ends when the client closes
the stream, or with a `SubscriptionsListenResult` when `server.close()` runs.
Each open stream holds a worker thread of the HTTP server: `serve_http` starts
`ServerConfig.http_workers` (64 by default) and answers a listen with HTTP 503
once half of them hold one. A host that mounts `http_handler` sizes its own
`worker_num`. HTTP/2 cannot stream, and neither can `handle_http_request`, so
there a listen is a finite stream that ends with its result. On stdio the
subscription shares the single stdout channel, and the server terminates it
with `notifications/cancelled` when the transport closes.

## Multi Round-Trip Requests (MRTR)

2026-07-28 removes server-initiated requests. Instead of calling the client
mid-flight, a handler returns an intermediate result asking for input, and the
client retries the *original* request with the answers attached. Handlers use a
take-or-require pattern: try to read the answer, and if it is not there yet,
ask for it.

```v oksyntax
import mcp

server.add_tool(mcp.Tool{ name: 'delete_project' }, fn (ctx mcp.Context, _ string) !mcp.ToolResult {
	// First pass: no answer yet, so ask.
	if answer := ctx.take_elicit_result('name') {
		return mcp.tool_text_result('deleted ${answer.content}')
	}
	// `content` is the raw JSON the client returned.
	return ctx.require_elicit('name', mcp.ElicitParams{
		message:          'Which project should I delete?'
		requested_schema: mcp.ElicitSchema{
			properties: '{"name":{"type":"string"}}'
			required:   ['name']
		}
	})
})!
```

The first call answers with `resultType: "input_required"` and an
`inputRequests` map naming what it needs. The client fills in
`params.inputResponses` and resends, and the handler is invoked again from the
top — so the `take_*` branch now wins and the tool finishes with
`resultType: "complete"`.

The typed readers are `take_elicit_result`, `take_roots_result` and
`take_sampling_result`; the asking counterparts are `require_elicit`,
`require_roots` and `require_sampling`. `ctx.request_state` carries the opaque
`requestState` token the server sent, and a `require_*` helper echoes it back
on the next round.

The server checks every ask before sending it. An embedded request needing a
capability the client did not declare (`elicitation`, `elicitation.url` for a
URL-mode request, `sampling`, `sampling.tools` for a request with tools, or
`roots`) gets a `-32021` error whose `data.requiredCapabilities` lists the
missing ones. An ask with neither `inputRequests` nor `requestState`, one that
embeds another method, or one from a method other than `tools/call`,
`prompts/get` and `resources/read` is an internal error. A retry whose
`inputResponses` is not an object of elicitation, sampling or roots results is
invalid params (`-32602`), and a `take_*` helper reads an answer of another
kind as missing, so the handler asks again.

On the client, register `roots_handler`, `sampling_handler` and
`elicitation_handler` in `ClientConfig`; the client answers the embedded
requests and retries automatically (up to 8 rounds), each retry with a new
request id and the exact `requestState` echoed; a result with only
`requestState` is retried with just that state.
The client reads the top-level `resultType` regardless of JSON member order or
formatting; a result without that member is treated as complete. Any other
value than `complete` and `input_required` fails the call, except `task` on a
`tools/call` when the client declares the Tasks extension (see below). The reserved
`_meta` keys are merged into a `_meta` object the caller's params already have,
and replace a `_meta` that is not an object, such as `null`.

## Tasks extension

The Tasks extension (`io.modelcontextprotocol/tasks`, [SEP-2663][sep-2663]) lets
a server answer a 2026-07-28 `tools/call` with a task handle instead of a
result. The client then polls `tasks/get` until the task ends, answers its
input requests through `tasks/update`, and may `tasks/cancel` it. It replaces
the experimental tasks of 2025-11-25, which are not implemented: on a
2025-11-25 session, every tool answers at once.

### Tasks on the server

`ServerConfig.enable_tasks` advertises the extension in `server/discover` and
serves the three methods. A tool opts in with `execution.task_support` set to
`optional` or `required`, a server-side setting there: the 2026-07-28 `Tool`
has no `execution` member, so `tools/list` sends it to 2025-11-25 clients only.
Its handler decides per request: when `ctx.can_run_as_task()` holds, returning
`ctx.run_as_task()` answers the request with a CreateTaskResult and calls the
handler again in the background, with `ctx.task_id` set. A handler can still
answer at once, e.g. when the work is quick, and can gather input through MRTR
before it hands over to the task.

```v oksyntax
import mcp
import time

mut server := mcp.new_server(name: 'jobs', version: '1.0.0', enable_tasks: true)
server.add_tool(mcp.Tool{
	name:      'build'
	execution: mcp.ToolExecution{
		task_support: 'optional'
	}
}, fn (ctx mcp.Context, _ string) !mcp.ToolResult {
	if ctx.can_run_as_task() {
		return ctx.run_as_task()
	}
	// In the task, or at once for a client that cannot take one.
	for step in 0 .. 10 {
		if ctx.is_cancelled() {
			return error('cancelled')
		}
		ctx.set_task_message('step ${step} of 10')
		time.sleep(time.second)
	}
	return mcp.tool_text_result('built')
})!
```

`can_run_as_task` holds when the request declares the extension in its
`_meta` client capabilities, the tool supports tasks, and the handler is not
already running in a task. A request that does not declare it gets the result
at once, or, for a `required` tool, a -32021 error whose
`data.requiredCapabilities` names the extension. `run_as_task` elsewhere is an
internal error. `mcp.RunAsTask{}` can also be returned directly to set the
`statusMessage`, `ttlMs` or `pollIntervalMs` of one task.

Inside the task, what the handler returns settles it: a result completes it,
`isError` results included, and so does any plain error, as a tool error. A
`ResponseError` fails it with that JSON-RPC error. A `require_*` helper parks it
in `input_required`: `tasks/get` lists the outstanding `inputRequests`, and
once `tasks/update` has answered all of them, the task works again and the
handler is called again from the top, with every answer in the `take_*`
helpers, those of the MRTR rounds before the task included. `tasks/update`
carries no `requestState`, so the server keeps it: `ctx.request_state` is the
one of the MRTR retry that created the task, then the one the last request for
input of the task carried. Answers to keys that are not outstanding are
ignored, an update that answers none of them changes nothing, and an update
whose answer to an outstanding key is not the result its request calls for (an
`ElicitResult` for `elicitation/create`, a `CreateMessageResult` for
`sampling/createMessage`, a `ListRootsResult` for `roots/list`) is invalid
params (-32602) and changes nothing either, not even its valid answers. A
handler that asks again for a key already answered fails the task.
`ctx.set_task_message` sets the `statusMessage` of a working task; progress and
log notifications are not sent from a task.

`tasks/cancel` cancels a task that has not ended: `ctx.is_cancelled()` turns
true and what the handler returns afterwards is dropped. Cancelling an ended
task is acknowledged and changes nothing, and `Server.close` cancels them all.
A task stays available for `ServerConfig.task_ttl_ms` after its creation (one
hour by default, 0 for ever), and `task_poll_interval_ms` (500 by default) is
the `pollIntervalMs` it suggests. Tasks belong to no session, and their id is a
UUID drawn from `crypto.rand`, which no third party can guess or enumerate, and
never one that a stored task holds. The spec requires an authorization check on
each task request: when `ServerConfig.caller_identity` names the caller of each
HTTP request, from the credentials the host authenticated, a task is bound to
the caller that created it, and for any other caller it does not exist.
Handlers read that identity as `ctx.caller`. Without it, every caller is the
same anonymous one, and any client that knows the id of a task can reach it.

The three methods answer -32601 unless tasks are enabled and the request runs
on 2026-07-28, -32021 when the request does not declare the extension, and
-32602 for a `taskId` that is missing, not a string, unknown or expired. Over
HTTP, their `Mcp-Name` header must carry the `taskId`, and that check comes
first: a request without `Mcp-Name`, or whose `Mcp-Name` differs from its
`taskId` (a missing `taskId` included), answers -32020 with HTTP 400.
`tasks/result` and `tasks/list` no longer exist and answer -32601, whatever
their `Mcp-Name`.

A `subscriptions/listen` whose `notifications.taskIds` names tasks gets a
`notifications/tasks` with the whole task, as `tasks/get` shows it, each time
one of them changes. A stream never gets a state of a task older than one it
already got: a notification that a newer change of its task overtook is
dropped, so the last one shows the task as it is. The acknowledgement keeps the
ids of the tasks the server knows and the caller can reach, and a request that
does not declare the extension gets -32021.

### Tasks on the client

`ClientConfig.enable_tasks` declares the extension in every 2026-07-28 request.
`call_tool` then hides the task: it polls `tasks/get` at the interval the task
suggests, answers its input requests with `elicitation_handler`,
`sampling_handler` and `roots_handler`, each key once, and returns the result
the task completed with, or the JSON-RPC error it failed with. A malformed
task is an error too. A positive `RequestOptions.timeout` bounds the whole
call, the wait for the task included, and fails it with a `TaskTimeoutError`
that names the task. When the wait fails, `call_tool` cancels the task, whose
id the caller never saw.

```v oksyntax
import mcp

mut client := mcp.connect_2026('http://localhost:8000/mcp', mcp.ClientConfig{
	enable_tasks: true
})!
result := client.call_tool('build', '{}')!
println(result.content)
client.close()
```

To drive a task yourself, `request_message('tools/call', ...)` returns the
CreateTaskResult as is, which `response.task()` decodes (`mcp.decode_task`
tells why a malformed one is none). `get_task`, `update_task`, `cancel_task`
and `wait_task` (which `call_tool` uses) then work on its `task_id`. They fail
at once on a client that does not declare the extension, and the HTTP transport
sets `Mcp-Name` to the task id. The `timeout` of `wait_task` bounds the whole
wait, and leaves the task running when it expires. A task in answer to another
method than `tools/call` is an error.

[sep-2663]: https://modelcontextprotocol.io/seps/2663-tasks-extension

## FUSE mounts (Linux)

`mcp.fusefs` turns a `Vfs` into a real mount with libfuse3:

```v ignore
import mcp.fusefs
import mcp.vfs

mounted, _ := vfs.connect([vfs.ServerSpec{ uri: 'https://example.com/mcp' }], vfs.Config{})!
fusefs.mount(mounted, '/mnt/mcp')!
```

The mount is read-only, single threaded and runs in the foreground until
`fusermount3 -u /mnt/mcp`. It needs the FUSE 3 development files
(`libfuse3-dev` on Debian/Ubuntu); on other platforms the module still compiles,
but `mount` returns an error.

## Streamable HTTP details

2025-11-25 transport behaviour:

- POST: returns JSON by default. Returns SSE if the client sends
  `Accept: text/event-stream` only, or if the request carries a
  `progressToken` and SSE is accepted. The response is sent once the request
  ends. With `Accept: text/event-stream` only, it carries every notification
  queued for the session; for a `progressToken`, only the progress of that
  request, the rest waiting for the GET stream.
- GET: opens an SSE stream of queued notifications. Resume with `Last-Event-ID`.
- DELETE: terminates the session (`MCP-Session-Id` required).
- 403 on disallowed `Origin`, 400 on unsupported `MCP-Protocol-Version`,
  406 when `Accept` lists neither `application/json` nor `text/event-stream`.

2026-07-28 stateless requests additionally require `Mcp-Method` (and
`Mcp-Name` where it applies) on every POST, and never receive an
`MCP-Session-Id`. A `subscriptions/listen`, or a request whose `_meta` carries a
`progressToken` or a `logLevel`, is answered with SSE whenever `Accept` allows
it, as is any request whose `Accept` prefers SSE. Over HTTP/1.1, through
`serve_http` or `http_handler`, these responses are streamed: each notification
goes out as the handler sends it, ahead of the response. A request that ends
within a second without sending any is answered at once, with the HTTP status
its error calls for. Otherwise the stream starts, and the server writes an SSE
comment after each second of silence: closing the stream cancels the request
(`ctx.is_cancelled()` turns true) at the next write that fails, within about
two seconds. A request answered with JSON cannot see its client go away. SSE
responses carry `X-Accel-Buffering: no`.

## Tests

```
v test vlib/mcp
```

`spec_compliance_test.v` cross-checks wire shapes against the
[official 2025-11-25 schema][schema-2025] and [2026-07-28 schema][schema-2026].
Add a case there whenever a payload field changes.

[`examples/mcp/conformance_server.v`](../../examples/mcp/conformance_server.v)
serves the fixtures of the [official conformance suite][conformance], which
then runs against it:

```sh
v run examples/mcp/conformance_server.v 127.0.0.1:3000
npx @modelcontextprotocol/conformance server --url http://127.0.0.1:3000/mcp
```

Use `--suite all` to include the Tasks extension and `x-mcp-header` checks. With
`--spec-version 2025-11-25`, only `tools-call-with-logging` fails: a 2025-11-25
POST answer is not streamed, so the logs of the tool are queued for the GET
stream, which the client reads after the check has stopped waiting for them.

[conformance]: https://github.com/modelcontextprotocol/conformance

[schema-2025]: https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/schema/2025-11-25/schema.json
[schema-2026]: https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/schema/2026-07-28/schema.json
