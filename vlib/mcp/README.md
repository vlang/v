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
| `logging/setLevel` + `notifications/message`                     | ✅ 2025-11-25      |
| `notifications/progress` + cooperative cancellation              | ✅                 |
| `*/list_changed` notifications (auto on `add_*`)                 | ✅                 |
| Server-initiated `roots/list`, `sampling/createMessage`, `elicitation/create` | ✅ 2025-11-25 |
| `Icon`, `BaseMetadata` (title), `Annotations`                    | ✅                 |
| `Tool.execution.taskSupport` advertisement                       | ✅                 |
| Content helpers (`text`, `image`, `audio`, embedded, link)       | ✅                 |
| `server/discover`                                                | ✅ 2026-07-28      |
| Stateless operation (no handshake, per-request `_meta`)          | ✅ 2026-07-28      |
| `subscriptions/listen`                                           | ✅ 2026-07-28      |
| Skills extension (`skills/list`, `skills/get`, `resources/directory/read`) | ✅ 2026-07-28 |
| MCP Apps extension (`ui://` views, `_meta.ui` metadata)          | ✅ (extension)     |
| Multi Round-Trip Requests (MRTR, `resultType: input_required`)   | ✅ 2026-07-28      |
| `resultType` on every result                                     | ✅ 2026-07-28      |
| CacheableResult `ttlMs` / `cacheScope`                           | ✅ 2026-07-28      |
| `Mcp-Method` / `Mcp-Name` request headers                        | ✅ 2026-07-28      |
| Tasks extension (`tasks/get`, `tasks/update`, `tasks/cancel`)     | ✅ 2026-07-28      |
| OAuth Client Credentials extension (client side)                | ✅                 |
| Enterprise-Managed Authorization extension (ID-JAG, client side) | ✅                |
| OAuth Authorization (interactive flow)                          | ⏳ deferred (`SHOULD`)     |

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
  request. Use it from a host route that already holds the request.
- `server.http_handler()` returns an `http.Handler` for hosts that take one,
  e.g. another `http.Server`.

Both apply the same routing rule as `serve_http`: the request URL must match
`ServerConfig.http_path` (default `/mcp`). The host server owns the listener
and its shutdown. `server.close()` only stops a listener started by
`serve_http`, so it has no effect on a mounted server.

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

## Cancellation and progress

Tool/resource/prompt handlers receive a `Context`. When the client supplies a
`_meta.progressToken`, the handler can call `ctx.notify_progress(progress, total, message)`.
For long-running work, poll `ctx.is_cancelled()` regularly — when the client
sends `notifications/cancelled`, the flag flips to `true` until the request
completes.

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

These block until the client returns the matching JSON-RPC response (or until
the timeout fires). They are a 2025-11-25 facility; under 2026-07-28 a server
cannot originate requests at all and uses MRTR instead — see below.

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

## Authorization extensions

The [MCP authorization extensions][auth-ext] cover deployments that the
interactive OAuth flow does not fit. A client declares the ones it supports in
its capabilities, and the streamable HTTP transport attaches the resulting
bearer token to every request:

```v oksyntax
import mcp

mut client := mcp.connect_http('https://mcp.example.com/mcp', mcp.ClientConfig{
	capabilities: mcp.AuthExtensions{
		oauth_client_credentials: true
	}.capabilities()
	auth:         mcp.OAuthClientCredentials{
		token_endpoint: 'https://auth.example.com/token'
		client_id:      'my-client'
		client_secret:  'my-secret'
		resource:       'https://mcp.example.com/mcp'
		scope:          'mcp:read mcp:write'
	}
})!
```

`OAuthClientCredentials` implements the OAuth Client Credentials extension.
It authenticates with a client secret (in the request body by default, or with
`auth_method: mcp.client_secret_basic`) or with a signed JWT assertion when
`private_key_pem` is set, and caches its token until it expires.

`IdentityAssertionAuthorizationGrant` implements the Enterprise-Managed
Authorization extension: it exchanges the ID token (or refresh token) of an
enterprise single sign-on for an ID-JAG, then redeems the ID-JAG for an MCP
access token.

Both implement `mcp.AuthProvider`, so a type of your own can replace them. The
transport refreshes the token once when a request is answered with HTTP 401.
The discovery metadata the extensions rely on is available through
`mcp.fetch_authorization_server_metadata(issuer)`,
`mcp.fetch_protected_resource_metadata(resource)` and
`mcp.resource_metadata_url(www_authenticate_header)`.

[auth-ext]: https://modelcontextprotocol.io/extensions/auth/overview

## Tasks extension

The [MCP Tasks extension][tasks-ext] lets a server answer a request with a
task handle instead of the final result, so long-running work can be polled
and, when needed, cancelled. Turn it on with `enable_tasks`:

[tasks-ext]: https://github.com/modelcontextprotocol/ext-tasks

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'tasks-demo', version: '0.1.0', enable_tasks: true)
```

A tool starts a task with `create_task` and returns it through
`ToolResult.task`; the dispatcher answers with a `CreateTaskResult`
(`resultType: "task"`) for clients that declared the extension:

```v oksyntax
import mcp

fn slow_tool(ctx mcp.Context, _ string) !mcp.ToolResult {
	mut server := ctx.server
	task := server.create_task(mcp.TaskConfig{
		ttl_ms:           60_000
		poll_interval_ms: 1_000
	})!
	return mcp.ToolResult{
		task: task
	}
}
```

Move the task along with `set_task_status`, `require_task_input`,
`complete_task(task_id, result_json)` and `fail_task(task_id, error_json)`;
`task(task_id)` reads the current state and `take_task_input_responses`
collects what `tasks/update` delivered. On the client, `get_task(task_id)`
polls, `update_task(task_id, responses_json)` answers `input_required`
requests, and `cancel_task(task_id)` asks for cancellation.

`notifications/tasks` is opt-in through `subscriptions/listen`: name the task
ids in `SubscriptionFilter.task_ids` (wire field `taskIds`) and every status
change is pushed with the full task state.

## MCP Apps extension

The [MCP Apps extension][apps-ext] attaches interactive HTML views to tools.
A tool points at a view with `_meta.ui.resourceUri`; the view is a `ui://`
resource whose content type is `text/html;profile=mcp-app`.

[apps-ext]: https://github.com/modelcontextprotocol/ext-apps

Turn the extension capability on with `enable_ui`:

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'apps-demo', version: '0.1.0', enable_ui: true)
```

`add_ui_resource` registers a view, forces the HTML MIME type and stores its
CSP and permissions under `_meta.ui`:

```v oksyntax
import mcp

mut server := mcp.new_server(name: 'apps-demo', version: '0.1.0', enable_ui: true)
server.add_ui_resource(mcp.Resource{
	uri:  'ui://apps-demo/weather'
	name: 'weather dashboard'
}, mcp.UiResourceMeta{
	csp:            mcp.UiCsp{
		connect_domains: ['https://api.openweathermap.org']
	}
	prefers_border: true
}, fn (_ mcp.Context, uri string) !mcp.ReadResourceResult {
	return mcp.ui_html_result(uri, '<!DOCTYPE html><html></html>', mcp.UiResourceMeta{})
})!
```

Link a tool to the view with `attach_ui_meta`, which writes
`_meta.ui.resourceUri` (and optionally `visibility`):

```v oksyntax
import mcp

fn weather(mut server mcp.Server) ! {
	mut tool := mcp.Tool{
		name: 'get_weather'
	}
	tool.attach_ui_meta(mcp.new_ui_tool_meta('ui://apps-demo/weather'))
	server.add_tool(tool, fn (_ mcp.Context, _ string) !mcp.ToolResult {
		return mcp.tool_text_result('sunny')
	})!
}
```

The `ui/*` message types (`UiInitializeParams`, `UiInitializeResult`,
`UiHostContext`, `UiMessageParams`, ...) and the `ui_method_*` constants
describe the host/view channel that runs beside the MCP transport.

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
the schema — a request missing either is rejected as a malformed request
(`-32600`):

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

`server/discover` tells a client what the server speaks, and is callable before
anything else:

```json
{"supportedVersions":["2025-11-25","2026-07-28"],"capabilities":{...}}
```

Over HTTP, a 2026-07-28 POST must also carry `MCP-Protocol-Version` (equal to
the `_meta` value) plus `Mcp-Method`, and `Mcp-Name` for the methods that
address a named tool, resource or prompt. A mismatch is a `HeaderMismatchError`
(-32020); an unknown revision is an `UnsupportedProtocolVersionError` (-32022)
whose `data` names the versions the server does speak. No `MCP-Session-Id` is
ever issued or expected.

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

If the server rejects the revision with -32022, the client reads
`data.supported`, switches to the first `ClientConfig.supported_versions` entry
the server listed and retries once — the 2025-11-25 handshake runs normally from
there. A server that does not implement `server/discover` gets the handshake with
the first entry older than 2026-07-28; without such an entry, the client returns
the discover error.

### Listening for notifications

`client.listen` opens a subscription and returns the subset the server agreed
to honor; the notifications themselves arrive in `client.take_notifications()`,
each tagged with `_meta["io.modelcontextprotocol/subscriptionId"]`.
Subscription metadata preserves the originating request ID's JSON type and value:
numeric `7` and string `"7"` identify different streams. Acknowledgment matching
keeps that distinction. `subscription_id_of` returns decoded string IDs and
numeric IDs as text for display.
The call returns when its matching acknowledgment arrives, without waiting for
the live stdio subscription to close. Notifications read while awaiting later
responses remain available through `take_notifications`. HTTP listen requests
use `Accept: text/event-stream` to agree with the server's subscription transport.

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

**Transport caveat.** `net.http` is strictly request→response, so a
`subscriptions/listen` over HTTP is a *finite* SSE stream: it carries the
`acknowledged` notification followed by a `SubscriptionsListenResult`, and the
subscription does not outlive the response — clients re-listen when they need
live updates. On stdio the subscription is genuinely long-lived: it shares the
single stdout channel, notifications are pushed as they happen, and the server
terminates the stream with `notifications/cancelled` when the transport closes.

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

On the client, register `roots_handler`, `sampling_handler` and
`elicitation_handler` in `ClientConfig`; the client answers the embedded
requests and retries automatically (up to 8 rounds).
The client reads the top-level `resultType` regardless of JSON member order or
formatting; a result without that member is treated as complete.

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
  `Accept: text/event-stream` only.
- GET: opens an SSE stream of queued notifications. Resume with `Last-Event-ID`.
- DELETE: terminates the session (`MCP-Session-Id` required).
- 403 on disallowed `Origin`, 400 on unsupported `MCP-Protocol-Version`,
  406 when `Accept` lists neither `application/json` nor `text/event-stream`.

2026-07-28 stateless requests additionally require `Mcp-Method` (and
`Mcp-Name` where it applies) on every POST, and never receive an
`MCP-Session-Id`.

## Tests

```
v test vlib/mcp
```

`spec_compliance_test.v` cross-checks wire
shapes against the [official 2025-11-25 schema][schema-2025] and
[2026-07-28 schema][schema-2026]. Add a case there whenever a payload field
changes.

[schema-2025]: https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/schema/2025-11-25/schema.json
[schema-2026]: https://github.com/modelcontextprotocol/modelcontextprotocol/blob/main/schema/2026-07-28/schema.json
