# Routes and responses

> The basics are in the parent skill. This reference covers: how a path is
> matched, what the `:name` forms do, and choosing a response.

## The attribute

```v ignore
@[get]                                  // GET /
@['/users']                             // GET /users: no method means GET
@['/users/:id']                         // one segment
@['/files/:path...']                    // the rest of the path
@['/upload'; post]                      // a method and a path
@[post; '/submit']                      // order does not matter
```

A bare `@[get]` is a method attribute: the default path for `GET` is `/`. A bare
`@[get]` on a method named `index` becomes `/`; a bare `@[get]` on `about` becomes
`/about`.

## Path parameters become arguments

A `:name` in the path is an argument **after** `ctx`, and it arrives already
decoded:

```v ignore
@['/users/:user']
pub fn (mut app App) user_endpoint(mut ctx Context, user string) veb.Result {
	return ctx.json({user: user})
}
```

Requesting `/users/alice` calls it with `user == 'alice'`.

`:name...` captures everything remaining, which is what a route-scoped middleware
uses:

```v ignore
app.Middleware.route_use('/admin/:path...', handler: check_auth)
```

## Method attributes

The usual ones: `get`, `post`, `put`, `patch`, `delete`, `head`, `options`;
`connect` and `trace` are accepted too. A route can list several, as in
`@['/items/:id'; get; delete]`.

A method plus a path, for the cases where the default path is wrong:

```v ignore
@['/upload'; post]
pub fn (mut app App) upload(mut ctx Context) veb.Result { ... }
```

## Exposing a route as an MCP tool

`@[McpTool(...)]` marks a route handler as an MCP tool. The route keeps
serving HTTP; `veb.register_mcp_tools` additionally exposes it as a tool on
an `mcp.Server`. The tool name defaults to the handler name, the description
to the positional value, and the input schema to one required property per
non-context handler parameter. Only handlers returning `veb.Result` or
`!veb.Result` are registered; a marked handler with another return type is a
registration error.

```v ignore
@['/users/:id'; get; McpTool('Fetch a user by id', name: 'get_user')]
pub fn (mut app App) user(mut ctx Context, id string) veb.Result {
	return ctx.json(User{id: id})
}

`headers` is a comma-separated list of `param:Header` pairs, e.g.
`headers: 'region:Region, limit:Limit'`. Each listed parameter gets an
`x-mcp-header` annotation in the generated input schema, so the MCP runtime
mirrors the argument into the `Mcp-Param-{Header}` header (SEP-2243).

`task_support: 'optional'` (or `'required'`) advertises MCP Tasks support;
a handler can then return `mcp.RunAsTask{}` (usually via `ctx.run_as_task()`)
to run as a task. Handler parameters whose V type is optional (`?T`) are
advertised as optional in the input schema and get a zero value when omitted.

Register every marked handler before serving MCP:

```v ignore
mut server := mcp.new_server(name: 'shop', version: '1.0.0')
veb.register_mcp_tools[App, Context](mut server, app)!
```

Supply each required argument by name with the JSON type shown in the schema.
For example, the `id` above is a string.

```v
import mcp

fn fetch_user(mut client mcp.Client) !mcp.ToolResult {
	return client.call_tool('get_user', '{"id":"42"}')
}
```

The tool handler is invoked directly with a zero-value context and the
`tools/call` arguments bound by parameter name, so veb middleware does not
run. A handler response with status >= 400 is reported as `isError`.

## The handler signature

```v ignore
pub fn (mut app App) name(mut ctx Context) veb.Result
pub fn (app &App) name(mut ctx Context) veb.Result      // read-only app
```

- `mut app App` when the handler mutates `App`.
- `app &App` when it only reads. Prefer this: it states the intent and lets the
  compiler reject an accidental mutation.
- `mut ctx Context` is the request. `ctx` is per-request, so anything on it needs
  no lock.
- Return `veb.Result`, which is what the `ctx` helpers return.
- It may return `!veb.Result`: a returned error becomes a JSON envelope through
  `ctx.error_with`, with status 500 unless the handler set one already.

Path parameters go after `ctx`. Getting this wrong is a compile error, not a
runtime one.

## Responses

| Want | Write |
| --- | --- |
| Plain text | `return ctx.text('hello')` |
| JSON | `return ctx.json(payload)` |
| Pretty JSON | `return ctx.json_pretty(payload)` |
| A 404 | `return ctx.not_found()` |
| Another status | `ctx.res.set_status(.bad_request)` then return a body |
| A redirect | `return ctx.redirect('/login')` |
| The rendered templates | `return $veb.html()` |
| One template file | `return $veb.html('page.html')` |
| A template in memory | `return ctx.html($tmpl('templates/index.html'))` |

Watch the name collision: **`ctx.error(s)` is not an HTTP error.** It sets a form
validation message on `ctx.form_error` and prints to stderr. For a response with a
status code use `ctx.not_found()`, or set `ctx.res.set_status(...)` and return a
body.

`ctx.json` is generic, so it serialises structs and maps alike:

```v ignore
struct User {
	name string
	age  int
}

@['/users/:id']
pub fn (mut app App) show(mut ctx Context, id string) veb.Result {
	return ctx.json(User{
		name: id
		age:  30
	})
}
```

`ctx.json` encodes every field, `pub` or not. Mark a field that must not be
serialised with `@[skip]`, or `@[json: '-']`.

## Templates

`$veb.html()` renders the template named after the handler, found next to the
source file or under `templates/`; an argument names the file instead. `$tmpl`
renders a string, which is how a page is composed into a layout:

```v ignore
@['/']
pub fn (app &App) index(mut ctx Context) veb.Result {
	content := $tmpl('templates/index.html')
	base := $tmpl('templates/base.html')
	return ctx.html(base)
}
```

Inside a template interpolation, a brace in a rune literal belongs to the literal.
For example, `` ${'abc'.contains_u8(`{`)} `` renders `false`.

Live reload is enabled by compiling with `-d veb_livereload` (for example
`v watch -d veb_livereload run .`). It applies to every HTML response that ends
with `</html>`, from `$veb.html()` and `ctx.html()` alike.

## Reading the request

```v ignore
// Query string: /search?q=hello&n=3
q := ctx.query['q'] or { '' }

// Form body, for a POST, PUT or PATCH
name := ctx.form['name'] or { '' }

// Uploaded files, for a multipart POST
file := ctx.files['upload'] or { [] }[0]

// Raw request, for anything else
println(ctx.req.method)
println(ctx.req.url)
```

`ctx.query`, `ctx.form` and `ctx.files` are `map[string]string`,
`map[string]string` and `map[string][]http.FileData`. A key that was not sent is
absent from the map, so unwrap at the boundary with `or { ... }` and treat the
result as a plain value. Reading a map key without `or { ... }` gives you an empty
string and no signal that the parameter was missing.

## Errors

`ctx.error` is for form validation, not for a response. For an error response,
return a status and a body:

```v ignore
@['/users/:id']
pub fn (mut app App) show(mut ctx Context, id string) veb.Result {
	user := load_user(id) or {
		ctx.res.set_status(.not_found)
		return ctx.text('no such user: ${id}')
	}
	return ctx.json(user)
}
```

`ctx.not_found()` is the shorthand when the status is genuinely 404.

## Before_request

Use `before_request` on the context for setup on each routed request.

```v ignore
struct Context {
	veb.Context
}

pub fn (ctx &Context) before_request() {
	$if trace_before_request ? {
		eprintln('[veb] ${ctx.req.method} ${ctx.req.url}')
	}
}
```

Keep setup cheap. See [request cleanup](MIDDLEWARE.md#request-cleanup) for the matching hook.
Middleware is usually the better home for anything non-trivial.

## Validation

```bash
v -check -shared path/to/veb_app.v
v fmt -verify path/to/veb_app.v
v run path/to/main.v
```

`-check` catches handler signature type errors, such as a context that does not
embed `veb.Context` or a parameter the string route arguments cannot fill. A route
attribute on a method that does not return `veb.Result` fails at startup, and a
path parameter count mismatch only prints `[veb] warning: uneven parameters count`
when the route is requested.