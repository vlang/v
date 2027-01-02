## Description

`viltrum` is a web framework with no compile-time magic: routes are registered with plain calls,
handlers are plain functions that take the request context, and middleware is a chain of the same
functions. There are no attribute routes, no methods found by reflection, no struct to embed and
no compile-time templates.

It brings its own engine: HTTP/1.1, HTTP/2 (TLS and h2c), HTTP/3 and WebSocket are written here,
not wrapped. TLS over TCP is mbedtls, which ships with V, or viltrum's own TLS 1.3 when asked for.
It runs one epoll worker per CPU and does not allocate per request.
Strings a handler gets are views into the connection's buffer, so `.clone()` what you keep past
the handler. Serving needs Linux; on macOS and Windows the module builds and its unit tests run.

## Hello world

```v
import viltrum

fn main() {
	mut app := viltrum.new()
	app.get('/', fn (mut c viltrum.Ctx) {
		c.text(200, 'hello\n')
	})
	app.listen('127.0.0.1:8080') or { panic(err) }
}
```

## Routes and parameters

```v
import viltrum

fn user(mut c viltrum.Ctx) {
	id := c.param_int('id') or {
		c.text(400, 'bad id\n')
		return
	}
	c.text(200, 'user ${id}\n')
}

fn main() {
	mut app := viltrum.new()
	app.get('/users/:id', user)
	app.post('/users', fn (mut c viltrum.Ctx) {
		c.text(201, 'created\n')
	})
	app.listen('127.0.0.1:8080') or { panic(err) }
}
```

## JSON

```v
import viltrum

struct User {
	id   int
	name string
}

struct NewUser {
	name string
}

fn main() {
	mut app := viltrum.new()
	app.get('/users/:id', fn (mut c viltrum.Ctx) {
		c.json(200, User{
			id:   int(c.param_int('id') or { 0 })
			name: 'ada'
		})
	})
	// read_json fills a struct from the body, or answers 400 naming the bad field
	app.post('/users', fn (mut c viltrum.Ctx) {
		mut u := NewUser{}
		c.read_json(mut u) or { return }
		c.json(201, User{
			id:   1
			name: u.name
		})
	})
	app.listen('127.0.0.1:8080') or { panic(err) }
}
```

## Middleware

A middleware is a handler that calls `c.next()`. `app.use` runs it before every route; handlers
put before the last one in `app.get` run for that route only.

```v
import viltrum

fn api_key(mut c viltrum.Ctx) {
	if c.header('x-api-key') or { '' } != 'secret' {
		c.text(401, 'no\n')
		return
	}
	c.next()
}

fn main() {
	mut app := viltrum.new()
	app.use(viltrum.recover)
	app.get('/admin', api_key, fn (mut c viltrum.Ctx) {
		c.text(200, 'welcome\n')
	})
	app.listen('127.0.0.1:8080') or { panic(err) }
}
```

## Documentation

The guides (routing, middleware, streaming, WebSocket, TLS, HTTP/2 and HTTP/3, static files,
the Postgres and Redis clients) and the benchmarks live at
[github.com/Tuntii/viltrum](https://github.com/Tuntii/viltrum), which is where the module is
developed.

## MCP tools

Use `viltrum.register_mcp_tools[Controller, viltrum.Ctx]` to expose controller methods
annotated with `@[viltrum.McpTool('description')]` on an MCP server. These methods take
`mut ctx viltrum.Ctx` first and return `!`. Tool calls invoke them directly, bypassing
HTTP routing and middleware. The adapter rejects integers outside the V `int` range.
Optional parameters must be trailing `?string` values with at most one required tool
argument before them. Registration rejects other optional parameter layouts.
Omitting a `?string` argument passes `none`. Supplying `""` passes an empty string.
A returned error or an HTTP status of 400 or higher signals an MCP tool error.
