## Description

`viltrum` is a web framework with no compile-time magic: routes are registered with plain calls,
handlers are plain functions that take the request context, and middleware is a chain of the same
functions. There are no attribute routes, no methods found by reflection, no struct to embed and
no compile-time templates.

It brings its own engine: HTTP/1.1, HTTP/2 (TLS and h2c), HTTP/3, WebSocket and TLS 1.3 are
written here, not wrapped. It runs one epoll worker per CPU and does not allocate per request.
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

fn main() {
	mut app := viltrum.new()
	app.get('/users/:id', fn (mut c viltrum.Ctx) {
		c.json(200, User{
			id:   int(c.param_int('id') or { 0 })
			name: 'ada'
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

## Reading HTTP/1 requests

In `viltrum.http1`, `parse_head_fast` reads the first request head and returns its end offset.
An error with code `-1` means the buffer needs more bytes. For an entire message, `frame_fast`
returns the message length or `-1` while waiting for more bytes. Keep the same `Frame` and `Head`
across reads of a message. Reset the frame before reading the next message.

## Documentation

The guides (routing, middleware, streaming, WebSocket, TLS, HTTP/2 and HTTP/3, static files,
the Postgres and Redis clients) and the benchmarks live at
[github.com/Tuntii/viltrum](https://github.com/Tuntii/viltrum), which is where the module is
developed.
