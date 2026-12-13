## Description

`viltrum` is a web framework with its own engine: HTTP/1.1, HTTP/2 (TLS and h2c), HTTP/3,
WebSocket and TLS 1.3 records and handshake are written here, not wrapped. It runs one epoll
worker per CPU and does not allocate per request; strings a handler gets are views into the
connection's buffer, so `.clone()` what you keep past the handler.

Serving needs Linux (the engine is epoll). On macOS and Windows the module builds and its unit
tests run, so handlers can be written and tested there with `app.handle_raw`.

## Example

```v
import viltrum

struct Hello {
	message string
	name    string
}

fn main() {
	mut app := viltrum.new()
	app.use(viltrum.recover)
	app.get('/', fn (mut c viltrum.Ctx) {
		c.text(200, 'ok\n')
	})
	app.get('/hi/:name', fn (mut c viltrum.Ctx) {
		c.json(200, Hello{
			message: 'hello'
			name:    c.param('name') or { 'world' }
		})
	})
	app.listen('127.0.0.1:8080') or { panic(err) }
}
```

```console
$ curl localhost:8080/hi/ada
{"message":"hello","name":"ada"}
```

## Documentation

The guides (routing, middleware, streaming, WebSocket, TLS, HTTP/2 and HTTP/3, static files,
the Postgres and Redis clients) and the benchmarks live at
[github.com/Tuntii/viltrum](https://github.com/Tuntii/viltrum), which is where the module is
developed.
