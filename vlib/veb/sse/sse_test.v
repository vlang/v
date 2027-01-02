// vtest retry: 3
// vtest build: !windows // fasthttp.Server.run is not implemented on windows yet
import veb
import veb.sse
import io
import time
import net
import net.http

const port = 13008
const localserver = 'http://127.0.0.1:${port}'
const exit_after = time.second * 10

pub struct Context {
	veb.Context
	after_middleware_done chan bool = chan bool{cap: 1}
}

pub struct App {
	veb.Middleware[Context]
mut:
	started chan bool
}

pub fn (mut app App) before_accept_loop() {
	app.started <- true
}

fn (app &App) sse(mut ctx Context) veb.Result {
	ctx.takeover_conn()
	spawn handle_sse_conn(mut ctx)
	return veb.no_result()
}

fn (app &App) sse_with_headers(mut ctx Context) veb.Result {
	ctx.set_cookie(name: 'first', value: '1')
	ctx.set_cookie(name: 'second', value: '2')
	ctx.set_header(.cache_control, 'no-cache, no-transform')
	// These do not fit an event stream.
	ctx.set_header(.content_type, 'text/plain')
	ctx.set_header(.content_length, '4')
	ctx.set_header(.transfer_encoding, 'chunked')
	ctx.set_header(.connection, 'close')
	ctx.takeover_conn()
	ctx.set_cookie(name: 'late', value: '3')
	spawn fn (mut ctx Context) {
		// Start the stream only when after-middleware has changed `ctx.res.header`.
		_ := <-ctx.after_middleware_done
		handle_sse_conn(mut ctx)
	}(mut ctx)
	return veb.no_result()
}

fn (app &App) sse_with_full_header(mut ctx Context) veb.Result {
	for i in 0 .. http.max_headers {
		ctx.set_custom_header('X-Field-${i}', '${i}') or { break }
	}
	ctx.takeover_conn()
	spawn handle_sse_conn(mut ctx)
	return veb.no_result()
}

fn change_response_headers(mut ctx Context) bool {
	ctx.res.header.delete(.access_control_allow_origin)
	ctx.set_header(.cache_control, 'no-store')
	ctx.set_cookie(name: 'after', value: '4')
	ctx.after_middleware_done <- true
	return true
}

fn handle_sse_conn(mut ctx Context) {
	mut sse_conn := sse.start_connection(mut ctx.Context)

	for _ in 0 .. 3 {
		sse_conn.send_message(data: 'ping') or { break }
	}
	sse_conn.close()
}

fn testsuite_begin() {
	mut app := &App{}
	app.use(veb.cors[Context](origins: ['https://app.example.com']))
	app.use(handler: change_response_headers, after: true)
	spawn fn () {
		time.sleep(exit_after)
		assert true == false, 'timeout reached!'
		exit(1)
	}()

	spawn veb.run_at[App, Context](mut app, port: port, family: .ip)
	// app startup time
	_ := <-app.started
}

fn test_sse() ! {
	mut x := http.get('${localserver}/sse')!

	connection := x.header.get(.connection) or {
		assert true == false, 'Header Connection should be set!'
		panic('missing header')
	}
	cache_control := x.header.get(.cache_control) or {
		assert true == false, 'Header Cache-Control should be set!'
		panic('missing header')
	}
	content_type := x.header.get(.content_type) or {
		assert true == false, 'Header Content-Type should be set!'
		panic('missing header')
	}
	assert connection == 'keep-alive'
	assert cache_control == 'no-cache'
	assert content_type == 'text/event-stream'

	eprintln(x.body)
	assert x.body == 'data: ping\n\ndata: ping\n\ndata: ping\n\nevent: close\ndata: Closing the connection\n\n'
}

// response_head returns the lines of the response head as they were sent.
fn response_head(path string) ![]string {
	mut conn := net.dial_tcp('127.0.0.1:${port}')!
	defer {
		conn.close() or {}
	}
	conn.write_string('GET ${path} HTTP/1.1\r\nHost: 127.0.0.1\r\nOrigin: https://app.example.com\r\n\r\n')!
	return io.read_all(reader: conn)!.bytestr().all_before('\r\n\r\n').split('\r\n')
}

fn test_sse_sends_the_headers_set_before_the_takeover() ! {
	assert response_head('/sse_with_headers')! == [
		'HTTP/1.1 200 OK',
		'Content-Type: text/event-stream',
		'Connection: keep-alive',
		'Server: veb',
		'Access-Control-Allow-Origin: https://app.example.com',
		'Vary: Origin, Access-Control-Request-Headers',
		'Set-Cookie: first=1',
		'Set-Cookie: second=2',
		'Cache-Control: no-cache, no-transform',
	]
}

fn test_sse_sends_its_own_headers_with_a_full_response_header() ! {
	head := response_head('/sse_with_full_header')!
	assert head[..5] == [
		'HTTP/1.1 200 OK',
		'Content-Type: text/event-stream',
		'Connection: keep-alive',
		'Cache-Control: no-cache',
		'Server: veb',
	]
	assert head.len == 5 + http.max_headers
	assert head.last() == 'X-Field-47: 47'
}
