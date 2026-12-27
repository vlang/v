// vtest build: !windows && !sanitized_job?
import io
import net
import net.http
import time
import veb

struct Context {
	veb.Context
}

struct App {
	ready       chan &veb.Server = chan &veb.Server{cap: 1}
	partial     chan bool        = chan bool{cap: 16}
	interrupted chan bool        = chan bool{cap: 16}
}

// init_server publishes the server lifecycle handle.
pub fn (app &App) init_server(server &veb.Server) {
	app.ready <- server
}

// wants_stream_request_body opts the upload routes into incremental reads.
pub fn (_ &App) wants_stream_request_body(req &http.Request) bool {
	return req.method == .put && req.url in ['/early', '/interrupt', '/upload']
}

@['/early'; put]
pub fn (_ &App) early(mut ctx Context) veb.Result {
	mut body := ctx.request_body_reader() or { return ctx.server_error('expected a body reader') }
	mut buf := []u8{len: 2}
	io.read_full(mut body, mut buf) or { return ctx.server_error(err.msg()) }
	return ctx.text(buf.bytestr())
}

@['/interrupt'; put]
pub fn (app &App) interrupt(mut ctx Context) veb.Result {
	mut body := ctx.request_body_reader() or { return ctx.server_error('expected a body reader') }
	mut buf := []u8{len: 2}
	io.read_full(mut body, mut buf) or { return ctx.server_error(err.msg()) }
	app.partial <- true
	_ := body.read(mut buf) or {
		app.interrupted <- err !is io.Eof
		return ctx.text('client interrupted')
	}
	app.interrupted <- false
	return ctx.server_error('unexpected request bytes')
}

@['/upload'; put]
pub fn (_ &App) upload(mut ctx Context) veb.Result {
	body := ctx.request_body_reader() or { return ctx.server_error('expected a body reader') }
	data := io.read_all(reader: body) or { return ctx.server_error(err.msg()) }
	return ctx.text(data.bytestr())
}

@['/health']
pub fn (_ &App) health(mut ctx Context) veb.Result {
	return ctx.text('healthy')
}

fn wait_for_signal(signal chan bool) ! {
	select {
		value := <-signal {
			assert value
			return
		}
		5 * time.second {
		}
	}
	return error('timed out waiting for the HTTP handler')
}

fn wait_for_server(ready chan &veb.Server) !&veb.Server {
	select {
		server := <-ready {
			return server
		}
		5 * time.second {
		}
	}
	return error('veb server was not initialized')
}

fn connect(port int) !&net.TcpConn {
	mut client := net.dial_tcp('127.0.0.1:${port}')!
	client.set_read_timeout(5 * time.second)
	client.set_write_timeout(5 * time.second)
	return client
}

fn test_http_streamed_request_body_connection_lifecycle() ! {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := listener.addr()!.port()!
	listener.close()!
	mut app := &App{}
	server_thread := spawn veb.run_at[App, Context](mut app,
		host:                  '127.0.0.1'
		port:                  port
		family:                .ip
		show_startup_message:  false
		timeout_in_seconds:    10
		max_request_body_size: 8192
	)
	server := wait_for_server(app.ready)!
	server.wait_till_running()!
	defer {
		server.shutdown(timeout: 15 * time.second) or { panic(err) }
		server_thread.wait() or { panic(err) }
	}
	check_early_return(port)!
	check_disconnect(port, app)!
	check_chunked_continue(port)!
	check_stream_admission(port, app)!
	check_chunked_continue(port)!
	check_health(port)!
}

fn check_early_return(port int) ! {
	mut client := connect(port)!
	defer { client.close() or {} }
	client.write_string('GET /health HTTP/1.1\r\nHost: localhost\r\n\r\nPUT /early HTTP/1.1\r\nHost: localhost\r\nContent-Length: 8192\r\n\r\nok')!
	// The normal pipelined response must precede the upload response. Then the
	// connection closes even though the rest of the declared body was never sent.
	response := io.read_all(reader: client)!.bytestr()
	assert response.starts_with('HTTP/1.1 200 OK')
	assert response.contains('\r\n\r\nhealthyHTTP/1.1 200 OK')
	assert response.contains('Connection: close\r\n')
	assert response.ends_with('\r\n\r\nok')
}

fn check_disconnect(port int, app &App) ! {
	for i, partial_body in ['Content-Length: 8\r\n\r\nab', 'Transfer-Encoding: chunked\r\n\r\n8\r\nab'] {
		mut client := connect(port)!
		client.write_string('PUT /interrupt HTTP/1.1\r\nHost: localhost\r\n${partial_body}')!
		wait_for_signal(app.partial)!
		check_health(port)!
		if i == 0 {
			shutdown_result := net.shutdown(client.sock.handle, how: .write)
			assert shutdown_result == 0
			response := io.read_all(reader: client)!.bytestr()
			assert response.starts_with('HTTP/1.1 400 ')
			assert response.contains('Connection: close\r\n')
		}
		client.close()!
		wait_for_signal(app.interrupted)!
	}
}

fn check_health(port int) ! {
	response := http.fetch(url: 'http://127.0.0.1:${port}/health', read_timeout: 2 * time.second)!
	assert response.body == 'healthy'
}

fn check_chunked_continue(port int) ! {
	mut client := connect(port)!
	defer { client.close() or {} }
	client.write_string('PUT /upload HTTP/1.1\r\nHost: localhost\r\nExpect: 100-continue\r\nTransfer-Encoding: chunked\r\n\r\n')!
	interim := 'HTTP/1.1 100 Continue\r\n\r\n'
	mut frame := []u8{len: interim.len}
	io.read_full(mut client, mut frame)!
	assert frame.bytestr() == interim
	client.write_string('2\r\nab\r\n3\r\ncde\r\n0\r\n\r\n')!
	response := io.read_all(reader: client)!.bytestr()
	assert response.starts_with('HTTP/1.1 200 OK')
	assert response.ends_with('\r\n\r\nabcde')
}

fn check_stream_admission(port int, app &App) ! {
	mut clients := []&net.TcpConn{cap: 16}
	defer {
		for mut client in clients {
			client.close() or {}
		}
	}
	for _ in 0 .. clients.cap {
		mut client := connect(port)!
		clients << client
		client.write_string('PUT /interrupt HTTP/1.1\r\nHost: localhost\r\nContent-Length: 8\r\n\r\nab')!
		wait_for_signal(app.partial)!
	}
	mut overflow := connect(port)!
	defer { overflow.close() or {} }
	overflow.write_string('PUT /early HTTP/1.1\r\nHost: localhost\r\nContent-Length: 8\r\n\r\nok')!
	response := io.read_all(reader: overflow)!.bytestr()
	assert response.starts_with('HTTP/1.1 503 ')
	check_health(port)!
	for mut client in clients {
		shutdown_result := net.shutdown(client.sock.handle, how: .write)
		assert shutdown_result == 0
		closed := io.read_all(reader: client)!.bytestr()
		assert closed.starts_with('HTTP/1.1 400 ')
		wait_for_signal(app.interrupted)!
	}
}
