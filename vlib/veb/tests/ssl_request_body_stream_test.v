// vtest build: !sanitized_job?
import io
import net
import net.http
import net.ssl
import os
import time
import veb

struct Context {
	veb.Context
}

struct App {
	started     chan bool = chan bool{cap: 1}
	partial     chan bool = chan bool{cap: 1}
	interrupted chan bool = chan bool{cap: 1}
}

// before_accept_loop signals when the listener is ready.
pub fn (app &App) before_accept_loop() {
	app.started <- true
}

// wants_stream_request_body opts the upload routes into incremental reads.
pub fn (_ &App) wants_stream_request_body(req &http.Request) bool {
	return req.method == .put && req.url in ['/early', '/interrupt', '/upload']
}

// early reads two bytes before returning with a partial request body.
@['/early'; put]
pub fn (_ &App) early(mut ctx Context) veb.Result {
	mut body := ctx.request_body_reader() or { return ctx.server_error('missing request body reader') }
	mut buf := []u8{len: 2}
	io.read_full(mut body, mut buf) or { return ctx.server_error(err.msg()) }
	return ctx.text(buf.bytestr())
}

// interrupt records whether an incomplete body is distinguishable from normal EOF.
@['/interrupt'; put]
pub fn (app &App) interrupt(mut ctx Context) veb.Result {
	mut body := ctx.request_body_reader() or { return ctx.server_error('missing request body reader') }
	mut buf := []u8{len: 2}
	io.read_full(mut body, mut buf) or { return ctx.server_error(err.msg()) }
	app.partial <- true
	_ := body.read(mut buf) or {
		app.interrupted <- err !is io.Eof
		return ctx.text('client interrupted')
	}
	app.interrupted <- false
	return ctx.server_error('unexpected extra request bytes')
}

// upload echoes a fully received body.
@['/upload'; put]
pub fn (_ &App) upload(mut ctx Context) veb.Result {
	body := ctx.request_body_reader() or { return ctx.server_error('missing request body reader') }
	data := io.read_all(reader: body) or { return ctx.server_error(err.msg()) }
	return ctx.text(data.bytestr())
}

// health shows the listener still serves requests after a streaming connection closes.
@['/health']
pub fn (_ &App) health(mut ctx Context) veb.Result {
	return ctx.text('healthy')
}

fn wait_for(signal chan bool) !bool {
	select {
		value := <-signal {
			return value
		}
		5 * time.second {
		}
	}
	return error('timed out waiting for the HTTPS handler')
}

fn connect(port int) !&ssl.SSLConn {
	mut client := ssl.new_ssl_conn(validate: false)!
	client.dial('127.0.0.1', port)!
	client.set_read_timeout(5 * time.second)
	client.set_write_timeout(5 * time.second)
	return client
}

fn test_https_streamed_request_body_connection_lifecycle() ! {
	mut probe := net.listen_tcp(.ip, '127.0.0.1:0')!
	port := probe.addr()!.port()!
	probe.close()!
	cert_dir := os.join_path(@VMODROOT, 'vlib', 'net', 'testdata')
	mut app := &App{}
	spawn veb.run_at[App, Context](mut app,
		host:                  '127.0.0.1'
		port:                  port
		family:                .ip
		show_startup_message:  false
		timeout_in_seconds:    3
		max_request_body_size: 8192
		ssl_config:            ssl.SSLConnectConfig{
			cert:     os.join_path(cert_dir, 'localhost_test_cert.pem')
			cert_key: os.join_path(cert_dir, 'localhost_test_key.pem')
		}.SSLConnectConfig
	)
	started := wait_for(app.started)!
	assert started
	check_early_return(port)!
	check_disconnect(port, app)!
	check_chunked_with_continue(port)!
	check_chunk_limit(port)!
	response := http.fetch(url: 'https://127.0.0.1:${port}/health', validate: false)!
	assert response.body == 'healthy'
}

fn check_early_return(port int) ! {
	mut client := connect(port)!
	defer { client.close() or {} }
	client.write_string('PUT /early HTTP/1.1\r\nHost: localhost\r\nContent-Length: 8192\r\n\r\nok')!
	// Wait for EOF without sending the remainder. The response must precede closure.
	response := io.read_all(reader: client)!.bytestr()
	assert response.starts_with('HTTP/1.1 200 OK')
	assert response.contains('Connection: close\r\n')
	assert response.ends_with('\r\n\r\nok')
}

fn check_disconnect(port int, app &App) ! {
	for partial_body in ['Content-Length: 8\r\n\r\nab', 'Transfer-Encoding: chunked\r\n\r\n8\r\nab'] {
		mut client := connect(port)!
		client.write_string('PUT /interrupt HTTP/1.1\r\nHost: localhost\r\n${partial_body}')!
		partial := wait_for(app.partial)!
		assert partial
		client.close()!
		interrupted := wait_for(app.interrupted)!
		assert interrupted
	}
}

fn check_chunked_with_continue(port int) ! {
	mut client := connect(port)!
	defer { client.close() or {} }
	client.write_string('PUT /upload HTTP/1.1\r\nHost: localhost\r\nExpect: 100-continue\r\nTransfer-Encoding: chunked\r\n\r\n')!
	interim := 'HTTP/1.1 100 Continue\r\n\r\n'
	mut frame := []u8{len: interim.len}
	io.read_full(mut client, mut frame)!
	assert frame.bytestr() == interim
	client.write_string('2\r\nab\r\n3\r\ncde\r\n0\r\nTrailer-Example: ok\r\n\r\n')!
	response := io.read_all(reader: client)!.bytestr()
	assert response.starts_with('HTTP/1.1 200 OK')
	assert response.ends_with('\r\n\r\nabcde')
}

fn check_chunk_limit(port int) ! {
	mut client := connect(port)!
	defer { client.close() or {} }
	client.write_string('PUT /upload HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n2001\r\n')!
	response := io.read_all(reader: client)!.bytestr()
	assert response.starts_with('HTTP/1.1 413 ')
	assert response.contains('Connection: close\r\n')
}
