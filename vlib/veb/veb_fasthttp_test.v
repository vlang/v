module veb

import fasthttp
import net.http

struct FasthttpBackendTestContext {
	Context
}

struct FasthttpBackendTestApp {}

@['/'; get]
fn (mut app FasthttpBackendTestApp) index(mut ctx FasthttpBackendTestContext) Result {
	return ctx.text('ok')
}

fn test_parallel_append_handler_rejects_invalid_chunked_body() {
	mut app := &FasthttpBackendTestApp{}
	routes := generate_routes[FasthttpBackendTestApp, FasthttpBackendTestContext](app) or {
		panic(err)
	}
	controllers := check_duplicate_routes_in_controllers[FasthttpBackendTestApp](app, routes) or {
		panic(err)
	}
	params := RequestParams{
		global_app:         unsafe { voidptr(app) }
		routes:             &routes
		controllers_sorted: controllers
	}
	head := 'POST / HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\n'
	body := 'not-hex\r\n'
	raw := head + body
	mut out := []u8{}
	mut ctl := fasthttp.ResponseControl{}
	step := parallel_append_handler[FasthttpBackendTestApp, FasthttpBackendTestContext](fasthttp.HttpRequest{
		buffer:         raw.bytes()
		body:           fasthttp.Slice{ start: head.len, len: body.len }
		client_conn_fd: -1
		user_data:      unsafe { voidptr(&params) }
	}, mut out, unsafe { nil }, mut ctl)
	assert step == .close
	assert ctl.should_close
	assert out.bytestr() == http_400_response.bytestr()
}

fn test_handle_request_and_route_rejects_invalid_uri() {
	mut app := &FasthttpBackendTestApp{}
	routes := map[string]Route{}
	params := RequestParams{
		routes: &routes
	}
	ctx := handle_request_and_route[FasthttpBackendTestApp, FasthttpBackendTestContext](mut app,
		http.Request{ url: '' }, -1, params)
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.body == '404 Not Found'
}

fn test_listening_process_ids_reports_only_positive_pids() {
	// Exercises the lsof invocation path; any listener reported must be a valid PID.
	for pid in listening_process_ids(1) {
		assert pid > 0
	}
}

fn test_run_at_handles_server_creation_failure() {
	mut app := FasthttpBackendTestApp{}
	run_at[FasthttpBackendTestApp, FasthttpBackendTestContext](mut app,
		host:                    '127.0.0.1'
		port:                    65533
		family:                  .ip
		max_request_buffer_size: 0
		show_startup_message:    false
	)!
}
