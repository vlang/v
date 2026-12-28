module veb

import io.fs
import net.http
import time

fn after_panic_callback(mut ctx Context, _arg u64) {
	ctx.res.set_status(.internal_server_error)
	panic('deferred response callback panicked')
}

fn test_after_timer_recovers_panicking_callback() {
	mut ctx := Context{
		req: http.Request{
			url: '/after-panic'
		}
	}
	ctx.deferred = true
	ctx.deferred_ms = 0
	ctx.deferred_cb = after_panic_callback
	after_timer(mut ctx, unsafe { nil })
	assert !ctx.deferred
}

fn test_throttle_store_timeout_and_release_zero() {
	mut store := new_throttle_store(1, 5, time.minute)
	slot := store.acquire(throttle_now_ms(), 0)
	assert slot != 0
	assert store.acquire(throttle_now_ms(), 10) == 0
	assert store.wait == 0
	store.release(0)
	store.release(slot)
}

struct RawKeepAliveApp {}

struct RawKeepAliveContext {
	Context
}

@['/']
fn (mut app RawKeepAliveApp) index(mut ctx RawKeepAliveContext) Result {
	return ctx.text('ok')
}

fn test_handle_raw_breaks_on_eof_after_keep_alive_response() {
	mut app := RawKeepAliveApp{}
	out := handle_raw[RawKeepAliveApp, RawKeepAliveContext](mut app,
		'GET / HTTP/1.1\r\nHost: localhost\r\n\r\n'.bytes()).bytestr()
	assert out.starts_with('HTTP/1.1 200 ')
	assert out.count('HTTP/') == 1
	assert out.all_after('\r\n\r\n') == 'ok'
}

struct RawDupLeaf {}

struct RawDupParent {
	Controller
}

struct RawDupContext {
	Context
}

fn (app &RawDupLeaf) leaf(mut ctx RawDupContext) Result {
	return ctx.text('leaf')
}

@['/nested/leaf'; get]
fn (app &RawDupParent) conflicting(mut ctx RawDupContext) Result {
	return ctx.text('conflict')
}

fn test_handle_raw_reports_duplicate_controller_routes() {
	mut leaf := &RawDupLeaf{}
	mut app := &RawDupParent{}
	app.register_controller[RawDupLeaf, RawDupContext]('/nested', mut leaf)!
	out := handle_raw[RawDupParent, RawDupContext](mut app,
		'GET /nested/leaf HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n'.bytes())
	assert out.bytestr() == http_500.bytes().bytestr()
}

struct DeniedWalkFS {}

fn (fsys DeniedWalkFS) open(name string) !fs.File {
	return error('denied: ${name}')
}

fn (fsys DeniedWalkFS) stat(name string) !fs.FileInfo {
	return error('denied: ${name}')
}

fn test_static_handler_reports_walk_errors_and_accepts_relative_prefix() {
	mut sh := StaticHandler{}
	assert static_prefix_for_url('assets/file.css') == 'assets/file.css'
	assert sh.handle_static_fs(DeniedWalkFS{}, true)!
}
