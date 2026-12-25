// vtest vflags: -d veb_livereload
//
// livereload_teardown_test.v - veb's own livereload endpoints answer before the
// routed pipeline, so neither `before_request` nor `teardown_request` runs for them.
module veb

import net.http

struct LivereloadTeardownApp {
	Middleware[LivereloadTeardownContext]
}

struct LivereloadTeardownContext {
	Context
}

fn (mut ctx LivereloadTeardownContext) before_request() {
	ctx.set_custom_header('X-Before-Hook', 'ran') or {}
}

fn (mut ctx LivereloadTeardownContext) teardown_request() {
	ctx.set_custom_header('X-Teardown-Hook', 'ran') or {}
}

fn test_livereload_script_runs_neither_hook() {
	mut app := LivereloadTeardownApp{}
	ctx := render_request[LivereloadTeardownApp, LivereloadTeardownContext](mut app,
		http.Request{
			method: .get
			url:    '/veb_livereload/1/script.js'
		})!
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.header.get_custom('X-Before-Hook') or { '' } == ''
	assert ctx.res.header.get_custom('X-Teardown-Hook') or { '' } == ''
}

fn test_livereload_events_endpoint_runs_neither_hook() {
	mut app := LivereloadTeardownApp{}
	ctx := render_request[LivereloadTeardownApp, LivereloadTeardownContext](mut app,
		http.Request{
			method: .get
			url:    '/veb_livereload/1/events'
		})!
	assert ctx.takeover_mode == .manual
	assert ctx.res.header.get_custom('X-Before-Hook') or { '' } == ''
	assert ctx.res.header.get_custom('X-Teardown-Hook') or { '' } == ''
}
