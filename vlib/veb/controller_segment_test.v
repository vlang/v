module veb

import net.http

struct SegmentContext {
	Context
}

struct SegmentApp {
	Controller
}

struct SegmentAdmin {}

@['/administrator']
fn (app &SegmentApp) administrator(mut ctx SegmentContext) Result {
	return ctx.text('main')
}

@['/']
fn (app &SegmentAdmin) index(mut ctx SegmentContext) Result {
	return ctx.text('admin')
}

@['/foo']
fn (app &SegmentAdmin) foo(mut ctx SegmentContext) Result {
	return ctx.text('admin foo')
}

fn test_controller_mount_matches_whole_segments() {
	mut app := SegmentApp{}
	mut admin := SegmentAdmin{}
	app.register_controller[SegmentAdmin, SegmentContext]('/admin', mut admin)!
	for path, expected in {
		'/admin':         'admin'
		'/admin/foo':     'admin foo'
		'/administrator': 'main'
	} {
		ctx := render_request[SegmentApp, SegmentContext](mut app, http.Request{
			method: .get
			url:    path
		})!
		assert ctx.res.body == expected
	}
	missing := render_request[SegmentApp, SegmentContext](mut app, http.Request{
		method: .get
		url:    '/adminfoo'
	})!
	assert missing.res.status_code == 404
}
