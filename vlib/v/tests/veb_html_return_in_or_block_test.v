module main

import veb

struct Context {
	veb.Context
mut:
	called string
}

struct App {
mut:
	continued bool
}

struct Order {}

fn get_order(valid bool) !Order {
	if valid {
		return Order{}
	}
	return error('missing order')
}

fn should_return_early() bool {
	return true
}

fn (mut app App) index(mut ctx Context) veb.Result {
	record := get_order(false) or {
		ctx.res.set_status(.not_found)
		return $veb.html('templates/veb_html_return_in_or_block_test.html')
	}
	_ = record
	app.continued = true
	return ctx.text('continued')
}

fn (mut app App) if_return(mut ctx Context) veb.Result {
	if should_return_early() {
		ctx.res.set_status(.not_found)
		return $veb.html('templates/veb_html_return_in_or_block_test.html')
	}
	app.continued = true
	return $veb.html('templates/veb_html_return_in_or_block_test.html')
}

fn test_veb_html_return_in_or_block_does_not_continue() {
	mut app := App{}
	mut ctx := Context{}
	_ = app.index(mut ctx)
	assert !app.continued
	assert ctx.res.status_code == 404
	assert ctx.res.body.trim_space() == 'Order not found!'
}

fn test_veb_html_return_in_if_block_does_not_continue() {
	mut app := App{}
	mut ctx := Context{}
	_ = app.if_return(mut ctx)
	assert !app.continued
	assert ctx.res.status_code == 404
	assert ctx.res.body.trim_space() == 'Order not found!'
}

struct ImplicitContextApp {}

fn (app &ImplicitContextApp) index() veb.Result {
	ctx.called = 'index'
	return veb.no_result()
}

fn (app &ImplicitContextApp) route(mut ctx Context, value string) veb.Result {
	ctx.called = value
	return veb.no_result()
}

fn dispatch_implicit_context[A](app &A, mut ctx Context, name string, args []string) {
	$for method in A.methods {
		if method.name == name {
			if method.args.len > 1 {
				app.$method(mut ctx, ...args)
			} else {
				app.$method(mut ctx)
			}
		}
	}
}

fn test_runtime_method_dispatch_uses_implicit_veb_context() {
	app := &ImplicitContextApp{}
	mut ctx := Context{}
	dispatch_implicit_context(app, mut ctx, 'index', [])
	assert ctx.called == 'index'
	dispatch_implicit_context(app, mut ctx, 'route', ['route'])
	assert ctx.called == 'route'
}
