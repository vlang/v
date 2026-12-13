module main

import config
import generichelper
import json2
import net.http
import veb

fn reflected_field_names[T]() []string {
	mut names := []string{}
	$for field in T.fields {
		names << field.name
	}
	return names
}

fn test_config_fields_keep_their_canonical_module_with_http_imported() {
	assert reflected_field_names[config.Cfg]() == ['name', 'n']
	cfg := json2.decode[config.Cfg]('{"name":"vails","n":3}')!
	assert cfg.name == 'vails'
	assert cfg.n == 3
	assert json2.encode(cfg).contains('"name":"vails"')
}

fn test_checked_value_reflection_survives_callee_import_alias() {
	value := config.Cfg{ name: 'canonical', n: 3 }
	assert generichelper.value_field_names(value) == ['name', 'n']
	names := generichelper.value_method_names(value)
	assert 'canonical_method' in names
	assert 'alias_method' !in names
}

fn test_request_proxy_can_be_interpolated_outside_net_http() {
	req := http.Request{}
	assert '${req.proxy}' == '&nil'
}

fn test_http_proxy_can_be_interpolated_outside_net_http() ! {
	proxy := http.new_http_proxy('http://user:pass@localhost:8888')!
	req := http.Request{
		proxy: proxy
	}
	assert '${req.proxy}' == '&http://user:pass@localhost:8888'
}

fn cookie_same_site(cookie http.Cookie) http.SameSite {
	return cookie.same_site
}

fn test_short_enum_syntax_across_module() {
	header := http.new_header_from_map({
		.content_type: 'application/json'
	})

	println(header)
	assert true
}

fn test_short_enum_syntax_in_collapsed_struct_call_across_module() {
	assert cookie_same_site(same_site: .same_site_lax_mode) == .same_site_lax_mode
}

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
