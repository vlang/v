module veb

import net.http
import strings

// Keep these ownership checks active with -prod, which removes assert statements.
fn test_response_writer_contract_in_production_builds() {
	payload := 'production-body\x00'.repeat(1024)
	mut source := Context{}
	source.text(payload)
	retained := source.res.body
	mut writer := Context{}
	writer.preserve_for_response_writer(mut source)
	if writer.res.body != payload {
		panic('response writer lost its body')
	}
	shares := writer.res.body.str == retained.str
	if shares != response_body_can_share_gc_buffer() {
		panic('response writer used the wrong ownership mode')
	}
	writer.release_response_body()
	gc_collect()
	if retained != payload || source.res.body != payload {
		panic('response writer invalidated a retained application body')
	}
}

fn test_response_writer_moves_owned_body_and_keeps_input_copy() {
	payload := 'a\x00b' + 'x'.repeat(8192)
	mut source := Context{}
	source.text(payload)
	owned := source.res.body.str
	assert owned != payload.str
	mut writer := Context{}
	writer.preserve_for_response_writer(mut source)
	if response_body_can_share_gc_buffer() {
		assert writer.res.body.str == owned
	}
	assert writer.res.body == payload
	assert source.res.body == payload
	assert source.owned_response_body == unsafe { nil }
	assert writer.owned_response_body == unsafe { nil }
	gc_collect()
	assert writer.res.bytestr().ends_with(payload)
	writer.release_response_body()
	assert source.res.body == payload
}

fn test_response_writer_keeps_independent_headers_and_file_path() {
	mut source := Context{}
	source.req.header = http.new_header_from_map({
		http.CommonHeader.connection: 'keep-alive'
	})
	source.res.header.add(.set_cookie, 'a=1')
	source.res.header.add(.set_cookie, 'b=2')
	source.res.set_status(.created)
	source.return_file = '/tmp/owned-response-file'.clone()
	source.text('owned')
	mut writer := Context{}
	writer.preserve_for_response_writer(mut source)
	source.res.header.set(.set_cookie, 'changed')
	source.req.header.set(.connection, 'close')
	source.return_file = ''
	assert writer.res.status_code == 201
	assert writer.res.header.values(.set_cookie) == ['a=1', 'b=2']
	assert writer.req.header.get(.connection) or { '' } == 'keep-alive'
	assert writer.return_file == '/tmp/owned-response-file'
	writer.release_response_body()
}

fn test_response_writer_empty_and_large_bodies() {
	for size in [0, 1, 1024 * 1024] {
		payload := strings.repeat(`z`, size)
		mut source := Context{}
		source.text(payload)
		owned := source.res.body.str
		mut writer := Context{}
		writer.preserve_for_response_writer(mut source)
		assert writer.res.body.len == size
		assert writer.res.body == payload
		if size > 0 {
			if response_body_can_share_gc_buffer() {
				assert writer.res.body.str == owned
			}
		}
		assert source.res.body == payload
		writer.release_response_body()
	}
}

fn test_response_writer_self_handoff_keeps_body() {
	mut ctx := Context{}
	ctx.text('same-owner')
	owned := ctx.res.body.str
	ctx.preserve_for_response_writer(mut ctx)
	assert ctx.res.body == 'same-owner'
	if response_body_can_share_gc_buffer() {
		assert ctx.res.body.str == owned
	} else {
		assert ctx.res.body.str != owned
	}
	ctx.release_response_body()
}

fn test_response_writer_clones_untracked_and_replaced_buffers() {
	for replaced in [false, true] {
		mut source := Context{}
		if replaced { source.text('previous owned response') }
		borrowed := 'borrowed'.repeat(32)
		source.res.body = borrowed
		mut writer := Context{}
		writer.preserve_for_response_writer(mut source)
		assert writer.res.body == borrowed
		assert writer.res.body.str != borrowed.str
		assert source.res.body == borrowed
		writer.release_response_body()
	}
}

fn test_response_writer_clones_a_slice_replacing_owned_body() {
	mut source := Context{}
	source.text('prefix:payload')
	source.res.body = source.res.body[7..]
	mut writer := Context{}
	writer.preserve_for_response_writer(mut source)
	assert writer.res.body == 'payload'
	assert writer.res.body.str != source.res.body.str
	writer.release_response_body()
	// The original allocation remains a managed source reference here.
}

fn test_response_writer_preserves_other_body_alias_after_write() {
	payload := 'retained:'.repeat(1024)
	mut source := Context{}
	source.text(payload)
	retained := source.res.body
	mut writer := Context{}
	writer.preserve_for_response_writer(mut source)
	assert writer.shared_response_body == response_body_can_share_gc_buffer()
	writer.release_response_body()
	mut churn := []string{}
	for _ in 0 .. 1000 { churn << 'overwrite'.repeat(1024) }
	gc_collect()
	assert retained == payload
	assert source.res.body == '' || source.res.body == payload
}

fn test_response_writer_releases_retained_owner_after_body_replacement() {
	mut source := Context{}
	source.text('old-owned-body'.repeat(1024))
	if response_body_can_share_gc_buffer() {
		assert source.owned_response_body == source.res.body.str
	}
	source.res.body = 'replacement'
	gc_collect()
	mut writer := Context{}
	writer.preserve_for_response_writer(mut source)
	assert writer.res.body == 'replacement'
	assert source.res.body == 'replacement'
	assert !writer.shared_response_body
	assert source.owned_response_body == unsafe { nil }
	assert writer.owned_response_body == unsafe { nil }
	writer.release_response_body()
}

struct MiddlewareLifetimeContext {
	Context
}

@[heap]
struct MiddlewareLifetimeApp {
	Middleware[MiddlewareLifetimeContext]
}

fn (mut app MiddlewareLifetimeApp) lookup(mut ctx MiddlewareLifetimeContext) bool {
	mut rows := []string{cap: 128}
	for i in 0 .. 128 {
		rows << '${ctx.req.url}:${i}:allocated before rejection'
	}
	_ = rows.len
	return true
}

fn (mut app MiddlewareLifetimeApp) reject_posts(mut ctx MiddlewareLifetimeContext) bool {
	if ctx.req.method == .post {
		ctx.res.set_status(.forbidden)
		ctx.res.header.add(.set_cookie, 'first=1')
		ctx.res.header.add_custom('X-Between-Cookies', 'yes') or { panic(err) }
		ctx.res.header.add(.set_cookie, 'second=2')
		ctx.res.header.add_custom('X-Rejected-By', 'middleware') or { panic(err) }
		ctx.text('Forbidden')
		return false
	}
	return true
}

@['/'; get; post]
fn (mut app MiddlewareLifetimeApp) index(mut ctx MiddlewareLifetimeContext) Result {
	return ctx.text('ok')
}

fn test_middleware_terminated_response_survives_after_handler_returns() {
	mut app := &MiddlewareLifetimeApp{}
	app.use(handler: app.lookup)
	app.use(handler: app.reject_posts)
	routes := generate_routes[MiddlewareLifetimeApp, MiddlewareLifetimeContext](app) or {
		panic(err)
	}
	controllers_sorted := check_duplicate_routes_in_controllers[MiddlewareLifetimeApp](app, routes) or {
		panic(err)
	}
	params := RequestParams{
		global_app:         unsafe { voidptr(app) }
		controllers_sorted: controllers_sorted
		routes:             &routes
	}
	req := http.Request{
		method: .post
		url:    '/'
		data:   'x=1'
		header: http.new_custom_header_from_map({
			'Host':           '127.0.0.1'
			'Content-Length': '3'
		}) or { panic(err) }
	}
	completed_context := handle_request_and_route[MiddlewareLifetimeApp, MiddlewareLifetimeContext](mut app,
		req, 0, params)
	mut churn := []string{cap: 512}
	for i in 0 .. 512 {
		churn << 'after route ${i}'
	}
	_ = churn.len
	gc_collect()
	raw := completed_context.res.bytestr()
	assert raw.starts_with('HTTP/1.1 403 Forbidden\r\n'), raw
	assert raw.contains('X-Rejected-By: middleware\r\n'), raw
	assert raw.contains('X-Between-Cookies: yes\r\n'), raw
	assert raw.count('Set-Cookie: first=1\r\n') == 1, raw
	assert raw.count('Set-Cookie: second=2\r\n') == 1, raw
	assert raw.count('Set-Cookie:') == 2, raw
	assert raw.ends_with('\r\n\r\nForbidden'), raw
}

struct MiddlewareAliasContext {
mut:
	steps []string
}

struct MiddlewareAliasCounter {
mut:
	calls int
}

fn middleware_alias_first(mut ctx MiddlewareAliasContext) bool {
	ctx.steps << 'first'
	return true
}

fn middleware_alias_stop(mut ctx MiddlewareAliasContext) bool {
	ctx.steps << 'stop'
	return false
}

fn middleware_alias_last(mut ctx MiddlewareAliasContext) bool {
	ctx.steps << 'last'
	return true
}

fn middleware_alias_count(mut ctx MiddlewareAliasCounter) bool {
	ctx.calls++
	return true
}

fn middleware_alias_after(mut ctx MiddlewareAliasContext) bool {
	ctx.steps << 'after'
	return true
}

fn invoke_middleware_alias[T](handler MiddlewareHandler[T], mut ctx T) bool {
	return handler(mut ctx)
}

fn test_middleware_handler_alias_preserves_mutable_context_types() {
	mut ctx := MiddlewareAliasContext{}
	mut counter := MiddlewareAliasCounter{}
	first := MiddlewareHandler[MiddlewareAliasContext](middleware_alias_first)
	count := MiddlewareHandler[MiddlewareAliasCounter](middleware_alias_count)

	assert invoke_middleware_alias[MiddlewareAliasContext](first, mut ctx)
	assert invoke_middleware_alias[MiddlewareAliasCounter](count, mut counter)
	assert invoke_middleware_alias[MiddlewareAliasContext](first, mut ctx)
	assert ctx.steps == ['first', 'first']
	assert counter.calls == 1
}

fn test_middleware_handler_alias_round_trips_through_voidptr() {
	mut ctx := MiddlewareAliasContext{}
	mut counter := MiddlewareAliasCounter{}

	// Exercise the same generic alias cast used by validate_middleware.
	first := MiddlewareHandler[MiddlewareAliasContext](voidptr(middleware_alias_first))
	count := MiddlewareHandler[MiddlewareAliasCounter](voidptr(middleware_alias_count))
	assert first(mut ctx)
	assert count(mut counter)
	assert ctx.steps == ['first']
	assert counter.calls == 1
}

fn test_middleware_handler_alias_empty_chain_continues() {
	mut ctx := MiddlewareAliasContext{}
	assert validate_middleware(mut ctx, []voidptr{})
	assert ctx.steps.len == 0
}

fn test_middleware_handler_alias_chain_stops_on_false() {
	mut ctx := MiddlewareAliasContext{}
	handlers := [voidptr(middleware_alias_first), voidptr(middleware_alias_stop),
		voidptr(middleware_alias_last)]
	assert !validate_middleware(mut ctx, handlers)
	assert ctx.steps == ['first', 'stop']
}

fn test_middleware_handler_alias_global_registration_keeps_order() {
	mut middleware := Middleware[MiddlewareAliasContext]{}
	middleware.use(handler: middleware_alias_first)
	middleware.use(handler: middleware_alias_last)
	middleware.use(handler: middleware_alias_after, after: true)
	mut ctx := MiddlewareAliasContext{}

	assert middleware.get_global_handlers().len == 2
	assert middleware.get_global_handlers_after().len == 1
	assert validate_middleware(mut ctx, middleware.get_global_handlers())
	assert ctx.steps == ['first', 'last']
	assert validate_middleware(mut ctx, middleware.get_global_handlers_after())
	assert ctx.steps == ['first', 'last', 'after']
}

fn test_middleware_handler_alias_route_registration_filters_methods() {
	mut middleware := Middleware[MiddlewareAliasContext]{}
	middleware.route_use('/alias', handler: middleware_alias_first, methods: [.get])
	middleware.route_use('/alias',
		handler: middleware_alias_last
		methods: [.get]
		after:   true
	)
	mut ctx := MiddlewareAliasContext{}
	handlers := middleware.get_handlers_for_route('/alias')
	after_handlers := middleware.get_handlers_for_route_after('/alias')

	assert handlers.len == 1
	assert after_handlers.len == 1
	assert get_handlers_for_method(handlers, .post).len == 0
	assert get_handlers_for_method(after_handlers, .post).len == 0
	assert validate_middleware(mut ctx, get_handlers_for_method(handlers, .get))
	assert validate_middleware(mut ctx, get_handlers_for_method(after_handlers, .get))
	assert ctx.steps == ['first', 'last']
}
