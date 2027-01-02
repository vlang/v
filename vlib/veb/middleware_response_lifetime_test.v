module veb

import net.http
import strings
import fasthttp
import os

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

// resp_ctx builds a Context whose request carries only the given headers. No
// socket is involved: `conn` stays nil and `client_fd` stays -1, which is the
// shape the response helpers have to tolerate when a handler runs without one.
fn resp_ctx(method http.Method, hdrs map[http.CommonHeader]string) Context {
	return Context{
		req:   http.Request{
			method: method
			url:    '/'
			header: http.new_header_from_map(hdrs)
		}
		query: {}
		form:  {}
		files: {}
		res:   http.Response{
			header: http.new_header()
		}
	}
}

fn assert_header(header http.Header, name http.CommonHeader, want string) {
	got := header.get(name) or {
		assert false, '${name} is missing, want "${want}"'
		return
	}
	assert got == want, '${name}: got "${got}", want "${want}"'
}

fn assert_header_absent(header http.Header, name http.CommonHeader) {
	if v := header.get(name) {
		assert false, '${name} should be absent, got "${v}"'
	}
}

fn test_user_agent_returns_the_request_header() {
	mut ctx := resp_ctx(.get, {
		.user_agent: 'cov/1.0'
	})
	assert ctx.user_agent() == 'cov/1.0'
}

fn test_user_agent_is_empty_without_the_header() {
	ctx := resp_ctx(.get, {})
	assert ctx.user_agent() == ''
}

fn test_get_custom_header_matches_the_name_in_either_case() {
	mut ctx := resp_ctx(.get, {})
	ctx.req.header.add_custom('X-Cov-Thing', 'yes') or { assert false, err.msg() }
	assert assert_custom(ctx, 'X-Cov-Thing') == 'yes'
	assert assert_custom(ctx, 'x-cov-thing') == 'yes'
}

fn assert_custom(ctx &Context, name string) string {
	return ctx.get_custom_header(name) or { '<absent>' }
}

fn test_get_custom_header_is_none_for_an_absent_name() {
	ctx := resp_ctx(.get, {})
	if v := ctx.get_custom_header('X-Cov-Absent') {
		assert false, 'an absent header must be none, got "${v}"'
	}
}

fn test_send_response_to_client_sets_the_usual_response_headers() {
	mut ctx := resp_ctx(.get, {})
	ctx.html('<b>hi</b>')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == '<b>hi</b>'
	assert ctx.res.http_version == '1.1'
	assert_header(ctx.res.header, .content_type, 'text/html')
	assert_header(ctx.res.header, .content_length, '9')
	assert_header(ctx.res.header, .server, 'veb')
	assert ctx.done
}

fn test_send_response_to_client_prefers_an_explicitly_set_content_type() {
	mut ctx := resp_ctx(.get, {})
	ctx.set_content_type('application/xml')
	ctx.text('x')
	assert_header(ctx.res.header, .content_type, 'application/xml')
	assert_header(ctx.res.header, .content_length, '1')
}

fn test_send_response_to_client_keeps_a_preset_content_length() {
	mut ctx := resp_ctx(.get, {})
	ctx.res.header.set(.content_length, '999')
	ctx.html('<b>hi</b>')
	assert_header(ctx.res.header, .content_length, '999')
	assert_header(ctx.res.header, .content_type, 'text/html')
}

fn test_send_response_to_client_sets_connection_close_only_for_a_closing_client() {
	mut closing := resp_ctx(.get, {})
	closing.client_wants_to_close = true
	closing.html('bye')
	assert_header(closing.res.header, .connection, 'close')

	mut keeping := resp_ctx(.get, {})
	keeping.html('bye')
	assert_header_absent(keeping.res.header, .connection)
}

fn test_send_response_to_client_leaves_no_content_type_for_an_empty_mimetype() {
	mut ctx := resp_ctx(.get, {})
	ctx.no_content()
	assert ctx.res.status_code == int(http.Status.no_content)
	assert ctx.res.body == ''
	assert_header_absent(ctx.res.header, .content_length)
	assert_header_absent(ctx.res.header, .content_type)
}

fn test_send_response_to_client_omits_content_length_for_an_informational_status() {
	mut ctx := resp_ctx(.get, {})
	ctx.res.set_status(.processing)
	ctx.send_response_to_client('text/plain', 'x')
	assert ctx.res.status_code == int(http.Status.processing)
	assert_header_absent(ctx.res.header, .content_length)
}

fn test_send_response_to_client_keeps_a_preset_content_length_on_a_no_content_status() {
	mut ctx := resp_ctx(.get, {})
	ctx.res.header.set(.content_length, '0')
	ctx.no_content()
	assert_header(ctx.res.header, .content_length, '0')
}

fn test_send_response_to_client_drops_a_second_response_over_one_connection() {
	mut ctx := resp_ctx(.get, {})
	ctx.html('one')
	ctx.html('two')
	assert ctx.res.body == 'one'
	assert_header(ctx.res.header, .content_length, '3')
	assert ctx.res.status_code == int(http.Status.ok)
}

fn test_server_error_sets_500_and_the_message_as_the_body() {
	mut ctx := resp_ctx(.get, {})
	ctx.server_error('boom')
	assert ctx.res.status_code == int(http.Status.internal_server_error)
	assert ctx.res.body == 'boom'
	assert_header(ctx.res.header, .content_type, 'text/plain')
	assert_header(ctx.res.header, .content_length, '4')
}

fn test_server_error_after_a_finished_response_leaves_the_first_body() {
	mut ctx := resp_ctx(.get, {})
	ctx.html('<b>hi</b>')
	ctx.server_error('boom')
	assert ctx.res.status_code == int(http.Status.internal_server_error)
	assert ctx.res.body == '<b>hi</b>'
	assert_header(ctx.res.header, .content_length, '9')
}

fn test_server_error_with_status_uses_the_status_it_is_given() {
	mut ctx := resp_ctx(.get, {})
	ctx.server_error_with_status(.not_found)
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.body == 'Server error'

	mut teapot := resp_ctx(.get, {})
	teapot.server_error_with_status(.im_a_teapot)
	assert teapot.res.status_code == int(http.Status.im_a_teapot)
}

fn test_time_to_render_is_zero_before_the_page_has_started() {
	ctx := resp_ctx(.get, {})
	assert ctx.time_to_render() == 0
}

fn test_time_to_render_counts_from_the_started_tick() {
	ctx := Context{
		req:            http.Request{
			header: http.new_header()
		}
		res:            http.Response{
			header: http.new_header()
		}
		page_gen_start: 1000
	}
	assert ctx.time_to_render() > 1000
}

fn test_takeover_conn_marks_the_context_and_leaves_the_response_unsent() {
	mut ctx := resp_ctx(.get, {})
	ctx.takeover_conn()
	assert ctx.takeover_mode == .manual
	assert ctx.conn == unsafe { nil }
	assert !ctx.done
	assert ctx.res.status_code == 0
}

fn test_takeover_conn_reusable_marks_the_context_as_reusable() {
	mut ctx := resp_ctx(.get, {})
	ctx.takeover_conn_reusable()
	assert ctx.takeover_mode == .reusable
	assert ctx.conn == unsafe { nil }
	assert !ctx.done
}

fn test_takeover_header_keeps_the_header_of_the_first_takeover() {
	mut ctx := resp_ctx(.get, {})
	ctx.set_header(.vary, 'Origin')
	ctx.takeover_conn_reusable()
	assert ctx.takeover_header().render() == ''
	ctx.takeover_conn()
	ctx.set_header(.vary, 'Accept')
	ctx.takeover_conn()
	mut header := ctx.takeover_header()
	assert header.render() == 'Vary: Origin\r\n'
	header.delete(.vary)
	assert ctx.takeover_header().render() == 'Vary: Origin\r\n'
	assert ctx.res.header.render() == 'Vary: Accept\r\n'
}

// A handler may answer with `!veb.Result`, not only `veb.Result`.
//
// A handler that can fail used to have two bad choices: hand-roll
// `ctx.res.set_status(...); return ctx.text(...)` in every fallible path, or
// not compile at all. A `!veb.Result` handler answers by returning the value
// and declines by returning an error, which the dispatcher turns into a JSON
// envelope. When the handler already chose a status, it is kept, so 4xx stays
// in the handler's hands; otherwise the envelope is a 500.

struct FallibleApp {}

struct FallibleContext {
	Context
}

@['/fine']
fn (app &FallibleApp) fine(mut ctx FallibleContext) !Result {
	return ctx.text('all good')
}

@['/broken']
fn (app &FallibleApp) broken(mut _ctx FallibleContext) !Result {
	return error('the disk is on fire')
}

@['/missing']
fn (app &FallibleApp) missing(mut ctx FallibleContext) !Result {
	ctx.res.set_status(.not_found)
	return error('no such thing')
}

@['/plain']
fn (app &FallibleApp) plain(mut ctx FallibleContext) Result {
	return ctx.text('still plain')
}

// fallible_request renders one path through the dispatcher.
fn fallible_request(url string) &Context {
	mut app := FallibleApp{}
	return render_request[FallibleApp, FallibleContext](mut app, http.Request{
		method: .get
		url:    url
	}) or { panic(err) }
}

fn test_a_returned_value_answers_200() {
	ctx := fallible_request('/fine')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'all good'
}

fn test_a_returned_error_answers_500_with_a_json_envelope() {
	ctx := fallible_request('/broken')
	assert ctx.res.status_code == int(http.Status.internal_server_error)
	assert ctx.res.body.contains('the disk is on fire')
}

fn test_a_status_the_handler_chose_is_kept() {
	// The handler set 404 before declining, so the envelope carries the
	// handler's status rather than a 500.
	ctx := fallible_request('/missing')
	assert ctx.res.status_code == int(http.Status.not_found)
	assert ctx.res.body.contains('no such thing')
}

fn test_a_plain_result_handler_is_unaffected() {
	ctx := fallible_request('/plain')
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'still plain'
}

struct CompressionEligibilityContext {
	Context
}

// Pure unit tests for the compression eligibility helpers in middleware.v.
// No network involved.
fn test_client_accepts_encoding_plain() {
	assert client_accepts_encoding('gzip', 'gzip') == true
	assert client_accepts_encoding('gzip, zstd, br', 'zstd') == true
	assert client_accepts_encoding('gzip, zstd, br', 'gzip') == true
}

fn test_client_accepts_encoding_no_match() {
	assert client_accepts_encoding('br', 'gzip') == false
	assert client_accepts_encoding('br', 'zstd') == false
	assert client_accepts_encoding('', 'gzip') == false
}

fn test_client_accepts_encoding_q_zero_refuses() {
	assert client_accepts_encoding('gzip;q=0', 'gzip') == false
	assert client_accepts_encoding('gzip; q=0', 'gzip') == false
	assert client_accepts_encoding('gzip;\tq=0', 'gzip') == false
	assert client_accepts_encoding('gzip; \tq=0.00\t', 'gzip') == false
	assert client_accepts_encoding('gzip;q=0.00', 'gzip') == false
	assert client_accepts_encoding('gzip;q=0, zstd', 'gzip') == false
	assert client_accepts_encoding('gzip;q=0, zstd', 'zstd') == true
}

fn test_client_accepts_encoding_positive_q_accepts() {
	assert client_accepts_encoding('gzip;q=0.5', 'gzip') == true
	assert client_accepts_encoding('gzip;q=1', 'gzip') == true
}

fn test_client_accepts_encoding_wildcard() {
	assert client_accepts_encoding('*', 'gzip') == true
	assert client_accepts_encoding('*;q=0.8', 'zstd') == true
	assert client_accepts_encoding('*;q=0', 'gzip') == false
	// An explicit entry wins over `*`.
	assert client_accepts_encoding('gzip;q=0, *;q=1', 'gzip') == false
	assert client_accepts_encoding('*;q=1, gzip;q=0', 'gzip') == false
	assert client_accepts_encoding('br, *;q=1', 'gzip') == true
}

fn test_client_accepts_encoding_case_insensitive() {
	assert client_accepts_encoding('GZip', 'gzip') == true
	assert client_accepts_encoding('ZSTD', 'zstd') == true
	assert client_accepts_encoding('  gzip  ', 'gzip') == true
}

fn test_compressible_content_type() {
	assert compressible_content_type('text/plain') == true
	assert compressible_content_type('text/html; charset=utf-8') == true
	assert compressible_content_type('application/json') == true
	assert compressible_content_type('Application/JSON; charset=utf-8') == true
	assert compressible_content_type('application/javascript') == true
	assert compressible_content_type('image/svg+xml') == true
	assert compressible_content_type('application/xml') == true
	// Untyped responses keep the previous behavior.
	assert compressible_content_type('') == true
}

fn test_incompressible_content_type() {
	assert compressible_content_type('image/png') == false
	assert compressible_content_type('image/jpeg') == false
	assert compressible_content_type('application/octet-stream') == false
	assert compressible_content_type('application/zip') == false
	assert compressible_content_type('application/pdf') == false
	assert compressible_content_type('video/mp4') == false
}

fn test_response_allows_body() {
	assert response_allows_body(200) == true
	assert response_allows_body(404) == true
	assert response_allows_body(500) == true
	assert response_allows_body(101) == false
	assert response_allows_body(204) == false
	assert response_allows_body(205) == false
	assert response_allows_body(304) == false
}

fn test_min_compression_body_bytes_is_viltrum_compatible() {
	assert min_compression_body_bytes == 256
}

const fixture_identity_offers = ['', 'br', 'gzip;\tq=0, zstd;q=0']!

fn test_encode_auto_identity_preserves_vary_fields() {
	for offer in fixture_identity_offers {
		mut ctx := CompressionEligibilityContext{}
		ctx.req.header.set(.accept_encoding, offer)
		ctx.res.body = 'compressible content '.repeat(100)
		ctx.res.header.set(.content_type, 'text/plain')
		ctx.res.header.add(.vary, 'Origin')
		ctx.res.header.add(.vary, 'Accept-Language')
		original := ctx.res.body
		middleware := encode_auto[CompressionEligibilityContext]()
		assert middleware.handler(mut ctx)
		assert ctx.res.body == original
		assert !ctx.res.header.contains(.content_encoding)
		assert ctx.res.header.values(.vary) == ['Origin', 'Accept-Language', 'Accept-Encoding']
	}
}

const fixture_vary_values = ['Origin', 'Origin, aCcEpT-EnCoDiNg', '*']!

fn test_compression_preserves_existing_vary_and_avoids_duplicates() {
	for vary in fixture_vary_values {
		mut ctx := Context{}
		ctx.req.header = http.new_header(key: .accept_encoding, value: 'gzip')
		ctx.res.body = 'compressible content '.repeat(100)
		ctx.res.header.set(.content_type, 'text/plain')
		ctx.res.header.set(.vary, vary)
		assert !send_compressed_response(mut ctx, .gzip)
		expected := if vary == 'Origin' { [vary, 'Accept-Encoding'] } else { [vary] }
		assert ctx.res.header.values(.vary) == expected
	}
}

const fixture_identity_etags = ['"identity"', 'W/"identity"']!

fn test_compression_weakens_identity_etag() {
	for etag in fixture_identity_etags {
		mut ctx := Context{}
		ctx.req.header.set(.accept_encoding, 'gzip')
		ctx.res.body = 'compressible content '.repeat(100)
		ctx.res.header.set(.etag, etag)
		assert !send_compressed_response(mut ctx, .gzip)
		assert (ctx.res.header.get(.etag) or { '' }) == 'W/"identity"'
	}
}

fn test_compression_combines_repeated_encoding_fields() {
	for middleware in [encode_auto[CompressionEligibilityContext](),
		encode_gzip[CompressionEligibilityContext](), encode_zstd[CompressionEligibilityContext]()] {
		mut ctx := CompressionEligibilityContext{}
		ctx.req.header.add(.accept_encoding, '*')
		ctx.req.header.add(.accept_encoding, 'gzip;\tq=0, zstd;q=0')
		ctx.res.body = 'compressible content '.repeat(100)
		original := ctx.res.body
		assert middleware.handler(mut ctx)
		assert ctx.res.body == original
		assert !ctx.res.header.contains(.content_encoding)
	}
}

fn test_encode_auto_combines_repeated_fields_before_selecting_encoding() {
	for refused, expected in {
		'zstd;q=0': 'gzip'
		'gzip;q=0': 'zstd'
	} {
		mut ctx := CompressionEligibilityContext{}
		ctx.req.header.add(.accept_encoding, '*')
		ctx.req.header.add(.accept_encoding, refused)
		ctx.res.body = 'compressible content '.repeat(100)
		middleware := encode_auto[CompressionEligibilityContext]()
		assert !middleware.handler(mut ctx)
		assert (ctx.res.header.get(.content_encoding) or { '' }) == expected
	}
}

struct WorkerWriterContext {
	Context
}

@[heap]
struct WorkerWriterApp {
mut:
	retained []&WorkerWriterContext
	routes   map[string]Route
	active   int
	begins   int
	ends     int
}

fn (mut app WorkerWriterApp) before_handle_request(_req http.Request) {
	if app.active != 0 { panic('worker started overlapping dispatch') }
	app.active++
	app.begins++
}

fn (mut app WorkerWriterApp) after_handle_request(_req http.Request) {
	if app.active != 1 { panic('worker ended an inactive dispatch') }
	app.active--
	app.ends++
}

@['/:path...'; get]
fn (mut app WorkerWriterApp) index(mut ctx WorkerWriterContext, raw_path string) Result {
	if app.active != 1 { panic('handler ran outside request activity hooks') }
	path := raw_path.trim_left('/')
	app.retained << &ctx
	ctx.form['saved'] = path
	ctx.res.header.add(.set_cookie, 'first=' + path)
	ctx.res.header.add(.set_cookie, 'second=' + path)
	if path == 'file' {
		return ctx.file(os.join_path(os.dir(@FILE), 'tests', 'testdata', 'root.txt'))
	}
	if path == 'panic' { panic('worker writer panic fixture') }
	result := ctx.text('reply:' + path)
	if path == 'manual' { ctx.takeover_mode = .manual }
	if path == 'reusable' { ctx.takeover_mode = .reusable }
	return result
}

fn worker_writer_params(mut app WorkerWriterApp) RequestParams {
	app.routes = generate_routes[WorkerWriterApp, WorkerWriterContext](app) or { panic(err) }
	return RequestParams{ global_app: unsafe { voidptr(&app) }, routes: &app.routes }
}

fn worker_writer_append(params &RequestParams, state voidptr, path string, close bool) ([]u8, fasthttp.ResponseControl) {
	connection := if close { 'close' } else { 'keep-alive' }
	raw := 'GET /${path} HTTP/1.1\r\nHost: localhost\r\nConnection: ${connection}\r\n\r\n'
	mut out := []u8{}
	mut ctl := fasthttp.ResponseControl{}
	step := parallel_append_handler[WorkerWriterApp, WorkerWriterContext](fasthttp.HttpRequest{
		buffer:         raw.bytes()
		client_conn_fd: -1
		user_data:      unsafe { voidptr(params) }
	}, mut out, state, mut ctl)
	assert step == .done
	return out, ctl
}

fn assert_worker_writer_empty(state &ResponseWriterState) {
	assert !state.busy
	// Cleared storage deliberately has no initialized map headers; inspect raw
	// bytes instead of calling Context/map operations before the next request.
	data := unsafe { &u8(&state.context) }
	for i in 0 .. int(sizeof(Context)) {
		assert unsafe { data[i] } == 0
	}
}

fn test_worker_writer_reuse_preserves_escaped_application_contexts() {
	state_ptr := make_response_writer_state[WorkerWriterApp]()
	if !response_writer_state_enabled[WorkerWriterApp]() {
		assert state_ptr == unsafe { nil }
		return
	}
	state := unsafe { &ResponseWriterState(state_ptr) }
	mut app := &WorkerWriterApp{}
	params := worker_writer_params(mut app)
	for i in 0 .. 32 {
		path := 'request-${i}'
		out, ctl := worker_writer_append(&params, state_ptr, path, i % 2 == 1)
		assert ctl.should_close == (i % 2 == 1)
		wire := out.bytestr()
		assert wire.ends_with('reply:' + path)
		assert wire.count('Set-Cookie:') == 2
		assert_worker_writer_empty(state)
	}
	gc_collect()
	for i, ctx in app.retained {
		assert voidptr(ctx) != state_ptr
		assert ctx.req.url == '/request-${i}'
		assert ctx.form['saved'] == 'request-${i}'
		assert ctx.res.body == 'reply:request-${i}'
		assert ctx.res.header.values(.set_cookie) == ['first=request-${i}', 'second=request-${i}']
	}
}

fn test_worker_writer_clears_after_parse_errors_and_takeovers() {
	state_ptr := make_response_writer_state[WorkerWriterApp]()
	if state_ptr == unsafe { nil } { return }
	state := unsafe { &ResponseWriterState(state_ptr) }
	mut app := &WorkerWriterApp{}
	params := worker_writer_params(mut app)
	mut out := []u8{}
	mut ctl := fasthttp.ResponseControl{}
	step := parallel_append_handler[WorkerWriterApp, WorkerWriterContext](fasthttp.HttpRequest{
		buffer:    'bad request\r\n\r\n'.bytes()
		user_data: unsafe { voidptr(&params) }
	}, mut out, state_ptr, mut ctl)
	assert step == .close
	assert ctl.should_close
	assert_worker_writer_empty(state)
	// A valid HTTP head with invalid JSON returns a separate error Context.
	// The pool slot is unused here; freeing the error response must use identity,
	// never a structural comparison against the deliberately cleared slot.
	head := 'POST /normal HTTP/1.1\r\nHost: localhost\r\nContent-Type: application/json\r\nContent-Length: 1\r\n\r\n'
	mut invalid_out := []u8{}
	mut invalid_ctl := fasthttp.ResponseControl{}
	invalid_step := parallel_append_handler[WorkerWriterApp, WorkerWriterContext](fasthttp.HttpRequest{
		buffer:    (head + '{').bytes()
		body:      fasthttp.Slice{ start: head.len, len: 1 }
		user_data: unsafe { voidptr(&params) }
	}, mut invalid_out, state_ptr, mut invalid_ctl)
	assert invalid_step == .done
	assert invalid_out.bytestr().starts_with('HTTP/1.1 400')
	assert_worker_writer_empty(state)
	panic_out, _ := worker_writer_append(&params, state_ptr, 'panic', false)
	assert panic_out.bytestr().starts_with('HTTP/1.1 500')
	assert_worker_writer_empty(state)
	for mode in ['manual', 'reusable', 'file', 'normal'] {
		wire, control := worker_writer_append(&params, state_ptr, mode, true)
		if mode == 'manual' {
			assert control.takeover_mode == .manual
		} else if mode == 'reusable' {
			assert control.takeover_mode == .reusable
		} else if mode == 'file' {
			assert control.file_path.ends_with('root.txt')
		} else {
			assert wire.bytestr().ends_with('reply:normal')
		}
		assert_worker_writer_empty(state)
	}
	gc_collect()
	for ctx in app.retained {
		assert ctx.req.url != ''
	}
}

fn test_busy_writer_slot_falls_back_without_overwriting_outer_request() {
	state_ptr := make_response_writer_state[WorkerWriterApp]()
	if state_ptr == unsafe { nil } { return }
	mut state := unsafe { &ResponseWriterState(state_ptr) }
	state.busy = true
	state.context.res.body = 'outer sentinel'
	mut app := &WorkerWriterApp{}
	params := worker_writer_params(mut app)
	out, _ := worker_writer_append(&params, state_ptr, 'nested', false)
	assert out.bytestr().ends_with('reply:nested')
	assert state.busy
	assert state.context.res.body == 'outer sentinel'
	state.busy = false
	state.context.res.body = ''
}

struct WorkerWriterControllerApp {
	Controller
}

fn test_controller_writer_storage_is_disabled() {
	assert !response_writer_state_enabled[WorkerWriterControllerApp]()
	assert make_response_writer_state[WorkerWriterControllerApp]() == unsafe { nil }
}

fn test_render_request_retains_independent_heap_snapshots() {
	mut app := &WorkerWriterApp{}
	first := render_request[WorkerWriterApp, WorkerWriterContext](mut app, http.Request{ url: '/first' }) or { panic(err) }
	second := render_request[WorkerWriterApp, WorkerWriterContext](mut app, http.Request{ url: '/second' }) or { panic(err) }
	gc_collect()
	assert voidptr(first) != voidptr(second)
	assert first.res.body == 'reply:first'
	assert second.res.body == 'reply:second'
	assert app.retained[0].res.body == 'reply:first'
}

fn worker_writer_job(label int) int {
	state := make_response_writer_state[WorkerWriterApp]()
	mut app := &WorkerWriterApp{}
	params := worker_writer_params(mut app)
	for i in 0 .. 32 {
		path := 'worker-${label}-${i}'
		out, _ := worker_writer_append(&params, state, path, false)
		assert out.bytestr().ends_with('reply:' + path)
	}
	return app.retained.len
}

fn test_worker_writer_threads_keep_request_state_independent() {
	mut jobs := []thread int{cap: 4}
	for i in 0 .. 4 { jobs << spawn worker_writer_job(i) }
	for job in jobs {
		assert job.wait() == 32
	}
}

// Explicit checks also exercise slot reuse and retained contexts under -prod.
fn test_worker_writer_contract_in_production_builds() {
	state_ptr := make_response_writer_state[WorkerWriterApp]()
	mut app := &WorkerWriterApp{}
	params := worker_writer_params(mut app)
	for i in 0 .. 16 {
		path := 'production-${i}'
		out, ctl := worker_writer_append(&params, state_ptr, path, i % 2 == 1)
		if !out.bytestr().ends_with('reply:' + path) || ctl.should_close != (i % 2 == 1) {
			panic('worker writer returned the wrong response')
		}
	}
	if app.active != 0 || app.begins != 16 || app.ends != 16 {
		panic('worker writer did not balance request activity hooks')
	}
	gc_collect()
	for i, ctx in app.retained {
		if ctx.req.url != '/production-${i}' || ctx.res.body != 'reply:production-${i}' {
			panic('worker writer overwrote a retained application context')
		}
	}
	if state_ptr != unsafe { nil } {
		state := unsafe { &ResponseWriterState(state_ptr) }
		if state.busy || state.context.res.body != '' {
			panic('worker writer retained request state')
		}
	}
}

struct ResponseWriterWireContext {
	Context
}

@[heap]
struct ResponseWriterWireApp {
mut:
	retained string
}

fn response_writer_wire_payload() string { return 'wire\x00payload'.repeat(2048) }

fn (mut app ResponseWriterWireApp) index(mut ctx ResponseWriterWireContext) Result {
	ctx.res.header.add(.set_cookie, 'first=1')
	ctx.res.header.add(.set_cookie, 'second=2')
	result := ctx.text(response_writer_wire_payload())
	app.retained = ctx.res.body
	return result
}

fn test_append_writer_serializes_then_releases_context_without_invalidating_alias() {
	mut app := &ResponseWriterWireApp{}
	routes := generate_routes[ResponseWriterWireApp, ResponseWriterWireContext](app) or { panic(err) }
	controllers := check_duplicate_routes_in_controllers[ResponseWriterWireApp](app, routes) or { panic(err) }
	params := RequestParams{ global_app: unsafe { voidptr(app) }, routes: &routes, controllers_sorted: controllers }
	mut out := []u8{cap: 65536}
	for close in [false, true] {
		connection := if close { 'close' } else { 'keep-alive' }
		raw := 'GET / HTTP/1.1\r\nHost: localhost\r\nConnection: ${connection}\r\n\r\n'
		mut control := fasthttp.ResponseControl{}
		out.clear()
		step := parallel_append_handler[ResponseWriterWireApp, ResponseWriterWireContext](fasthttp.HttpRequest{
			buffer:         raw.bytes()
			client_conn_fd: -1
			user_data:      unsafe { voidptr(&params) }
		}, mut out, unsafe { nil }, mut control)
		assert step == .done
		assert control.should_close == close
		assert control.takeover_mode == .none
		wire := out.bytestr()
		assert wire.starts_with('HTTP/1.1 200 OK\r\n')
		assert wire.count('Set-Cookie:') == 2
		assert wire.ends_with(response_writer_wire_payload())
		mut churn := []string{}
		for _ in 0 .. 256 { churn << 'reuse'.repeat(4096) }
		gc_collect()
		assert app.retained == response_writer_wire_payload()
	}
}
