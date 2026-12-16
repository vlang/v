module veb

import net.http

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

fn test_encode_auto_identity_preserves_vary_fields() {
	for offer in ['', 'br', 'gzip;\tq=0, zstd;q=0'] {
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

fn test_compression_preserves_existing_vary_and_avoids_duplicates() {
	for vary in ['Origin', 'Origin, aCcEpT-EnCoDiNg', '*'] {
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

fn test_compression_weakens_identity_etag() {
	for etag in ['"identity"', 'W/"identity"'] {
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
