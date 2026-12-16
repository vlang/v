module veb

import net.http
import net.urllib

const issue_20757_allowed_origin = 'https://vlang.io'
const issue_20757_route = '/before_request'
const issue_20757_secret_key = 'secretkey'

struct Issue20757Context {
	Context
}

fn (mut ctx Issue20757Context) before_request() {
	if ctx.req.url != issue_20757_route {
		return
	}
	ctx.set_custom_header('X-BEFORE-REQUEST', 'true') or {}
	key := ctx.get_header(.authorization) or { 'Basic none' }
	if key != 'Basic ${issue_20757_secret_key}' {
		ctx.request_error('Authorization failed')
	}
}

struct Issue20757App {
	Middleware[Issue20757Context]
}

@['/before_request']
fn (app &Issue20757App) authorized(mut ctx Issue20757Context) Result {
	return ctx.text('authorized')
}

fn new_issue_20757_context(auth_header string) Issue20757Context {
	mut header := http.new_header_from_map({
		http.CommonHeader.origin: issue_20757_allowed_origin
	})
	if auth_header != '' {
		header.add(.authorization, auth_header)
	}
	return Issue20757Context{
		Context: Context{
			req:   http.Request{
				method: .get
				url:    issue_20757_route
				header: header
			}
			query: {}
			form:  {}
			files: {}
			res:   http.Response{
				header: http.new_header()
			}
		}
	}
}

fn new_issue_20757_app() &Issue20757App {
	mut app := &Issue20757App{}
	app.use(cors[Issue20757Context](CorsOptions{
		origins:         [issue_20757_allowed_origin]
		allowed_methods: [.get]
	}))
	return app
}

fn test_before_request_still_runs_with_cors_middleware() {
	mut app := new_issue_20757_app()
	mut ctx := new_issue_20757_context('')
	routes := generate_routes[Issue20757App, Issue20757Context](app)!
	url := urllib.parse(issue_20757_route)!

	handle_route[Issue20757App, Issue20757Context](mut app, mut ctx, url, '', &routes)

	assert ctx.res.status_code == int(http.Status.bad_request)
	assert ctx.res.body == 'Authorization failed'
	assert ctx.res.header.get_custom('X-BEFORE-REQUEST')? == 'true'
}

fn test_before_request_can_allow_cors_request() {
	mut app := new_issue_20757_app()
	mut ctx := new_issue_20757_context('Basic ${issue_20757_secret_key}')
	routes := generate_routes[Issue20757App, Issue20757Context](app)!
	url := urllib.parse(issue_20757_route)!

	handle_route[Issue20757App, Issue20757Context](mut app, mut ctx, url, '', &routes)

	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'authorized'
	assert ctx.res.header.get_custom('X-BEFORE-REQUEST')? == 'true'
	assert ctx.res.header.get(.access_control_allow_origin)? == issue_20757_allowed_origin
}

const cov_cors_origin = 'https://cov.example'
const cov_cors_foreign_origin = 'https://foreign.example'

// cors_ctx builds a Context holding only the given request headers, so the CORS
// option methods can be driven without a server. `set_headers` writes to
// `ctx.res.header` and `validate_request` writes a body, both of which are
// readable afterwards.
fn cors_ctx(method http.Method, hdrs map[http.CommonHeader]string) Context {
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

fn test_cors_set_headers_wildcard_origin_echoes_the_caller_origin() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_foreign_origin
	})
	options := CorsOptions{
		origins:         ['*']
		allowed_methods: [.get, .post]
	}
	options.set_headers(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_origin, cov_cors_foreign_origin)
	assert_header(ctx.res.header, .vary, 'Origin, Access-Control-Request-Headers')
	assert_header(ctx.res.header, .access_control_allow_methods, 'GET, POST')
	assert_header_absent(ctx.res.header, .access_control_allow_credentials)
	assert ctx.res.status_code == 0
	assert ctx.res.body == ''
}

fn test_cors_set_headers_emits_every_configured_header() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins:           ['*']
		allowed_methods:   [.get, .post]
		allowed_headers:   ['X-Token', 'X-Other']
		expose_headers:    ['X-Secret']
		max_age:           600
		allow_credentials: true
	}
	options.set_headers(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_credentials, 'true')
	assert_header(ctx.res.header, .access_control_allow_headers, 'X-Token,X-Other')
	assert_header(ctx.res.header, .access_control_expose_headers, 'X-Secret')
	assert_header(ctx.res.header, .access_control_max_age, '600')
}

fn test_cors_set_headers_falls_back_to_the_safelisted_list() {
	mut ctx := cors_ctx(.options, {
		.origin:                         cov_cors_origin
		.access_control_request_headers: 'x-token'
	})
	options := CorsOptions{
		origins: [cov_cors_origin]
	}
	options.set_headers(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_headers, cors_safelisted_response_headers)
}

fn test_cors_set_headers_omits_allow_headers_without_the_request_header() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins: [cov_cors_origin]
	}
	options.set_headers(mut ctx)
	assert_header_absent(ctx.res.header, .access_control_allow_headers)
	assert_header_absent(ctx.res.header, .access_control_allow_methods)
	assert_header_absent(ctx.res.header, .access_control_max_age)
}

fn test_cors_set_headers_skips_an_unlisted_origin() {
	mut ctx := cors_ctx(.options, {
		.origin: cov_cors_foreign_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
	}
	options.set_headers(mut ctx)
	assert ctx.res.header.keys().len == 0
}

fn test_cors_set_headers_skips_a_request_without_an_origin() {
	mut ctx := cors_ctx(.options, {})
	options := CorsOptions{
		origins:         ['*']
		allowed_methods: [.get]
	}
	options.set_headers(mut ctx)
	assert ctx.res.header.keys().len == 0
}

fn test_cors_validate_request_accepts_a_listed_origin_and_method() {
	mut ctx := cors_ctx(.get, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get, .put]
	}
	assert options.validate_request(mut ctx)
	assert_header(ctx.res.header, .access_control_allow_origin, cov_cors_origin)
	assert_header(ctx.res.header, .vary, 'Origin, Access-Control-Request-Headers')
	assert ctx.res.status_code == 0
}

fn test_cors_validate_request_accepts_a_request_without_an_origin() {
	mut ctx := cors_ctx(.delete, {})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.header.keys().len == 0
}

fn test_cors_validate_request_rejects_an_unlisted_origin() {
	mut ctx := cors_ctx(.get, {
		.origin: cov_cors_foreign_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.forbidden)
	assert ctx.res.body == 'invalid CORS origin'
	assert_header(ctx.res.header, .content_type, 'text/plain')
}

fn test_cors_validate_request_rejects_an_unlisted_method() {
	mut ctx := cors_ctx(.post, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get, .put]
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.body == 'POST requests are not allowed'
	assert_header(ctx.res.header, .access_control_allow_origin, cov_cors_origin)
}

// An empty `allowed_methods` matches nothing, so every request that carries an
// allowed origin is refused with a 405 rather than being waved through.
fn test_cors_validate_request_rejects_every_method_when_none_are_listed() {
	mut ctx := cors_ctx(.delete, {
		.origin: cov_cors_origin
	})
	options := CorsOptions{
		origins: [cov_cors_origin]
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.method_not_allowed)
	assert ctx.res.body == 'DELETE requests are not allowed'
}

fn test_cors_validate_request_with_a_wildcard_header_allowlist_passes_any_header() {
	mut ctx := cors_ctx(.get, {
		.origin:     cov_cors_origin
		.user_agent: 'cov/1.0'
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['*']
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.status_code == 0
}

fn test_cors_validate_request_accepts_browser_headers_with_an_allowlist() {
	mut ctx := cors_ctx(.get, {
		.origin:     cov_cors_origin
		.user_agent: 'cov/1.0'
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['X-Token']
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.status_code == 0
	assert ctx.res.body == ''
}

fn test_cors_validate_request_matches_requested_headers_case_insensitively() {
	mut ctx := cors_ctx(.get, {
		.origin:                         cov_cors_origin
		.access_control_request_headers: ' x-ToKeN , CONTENT-TYPE '
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['X-Token', 'Content-Type']
	}
	assert options.validate_request(mut ctx)
	assert ctx.res.status_code == 0
}

fn test_cors_validate_request_rejects_an_unlisted_requested_header() {
	mut ctx := cors_ctx(.get, {
		.origin:                         cov_cors_origin
		.access_control_request_headers: 'x-token, X-Forbidden'
	})
	options := CorsOptions{
		origins:         [cov_cors_origin]
		allowed_methods: [.get]
		allowed_headers: ['X-Token']
	}
	assert !options.validate_request(mut ctx)
	assert ctx.res.status_code == int(http.Status.forbidden)
	assert ctx.res.body == 'invalid Header "X-Forbidden"'
}

// NOTE: `cors_safelisted_response_headers` names CORS-safelisted *response*
// headers, and it is what a preflight is told are the allowed *request*
// headers. Asserted as it stands.
fn test_cors_safelisted_response_headers_holds_the_fetch_safelist() {
	assert cors_safelisted_response_headers == 'Cache-Control,Content-Language,Content-Length,Content-Type,Expires,Last-Modified,Pragma'
}

// The secure_headers middleware sets defaults for browser responses.
struct SecureApp {
	Middleware[SecureContext]
}

struct SecureContext {
	Context
}

@['/page']
fn (app &SecureApp) page(mut ctx SecureContext) Result {
	return ctx.text('page')
}

// secure_ctx builds a Context whose response header the option methods can be
// driven against without a server.
fn secure_ctx() Context {
	return Context{
		req:   http.Request{
			method: .get
			url:    '/'
			header: http.new_header()
		}
		query: {}
		form:  {}
		files: {}
		res:   http.Response{
			header: http.new_header()
		}
	}
}

fn secure_header(header http.Header, name string) string {
	return header.get_custom(name) or { '' }
}

fn test_secure_headers_set_every_default() {
	mut ctx := secure_ctx()
	SecureHeadersOptions{}.set_headers(mut ctx)
	assert secure_header(ctx.res.header, 'Content-Security-Policy') == "default-src 'self'"
	assert secure_header(ctx.res.header, 'Strict-Transport-Security') == 'max-age=31536000; includeSubDomains'
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'SAMEORIGIN'
	assert secure_header(ctx.res.header, 'X-Content-Type-Options') == 'nosniff'
	assert secure_header(ctx.res.header, 'Referrer-Policy') == 'strict-origin-when-cross-origin'
}

fn test_secure_headers_honours_custom_values() {
	mut ctx := secure_ctx()
	SecureHeadersOptions{
		content_security_policy: "default-src 'self' https://cdn.example"
		x_frame_options:         'DENY'
	}.set_headers(mut ctx)
	assert secure_header(ctx.res.header, 'Content-Security-Policy') == "default-src 'self' https://cdn.example"
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'DENY'
}

fn test_secure_headers_empty_disables_only_that_header() {
	// An empty option must be a working setup, not a broken one: the disabled
	// header stays absent and every other default is still set.
	mut ctx := secure_ctx()
	SecureHeadersOptions{
		strict_transport_security: ''
	}.set_headers(mut ctx)
	assert secure_header(ctx.res.header, 'Strict-Transport-Security') == ''
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'SAMEORIGIN'
	assert secure_header(ctx.res.header, 'X-Content-Type-Options') == 'nosniff'
}

fn test_secure_headers_yields_to_a_value_the_handler_sets() {
	// In a request the middleware runs before the handler, so the handler's
	// value must survive: the default goes on first, then the handler's.
	mut ctx := secure_ctx()
	SecureHeadersOptions{}.set_headers(mut ctx)
	ctx.res.header.set_custom('Content-Security-Policy', "script-src 'none'") or {
		assert false, 'test setup failed: ${err}'
	}
	assert secure_header(ctx.res.header, 'Content-Security-Policy') == "script-src 'none'"
	// ...and the headers the handler did not touch keep their defaults.
	assert secure_header(ctx.res.header, 'X-Frame-Options') == 'SAMEORIGIN'
}

fn test_secure_headers_middleware_lets_the_request_continue() {
	// The middleware must not answer or stop the chain: the handler still runs
	// and its body reaches the client with the headers attached.
	mut app := SecureApp{}
	app.use(secure_headers[SecureContext]())
	ctx := render_request[SecureApp, SecureContext](mut app, http.Request{
		method: .get
		url:    '/page'
	}) or { panic(err) }
	assert ctx.res.status_code == int(http.Status.ok)
	assert ctx.res.body == 'page'
	assert secure_header(ctx.res.header, 'X-Content-Type-Options') == 'nosniff'
}
