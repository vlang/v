// vtest build: !windows // fasthttp.Server.run is not implemented on windows yet
import time
import net.http
import net.html
import os
import veb
import veb.csrf

const sport = 12385
const localserver = '127.0.0.1:${sport}'
const exit_after_time = 12000 // milliseconds

const session_id_cookie_name = 'session_id'
const csrf_config = &csrf.CsrfConfig{
	secret:         'my-256bit-secret'
	allowed_hosts:  ['*']
	session_cookie: session_id_cookie_name
}

const allowed_origin = 'example.com'
const csrf_config_origin = csrf.CsrfConfig{
	secret:         'my-256bit-secret'
	allowed_hosts:  [allowed_origin]
	session_cookie: session_id_cookie_name
}

// 			Test CSRF functions
// =====================================

type RawHtml = string

fn untrusted_html() RawHtml {
	return '<script>alert(1)</script>'
}

fn test_token_input_rendering() {
	ctx := csrf.CsrfContext{
		config:     csrf.CsrfConfig{ token_name: 'csrf_token' }
		csrf_token: 'test-token'
	}
	expected := '<input type="hidden" name="csrf_token" value="test-token">'
	assert '${ctx.csrf_token_input()}' == expected
	assert veb.filter_html(ctx.csrf_token_input()) == expected
	assert veb.filter_html(veb.raw(expected)) == expected
	assert veb.filter_html(untrusted_html()) == '&lt;script&gt;alert(1)&lt;/script&gt;'
}

fn test_set_token() {
	mut ctx := veb.Context{}

	token := csrf.set_token(mut ctx, csrf_config)

	cookie := ctx.res.header.get(.set_cookie) or { '' }
	assert cookie.len != 0
	assert cookie.starts_with('${csrf_config.cookie_name}=')
}

fn test_protect() {
	mut ctx := veb.Context{}

	token := csrf.set_token(mut ctx, csrf_config)

	mut cookie := ctx.res.header.get(.set_cookie) or { '' }
	// get cookie value from "name=value;"
	cookie = cookie.split(' ')[0].all_after('=').replace(';', '')

	ctx = veb.Context{
		form: {
			csrf_config.token_name: token
		}
		req:  http.Request{
			method: .post
		}
	}
	ctx.req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	valid := csrf.protect(mut ctx, csrf_config)

	assert valid == true
}

fn test_protect_rejects_expired_token() {
	// Issue a signed token whose expiration time is already in the past.
	expired_config := csrf.CsrfConfig{
		...*csrf_config
		max_age: -1
	}

	mut ctx := veb.Context{}
	token := csrf.set_token(mut ctx, &expired_config)
	cookies := ctx.res.cookies()
	assert cookies.len == 2
	assert cookies[0].name == csrf_config.cookie_name
	assert cookies[1].name == '${csrf_config.cookie_name}_token'

	ctx = veb.Context{
		form: {
			csrf_config.token_name: token
		}
		req:  http.Request{
			method: .post
		}
	}
	ctx.req.add_cookie(cookies[0])

	assert !csrf.protect(mut ctx, csrf_config)
}

fn test_valid_origin() {
	// valid because both Origin and Referer headers are present
	token, cookie := get_token_cookie('')

	mut req := http.Request{
		method: .post
	}
	req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	req.add_header(.origin, 'http://${allowed_origin}')
	req.add_header(.referer, 'http://${allowed_origin}/test')
	mut ctx := veb.Context{
		form: {
			csrf_config.token_name: token
		}
		req:  req
	}

	mut valid := csrf.protect(mut ctx, csrf_config_origin)
	assert valid == true
}

fn test_invalid_origin() {
	// invalid because either the Origin, Referer or neither are present
	token, cookie := get_token_cookie('')

	mut req := http.Request{
		method: .post
	}
	req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	req.add_header(.origin, 'http://${allowed_origin}')
	mut ctx := veb.Context{
		form: {
			csrf_config.token_name: token
		}
		req:  req
	}

	mut valid := csrf.protect(mut ctx, csrf_config_origin)
	assert valid == false

	req = http.Request{
		method: .post
	}
	req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	req.add_header(.referer, 'http://${allowed_origin}/test')
	ctx = veb.Context{
		form: {
			csrf_config.token_name: token
		}
		req:  req
	}

	valid = csrf.protect(mut ctx, csrf_config_origin)
	assert valid == false

	req = http.Request{
		method: .post
	}
	req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	ctx = veb.Context{
		form: {
			csrf_config.token_name: token
		}
		req:  req
	}

	valid = csrf.protect(mut ctx, csrf_config_origin)
	assert valid == false
}

fn test_protect_header_token_and_precedence() {
	session_id := 'header-session'
	token, cookie := get_token_cookie(session_id)

	// Valid DELETE with default header, lowercase header, and mixed-case header.
	for header_key in [csrf_config_origin.header_name, 'x-csrf-token', 'X-Csrf-Token'] {
		mut req := http.Request{
			method: .delete
		}
		req.add_cookie(name: csrf_config_origin.cookie_name, value: cookie)
		req.add_cookie(name: session_id_cookie_name, value: session_id)
		req.add_header(.origin, 'http://${allowed_origin}')
		req.add_header(.referer, 'http://${allowed_origin}/items/1')
		req.add_custom_header(header_key, token) or { panic(err) }
		mut ctx := veb.Context{
			req: req
		}
		assert csrf.protect(mut ctx, csrf_config_origin)
	}

	// DELETE with missing, empty, or invalid header token is rejected with 403.
	for bad_header in ['', 'invalid-token', token + 'x'] {
		mut req := http.Request{
			method: .delete
		}
		req.add_cookie(name: csrf_config_origin.cookie_name, value: cookie)
		req.add_cookie(name: session_id_cookie_name, value: session_id)
		req.add_header(.origin, 'http://${allowed_origin}')
		req.add_header(.referer, 'http://${allowed_origin}/items/1')
		if bad_header != '' {
			req.add_custom_header(csrf_config_origin.header_name, bad_header) or { panic(err) }
		}
		mut ctx := veb.Context{
			req: req
		}
		assert !csrf.protect(mut ctx, csrf_config_origin)
		assert ctx.res.status() == .forbidden
	}

	// Valid header does not bypass Origin/Referer, session binding, or cookie HMAC checks.
	mut bad_origin_req := http.Request{
		method: .delete
	}
	bad_origin_req.add_cookie(name: csrf_config_origin.cookie_name, value: cookie)
	bad_origin_req.add_cookie(name: session_id_cookie_name, value: session_id)
	bad_origin_req.add_header(.origin, 'http://evil.com')
	bad_origin_req.add_header(.referer, 'http://${allowed_origin}/items/1')
	bad_origin_req.add_custom_header(csrf_config_origin.header_name, token) or { panic(err) }
	mut bad_origin_ctx := veb.Context{
		req: bad_origin_req
	}
	assert !csrf.protect(mut bad_origin_ctx, csrf_config_origin)
	assert bad_origin_ctx.res.status() == .forbidden

	mut bad_session_req := http.Request{
		method: .delete
	}
	bad_session_req.add_cookie(name: csrf_config_origin.cookie_name, value: cookie)
	bad_session_req.add_cookie(name: session_id_cookie_name, value: 'altered')
	bad_session_req.add_header(.origin, 'http://${allowed_origin}')
	bad_session_req.add_header(.referer, 'http://${allowed_origin}/items/1')
	bad_session_req.add_custom_header(csrf_config_origin.header_name, token) or { panic(err) }
	mut bad_session_ctx := veb.Context{
		req: bad_session_req
	}
	assert !csrf.protect(mut bad_session_ctx, csrf_config_origin)
	assert bad_session_ctx.res.status() == .forbidden

	mut no_cookie_req := http.Request{
		method: .delete
	}
	no_cookie_req.add_cookie(name: session_id_cookie_name, value: session_id)
	no_cookie_req.add_header(.origin, 'http://${allowed_origin}')
	no_cookie_req.add_header(.referer, 'http://${allowed_origin}/items/1')
	no_cookie_req.add_custom_header(csrf_config_origin.header_name, token) or { panic(err) }
	mut no_cookie_ctx := veb.Context{
		req: no_cookie_req
	}
	assert !csrf.protect(mut no_cookie_ctx, csrf_config_origin)
	assert no_cookie_ctx.res.status() == .forbidden

	// Expired token in header is rejected.
	expired_config := csrf.CsrfConfig{
		...*csrf_config
		max_age: -1
	}
	mut exp_setup := veb.Context{}
	exp_token := csrf.set_token(mut exp_setup, &expired_config)
	exp_cookies := exp_setup.res.cookies()
	mut exp_req := http.Request{
		method: .delete
	}
	exp_req.add_cookie(exp_cookies[0])
	exp_req.add_custom_header(csrf_config.header_name, exp_token) or { panic(err) }
	mut exp_ctx := veb.Context{
		req: exp_req
	}
	assert !csrf.protect(mut exp_ctx, csrf_config)
	assert exp_ctx.res.status() == .forbidden

	// Invalid non-empty form token takes precedence over a valid header token.
	mut precedence_req := http.Request{
		method: .post
	}
	precedence_req.add_cookie(name: csrf_config_origin.cookie_name, value: cookie)
	precedence_req.add_cookie(name: session_id_cookie_name, value: session_id)
	precedence_req.add_header(.origin, 'http://${allowed_origin}')
	precedence_req.add_header(.referer, 'http://${allowed_origin}/items/1')
	precedence_req.add_custom_header(csrf_config_origin.header_name, token) or { panic(err) }
	mut precedence_ctx := veb.Context{
		form: {
			csrf_config_origin.token_name: 'invalid-form-token'
		}
		req:  precedence_req
	}
	assert !csrf.protect(mut precedence_ctx, csrf_config_origin)
	assert precedence_ctx.res.status() == .forbidden

	// Empty form token falls back to a valid header token.
	mut empty_form_ctx := veb.Context{
		form: {
			csrf_config_origin.token_name: ''
		}
		req:  precedence_req
	}
	assert csrf.protect(mut empty_form_ctx, csrf_config_origin)

	// Custom header_name is honored and ignores the default header.
	custom_config := csrf.CsrfConfig{
		...csrf_config_origin
		header_name: 'X-Custom-CSRF'
	}
	mut custom_req := http.Request{
		method: .delete
	}
	custom_req.add_cookie(name: custom_config.cookie_name, value: cookie)
	custom_req.add_cookie(name: session_id_cookie_name, value: session_id)
	custom_req.add_header(.origin, 'http://${allowed_origin}')
	custom_req.add_header(.referer, 'http://${allowed_origin}/items/1')
	custom_req.add_custom_header('X-CSRF-Token', token) or { panic(err) }
	mut wrong_header_ctx := veb.Context{
		req: custom_req
	}
	assert !csrf.protect(mut wrong_header_ctx, &custom_config)
	assert wrong_header_ctx.res.status() == .forbidden

	custom_req.add_custom_header('x-custom-csrf', token) or { panic(err) }
	mut custom_header_ctx := veb.Context{
		req: custom_req
	}
	assert csrf.protect(mut custom_header_ctx, &custom_config)

	// Setting header_name to '' disables header lookup.
	disabled_config := csrf.CsrfConfig{
		...csrf_config_origin
		header_name: ''
	}
	mut disabled_ctx := veb.Context{
		req: precedence_req
	}
	assert !csrf.protect(mut disabled_ctx, &disabled_config)
	assert disabled_ctx.res.status() == .forbidden
}

// 			Testing App
// ================================

pub struct Context {
	veb.Context
	csrf.CsrfContext
}

pub struct App {
	veb.Middleware[Context]
mut:
	started chan bool
}

pub fn (mut app App) before_accept_loop() {
	app.started <- true
}

fn (app &App) index(mut ctx Context) veb.Result {
	ctx.config = *csrf_config
	ctx.set_csrf_token(mut ctx)

	return ctx.html('<form action="/auth" method="post">
	${ctx.csrf_token_input()}
    <label for="password">Your password:</label>
    <input type="text"  id="password" name="password" placeholder="Your password" />
</form>')
}

fn (app &App) template(mut ctx Context) veb.Result {
	ctx.config = *csrf_config
	ctx.set_csrf_token(mut ctx)
	return $veb.html('templates/csrf.html')
}

@[post]
fn (app &App) auth(mut ctx Context) veb.Result {
	return ctx.ok('authenticated')
}

@[delete]
fn (app &App) item(mut ctx Context) veb.Result {
	return ctx.ok('deleted')
}

// 			App cleanup function
// ======================================

pub fn (mut app App) shutdown(mut ctx Context) veb.Result {
	spawn app.exit_gracefully()
	return ctx.ok('good bye')
}

fn (app &App) exit_gracefully() {
	eprintln('>> webserver: exit_gracefully')
	time.sleep(100 * time.millisecond)
	exit(0)
}

fn exit_after_timeout(mut app App, timeout_in_ms int) {
	time.sleep(timeout_in_ms * time.millisecond)
	eprintln('>> webserver: pid: ${os.getpid()}, exiting ...')
	app.exit_gracefully()

	eprintln('App timed out!')
	assert true == false
}

// 			Tests for the App
// ======================================

fn test_run_app_in_background() {
	mut app := &App{}
	app.route_use('/auth', csrf.middleware[Context](csrf_config))
	app.route_use('/item', csrf.middleware[Context](csrf_config))

	spawn exit_after_timeout(mut app, exit_after_time)
	spawn veb.run_at[App, Context](mut app, port: sport, family: .ip)
	_ := <-app.started
}

fn test_token_input_template() {
	res := http.get('http://${localserver}/template') or { panic(err) }
	assert res.status() == .ok
	assert res.body.starts_with('<form>\n<input type="hidden"'), res.body
	assert res.body.ends_with('>\n</form>\n'), res.body
	mut doc := html.parse(res.body)
	inputs := doc.get_tags_by_attribute_value('type', 'hidden')
	assert inputs.len == 1
	assert inputs[0].attributes['name'] == csrf_config.token_name
	assert inputs[0].attributes['value'].len > 0
}

fn test_token_input() {
	res := http.get('http://${localserver}/') or { panic(err) }

	mut doc := html.parse(res.body)
	inputs := doc.get_tags_by_attribute_value('type', 'hidden')
	assert inputs.len == 1
	assert csrf_config.token_name == inputs[0].attributes['name']
}

fn test_token_roundtrip_from_index_form() {
	res := http.get('http://${localserver}/') or { panic(err) }
	assert res.status() == .ok

	cookies := res.cookies()
	assert cookies.len == 2
	assert cookies[0].name == csrf_config.cookie_name
	assert cookies[1].name == '${csrf_config.cookie_name}_token'

	mut doc := html.parse(res.body)
	inputs := doc.get_tags_by_attribute_value('type', 'hidden')
	assert inputs.len == 1

	token := inputs[0].attributes['value']
	assert token.len != 0

	mut req := http.Request{
		method: .post
		url:    'http://${localserver}/auth'
		data:   http.url_encode_form_data({
			csrf_config.token_name: token
		})
	}
	for cookie in cookies {
		req.add_cookie(cookie)
	}

	post_res := req.do() or { panic(err) }
	assert post_res.status() == .ok
	assert post_res.body == 'authenticated'
}

// utility function to check whether the route at `path` is protected against csrf
fn protect_route_util(path string) {
	mut req := http.Request{
		method: .post
		url:    'http://${localserver}/${path}'
	}
	mut res := req.do() or { panic(err) }
	assert res.status() == .forbidden

	// A valid request with CSRF protection should have a cookie session id,
	// csrftoken in `app.form` and the hmac of that token in a cookie
	session_id := 'user_session_id'
	token, cookie := get_token_cookie(session_id)

	header := http.new_header_from_map({
		http.CommonHeader.origin:  'http://${allowed_origin}'
		http.CommonHeader.referer: 'http://${allowed_origin}/route'
	})

	formdata := http.url_encode_form_data({
		csrf_config.token_name: token
	})

	// session id is altered: test if session hijacking is possible
	// if the session id the csrftoken changes so the cookie can't be validated
	mut cookies := {
		csrf_config.cookie_name: cookie
		session_id_cookie_name:  'altered'
	}

	req = http.Request{
		method: .post
		url:    'http://${localserver}/${path}'
		data:   formdata
		header: header
	}
	req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	req.add_cookie(name: session_id_cookie_name, value: 'altered')

	res = req.do() or { panic(err) }
	assert res.status() == .forbidden

	req = http.Request{
		method: .post
		url:    'http://${localserver}/${path}'
		data:   formdata
		header: header
	}
	req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	req.add_cookie(name: session_id_cookie_name, value: session_id)

	// Everything is valid now and the request should succeed, since session_id_cookie_name will be session_id
	res = req.do() or { panic(err) }
	assert res.status() == .ok
}

fn test_protect_app() {
	protect_route_util('/auth')
}

fn test_delete_and_json_post_with_header_token() {
	session_id := 'header_roundtrip_session'
	token, cookie := get_token_cookie(session_id)

	// DELETE without token header is forbidden even with cookies.
	mut delete_req := http.Request{
		method: .delete
		url:    'http://${localserver}/item'
	}
	delete_req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	delete_req.add_cookie(name: session_id_cookie_name, value: session_id)
	mut res := delete_req.do() or { panic(err) }
	assert res.status() == .forbidden

	// DELETE with invalid header token is forbidden.
	delete_req.add_custom_header(csrf_config.header_name, 'wrong-token') or { panic(err) }
	res = delete_req.do() or { panic(err) }
	assert res.status() == .forbidden

	// DELETE with valid header token succeeds.
	mut valid_delete_req := http.Request{
		method: .delete
		url:    'http://${localserver}/item'
	}
	valid_delete_req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	valid_delete_req.add_cookie(name: session_id_cookie_name, value: session_id)
	valid_delete_req.add_custom_header('x-csrf-token', token) or { panic(err) }
	res = valid_delete_req.do() or { panic(err) }
	assert res.status() == .ok
	assert res.body == 'deleted'

	// POST JSON request without form token succeeds when X-CSRF-Token header is valid.
	mut json_post_req := http.Request{
		method: .post
		url:    'http://${localserver}/auth'
		data:   '{"action":"login"}'
	}
	json_post_req.add_header(.content_type, 'application/json')
	json_post_req.add_cookie(name: csrf_config.cookie_name, value: cookie)
	json_post_req.add_cookie(name: session_id_cookie_name, value: session_id)
	json_post_req.add_custom_header(csrf_config.header_name, token) or { panic(err) }
	res = json_post_req.do() or { panic(err) }
	assert res.status() == .ok
	assert res.body == 'authenticated'
}

fn testsuite_end() {
	// This test is guaranteed to be called last.
	// It sends a request to the server to shutdown.
	x := http.get('http://${localserver}/shutdown') or {
		assert err.msg() == ''
		return
	}
	assert x.status() == .ok
	assert x.body == 'good bye'
}

// Utility functions

fn get_token_cookie(session_id string) (string, string) {
	mut ctx := veb.Context{}
	ctx.req.add_cookie(name: session_id_cookie_name, value: session_id)

	token := csrf.set_token(mut ctx, csrf_config_origin)

	mut cookie := ctx.res.header.get(.set_cookie) or { '' }
	// get cookie value from "name=value;"
	cookie = cookie.split(' ')[0].all_after('=').replace(';', '')
	return token, cookie
}
