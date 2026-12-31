import net.http
import veb
import veb.csrf

const multi_tab_session_cookie = 'session_id'
const multi_tab_config = &csrf.CsrfConfig{
	secret:         'multi-tab-secret'
	allowed_hosts:  ['*']
	session_cookie: multi_tab_session_cookie
	token_name:     '_csrf'
}

// multi_tab_request_ctx returns a context whose request carries the browser's
// cookies and session id, as a new request from the same browser would.
fn multi_tab_request_ctx(cookies []http.Cookie, session_id string) veb.Context {
	mut ctx := veb.Context{}
	ctx.req.add_cookie(name: multi_tab_session_cookie, value: session_id)
	for cookie in cookies {
		ctx.req.add_cookie(cookie)
	}
	return ctx
}

// multi_tab_submit_ctx returns a POST context with a form token and the
// browser's cookies, as a form submission would.
fn multi_tab_submit_ctx(token string, cookies []http.Cookie, session_id string) veb.Context {
	mut ctx := veb.Context{
		form: {
			multi_tab_config.token_name: token
		}
		req:  http.Request{
			method: .post
		}
	}
	ctx.req.add_cookie(name: multi_tab_session_cookie, value: session_id)
	for cookie in cookies {
		ctx.req.add_cookie(cookie)
	}
	return ctx
}

fn test_set_token_reuses_token_across_tabs() {
	mut first_tab := veb.Context{}
	first_tab.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	first_token := csrf.set_token(mut first_tab, multi_tab_config)
	first_cookies := first_tab.res.cookies()
	assert first_cookies.len == 2
	assert first_cookies[0].name == multi_tab_config.cookie_name
	assert first_cookies[1].name == '${multi_tab_config.cookie_name}_token'

	// The second tab is another request from the same browser: it carries the
	// cookies of the first response.
	mut second_tab := multi_tab_request_ctx(first_cookies, 'session-1')
	second_token := csrf.set_token(mut second_tab, multi_tab_config)
	assert second_token == first_token
	// Reusing the token must not replace any of the cookies.
	assert second_tab.res.cookies().len == 0

	// The form rendered by the first tab still validates after the second tab
	// rendered its own form.
	mut submit := multi_tab_submit_ctx(first_token, first_cookies, 'session-1')
	assert csrf.protect(mut submit, multi_tab_config)
}

fn test_set_token_is_idempotent_in_one_response() {
	mut ctx := veb.Context{}
	ctx.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	first_token := csrf.set_token(mut ctx, multi_tab_config)
	second_token := csrf.set_token(mut ctx, multi_tab_config)
	assert second_token == first_token
	// The second call must not add another pair of cookies.
	assert ctx.res.cookies().len == 2
}

fn test_expired_token_is_rejected_and_not_reused() {
	expired_config := csrf.CsrfConfig{
		...*multi_tab_config
		max_age: -1
	}
	mut ctx := veb.Context{}
	ctx.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	expired_token := csrf.set_token(mut ctx, &expired_config)
	expired_cookies := ctx.res.cookies()
	assert expired_cookies.len == 2

	mut submit := multi_tab_submit_ctx(expired_token, expired_cookies, 'session-1')
	assert !csrf.protect(mut submit, multi_tab_config)

	// An expired token must be rotated, not returned again.
	mut next := multi_tab_request_ctx(expired_cookies, 'session-1')
	next_token := csrf.set_token(mut next, multi_tab_config)
	assert next_token != expired_token
}

fn test_wrong_and_empty_tokens_are_rejected() {
	mut ctx := veb.Context{}
	ctx.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	token := csrf.set_token(mut ctx, multi_tab_config)
	cookies := ctx.res.cookies()

	for bad_token in ['', 'not-a-token', token + 'x'] {
		mut submit := multi_tab_submit_ctx(bad_token, cookies, 'session-1')
		assert !csrf.protect(mut submit, multi_tab_config)
	}

	// A request without the form token is rejected too.
	mut missing := veb.Context{
		req: http.Request{
			method: .post
		}
	}
	for cookie in cookies {
		missing.req.add_cookie(cookie)
	}
	assert !csrf.protect(mut missing, multi_tab_config)
}

fn test_token_with_foreign_cookie_is_rejected() {
	mut first := veb.Context{}
	first.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	first_token := csrf.set_token(mut first, multi_tab_config)

	mut second := veb.Context{}
	second.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	csrf.set_token(mut second, multi_tab_config)
	second_cookies := second.res.cookies()

	// Form token from one response, hmac cookie from another one.
	mut submit := multi_tab_submit_ctx(first_token, second_cookies, 'session-1')
	assert !csrf.protect(mut submit, multi_tab_config)
}

fn test_set_token_rotates_when_session_changes() {
	mut first := veb.Context{}
	first.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	token := csrf.set_token(mut first, multi_tab_config)
	cookies := first.res.cookies()

	mut second := multi_tab_request_ctx(cookies, 'session-2')
	new_token := csrf.set_token(mut second, multi_tab_config)
	assert new_token != token

	// A form rendered before the session change is no longer accepted.
	mut submit := multi_tab_submit_ctx(token, cookies, 'session-2')
	assert !csrf.protect(mut submit, multi_tab_config)
}

fn test_set_token_ignores_forged_token_cookie() {
	mut first := veb.Context{}
	first.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	token := csrf.set_token(mut first, multi_tab_config)
	cookies := first.res.cookies()

	// The hmac cookie is genuine but the token cookie was replaced: the pair is
	// not valid, so a new token must be issued instead of returning the forged one.
	mut forged := veb.Context{}
	forged.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	forged.req.add_cookie(name: multi_tab_config.cookie_name, value: cookies[0].value)
	forged.req.add_cookie(name: '${multi_tab_config.cookie_name}_token', value: 'forged-token')
	rotated := csrf.set_token(mut forged, multi_tab_config)
	assert rotated != token
	assert forged.res.cookies().len == 2
}

fn test_token_cookie_attributes() {
	config := csrf.CsrfConfig{
		...*multi_tab_config
		secure:      true
		cookie_path: '/account'
		same_site:   .same_site_lax_mode
	}
	mut ctx := veb.Context{}
	csrf.set_token(mut ctx, &config)
	cookies := ctx.res.cookies()
	assert cookies.len == 2

	hmac_cookie := cookies[0]
	assert hmac_cookie.name == config.cookie_name
	assert hmac_cookie.http_only
	assert hmac_cookie.secure
	assert hmac_cookie.path == '/account'
	assert hmac_cookie.same_site == .same_site_lax_mode
	assert hmac_cookie.max_age == config.max_age
	assert hmac_cookie.expires.unix() > 0

	token_cookie := cookies[1]
	assert token_cookie.name == '${config.cookie_name}_token'
	assert token_cookie.value.len > 0
	assert token_cookie.http_only
	assert token_cookie.secure
	assert token_cookie.path == '/account'
	assert token_cookie.same_site == .same_site_lax_mode
	assert token_cookie.max_age == config.max_age
	assert token_cookie.expires.unix() > 0
}

fn test_set_token_reuses_the_first_rotation_of_a_response() {
	mut ctx := veb.Context{}
	ctx.req.add_cookie(name: multi_tab_session_cookie, value: 'session-1')
	// A stale token pair from an earlier response must not cause a second
	// rotation within this response: the first call already set a fresh pair.
	ctx.req.add_cookie(name: multi_tab_config.cookie_name, value: 'stale')
	ctx.req.add_cookie(name: '${multi_tab_config.cookie_name}_token', value: 'stale')
	first := csrf.set_token(mut ctx, multi_tab_config)
	second := csrf.set_token(mut ctx, multi_tab_config)
	assert second == first
	assert ctx.res.cookies().len == 2
}

fn test_set_clear_set_reuses_only_the_replacement() {
	mut ctx := multi_tab_request_ctx([], 'old')
	first := csrf.set_token(mut ctx, multi_tab_config)
	csrf_ctx := csrf.CsrfContext{ config: *multi_tab_config }
	csrf_ctx.clear_csrf_token(mut ctx)
	second := csrf.set_token(mut ctx, multi_tab_config)
	assert first != second
	assert csrf.set_token(mut ctx, multi_tab_config) == second
	assert ctx.res.cookies().len == 6
}

fn test_set_token_binds_to_session_issued_in_response() {
	mut ctx := multi_tab_request_ctx([], 'old')
	ctx.set_cookie(http.Cookie{ name: multi_tab_session_cookie, value: 'new' })
	token := csrf.set_token(mut ctx, multi_tab_config)
	cookies := ctx.res.cookies()[1..]
	mut submit := multi_tab_submit_ctx(token, cookies, 'new')
	assert csrf.protect(mut submit, multi_tab_config)
	mut stale := multi_tab_submit_ctx(token, cookies, 'old')
	assert !csrf.protect(mut stale, multi_tab_config)
}

fn test_clear_csrf_token_uses_configured_cookie_name() {
	ctx := csrf.CsrfContext{
		config: csrf.CsrfConfig{ cookie_name: 'custom_csrf' }
	}
	mut user_context := veb.Context{}
	ctx.clear_csrf_token(mut user_context)
	cookies := user_context.res.cookies()
	assert cookies.len == 2
	assert cookies[0].name == 'custom_csrf'
	assert cookies[0].value == ''
	assert cookies[1].name == 'custom_csrf_token'
	assert cookies[1].value == ''
}

fn test_clear_csrf_token_expires_cookie() {
	ctx := csrf.CsrfContext{}
	mut user_context := veb.Context{}
	ctx.clear_csrf_token(mut user_context)
	cookie_headers := user_context.res.header.values(.set_cookie)
	assert cookie_headers.len == 2
	for cookie_header in cookie_headers {
		assert 'Max-Age=0' in cookie_header.split('; ')
	}
}

fn test_clear_csrf_token_uses_configured_cookie_path() {
	for config in [csrf.CsrfConfig{}, csrf.CsrfConfig{ cookie_path: '/account' }] {
		ctx := csrf.CsrfContext{
			config: config
		}
		mut user_context := veb.Context{}
		ctx.clear_csrf_token(mut user_context)
		cookies := user_context.res.cookies()
		assert cookies.len == 2
		for cookie in cookies {
			assert cookie.path == config.cookie_path
		}
	}
}

fn test_csrf_cookie_domain_on_set_and_clear() {
	for domain in ['', 'example.com'] {
		config := csrf.CsrfConfig{
			...*multi_tab_config
			cookie_domain: domain
		}
		mut ctx := veb.Context{}
		csrf.set_token(mut ctx, &config)
		csrf_ctx := csrf.CsrfContext{ config: config }
		csrf_ctx.clear_csrf_token(mut ctx)
		headers := ctx.res.header.values(.set_cookie)
		assert headers.len == 4
		for header in headers {
			if domain == '' {
				assert !header.contains('; Domain=')
			} else {
				assert 'Domain=example.com' in header.split('; ')
			}
		}
	}
}
