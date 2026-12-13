import crypto.hmac
import crypto.sha256
import encoding.base64
import net.http
import time
import veb
import veb.csrf

const reuse_config = csrf.CsrfConfig{
	secret:         'csrf-reuse-test-secret'
	allowed_hosts:  ['*']
	session_cookie: 'test_session'
	token_name:     '_csrf'
	cookie_name:    'test_csrf'
	cookie_path:    '/forms'
	same_site:      .same_site_lax_mode
	secure:         true
	nonce_length:   32
	max_age:        3600
}

fn reuse_context(cookies []http.Cookie, session string) veb.Context {
	mut ctx := veb.Context{}
	for cookie in cookies {
		ctx.req.add_cookie(cookie)
	}
	ctx.req.add_cookie(name: reuse_config.session_cookie, value: session)
	return ctx
}

fn accepts_reused_token(token string, cookie http.Cookie, session string, config &csrf.CsrfConfig) bool {
	mut ctx := reuse_context([cookie], session)
	ctx.req.method = .post
	ctx.form[config.token_name] = token
	valid := csrf.protect(mut ctx, config)
	if !valid {
		assert ctx.res.status_code == 403
	}
	return valid
}

fn test_rendering_another_page_preserves_existing_forms_and_expiration() {
	mut first := reuse_context([], 'session.with.dots')
	token := csrf.set_token(mut first, &reuse_config)
	cookie := first.res.cookies()[0]
	assert accepts_reused_token(token, cookie, 'session.with.dots', &reuse_config)
	nonce := base64.url_decode_str(token).all_after_last('.')
	assert nonce.len == reuse_config.nonce_length
	// Keep the session ID in the form token, not in the CSRF cookie: the session
	// cookie and CSRF cookie may have different Secure or domain settings.
	assert cookie.value.split('.')[1] == nonce
	assert !cookie.value.contains(token)
	assert cookie.name == reuse_config.cookie_name
	assert cookie.path == reuse_config.cookie_path
	assert cookie.http_only
	assert cookie.secure
	assert cookie.same_site == reuse_config.same_site
	assert cookie.expires.unix() == cookie.value.all_before('.').i64()

	// Rendering another page must not slide the existing token's expiration,
	// even if a newly issued token would now have a longer configured lifetime.
	longer_config := csrf.CsrfConfig{
		...reuse_config
		max_age: reuse_config.max_age * 2
	}
	mut second := reuse_context([cookie], 'session.with.dots')
	second_token := csrf.set_token(mut second, &longer_config)
	second_cookie := second.res.cookies()[0]
	assert second_token == token
	assert second_cookie.value == cookie.value
	assert second_cookie.expires.unix() == cookie.expires.unix()
	assert second_cookie.max_age > 0
	assert second_cookie.max_age <= cookie.max_age
	assert accepts_reused_token(token, second_cookie, 'session.with.dots', &longer_config)
	assert accepts_reused_token(second_token, second_cookie, 'session.with.dots', &longer_config)
}

fn test_repeated_calls_reuse_response_token_and_clearing_it_rotates() {
	mut ctx := reuse_context([], 'session')
	first := csrf.set_token(mut ctx, &reuse_config)
	assert csrf.set_token(mut ctx, &reuse_config) == first
	cookies := ctx.res.cookies()
	assert cookies.len == 2
	assert cookies[0].value == cookies[1].value

	mut next := reuse_context([cookies[0]], 'session')
	csrf_context := csrf.CsrfContext{
		config: reuse_config
	}
	csrf_context.clear_csrf_token(mut next)
	replacement := csrf.set_token(mut next, &reuse_config)
	assert replacement != first
	replacement_cookie := next.res.cookies().last()
	assert accepts_reused_token(replacement, replacement_cookie, 'session', &reuse_config)
	assert !accepts_reused_token(first, replacement_cookie, 'session', &reuse_config)
}

fn test_reuse_preserves_current_cookie_security_options() {
	mut first := reuse_context([], 'session')
	token := csrf.set_token(mut first, &reuse_config)
	cookie := first.res.cookies()[0]
	changed_options := csrf.CsrfConfig{
		...reuse_config
		cookie_path: '/account'
		same_site:   .same_site_strict_mode
	}
	mut second := reuse_context([cookie], 'session')
	assert csrf.set_token(mut second, &changed_options) == token
	reissued := second.res.cookies()[0]
	assert reissued.name == changed_options.cookie_name
	assert reissued.path == changed_options.cookie_path
	assert reissued.same_site == changed_options.same_site
	assert reissued.secure
	assert reissued.http_only
	assert reissued.expires.unix() == cookie.expires.unix()
}

fn test_legacy_signed_cookie_is_accepted_and_upgraded_on_render() {
	expires := time.now().unix() + 900
	token := base64.url_encode_str('${expires}.session.legacy-nonce')
	mac := base64.url_encode(hmac.new(reuse_config.secret.bytes(), token.bytes(), sha256.sum,
		sha256.block_size))
	legacy_cookie := http.Cookie{
		name:  reuse_config.cookie_name
		value: '${expires}.${mac}'
	}
	assert accepts_reused_token(token, legacy_cookie, 'session', &reuse_config)

	// The old cookie authenticates its token but cannot recover its nonce.
	mut page := reuse_context([legacy_cookie], 'session')
	new_token := csrf.set_token(mut page, &reuse_config)
	new_cookie := page.res.cookies()[0]
	assert new_token != token
	assert new_cookie.value.split('.').len == 3
	assert accepts_reused_token(new_token, new_cookie, 'session', &reuse_config)
	mut next := reuse_context([new_cookie], 'session')
	assert csrf.set_token(mut next, &reuse_config) == new_token
	assert accepts_reused_token(token, legacy_cookie, 'session', &reuse_config)
}

fn test_tampered_and_malformed_cookies_are_rejected_and_replaced() {
	mut first := reuse_context([], 'session')
	token := csrf.set_token(mut first, &reuse_config)
	cookie := first.res.cookies()[0]
	parts := cookie.value.split('.')
	changed_token := base64.url_encode_str('${parts[0]}.session.changed-nonce')
	changed_expiration := parts[0].i64() + 1000
	changed_time_token := base64.url_encode_str('${changed_expiration}.session.changed-nonce')
	for value in ['', 'not-a-cookie', '.', '${parts[0]}.!!!!.${parts[2]}',
		'${parts[0]}.${parts[1]}.invalid-signature', '${changed_expiration}.${parts[1]}.${parts[2]}',
		'${parts[0]}.changed-nonce.${parts[2]}', '${changed_expiration}.changed-nonce.${parts[2]}',
		'${cookie.value}.extra'] {
		invalid := http.Cookie{
			name:  reuse_config.cookie_name
			value: value
		}
		assert !accepts_reused_token(token, invalid, 'session', &reuse_config), value
		mut page := reuse_context([invalid], 'session')
		replacement := csrf.set_token(mut page, &reuse_config)
		assert replacement != token, value
		assert accepts_reused_token(replacement, page.res.cookies()[0], 'session', &reuse_config), value
	}
	for malformed_token in ['', '!', 'a', 'é', base64.url_encode_str('missing.fields')] {
		assert !accepts_reused_token(malformed_token, cookie, 'session', &reuse_config)
	}
	assert !accepts_reused_token(changed_token, cookie, 'session', &reuse_config)
	assert !accepts_reused_token(changed_time_token, cookie, 'session', &reuse_config)
}

fn test_expired_cookies_are_replaced() {
	expired_config := csrf.CsrfConfig{
		...reuse_config
		max_age: -60
	}
	mut first := reuse_context([], 'session')
	expired_token := csrf.set_token(mut first, &expired_config)
	expired_cookie := first.res.cookies()[0]
	assert !accepts_reused_token(expired_token, expired_cookie, 'session', &reuse_config)
	mut page := reuse_context([expired_cookie], 'session')
	replacement := csrf.set_token(mut page, &reuse_config)
	assert replacement != expired_token
	assert accepts_reused_token(replacement, page.res.cookies()[0], 'session', &reuse_config)
}

fn test_tokens_remain_bound_to_the_current_session_and_secret() {
	mut first := reuse_context([], 'first-session')
	token := csrf.set_token(mut first, &reuse_config)
	cookie := first.res.cookies()[0]
	assert !accepts_reused_token(token, cookie, 'second-session', &reuse_config)
	mut changed_session := reuse_context([cookie], 'second-session')
	new_token := csrf.set_token(mut changed_session, &reuse_config)
	new_cookie := changed_session.res.cookies()[0]
	assert new_token != token
	assert accepts_reused_token(new_token, new_cookie, 'second-session', &reuse_config)
	assert !accepts_reused_token(new_token, new_cookie, 'first-session', &reuse_config)

	rotated_secret := csrf.CsrfConfig{
		...reuse_config
		secret: 'rotated-test-secret'
	}
	assert !accepts_reused_token(token, cookie, 'first-session', &rotated_secret)
	mut changed_secret := reuse_context([cookie], 'first-session')
	rotated_token := csrf.set_token(mut changed_secret, &rotated_secret)
	rotated_cookie := changed_secret.res.cookies()[0]
	assert rotated_token != token
	assert accepts_reused_token(rotated_token, rotated_cookie, 'first-session', &rotated_secret)
	assert !accepts_reused_token(rotated_token, rotated_cookie, 'first-session', &reuse_config)
}

fn test_tokens_with_no_remaining_lifetime_cannot_be_reused() {
	immediate := csrf.CsrfConfig{
		...reuse_config
		max_age: 0
	}
	mut first := reuse_context([], 'session')
	token := csrf.set_token(mut first, &immediate)
	cookie := first.res.cookies()[0]
	assert !accepts_reused_token(token, cookie, 'session', &reuse_config)
	mut next := reuse_context([cookie], 'session')
	replacement := csrf.set_token(mut next, &reuse_config)
	assert replacement != token
	assert accepts_reused_token(replacement, next.res.cookies()[0], 'session', &reuse_config)
}
