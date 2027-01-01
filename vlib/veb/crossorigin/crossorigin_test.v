import net.http
import veb
import veb.crossorigin

struct TestContext {
	veb.Context
}

fn make_request(method http.Method, fetch_site string, origin string, url string) http.Request {
	mut req := http.Request{
		method: method
		url:    url
	}
	if fetch_site != '' {
		req.add_header(.sec_fetch_site, fetch_site)
	}
	if origin != '' {
		req.add_header(.origin, origin)
	}
	return req
}

fn assert_rejected(p &crossorigin.CrossOriginProtection, req &http.Request, expected string) {
	assert !p.is_allowed(req)
	p.check(req) or {
		assert err.msg() == expected
		return
	}
	assert false
}

fn test_safe_methods_always_allowed() {
	p := crossorigin.new_cross_origin_protection()
	for method in [http.Method.get, http.Method.head, http.Method.options] {
		req := make_request(method, 'cross-site', 'https://evil.example', '/delete')
		assert p.is_allowed(&req)
	}
	// The allowlist is configurable.
	mut custom := crossorigin.new_cross_origin_protection()
	custom.safe_methods << .post
	req := make_request(.post, 'cross-site', 'https://evil.example', '/delete')
	assert custom.is_allowed(&req)
}

fn test_zero_value_protection() {
	p := crossorigin.CrossOriginProtection{}
	get_req := make_request(.get, 'cross-site', 'https://evil.example', '/submit')
	assert p.is_allowed(&get_req)
	post_req := make_request(.post, 'cross-site', 'https://evil.example', '/submit')
	assert_rejected(&p, &post_req, crossorigin.err_cross_origin_request)
}

fn test_sec_fetch_site_values() {
	p := crossorigin.new_cross_origin_protection()
	for site in ['same-origin', 'same-site', 'none'] {
		req := make_request(.post, site, '', '/submit')
		assert p.is_allowed(&req)
	}
	req := make_request(.post, 'cross-site', 'https://evil.example', '/submit')
	assert_rejected(&p, &req, crossorigin.err_cross_origin_request)
	unknown := make_request(.post, 'unknown-value', '', '/submit')
	assert_rejected(&p, &unknown, crossorigin.err_cross_origin_request)
}

fn test_missing_fetch_site_default_deny_and_opt_in() {
	p := crossorigin.new_cross_origin_protection()
	req := make_request(.post, '', '', '/submit')
	assert_rejected(&p, &req, crossorigin.err_missing_fetch_site)

	// Even an Origin matching Host does not bypass the default deny.
	mut with_origin := make_request(.post, '', 'https://example.com', 'https://example.com/submit')
	with_origin.host = 'example.com'
	assert_rejected(&p, &with_origin, crossorigin.err_missing_fetch_site)

	// Opting in allows legacy clients that omit Fetch Metadata headers.
	mut legacy := crossorigin.new_cross_origin_protection()
	legacy.allow_missing_fetch_site = true
	assert legacy.is_allowed(&req)
	assert legacy.is_allowed(&with_origin)
}

fn test_trusted_origin_bypass() {
	mut p := crossorigin.new_cross_origin_protection()
	p.add_trusted_origin('https://app.example.com:8443') or { assert false }
	allowed := make_request(.post, 'cross-site', 'https://app.example.com:8443', '/submit')
	assert p.is_allowed(&allowed)
	// Trusted origins also bypass the missing-header default deny.
	no_site := make_request(.post, '', 'https://app.example.com:8443', '/submit')
	assert p.is_allowed(&no_site)

	wrong := make_request(.post, 'cross-site', 'https://app.example.com', '/submit')
	assert_rejected(&p, &wrong, crossorigin.err_cross_origin_request)
	// Fetch Metadata is still honored for same-origin requests.
	same_site := make_request(.post, 'same-origin', 'https://evil.example', '/submit')
	assert p.is_allowed(&same_site)
}

fn test_add_trusted_origin_rejects_invalid_values() {
	mut p := crossorigin.new_cross_origin_protection()
	for origin in [
		'example.com',
		'https://',
		'https://example.com/path',
		'https://example.com?a=1',
		'https://example.com#frag',
		'mailto:user@example.com',
	] {
		mut errored := false
		p.add_trusted_origin(origin) or {
			assert err.msg().starts_with('invalid origin')
			errored = true
		}
		assert errored
	}
}

fn test_bypass_pattern_origins() {
	mut p := crossorigin.new_cross_origin_protection()
	p.add_bypass_pattern('https://partner.example') or { assert false }
	p.add_bypass_pattern('https://*.example.com') or { assert false }
	p.add_bypass_pattern('*.legacy.test') or { assert false }

	exact := make_request(.post, 'cross-site', 'https://partner.example', '/submit')
	assert p.is_allowed(&exact)
	sub := make_request(.post, 'cross-site', 'https://a.b.example.com', '/submit')
	assert p.is_allowed(&sub)
	bare := make_request(.post, 'cross-site', 'https://example.com', '/submit')
	assert p.is_allowed(&bare)
	legacy := make_request(.post, 'cross-site', 'http://foo.legacy.test', '/submit')
	assert p.is_allowed(&legacy)

	wrong_scheme := make_request(.post, 'cross-site', 'http://example.com', '/submit')
	assert_rejected(&p, &wrong_scheme, crossorigin.err_cross_origin_request)
	lookalike := make_request(.post, 'cross-site', 'https://notexample.com', '/submit')
	assert_rejected(&p, &lookalike, crossorigin.err_cross_origin_request)
	evil := make_request(.post, 'cross-site', 'https://evil.test', '/submit')
	assert_rejected(&p, &evil, crossorigin.err_cross_origin_request)
}

fn test_bypass_pattern_paths() {
	mut p := crossorigin.new_cross_origin_protection()
	p.add_bypass_pattern('/api/*') or { assert false }
	p.add_bypass_pattern('/hooks/') or { assert false }
	p.add_bypass_pattern('*/callback') or { assert false }
	p.add_bypass_pattern('/exact/webhook') or { assert false }
	p.add_bypass_pattern('POST /method-only/*') or { assert false }

	for url in [
		'https://example.com/api/v1/items?x=1',
		'https://example.com/hooks/github',
		'https://example.com/oauth/callback',
		'/exact/webhook',
	] {
		req := make_request(.post, 'cross-site', 'https://evil.example', url)
		assert p.is_allowed(&req)
	}

	post_allowed := make_request(.post, 'cross-site', 'https://evil.example', '/method-only/x')
	assert p.is_allowed(&post_allowed)
	delete_denied := make_request(.delete, 'cross-site', 'https://evil.example', '/method-only/x')
	assert_rejected(&p, &delete_denied, crossorigin.err_cross_origin_request)
	prefix_escape := make_request(.post, 'cross-site', 'https://evil.example', '/apiv2/items')
	assert_rejected(&p, &prefix_escape, crossorigin.err_cross_origin_request)
}

fn test_bypass_pattern_wildcard_and_invalid_patterns() {
	mut p := crossorigin.new_cross_origin_protection()
	for pattern in [
		'',
		'/api/*/v1',
		'*/callback*',
		'https://*.example.com/evil',
		'https://*',
		'not-a-pattern',
		'POST ',
		'*/',
	] {
		mut errored := false
		p.add_bypass_pattern(pattern) or {
			assert err.msg().starts_with('invalid')
			errored = true
		}
		assert errored
	}

	p.add_bypass_pattern('*') or { assert false }
	req := make_request(.delete, 'cross-site', 'https://evil.example', '/anything')
	assert p.is_allowed(&req)
}

fn test_protect_writes_forbidden() {
	p := crossorigin.new_cross_origin_protection()
	bad := make_request(.post, 'cross-site', 'https://evil.example', '/submit')
	mut ctx := veb.Context{ req: bad }
	assert !p.protect(mut ctx)
	assert ctx.res.status() == .forbidden
	assert ctx.res.body == crossorigin.deny_message

	good := make_request(.post, 'same-origin', '', '/submit')
	mut ok_ctx := veb.Context{ req: good }
	assert p.protect(mut ok_ctx)
	assert ok_ctx.res.status_code == 0
}

fn test_middleware_options() {
	mut p := crossorigin.new_cross_origin_protection()
	p.add_trusted_origin('https://trusted.example') or { assert false }
	opts := p.middleware[TestContext]()
	assert !opts.after

	bad := make_request(.post, 'cross-site', 'https://evil.example', '/submit')
	mut bad_ctx := TestContext{ Context: veb.Context{ req: bad } }
	assert !opts.handler(mut bad_ctx)
	assert bad_ctx.res.status() == .forbidden
	assert bad_ctx.res.body == crossorigin.deny_message

	good := make_request(.post, 'cross-site', 'https://trusted.example', '/submit')
	mut good_ctx := TestContext{ Context: veb.Context{ req: good } }
	assert opts.handler(mut good_ctx)
	assert good_ctx.res.status_code == 0
}
