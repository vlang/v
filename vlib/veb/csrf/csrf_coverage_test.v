module csrf

import net.http
import veb

struct CsrfCoverageContext {
	veb.Context
	CsrfContext
}

fn csrf_coverage_config(verbose bool) CsrfConfig {
	return CsrfConfig{
		secret:         'my-256bit-secret'
		allowed_hosts:  ['*']
		session_cookie: 'session_id'
		verbose:        verbose
	}
}

fn csrf_coverage_request(config &CsrfConfig, token string, cookies []http.Cookie) veb.Context {
	mut ctx := veb.Context{
		form: {
			config.token_name: token
		}
		req:  http.Request{
			method: .post
		}
	}
	for cookie in cookies {
		ctx.req.add_cookie(cookie)
	}
	return ctx
}

fn test_middleware_allows_exempt_and_safe_methods() {
	options := middleware[CsrfCoverageContext](csrf_coverage_config(false))
	mut exempt_ctx := CsrfCoverageContext{}
	exempt_ctx.exempt = true
	assert options.handler(mut exempt_ctx)
	assert exempt_ctx.config.secret == 'my-256bit-secret'

	mut safe_ctx := CsrfCoverageContext{}
	safe_ctx.req.method = .get
	assert options.handler(mut safe_ctx)

	mut unsafe_ctx := CsrfCoverageContext{}
	unsafe_ctx.req.method = .post
	assert !options.handler(mut unsafe_ctx)
}

fn test_protect_allows_safe_methods() {
	config := csrf_coverage_config(false)
	for method in [http.Method.get, .head, .options] {
		mut ctx := veb.Context{
			req: http.Request{
				method: method
			}
		}
		assert protect(mut ctx, &config)
	}
}

fn test_protect_rejects_a_missing_hash_cookie() {
	config := csrf_coverage_config(false)
	mut setup := veb.Context{}
	setup.req.add_cookie(name: config.session_cookie, value: 'session-1')
	token := set_token(mut setup, &config)
	cookies := setup.res.cookies()
	mut ctx := csrf_coverage_request(&config, token, [cookies[1]])
	assert !protect(mut ctx, &config)
}

fn test_protect_verbose_logs_and_accepts_a_valid_token() {
	config := csrf_coverage_config(true)
	mut setup := veb.Context{}
	setup.req.add_cookie(name: config.session_cookie, value: 'session-1')
	token := set_token(mut setup, &config)
	cookies := setup.res.cookies()
	session_cookie := http.Cookie{
		name:  config.session_cookie
		value: 'session-1'
	}

	mut ctx := csrf_coverage_request(&config, token, [session_cookie, cookies[0]])
	assert protect(mut ctx, &config)

	wrong_hash := http.Cookie{
		name:  cookies[0].name
		value: 'wrong-hash'
	}
	mut bad_ctx := csrf_coverage_request(&config, token, [session_cookie, wrong_hash])
	assert !protect(mut bad_ctx, &config)
}
