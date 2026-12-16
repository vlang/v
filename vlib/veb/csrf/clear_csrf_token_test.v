import veb
import veb.csrf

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
