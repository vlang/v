module veb

import net.http

fn access_log_ctx(url string) Context {
	mut ctx := Context{
		req:   http.Request{
			method: .get
			url:    url
			header: http.new_header()
		}
		query: {}
		form:  {}
		files: {}
		res:   http.Response{
			header: http.new_header()
		}
	}
	ctx.res.status_code = 200
	ctx.res.body = 'ok'
	return ctx
}

fn test_access_log_line_escapes_backslash_cr_tab_and_control_chars() {
	ctx := access_log_ctx('/a\\b\rc\td\x01e')
	line := format_access_log(AccessLogOptions{}, &ctx)
	assert line == '{"method":"GET","path":"/a\\\\b\\rc\\td\\u0001e","status":200,"bytes":2,"latency_ms":-1,"request_id":""}'
	assert !line.contains('\r')
	assert !line.contains('\t')
	assert !line.contains('\x01')
}
