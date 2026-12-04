import net.http

fn test_request_proxy_can_be_interpolated_outside_net_http() {
	req := http.Request{}
	assert '${req.proxy}' == '&nil'
}

fn test_http_proxy_can_be_interpolated_outside_net_http() ! {
	proxy := http.new_http_proxy('http://user:pass@localhost:8888')!
	req := http.Request{
		proxy: proxy
	}
	assert '${req.proxy}' == '&http://user:pass@localhost:8888'
}

fn cookie_same_site(cookie http.Cookie) http.SameSite {
	return cookie.same_site
}

fn test_short_enum_syntax_across_module() {
	header := http.new_header_from_map({
		.content_type: 'application/json'
	})

	println(header)
	assert true
}

fn test_short_enum_syntax_in_collapsed_struct_call_across_module() {
	assert cookie_same_site(same_site: .same_site_lax_mode) == .same_site_lax_mode
}
