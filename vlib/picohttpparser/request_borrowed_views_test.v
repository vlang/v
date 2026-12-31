module picohttpparser

fn test_request_borrowed_views_survive_reparse_and_cleanup() {
	full := 'GET /a HTTP/1.1\r\nHost: one.example\r\nX-Long-Header: yyyyyyyy\r\n\r\nbody'.clone()
	part := full[..30].clone()
	{
		mut r := Request{}
		assert r.parse_request(part)! == -2
		r.num_headers = 0
		assert r.parse_request(full)! == 63
		assert r.method == 'GET'
		assert r.path == '/a'
		assert r.headers[0].name == 'Host'
		assert r.headers[0].value == 'one.example'
		assert r.body == 'body'
		assert r.method.str == full.str
		assert r.path.str == unsafe { full.str + 4 }
		assert r.headers[0].name.str == unsafe { full.str + 17 }
		assert r.headers[0].value.str == unsafe { full.str + 23 }
		assert r.body.str == unsafe { full.str + 63 }
	}
	assert full.ends_with('body')
	assert part.starts_with('GET /a')
}

fn test_request_path_borrowed_views_survive_reparse() {
	first := 'GET /first HTTP/1.1\r\n\r\n'.clone()
	second := 'POST /second HTTP/1.1\r\n\r\n'.clone()
	{
		mut r := Request{}
		r.parse_request_path(first)!
		r.parse_request_path(second)!
		assert r.method == 'POST'
		assert r.path == '/second'
		assert r.method.str == second.str
		assert r.path.str == unsafe { second.str + 5 }
	}
	assert first.starts_with('GET')
	assert second.starts_with('POST')
}

fn test_request_pipeline_borrowed_views_survive_reparse() {
	input := 'GET /a HTTP/1.1\r\n\r\nPOST /b HTTP/1.1\r\n\r\n'.clone()
	{
		mut r := Request{}
		first_len := r.parse_request_path_pipeline(input)!
		assert r.method.str == input.str
		r.parse_request_path_pipeline(input)!
		assert r.method == 'POST'
		assert r.path == '/b'
		assert r.method.str == unsafe { input.str + first_len }
		assert r.path.str == unsafe { input.str + first_len + 5 }
	}
	assert input.starts_with('GET')
}
