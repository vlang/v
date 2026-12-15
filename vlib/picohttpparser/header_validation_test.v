module picohttpparser

import strings

// Header-count limits and the header-name character set.

fn request_with_headers(count int) string {
	request_line := 'GET / HTTP/1.1\r\n'
	header_tail := ': v\r\n'
	mut b := strings.new_builder(request_line.len + count * (2 + header_tail.len) + 2)
	b.write_string(request_line)
	for i in 0 .. count {
		b.write_u8(`a` + u8(i / 26))
		b.write_u8(`a` + u8(i % 26))
		b.write_string(header_tail)
	}
	b.write_string('\r\n')
	return b.str()
}

fn test_parse_request_accepts_99_headers() {
	mut r := Request{}
	n := r.parse_request(request_with_headers(99)) or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == 711, 'ret ${n}'
	assert r.num_headers == 99, 'num_headers ${r.num_headers}'
	assert r.headers[0].name == 'aa'
	assert r.headers[98].name == 'du'
	assert r.headers[0].value == 'v'
}

fn test_parse_request_rejects_100_headers() {
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request(request_with_headers(100)) or {
		got_err = err.msg()
		-99
	}
	assert n == -99, 'ret ${n}'
	assert got_err == 'error parsing request: too many headers!', got_err
	// NOTE: max_headers is 100, but the counter is incremented before the end
	// of headers is seen, so 100 header lines is already one too many: the
	// 100th header is stored and the loop then reports the overflow.
	assert r.num_headers == 100, 'num_headers ${r.num_headers}'
	assert r.headers[0].name == 'aa'
	assert r.headers[99].name == 'dv'
}

fn test_parse_request_keeps_every_header_in_order() {
	mut r := Request{}
	n := r.parse_request('GET / HTTP/1.1\r\nHost: example.com\r\nAccept: text/html\r\nX-Custom-Key: 7\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == 73, 'ret ${n}'
	assert r.num_headers == 3, 'num_headers ${r.num_headers}'
	for i in 0 .. r.num_headers {
		assert r.headers[i].name != '', 'header ${i} has no name'
	}
	assert r.headers[0].name == 'Host'
	assert r.headers[0].value == 'example.com'
	assert r.headers[1].name == 'Accept'
	assert r.headers[1].value == 'text/html'
	assert r.headers[2].name == 'X-Custom-Key'
	assert r.headers[2].value == '7'
}

fn test_parse_request_rejected_header_name_characters() {
	// Probe header-name separators byte by byte over the
	// printable ASCII range 33..126, as the middle byte of the name "A<c>B".
	// NOTE: `:` cannot be probed this way — it terminates the name, so
	// `A:B: v` parses as the header `A` and is accepted either way.
	empty := Request{}
	mut rejected := []u8{}
	for c in u8(33) .. u8(127) {
		if c == `:` {
			continue
		}
		mut r := empty
		mut ok := true
		r.parse_request('GET / HTTP/1.1\r\nA${c:c}B:v\r\n\r\n') or { ok = false }
		if !ok {
			rejected << c
		}
	}
	// The table must describe exactly the 256 byte values, so it is 256 bytes
	// long: `\1` is not an escape in V and would occupy two bytes each.
	assert token_char_map.len == 256, 'token_char_map is ${token_char_map.len} bytes, want 256'
	// Everything outside the RFC 7230 tchar set must be rejected. tchar is
	// !#$%&'*+-.^_`|~ plus digits and letters.
	assert rejected.bytestr() == '"(),/;<=>?@[\\]{}', 'rejected=${rejected.bytestr()} want the non-tchar printable bytes'
}

fn test_parse_request_accepts_ordinary_header_names() {
	empty := Request{}
	for name in ['Host', 'Content-Length', 'User-Agent', 'Accept-Encoding', 'X-Forwarded-For'] {
		mut r := empty
		n := r.parse_request('GET / HTTP/1.1\r\n${name}: v\r\n\r\n') or {
			assert false, 'unexpected error for ${name}: ${err}'
			0
		}
		assert n > 0, 'ret ${n}'
		assert r.num_headers == 1, 'num_headers ${r.num_headers}'
		assert r.headers[0].name == name
		assert r.headers[0].value == 'v'
	}
}

fn test_token_char_map_matches_tchar_for_every_byte() {
	punctuation := "!#$%&'*+-.^_`|~"
	assert token_char_map.len == 256
	for value in 0 .. 256 {
		c := u8(value)
		allowed := (c >= `0` && c <= `9`) || (c >= `A` && c <= `Z`)
			|| (c >= `a` && c <= `z`) || punctuation.contains_u8(c)
		assert (token_char_map[value] != 0) == allowed, 'byte ${value}'
	}
}

fn is_header_token_byte(c u8) bool {
	return (c >= `0` && c <= `9`) || (c >= `A` && c <= `Z`)
		|| (c >= `a` && c <= `z`) || c in "!#$%&'*+-.^_`|~".bytes()
}

fn test_header_token_table_covers_every_byte() {
	assert token_char_map.len == 256
	for i in 0 .. 256 {
		assert (token_char_map[i] != 0) == is_header_token_byte(u8(i)), 'byte ${i}'
	}
}

fn test_header_name_accepts_http_token_characters() {
	prefix := 'GET / HTTP/1.1\r\nA'
	mut request := (prefix + '?B: value\r\n\r\n').bytes()
	mut name := 'A?B'.bytes()
	empty := Request{}
	for i in 0 .. 256 {
		c := u8(i)
		if !is_header_token_byte(c) {
			continue
		}
		name[1] = c
		request[prefix.len] = c
		mut req := empty
		assert req.parse_request(request.bytestr())! == request.len
		assert req.num_headers == 1
		assert req.headers[0].name == name.bytestr()
		assert req.headers[0].value == 'value'
	}
}

fn test_header_name_rejects_non_token_bytes() {
	// Insert the raw byte without converting non-ASCII values to UTF-8.
	prefix := 'GET / HTTP/1.1\r\nA'
	empty := Request{}
	mut request := (prefix + '?B: value\r\n\r\n').bytes()
	for i in 0 .. 256 {
		c := u8(i)
		// A colon ends the header name instead of being part of it.
		if is_header_token_byte(c) || c == `:` {
			continue
		}
		request[prefix.len] = c
		mut req := empty
		if _ := req.parse_request(request.bytestr()) {
			assert false, 'accepted byte ${i} in a header name'
		}
	}
}
