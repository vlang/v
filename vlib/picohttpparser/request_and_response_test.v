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

fn test_parse_request_accepts_exact_header_limit() ! {
	for count in [0, 2, 100] {
		mut r := Request{
			max_headers: count
		}
		s := request_with_headers(count)
		assert r.parse_request(s)! == s.len
		assert r.num_headers == count
	}
}

fn test_parse_request_rejects_101_headers() {
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request(request_with_headers(101)) or {
		got_err = err.msg()
		-99
	}
	assert n == -99, 'ret ${n}'
	assert got_err == 'error parsing request: too many headers!', got_err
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

fn header_test_view(bytes []u8) string {
	// Each nonempty buffer stays live and unchanged until the current case finishes.
	return unsafe { tos(bytes.data, bytes.len) }
}

fn test_parse_request_rejected_header_name_characters() {
	// Probe header-name separators byte by byte over the
	// printable ASCII range 33..126, as the middle byte of the name "A<c>B".
	// NOTE: `:` cannot be probed this way — it terminates the name, so
	// `A:B: v` parses as the header `A` and is accepted either way.
	empty := Request{}
	prefix := 'GET / HTTP/1.1\r\nA'
	mut request := (prefix + '?B:v\r\n\r\n').bytes()
	mut rejected := []u8{cap: 16}
	for c in u8(33) .. u8(127) {
		if c == `:` {
			continue
		}
		mut r := empty
		mut ok := true
		request[prefix.len] = c
		r.parse_request(header_test_view(request)) or { ok = false }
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
	for name in ['Host', 'Content-Length', 'User-Agent', 'Accept-Encoding', 'X-Forwarded-For']! {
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
		assert req.parse_request(header_test_view(request))! == request.len
		assert req.num_headers == 1
		assert req.headers[0].name == header_test_view(name)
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
		if _ := req.parse_request(header_test_view(request)) {
			assert false, 'accepted byte ${i} in a header name'
		}
	}
}

// Body extraction and reuse of one `Request` across several calls, which is
// what `prev_len` (the slowloris counter) exists for.

struct BodyCase {
	input string
	ret   int
	body  string
}

const body_cases = [
	BodyCase{
		input: 'POST / HTTP/1.1\r\nContent-Length: 10\r\n\r\nsomedata'
		ret:   39
		body:  'somedata'
	},
	// Content-Length is not used to bound the body: everything after the blank
	// line becomes `body`, longer or shorter than the header claims.
	BodyCase{
		input: 'POST / HTTP/1.1\r\nContent-Length: 4\r\n\r\nabcdef'
		ret:   38
		body:  'abcdef'
	},
	BodyCase{
		input: 'POST / HTTP/1.1\r\nContent-Length: 10\r\n\r\nabc'
		ret:   39
		body:  'abc'
	},
	BodyCase{
		input: 'POST / HTTP/1.1\r\nContent-Length: abc\r\n\r\nxyz'
		ret:   40
		body:  'xyz'
	},
	BodyCase{
		input: 'POST / HTTP/1.1\r\nContent-Length: 99999999\r\n\r\nabc'
		ret:   45
		body:  'abc'
	},
	BodyCase{
		input: 'POST / HTTP/1.1\r\nHost: x\r\n\r\nsomedata'
		ret:   28
		body:  'somedata'
	},
	BodyCase{
		input: 'POST / HTTP/1.1\r\nContent-Length: 0\r\n\r\n'
		ret:   38
		body:  ''
	},
	// CRLF inside the body survives; only the headers are line-parsed
	BodyCase{
		input: 'POST / HTTP/1.1\r\nContent-Length: 7\r\n\r\na\r\nb\r\nc'
		ret:   38
		body:  'a\r\nb\r\nc'
	},
]

// test_parse_request_body_table checks the header length and body for each request.
pub fn test_parse_request_body_table() {
	blank := Request{}
	for c in body_cases {
		mut r := blank
		mut got_err := ''
		n := r.parse_request(c.input) or {
			got_err = err.msg()
			-99
		}
		assert got_err == '', 'input "${c.input}": ${got_err}'
		assert n == c.ret, 'input "${c.input}": ret ${n}, want ${c.ret}'
		assert r.body == c.body, 'input "${c.input}": body "${r.body}", want "${c.body}"'
	}
}

// test_parse_request_body_keeps_binary_bytes checks that a NUL does not truncate the body.
pub fn test_parse_request_body_keeps_binary_bytes() {
	raw := 'POST / HTTP/1.1\r\nContent-Length: 3\r\n\r\n\x00\x01\x02'
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request(raw) or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', got_err
	assert n == 38, 'ret ${n}'
	assert r.body.len == 3, 'body len ${r.body.len}'
	assert r.body[0] == `\0`
	assert r.body[1] == `\x01`
	assert r.body[2] == `\x02`
}

pub fn test_parse_request_sets_prev_len_to_the_buffer_length() {
	mut r := Request{}
	n := r.parse_request('GET / HTTP/1.1\r\nHost: x\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == 27, 'ret ${n}'
	assert r.prev_len == 27, 'prev_len ${r.prev_len}'
	assert r.body == '', 'body "${r.body}"'
}

pub fn test_parse_request_reports_a_longer_incomplete_buffer_as_2() {
	// After one complete request, a longer buffer that still has no final blank
	// line goes through the is_complete path and returns -2.
	mut r := Request{}
	r.parse_request('GET / HTTP/1.1\r\nHost: x\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
	}
	mut got_err := ''
	n := r.parse_request('GET /partial HTTP/1.1\r\nHost: x') or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', got_err
	assert n == -2, 'ret ${n}'
	assert r.prev_len == 27, 'prev_len ${r.prev_len}'
	assert r.method == 'GET'
	assert r.path == '/'
}

pub fn test_parse_request_parses_the_next_request_from_a_reused_request() {
	mut r := Request{}
	r.parse_request('GET / HTTP/1.1\r\nHost: x\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
	}
	mut got_err := ''
	n := r.parse_request('GET /p HTTP/1.1\r\nHost: y\r\n\r\n') or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', got_err
	assert n == 28, 'ret ${n}'
	assert r.method == 'GET'
	assert r.path == '/p'
	assert r.body == '', 'body "${r.body}"'
	assert r.prev_len == 28, 'prev_len ${r.prev_len}'
	// NOTE: num_headers is cumulative across calls; a second parse appends to
	// the same fixed array instead of replacing the first request's headers.
	assert r.num_headers == 2, 'num_headers ${r.num_headers}'
	assert r.headers[0].name == 'Host'
	assert r.headers[0].value == 'x'
	assert r.headers[1].name == 'Host'
	assert r.headers[1].value == 'y'
}

pub fn test_parse_request_incomplete_first_call_leaves_prev_len_at_zero() {
	mut r := Request{}
	n := r.parse_request('GET / HT') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == -2, 'ret ${n}'
	assert r.prev_len == 0, 'prev_len ${r.prev_len}'
	// the request line is fully read before the version is found missing
	assert r.method == 'GET'
	assert r.path == '/'
}

// Test various values under 10,000
pub fn test_u64toa_small_values() {
	for v in [u64(0), 1, 10, 99, 100, 999, 1000, 9999]! {
		mut buf := [10]u8{}
		len := unsafe { u64toa(&buf[0], v) or { 0 } }

		assert len == expected_len(v)

		// Check the actual string for accuracy
		assert buf[0..len] == v.str().bytes()
	}
}

// Test various values above 10,000 and error handling
pub fn test_u64toa_large_values() {
	for i, v in [u64(10000), 12345, 99999, 100000, 999999, 12345678, 99_999_999, 100_000_000]! {
		mut buf := [20]u8{}

		len := unsafe {
			u64toa(&buf[0], v) or {
				assert err.msg() == 'Maximum size of 100MB exceeded!'
				0
			}
		}

		if v < 100_000_000 {
			assert len == expected_len(v)

			assert buf[0..len] == v.str().bytes()
		} else {
			assert len == 0
		}
	}
}

// Test edge cases
pub fn test_u64toa_edge_cases() {
	mut buf := [10]u8{}

	// Test zero value
	len := unsafe {
		u64toa(&buf[0], 0) or {
			assert false
			0
		}
	}

	assert len == 1
	assert buf[0] == `0`
}

// Helper functions for expected values
fn expected_len(v u64) int {
	if v == 0 {
		return 1
	}

	// return int(math.ceil(math.log10(f64(v + 1))))

	mut count := 0
	mut temp := v

	for temp > 0 {
		temp /= 10
		count++
	}

	return count
}

// Additional `u64toa` coverage: every decimal-boundary value and
// a deterministic pseudo-random sample, each compared against `u64.str()`.

const u64toa_boundaries = [
	u64(0),
	1,
	2,
	9,
	10,
	11,
	99,
	100,
	101,
	989,
	990,
	999,
	1000,
	1001,
	9989,
	9990,
	9999,
	10000,
	10001,
	98999,
	99999,
	100000,
	100001,
	998999,
	999999,
	1000000,
	1000001,
	9989999,
	9999999,
	10000000,
	10000001,
	98999999,
	99999998,
	99999999,
]

fn check_u64toa(v u64) {
	mut buf := [20]u8{}
	// u64toa writes at most eight digits for these inputs.
	len := unsafe { u64toa(&buf[0], v) } or {
		assert false, 'u64toa(${v}) failed: ${err}'
		return
	}
	// Compare the borrowed string while the buffer is still in scope.
	got := unsafe { tos(&buf[0], len) }
	want := v.str()
	assert got == want, 'u64toa(${v}) = "${got}", want "${want}"'
}

// test_u64toa_matches_str_on_decimal_boundaries checks digit transitions.
pub fn test_u64toa_matches_str_on_decimal_boundaries() {
	for v in u64toa_boundaries {
		check_u64toa(v)
	}
}

// test_u64toa_matches_str_on_a_deterministic_sample checks a repeatable sequence of values.
pub fn test_u64toa_matches_str_on_a_deterministic_sample() {
	mut state := u64(12345)
	for _ in 0 .. 4096 {
		state = state * 6364136223846793005 + 1442695040888963407
		v := (state >> 33) % 100_000_000
		check_u64toa(v)
	}
}

pub fn test_u64toa_rejects_values_from_100mb() {
	for v in [u64(100_000_000), 100_000_001, 4_294_967_295, 18_446_744_073_709_551_615]! {
		mut buf := [20]u8{}
		mut msg := ''
		unsafe {
			u64toa(&buf[0], v) or { msg = err.msg() }
		}
		assert msg == 'Maximum size of 100MB exceeded!', 'u64toa(${v}) gave "${msg}"'
	}
}

pub fn test_u64toa_writes_nothing_past_the_returned_length() {
	mut buf := [20]u8{}
	for i in 0 .. 20 {
		buf[i] = 0xAA
	}
	len := unsafe { u64toa(&buf[0], 4242) or { 0 } }
	assert len == 4, 'len ${len}'
	for i in len .. 20 {
		assert buf[i] == 0xAA, 'byte ${i} was modified: ${buf[i]}'
	}
}

pub fn test_parses_a_simple_get_request() {
	mut req := Request{}
	parsed := req.parse_request('GET / HTTP/1.1\r\nHost: example.com\r\n\r\n') or {
		assert false, 'error while parse request: ${err}'
		0
	}

	assert parsed == 37
	assert req.method == 'GET'
	assert req.path == '/'
	assert req.headers[0].name == 'Host'
	assert req.headers[0].value == 'example.com'
}

pub fn test_parses_multiple_headers() {
	mut req := Request{}
	parsed := req.parse_request('GET /foo?bar=baz HTTP/1.1\r\nHeader1: value1\r\nHeader2: value2\r\n\r\n') or {
		assert false, 'error while parse request: ${err}'
		0
	}
	assert parsed == 63
	assert req.headers[1].name == 'Header2'
	assert req.headers[1].value == 'value2'
}

pub fn test_parses_requests_with_bodies() {
	mut req := Request{}
	parsed := req.parse_request('POST /data HTTP/1.1\r\nContent-Length: 10\r\n\r\nsomedata') or {
		assert false, 'error while parse request: ${err}'
		0
	}
	assert parsed == 43
	assert req.body == 'somedata'
}

pub fn test_handles_empty_requests() {
	mut req := Request{}
	parsed := req.parse_request('') or {
		assert false, 'error while parse request: ${err}'
		0
	}
	assert parsed == -2
}

pub fn test_handles_incomplete_requests() {
	mut req := Request{}
	partial_parsed := req.parse_request('GET /partial') or {
		assert false, 'error while parse request: ${err}'
		0
	}
	assert partial_parsed == -2
	assert req.prev_len == 0

	remaining_parsed := req.parse_request(' HTTP/1.1\r\n\r\n') or {
		assert err.msg() == 'error parsing request: invalid character "13"'
		0
	}
	assert remaining_parsed == 0
	assert req.method == ''
	assert req.path == ''
}

fn test_request_with_one_leading_crlf() {
	mut req := Request{}
	input := '\r\nPOST /data HTTP/1.1\r\nContent-Length: 4\r\n\r\nbody'
	parsed := req.parse_request(input)!
	assert parsed == input.len - 4
	assert req.method == 'POST'
	assert req.path == '/data'
	assert req.body == 'body'
}

fn test_incomplete_leading_crlf() {
	for input in ['\r', '\r\n']! {
		mut req := Request{}
		assert req.parse_request(input)! == -2
	}
	mut req := Request{}
	if parsed := req.parse_request('\rXGET / HTTP/1.1\r\n\r\n') {
		assert false, 'accepted invalid leading CRLF: ${parsed}'
	} else {
		assert err.msg().contains('expected "\n" after "\r"')
	}
}

// Coverage for `parse_request_path` and `parse_request_path_pipeline`, the two
// entry points that stop at the request line instead of parsing the whole
// request. Every `ret`/`method`/`path`/`err` value below was measured on this
// tree, not derived from the RFC.

struct RequestLineCase {
	input  string
	ret    int
	method string
	path   string
	err    string
}

const request_line_cases = [
	RequestLineCase{
		input:  'GET /path HTTP/1.1\r\nHost: x\r\n\r\n'
		ret:    10
		method: 'GET'
		path:   '/path'
	},
	RequestLineCase{
		input:  'GET /path '
		ret:    10
		method: 'GET'
		path:   '/path'
	},
	RequestLineCase{
		input:  'GET  /a  HTTP/1.1\r\n\r\n'
		ret:    9
		method: 'GET'
		path:   '/a'
	},
	RequestLineCase{
		input:  'GET http://example.com/x HTTP/1.1\r\n\r\n'
		ret:    25
		method: 'GET'
		path:   'http://example.com/x'
	},
	RequestLineCase{
		input:  'GET /a/very/long/path?q=1&z=2 HTTP/1.1\r\n\r\n'
		ret:    30
		method: 'GET'
		path:   '/a/very/long/path?q=1&z=2'
	},
	// No space after the path: the version is read as the path token, which
	// then runs straight into the CR and is rejected as a control character.
	RequestLineCase{
		input:  'GET /path HTTP/1.1\r\n\r\n'
		ret:    10
		method: 'GET'
		path:   '/path'
	},
	RequestLineCase{
		input: 'GET HTTP/1.1\r\n\r\n'
		err:   'error parsing request: invalid character "13"'
	},
	RequestLineCase{
		input: 'GET /path'
		ret:   -2
	},
	RequestLineCase{
		input: 'GET'
		ret:   -2
	},
	RequestLineCase{
		input: ''
		err:   'error parsing request: invalid character "0"'
	},
	RequestLineCase{
		input: 'GET\t/a HTTP/1.1\r\n\r\n'
		err:   'error parsing request: invalid character "9"'
	},
	RequestLineCase{
		input: ' GET /a HTTP/1.1\r\n\r\n'
		err:   'error parsing request: invalid method or path'
	},
	RequestLineCase{
		input: '  HTTP/1.1\r\n\r\n'
		err:   'error parsing request: invalid character "13"'
	},
]

// test_parse_request_path_table checks the method, path, and result for each request line.
pub fn test_parse_request_path_table() {
	blank := Request{}
	for c in request_line_cases {
		mut r := blank
		mut got_err := ''
		mut n := r.parse_request_path(c.input) or {
			got_err = err.msg()
			-99
		}
		assert got_err == c.err, 'input "${c.input}": error "${got_err}", want "${c.err}"'
		if got_err != '' {
			continue
		}
		assert n == c.ret, 'input "${c.input}": ret ${n}, want ${c.ret}'
		assert r.method == c.method, 'input "${c.input}": method "${r.method}", want "${c.method}"'
		assert r.path == c.path, 'input "${c.input}": path "${r.path}", want "${c.path}"'
	}
}

// test_parse_request_path_rejects_control_characters checks control bytes in the method and path.
pub fn test_parse_request_path_rejects_control_characters() {
	blank := Request{}
	for raw in ['GE\x01T /a HTTP/1.1\r\n\r\n', 'GET /a\x7fb HTTP/1.1\r\n\r\n']! {
		mut r := blank
		mut got_err := ''
		r.parse_request_path(raw) or { got_err = err.msg() }
		assert got_err != '', 'expected a parse error for "${raw}"'
		assert got_err.starts_with('error parsing request: invalid character "'), got_err
	}
}

pub fn test_pipeline_reads_requests_from_one_buffer() {
	mut r := Request{}
	buffer := 'GET /a HTTP/1.1\r\nHost: x\r\n\r\n' + 'GET /b HTTP/1.1\r\nHost: y\r\n\r\n'

	mut got_err := ''
	mut first := r.parse_request_path_pipeline(buffer) or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', 'first call: ${got_err}'
	assert first == 28, 'first ret ${first}'
	assert r.prev_len == 28, 'first prev_len ${r.prev_len}'
	assert r.method == 'GET'
	assert r.path == '/a'

	mut second := r.parse_request_path_pipeline(buffer) or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', 'second call: ${got_err}'
	assert second == 28, 'second ret ${second}'
	assert r.method == 'GET'
	assert r.path == '/b'

	// NOTE: prev_len is assigned the offset *relative to the previous
	// prev_len*, so it is 28 again rather than 56. A third call therefore
	// re-parses the second request instead of advancing.
	mut third := r.parse_request_path_pipeline(buffer) or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', 'third call: ${got_err}'
	assert third == 28, 'third ret ${third}'
	assert r.prev_len == 28, 'third prev_len ${r.prev_len}'
	assert r.path == '/b'
}

pub fn test_pipeline_single_request_sets_prev_len() {
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request_path_pipeline('GET /a HTTP/1.1\r\nHost: x\r\n\r\n') or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', got_err
	assert n == 28, 'ret ${n}'
	assert r.prev_len == 28, 'prev_len ${r.prev_len}'
	assert r.method == 'GET'
	assert r.path == '/a'
}

fn test_pipeline_delimiter_bounds_at_all_alignments() {
	blank := Request{}
	for offset in 0 .. 4 {
		padding := 'x'.repeat(offset)
		for suffix in ['', '\r', '\r\n', '\r\n\r', '\r\n\r\n']! {
			request := 'GET /aligned HTTP/1.1\r\nX: value' + suffix
			buffer := (padding + request + '\r\n\r\n').bytes()
			// A delimiter beyond the string's declared end must not complete it.
			input := unsafe { tos(&buffer[offset], request.len) }
			mut r := blank
			mut parse_error := ''
			n := r.parse_request_path_pipeline(input) or {
				parse_error = err.msg()
				-1
			}
			if suffix.len == 4 {
				assert parse_error == '', parse_error
				assert n == request.len
				assert r.prev_len == request.len
			} else {
				assert parse_error == 'error parsing request: no request found'
				assert n == -1
				assert r.prev_len == 0
			}
			assert r.method == 'GET'
			assert r.path == '/aligned'
		}
	}
}

pub fn test_pipeline_without_final_blank_line_is_rejected() {
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request_path_pipeline('GET /a HTTP/1.1\r\nHost: x\r\n') or {
		got_err = err.msg()
		-99
	}
	assert n == -99, 'ret ${n}'
	assert got_err == 'error parsing request: no request found', got_err
	assert r.prev_len == 0, 'prev_len ${r.prev_len}'
	assert r.method == 'GET'
	assert r.path == '/a'
}

pub fn test_pipeline_empty_input_has_no_request() {
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request_path_pipeline('') or {
		got_err = err.msg()
		-99
	}
	assert n == -99, 'ret ${n}'
	assert got_err == 'error parsing request: no request found', got_err
	assert r.prev_len == 0, 'prev_len ${r.prev_len}'
	assert r.method == ''
	assert r.path == ''
}

// Malformed and edge-case input coverage for `parse_request`. Each row was
// measured on this tree; the error strings are the parser's own.

struct MalformedCase {
	input       string
	ret         int
	num_headers int
	err         string
}

const malformed_cases = [
	// valid baselines: any HTTP/1.x minor version digit is accepted
	MalformedCase{
		input: 'GET / HTTP/1.0\r\n\r\n'
		ret:   18
	},
	MalformedCase{
		input: 'GET / HTTP/1.1\r\n\r\n'
		ret:   18
	},
	MalformedCase{
		input: 'GET / HTTP/1.9\r\n\r\n'
		ret:   18
	},
	// version must be HTTP/1.x
	MalformedCase{
		input: 'GET / HTTP/2.0\r\n\r\n'
		err:   'error parsing request: picohttpparser only supports HTTP/1.x'
	},
	MalformedCase{
		input: 'GET / http/1.1\r\n\r\n'
		err:   'error parsing request: picohttpparser only supports HTTP/1.x'
	},
	MalformedCase{
		input: 'GET / HTTP/1.x\r\n\r\n'
		err:   'error parsing request: invalid HTTP version'
	},
	// bare LF line endings are accepted everywhere
	MalformedCase{
		input:       'GET / HTTP/1.1\nHost: x\n\n'
		ret:         24
		num_headers: 1
	},
	// truncated requests report -2 (incomplete), not an error
	MalformedCase{
		input: 'GET / HTTP/1.1'
		ret:   -2
	},
	MalformedCase{
		input: 'GET / HTTP/1.1\r\n'
		ret:   -2
	},
	MalformedCase{
		input: 'GET / HTTP/1.1\r\nHo'
		ret:   -2
	},
	MalformedCase{
		input:       'GET / HTTP/1.1\r\nHost: x\r\n'
		ret:         -2
		num_headers: 1
	},
	// request line shapes
	MalformedCase{
		input: 'GET\t/ HTTP/1.1\r\n\r\n'
		err:   'error parsing request: invalid character "9"'
	},
	MalformedCase{
		input: 'GET/ HTTP/1.1\r\n\r\n'
		err:   'error parsing request: invalid character "13"'
	},
	MalformedCase{
		input: '  GET / HTTP/1.1\r\n\r\n'
		err:   'error parsing request: invalid method or path'
	},
	// header shapes
	MalformedCase{
		input: 'GET / HTTP/1.1\r\n: v\r\n\r\n'
		err:   'error parsing request: invalid header name'
	},
	MalformedCase{
		input: 'GET / HTTP/1.1\r\nHost : v\r\n\r\n'
		err:   'error parsing request: invalid character in header "32"'
	},
	MalformedCase{
		input: 'GET / HTTP/1.1\r\nNoColon\r\n\r\n'
		// `N` is a tchar, so the name scan now runs to the CR.
		err:   'error parsing request: invalid character in header "13"'
	},
	// a control byte in a header name, and DEL in a header value
	MalformedCase{
		input: 'GET / HTTP/1.1\r\nBad\x01: v\r\n\r\n'
		err:   'error parsing request: invalid character in header "1"'
	},
	MalformedCase{
		input: 'GET / HTTP/1.1\r\nHost: a\x7fb\r\n\r\n'
		err:   'error parsing request: expecting "\r\n" after header'
	},
	// a head that stops after an empty header value is incomplete
	MalformedCase{
		input:       'GET / HTTP/1.1\r\nHost:\r\n'
		ret:         -2
		num_headers: 1
	},
	MalformedCase{
		input:       'GET / HTTP/1.1\r\nHost: \n'
		ret:         -2
		num_headers: 1
	},
	// what follows an empty header value is a header line, and is checked as one
	MalformedCase{
		input: 'GET / HTTP/1.1\r\nHost:\r\n: v\r\n\r\n'
		err:   'error parsing request: invalid header name'
	},
]

fn test_parse_request_malformed_table() {
	blank := Request{}
	for c in malformed_cases {
		mut r := blank
		mut got_err := ''
		mut n := r.parse_request(c.input) or {
			got_err = err.msg()
			-99
		}
		assert got_err == c.err, 'input "${c.input}": error "${got_err}", want "${c.err}"'
		if got_err != '' {
			continue
		}
		assert n == c.ret, 'input "${c.input}": ret ${n}, want ${c.ret}'
		assert r.num_headers == c.num_headers, 'input "${c.input}": num_headers ${r.num_headers}, want ${c.num_headers}'
	}
}

fn test_parse_request_keeps_trailers_after_the_first_request() {
	// A second request in the same buffer is body, not headers.
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request('GET / HTTP/1.1\r\nA: b\r\n\r\nC: d\r\n\r\n') or {
		got_err = err.msg()
		-99
	}
	assert got_err == '', got_err
	assert n == 24, 'ret ${n}'
	assert r.num_headers == 1, 'num_headers ${r.num_headers}'
	assert r.headers[0].name == 'A'
	assert r.headers[0].value == 'b'
	assert r.body == 'C: d\r\n\r\n', 'body "${r.body}"'
}

fn test_parse_request_trims_header_value_whitespace() {
	// leading OWS after the colon and trailing OWS before CRLF are both dropped
	mut r := Request{}
	n := r.parse_request('GET / HTTP/1.1\r\nHost:   x  \r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == 31, 'ret ${n}'
	assert r.headers[0].name == 'Host'
	assert r.headers[0].value == 'x', 'value "${r.headers[0].value}"'

	mut r2 := Request{}
	n2 := r2.parse_request('GET / HTTP/1.1\r\nHost:\tx\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n2 == 27, 'ret ${n2}'
	assert r2.headers[0].value == 'x', 'value "${r2.headers[0].value}"'
}

fn test_parse_request_allows_an_empty_header_value() {
	mut r := Request{}
	n := r.parse_request('GET / HTTP/1.1\r\nHost:\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == 25, 'ret ${n}'
	assert r.num_headers == 1, 'num_headers ${r.num_headers}'
	assert r.headers[0].name == 'Host'
	assert r.headers[0].value == '', 'value "${r.headers[0].value}"'
}

fn test_parse_request_reads_the_headers_after_an_empty_value() {
	blank := Request{}
	for empty in ['Accept:', 'Accept: ', 'Accept: \t ']! {
		for line_end in ['\r\n', '\n']! {
			head := ['POST / HTTP/1.1', empty, 'Host: example', 'Content-Length: 4', '', ''].join(line_end)
			mut r := blank
			n := r.parse_request(head + 'body') or {
				assert false, 'unexpected error: ${err}'
				0
			}
			assert n == head.len, 'ret ${n} for "${empty}"'
			assert r.num_headers == 3, 'num_headers ${r.num_headers} for "${empty}"'
			assert r.headers[0].name == 'Accept'
			assert r.headers[0].value == ''
			assert r.headers[1].name == 'Host'
			assert r.headers[1].value == 'example'
			assert r.headers[2].value == '4'
			assert r.body == 'body', 'body "${r.body}"'
		}
	}
}

fn test_parse_request_reads_consecutive_empty_values() {
	head := 'GET / HTTP/1.1\r\nA:\r\nB: \r\nC:\r\n\r\n'
	mut r := Request{}
	n := r.parse_request(head) or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == head.len, 'ret ${n}'
	assert r.num_headers == 3, 'num_headers ${r.num_headers}'
	for i, name in ['A', 'B', 'C']! {
		assert r.headers[i].name == name
		assert r.headers[i].value == '', 'value "${r.headers[i].value}"'
	}
}

fn test_parse_request_reads_an_obs_fold_after_an_empty_value() {
	head := 'GET / HTTP/1.1\r\nA:\r\n y\r\nB: x\r\n\r\n'
	mut r := Request{}
	n := r.parse_request(head) or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == head.len, 'ret ${n}'
	assert r.num_headers == 3, 'num_headers ${r.num_headers}'
	assert r.headers[0].name == 'A'
	assert r.headers[0].value == ''
	assert r.headers[1].name == ''
	assert r.headers[1].value == ' y', 'value "${r.headers[1].value}"'
	assert r.headers[2].name == 'B'
	assert r.headers[2].value == 'x'
}

fn test_parse_request_reads_the_body_after_a_last_empty_value() {
	head := 'POST / HTTP/1.1\r\nContent-Length: 4\r\nAccept: \r\n\r\n'
	mut r := Request{}
	n := r.parse_request(head + 'body') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == head.len, 'ret ${n}'
	assert r.num_headers == 2, 'num_headers ${r.num_headers}'
	assert r.body == 'body', 'body "${r.body}"'
}

fn test_parse_request_stores_obs_fold_as_a_nameless_header() {
	// A continuation line becomes a header with an empty name and the original
	// whitespace kept in the value.
	mut r := Request{}
	n := r.parse_request('GET / HTTP/1.1\r\nHost: x\r\n  y\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == 32, 'ret ${n}'
	assert r.num_headers == 2, 'num_headers ${r.num_headers}'
	assert r.headers[0].name == 'Host'
	assert r.headers[0].value == 'x'
	assert r.headers[1].name == '', 'name "${r.headers[1].name}"'
	assert r.headers[1].value == '  y', 'value "${r.headers[1].value}"'

	mut r2 := Request{}
	n2 := r2.parse_request('GET / HTTP/1.1\r\nHost: x\r\n\ty\r\n\r\n') or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n2 == 31, 'ret ${n2}'
	assert r2.num_headers == 2, 'num_headers ${r2.num_headers}'
	assert r2.headers[1].name == ''
	assert r2.headers[1].value == '\ty', 'value "${r2.headers[1].value}"'
}

fn test_parse_request_leading_crlf_is_accepted() {
	input := '\r\nGET / HTTP/1.1\r\nHost: x\r\n\r\n'
	mut r := Request{}
	assert r.parse_request(input)! == input.len
	assert r.method == 'GET'
	assert r.path == '/'
	assert r.num_headers == 1
	assert r.headers[0].name == 'Host'
	assert r.headers[0].value == 'x'
}

fn test_parse_request_leading_crlf_without_request_is_incomplete() {
	mut r := Request{}
	assert r.parse_request('\r\n')! == -2
}

fn test_parse_request_leading_bare_lf_is_rejected() {
	mut r := Request{}
	if _ := r.parse_request('\n') {
		assert false, 'a bare leading LF must be rejected'
	} else {
		assert err.msg() == 'error parsing request: invalid character "10"'
	}
}

// Coverage for the response writer in response.c.v, which builds a response
// into a caller-supplied buffer. `end()` is not exercised here because it calls
// C.send on `fd`; see response_sigpipe_test.c.v for that path.

fn response_at(ptr &u8) Response {
	return Response{
		buf_start: ptr
		buf:       ptr
	}
}

fn response_with_date(ptr &u8, date_ptr &u8) Response {
	return Response{
		buf_start: ptr
		buf:       ptr
		date:      date_ptr
	}
}

fn written(mut r Response) string {
	n := int(i64(r.buf) - i64(r.buf_start))
	return unsafe { tos(r.buf_start, n) }
}

fn written_len(mut r Response) int {
	return int(i64(r.buf) - i64(r.buf_start))
}

pub fn test_response_writes_a_full_response() {
	mut buf := [512]u8{}
	mut r := response_at(unsafe { &buf[0] })
	r.http_ok()
	r.header('Content-Type', 'text/plain')
	r.body('hello')
	r.http_404()
	r.http_405()
	r.http_500()
	r.raw('RAW')

	assert written(mut r) == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 5\r\n\r\nhello' +
		'HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n' +
		'HTTP/1.1 405 Method Not Allowed\r\nContent-Length: 0\r\n\r\n' +
		'HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\n\r\n' + 'RAW', 'written: ${written(mut r)}'
	assert written_len(mut r) == 228, 'len ${written_len(mut r)}'
}

pub fn test_response_chains_and_writes_default_headers() {
	mut buf := [256]u8{}
	mut date := [40]u8{}
	for i in 0 .. 29 {
		date[i] = `7`
	}
	mut r := response_with_date(unsafe { &buf[0] }, unsafe { &date[0] })
	r.http_ok().header_server().content_type('application/json').html()
	r.header_date()

	assert written(mut r) == 'HTTP/1.1 200 OK\r\nServer: V\r\nContent-Type: application/json\r\nContent-Type: text/html\r\nDate: 77777777777777777777777777777\r\n', 'written: ${written(mut r)}'
	assert written_len(mut r) == 122, 'len ${written_len(mut r)}'
}

pub fn test_response_body_writes_the_content_length() {
	mut buf := [128]u8{}
	mut r := response_at(unsafe { &buf[0] })
	r.http_ok()
	r.body('1234567890')
	assert written(mut r) == 'HTTP/1.1 200 OK\r\nContent-Length: 10\r\n\r\n1234567890', 'written: ${written(mut r)}'

	// NOTE: body() appends to the same buffer, so a second call continues the
	// response and writes a fresh Content-Length for the new body.
	r.body('')
	assert written(mut r).ends_with('Content-Length: 0\r\n\r\n'), 'written: ${written(mut r)}'
}

pub fn test_response_content_type_helpers() {
	mut buf := [128]u8{}

	mut r1 := response_at(unsafe { &buf[0] })
	r1.html()
	assert written(mut r1) == 'Content-Type: text/html\r\n', 'written: ${written(mut r1)}'

	mut r2 := response_at(unsafe { &buf[0] })
	r2.plain()
	assert written(mut r2) == 'Content-Type: text/plain\r\n', 'written: ${written(mut r2)}'

	mut r3 := response_at(unsafe { &buf[0] })
	r3.json()
	assert written(mut r3) == 'Content-Type: application/json\r\n', 'written: ${written(mut r3)}'

	mut r4 := response_at(unsafe { &buf[0] })
	r4.content_type('image/png')
	assert written(mut r4) == 'Content-Type: image/png\r\n', 'written: ${written(mut r4)}'
}

pub fn test_response_header_with_empty_parts() {
	mut buf := [128]u8{}
	mut r := response_at(unsafe { &buf[0] })
	r.header('', '')
	r.header('X', '')
	r.header('', 'v')
	assert written(mut r) == ': \r\nX: \r\n: v\r\n', 'written: ${written(mut r)}'
}

pub fn test_response_status_helpers() {
	mut buf := [128]u8{}

	mut r := response_at(unsafe { &buf[0] })
	r.http_404()
	assert written(mut r) == 'HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\n\r\n', 'written: ${written(mut r)}'
	assert written_len(mut r) == 45, 'len ${written_len(mut r)}'

	mut r2 := response_at(unsafe { &buf[0] })
	r2.http_405()
	assert written(mut r2) == 'HTTP/1.1 405 Method Not Allowed\r\nContent-Length: 0\r\n\r\n', 'written: ${written(mut r2)}'

	mut r3 := response_at(unsafe { &buf[0] })
	r3.http_500()
	assert written(mut r3) == 'HTTP/1.1 500 Internal Server Error\r\nContent-Length: 0\r\n\r\n', 'written: ${written(mut r3)}'
}

// Check how Response.write_string advances buf while preserving buf_start.
fn writer(buf &[128]u8) Response {
	return Response{
		buf_start: unsafe { &buf[0] }
		buf:       unsafe { &buf[0] }
	}
}

fn offset(mut r Response) int {
	return int(i64(r.buf) - i64(r.buf_start))
}

fn raw_bytes(mut r Response, n int) []u8 {
	mut out := []u8{cap: n}
	for i in 0 .. n {
		out << unsafe { *(r.buf_start + i) }
	}
	return out
}

fn test_write_string_appends_where_the_cursor_is() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	r.write_string('ab')
	r.write_string('cd')
	assert offset(mut r) == 4
	assert raw_bytes(mut r, 4) == [u8(`a`), `b`, `c`, `d`]
}

fn test_write_string_of_an_empty_string_copies_nothing() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	r.write_string('')
	assert offset(mut r) == 0
	// The buffer is untouched, so it still holds its zero fill.
	assert raw_bytes(mut r, 8) == [u8(0), 0, 0, 0, 0, 0, 0, 0]
}

fn test_write_string_does_not_move_buf_start() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	start := unsafe { &heap_buf[0] }
	r.write_string('GET / HTTP/1.1\r\n')
	assert offset(mut r) == 16
	assert unsafe { r.buf_start } == start
	// Every subsequent write still lands after the first one.
	r.write_string('Host: x\r\n')
	assert raw_bytes(mut r, 3) == [u8(`G`), `E`, `T`]
	assert offset(mut r) == 25
}

fn test_write_string_copies_bytes_not_just_printable_characters() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	// A backslash and a NUL are ordinary bytes as far as vmemcpy is concerned,
	// so the payload is built from bytes to get the NUL in at all.
	payload := [u8(`a`), `\\`, 0, `b`].bytestr()
	r.write_string(payload)
	assert offset(mut r) == 4
	bs := raw_bytes(mut r, 4)
	assert bs[0] == `a`
	assert bs[1] == `\\`
	assert bs[2] == 0
	assert bs[3] == `b`
	// NOTE: reading the buffer back through `tos` stops at the NUL, so the
	// string form is shorter than the offset. That is why the byte form is
	// asserted here.
	r.write_string('Z')
	assert offset(mut r) == 5
}

fn test_write_string_is_what_raw_writes() {
	mut heap_buf := [128]u8{}
	mut r := writer(&heap_buf)
	r.raw('HTTP/1.1 200 OK\r\n')
	assert offset(mut r) == 17
	// The cursor is now past the status line, and the bytes are the raw ones.
	// Index 8 is the space after the version, index 9 the first digit of 200.
	assert unsafe { *(r.buf_start + 8) } == ` `
	assert unsafe { *(r.buf_start + 9) } == `2`
	r.write_string('Tail')
	assert offset(mut r) == 21
	// The new write landed at the cursor, i.e. right after the raw response.
	assert unsafe { *(r.buf_start + 17) } == `T`
	assert unsafe { *(r.buf_start + 20) } == `l`
}
