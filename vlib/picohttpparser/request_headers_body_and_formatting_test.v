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
