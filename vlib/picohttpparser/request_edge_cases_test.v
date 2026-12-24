module picohttpparser

// Truncated and malformed input at each stage of the request head: a CR after
// the version, a CR that is not followed by LF, EOF while skipping the space
// before a header value, and EOF inside a header value. Every `ret` and error
// string below was measured on this tree.

struct RequestEdgeCase {
	input       string
	ret         int
	num_headers int
	err         string
}

const request_edge_cases = [
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\r'
		ret:   -2
	},
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\rX'
		err:   'error parsing request: expected "\n" after "\r"'
	},
	RequestEdgeCase{
		input: 'GET / HTTP/1.1 X\r\n\r\n'
		err:   'error parsing request: expecting "\r\n" after HTTP version'
	},
	// The same CR handling while scanning headers.
	RequestEdgeCase{
		input:       'GET / HTTP/1.1\r\nX: v\r\n\r'
		ret:         -2
		num_headers: 1
	},
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\r\nX: v\r\n\rX'
		err:   'error parsing request: expected "\n" after "\r"'
	},
	// EOF while skipping the whitespace before a header value.
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\r\nHost: '
		ret:   -2
	},
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\r\nHost: \t '
		ret:   -2
	},
	// EOF inside a header value, and CR handling inside one.
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\r\nHost: x'
		ret:   -2
	},
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\r\nHost: x\r'
		ret:   -2
	},
	RequestEdgeCase{
		input: 'GET / HTTP/1.1\r\nHost: x\rX'
		err:   'error parsing request: expected "\n" after "\r"'
	},
]

fn test_parse_request_edge_cases() {
	blank := Request{}
	for c in request_edge_cases {
		mut r := blank
		mut got_err := ''
		n := r.parse_request(c.input) or {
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

// is_complete runs when a Request is reused (prev_len != 0): it scans the new
// buffer from the last three bytes of the previous one and reports -2 until it
// sees two line endings. These tests pin its CR and bare-LF handling.

pub fn test_prev_len_path_reports_incomplete_after_cr() {
	mut r := Request{}
	assert r.parse_request('GET / HTTP/1.1\r\n\r\n')! == 18
	assert r.parse_request('GET /x HTTP/1.1\r\nA: b\r')! == -2
}

pub fn test_prev_len_path_rejects_cr_without_lf() {
	mut r := Request{}
	assert r.parse_request('GET / HTTP/1.1\r\n\r\n')! == 18
	if _ := r.parse_request('GET /x HTTP/1.1\r\nA: b\rX') {
		assert false, 'accepted a CR that was not followed by LF'
	} else {
		assert err.msg() == 'error parsing request: expected "\n" after "\r"'
	}
}

pub fn test_prev_len_path_counts_a_bare_lf() {
	mut r := Request{}
	assert r.parse_request('GET / HTTP/1.1\r\n\r\n')! == 18
	// 16 padding bytes put the bare LF after the scan start (prev_len - 3),
	// and the following byte resets the line-ending counter again.
	assert r.parse_request('AAAAAAAAAAAAAAAA\nB')! == -2
}

pub fn test_prev_len_path_stops_at_two_line_endings() {
	mut r := Request{}
	assert r.parse_request('GET / HTTP/1.1\r\n\r\n')! == 18
	// The blank line satisfies is_complete, so the buffer is then parsed as a
	// request line, which is rejected on its first CR.
	if _ := r.parse_request('AAAAAAAAAAAAAAAA\r\n\r\n') {
		assert false, 'accepted an invalid request line'
	} else {
		assert err.msg() == 'error parsing request: invalid character "13"'
	}
}

// The pipeline entry point validates the method and path separately from the
// single-request one, and has its own error for a missing path token.

pub fn test_pipeline_rejects_an_empty_method() {
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request_path_pipeline('  HTTP/1.1 \r\n\r\n') or {
		got_err = err.msg()
		-99
	}
	assert n == -99, 'ret ${n}'
	assert got_err == 'error parsing request: invalid method or path', got_err
	// Both fields are assigned only after the validation, so they stay empty.
	assert r.method == ''
	assert r.path == ''
}

pub fn test_pipeline_reports_no_request_when_the_path_is_missing() {
	mut r := Request{}
	mut got_err := ''
	n := r.parse_request_path_pipeline('GET ') or {
		got_err = err.msg()
		-99
	}
	assert n == -99, 'ret ${n}'
	assert got_err == 'error parsing request: no request found', got_err
	assert r.method == ''
	assert r.path == ''
	assert r.prev_len == 0
}

// Chunked framing is not decoded: the header stays a header and every byte
// after the blank line, chunks included, is returned as the body.

pub fn test_parse_request_leaves_chunked_framing_in_the_body() {
	head := 'POST /upload HTTP/1.1\r\nTransfer-Encoding: chunked\r\n\r\n'
	body := '4\r\nWiki\r\n5\r\npedia\r\n0\r\n\r\n'
	mut r := Request{}
	n := r.parse_request(head + body) or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == head.len, 'ret ${n}, want ${head.len}'
	assert r.num_headers == 1
	assert r.headers[0].name == 'Transfer-Encoding'
	assert r.headers[0].value == 'chunked'
	assert r.body == body, 'body "${r.body}"'
}

// A head cut at each interesting boundary reports -2 (incomplete), and the
// complete buffer then parses to the pinned values.

pub fn test_split_input_reports_incomplete_then_parses() {
	request := 'POST /x HTTP/1.1\r\nHost: example.com\r\nContent-Length: 3\r\n\r\nabc'
	head_len := request.len - 3
	splits := [
		'POST /x HT', // inside the version
		'POST /x HTTP/1.1', // version shorter than the 9 bytes parse_http_version needs
		'POST /x HTTP/1.1\r', // CR after the version
		'POST /x HTTP/1.1\r\n', // before the first header
		'POST /x HTTP/1.1\r\nHost: exam', // inside a value
		'POST /x HTTP/1.1\r\nHost: example.com\r', // CR before the header LF
		'POST /x HTTP/1.1\r\nHost: example.com\r\n', // after the first header
		request[..head_len - 1], // CR of the blank line
	]
	for split in splits {
		mut r := Request{}
		assert r.parse_request(split)! == -2, 'split "${split}"'
	}
	mut r := Request{}
	assert r.parse_request(request)! == head_len
	assert r.method == 'POST'
	assert r.path == '/x'
	assert r.num_headers == 2
	assert r.headers[0].name == 'Host'
	assert r.headers[0].value == 'example.com'
	assert r.headers[1].name == 'Content-Length'
	assert r.headers[1].value == '3'
	assert r.body == 'abc'
}

// A value longer than one SWAR word keeps its exact length and bytes.

pub fn test_parse_request_accepts_a_long_header_value() {
	value := 'x'.repeat(8192)
	request := 'GET / HTTP/1.1\r\nHost: ${value}\r\n\r\n'
	mut r := Request{}
	n := r.parse_request(request) or {
		assert false, 'unexpected error: ${err}'
		0
	}
	assert n == request.len, 'ret ${n}'
	assert r.num_headers == 1
	assert r.headers[0].value.len == value.len
	assert r.headers[0].value == value
}
