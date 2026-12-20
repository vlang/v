module http

// parse_headers is the header half of every HTTP/1.1 message parser; these
// pin its edges, which the round-trip tests in header_test.v do not reach.

fn test_parse_headers_accepts_no_fields() ! {
	// An empty header block is valid, e.g. the one of a `204 No Content`.
	assert parse_headers('')!.keys().len == 0
	assert parse_headers(' \r\n\t')!.keys().len == 0
}

fn test_parse_headers_stops_at_the_body_separator() ! {
	h := parse_headers('foo: bar\r\n\r\nbody: not-a-header')!
	assert h.custom_values('foo') == ['bar']
	assert !h.contains_custom('body')
}

fn test_parse_headers_rejects_missing_colon_and_nul() {
	if _ := parse_headers('foo bar') {
		assert false, 'a header line without a colon must be rejected'
	}
	if _ := parse_headers('foo: a\x00b') {
		assert false, 'a NUL in a value must be rejected'
	}
}

fn test_parse_headers_keeps_colons_in_the_value() ! {
	h := parse_headers('location: http://example.com:8080/x')!
	assert h.custom_values('location') == ['http://example.com:8080/x']
}
