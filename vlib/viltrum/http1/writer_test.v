module http1

import time

fn test_status_line_and_headers() {
	mut out := []u8{}
	write_status_line(mut out, 200)
	write_header(mut out, 'Content-Type', 'text/plain')
	assert out.bytestr() == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n'
	unsafe {
		out.len = 0
	}
	write_status_line(mut out, 599)
	assert out.bytestr() == 'HTTP/1.1 599 Unknown\r\n'
	assert reason(404) == 'Not Found' && reason(413) == 'Content Too Large'
	assert !body_allowed(204) && !body_allowed(304) && !body_allowed(100) && body_allowed(200)
}

fn test_date_matches_time_formatting() {
	mut d := DateCache{}
	mut ts := i64(0)
	for ts < 4102444800 {
		d.format(ts)
		want := time.unix(ts).custom_format('ddd, DD MMM YYYY HH:mm:ss') + ' GMT'
		assert d.text[..].bytestr() == want, ts.str()
		ts += 839_999
	}
}

fn test_date_write_allocates_nothing() {
	mut d := DateCache{}
	mut out := []u8{cap: 4096}
	d.write(mut out)
	assert out.bytestr().starts_with('Date: ') && out.len == 37
	before := allocated_bytes()
	for _ in 0 .. 10000 {
		unsafe {
			out.len = 0
		}
		d.write(mut out)
		write_status_line(mut out, 200)
		write_header(mut out, 'Server', 'viltrum')
	}
	assert allocated_bytes() - before == 0
}

// write above stays in one second; format runs once per second per worker.
fn test_date_format_allocates_nothing() {
	mut d := DateCache{}
	before := allocated_bytes()
	for ts := i64(0); ts < 4102444800; ts += 839_999 {
		d.format(ts)
	}
	assert allocated_bytes() - before == 0
}

fn test_format_imf_known_epochs() {
	cases := {
		i64(0):       'Thu, 01 Jan 1970 00:00:00 GMT'
		951782400:    'Tue, 29 Feb 2000 00:00:00 GMT'
		2147483648:   'Tue, 19 Jan 2038 03:14:08 GMT'
		253402300799: 'Fri, 31 Dec 9999 23:59:59 GMT'
	}
	mut buf := [29]u8{}
	for secs, want in cases {
		format_imf(secs, &buf[0])
		got := unsafe { tos(&buf[0], 29) }
		assert got == want, got
	}
}

fn test_parse_imf_round_trip() {
	mut buf := [29]u8{}
	for secs in [i64(0), 784111777, 951782400, 1700000000, 2147483648, 4102444799, 253402300799] {
		format_imf(secs, &buf[0])
		s := unsafe { tos(&buf[0], 29) }
		assert parse_imf(s) or { -1 } == secs, s
	}
	assert parse_imf('Sun, 06 Nov 1994 08:49:37 GMT') or { -1 } == 784111777
}

fn test_parse_imf_rejects_malformed_input() {
	for bad in ['Sunday, 06-Nov-94 08:49:37 GMT', 'Sun Nov  6 08:49:37 1994',
		'Sun, 06 Nov 1994 08:49:37 UTC', 'Sun, 06 Xyz 1994 08:49:37 GMT',
		'Sun, 6a Nov 1994 08:49:37 GMT', 'Sun, 06 Nov 1994 25:49:37 GMT',
		'Sun, 06 Nov 1994 08:60:37 GMT', 'Sun, 06 Nov 1994 08:49:61 GMT',
		'Sun, 00 Nov 1994 08:49:37 GMT', 'Sun, 32 Nov 1994 08:49:37 GMT', ''] {
		assert parse_imf(bad) == none, bad
	}
}
