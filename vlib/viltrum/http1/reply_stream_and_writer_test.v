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

fn reply_of(s string, head bool, eof bool) !(int, ReplyFrame, []u8) {
	buf := s.bytes()
	mut f := ReplyFrame{}
	n := frame_reply(buf, mut f, head, eof, 1024 * 1024)!
	return n, f, buf
}

fn test_reply_with_length() {
	s := 'HTTP/1.1 200 OK\r\nContent-Length: 5\r\nContent-Type: text/plain\r\n\r\nhello'
	n, f, buf := reply_of(s, false, false)!
	assert n == s.len
	assert f.status == 200
	assert f.keep
	assert reply_body(buf, &f, n).bytestr() == 'hello'
	assert reply_header(view(buf, 0, f.head_end), 'content-type')? == 'text/plain'
	assert reply_header(view(buf, 0, f.head_end), 'CONTENT-LENGTH')? == '5'
	assert reply_header(view(buf, 0, f.head_end), 'x-none') == none
	// a byte short is not whole yet; the same bytes after the upstream closed are cut short
	m, _, _ := reply_of(s[..s.len - 1], false, false)!
	assert m == -1
	reply_of(s[..s.len - 1], false, true) or {
		assert err.code() == 503
		return
	}
	assert false
}

fn test_reply_chunked_byte_by_byte() {
	s := 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n7;x=y\r\n, world\r\n0\r\nX-T: 1\r\n\r\n'
	all := s.bytes()
	mut f := ReplyFrame{}
	mut n := -1
	for i in 1 .. all.len + 1 {
		n = frame_reply(all[..i], mut f, false, false, 1024)!
		if i < all.len {
			assert n == -1, '${i}'
		}
	}
	assert n == all.len
	assert reply_body(all, &f, n).bytestr() == 'hello, world'
}

fn test_reply_until_close() {
	s := 'HTTP/1.1 200 OK\r\n\r\nall of it'
	n, f, _ := reply_of(s, false, false)!
	assert n == -1
	assert f.until_close && !f.keep
	m, g, buf := reply_of(s, false, true)!
	assert m == s.len
	assert reply_body(buf, &g, m).bytestr() == 'all of it'
}

fn test_reply_without_body() {
	for s in ['HTTP/1.1 204 No Content\r\n\r\n', 'HTTP/1.1 304 Not Modified\r\nContent-Length: 9\r\n\r\n'] {
		n, f, _ := reply_of(s, false, false)!
		assert n == s.len
		assert f.keep
	}
	s := 'HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\n'
	n, _, _ := reply_of(s, true, false)!
	assert n == s.len
}

fn test_reply_interim_head() {
	s := 'HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok'
	n, f, _ := reply_of(s, false, false)!
	assert f.interim
	assert n == 'HTTP/1.1 100 Continue\r\n\r\n'.len
	m, g, buf := reply_of(s[n..], false, false)!
	assert g.status == 200
	assert reply_body(buf, &g, m).bytestr() == 'ok'
}

fn test_reply_keep_alive_rules() {
	cases := {
		'HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: 0\r\n\r\n':      false
		'HTTP/1.1 200 OK\r\nConnection: x, Close\r\nContent-Length: 0\r\n\r\n':   false
		'HTTP/1.0 200 OK\r\nContent-Length: 0\r\n\r\n':                           false
		'HTTP/1.0 200 OK\r\nConnection: keep-alive\r\nContent-Length: 0\r\n\r\n': true
		'HTTP/1.1 200 OK\r\nConnection: keep-alive\r\nContent-Length: 0\r\n\r\n': true
	}
	for s, keep in cases {
		_, f, _ := reply_of(s, false, false)!
		assert f.keep == keep, s
	}
}

fn test_reply_refused() {
	cases := {
		'HTTP/2 200 OK\r\n\r\n':                                                                        502
		'HTTP/1.1 2x0 OK\r\n\r\n':                                                                      502
		'HTTP/1.1 200OK\r\n\r\n':                                                                       502
		'HTTP/1.1 101 Switching\r\n\r\n':                                                               502
		'HTTP/1.1 200 OK\r\nContent-Length: 1\r\nTransfer-Encoding: chunked\r\n\r\n':                   502
		'HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip\r\n\r\n':                                           502
		'HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\n':                                                502
		// a bare LF or CR, or a NUL, in the head: a handler could copy it into its response
		'HTTP/1.1 200 OK\r\nContent-Type: a\nSet-Cookie: x\r\n\r\n':                                    502
		'HTTP/1.1 200 OK\r\nContent-Type: a\rb\r\n\r\n':                                                502
		'HTTP/1.1 200 OK\r\nX: a\x00b\r\n\r\n':                                                         502
		'HTTP/1.1 200 OK\r\nContent-Length: 2000000\r\n\r\n':                                           413
		'HTTP/1.1 200 OK\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\nab':                          502
		'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n': 502
		'HTTP/1.1 200 OK\r\nContent-Length: 1048576\r\n\r\n':                                           413
		'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n':                                  502
		'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n200000\r\n${'x'.repeat(8)}':              413
	}
	for s, code in cases {
		reply_of(s, false, false) or {
			assert err.code() == code, s
			continue
		}
		assert false, s
	}
}

fn test_write_fetch() {
	mut c := Ctx.new()
	c.begin(view(c.buf, 0, 0))
	c.fetch(Upstream{ id: 0 }, .post, '/users?x=1', unsafe { nil }, 7)
	c.fetch_body('{"a":1}'.bytes())
	c.fetch_header('Content-Type', 'application/json')
	c.fetch_header('Bad', 'a\r\nInjected: 1') // dropped
	// the engine frames the request: these names are not the handler's to set
	for name in ['Host', 'content-length', 'Transfer-Encoding', 'CONNECTION', 'Keep-Alive',
		'Proxy-Connection', 'TE', 'Upgrade', 'Expect'] {
		c.fetch_header(name, 'x')
	}
	assert c.fetch_valid()
	mut out := []u8{}
	c.write_fetch(mut out, 'api:9000')
	assert out.bytestr() == 'POST /users?x=1 HTTP/1.1\r\nHost: api:9000\r\nContent-Length: 7\r\nContent-Type: application/json\r\n\r\n{"a":1}'
	assert c.deferred && c.defer_arg == 7
	// a target that would split the request line, or a method fetch cannot name
	for t in ['/a b', '/a\r\nX: 1', '/\x00'] {
		c.begin(view(c.buf, 0, 0))
		c.fetch(Upstream{ id: 0 }, .get, t, unsafe { nil }, 0)
		assert !c.fetch_valid(), t
	}
	c.begin(view(c.buf, 0, 0))
	c.fetch(Upstream{ id: 0 }, .get, '', unsafe { nil }, 0)
	unsafe {
		out.len = 0
	}
	c.write_fetch(mut out, 'h')
	assert out.bytestr() == 'GET / HTTP/1.1\r\nHost: h\r\n\r\n'
}

fn test_reply_allocates_nothing() {
	s := 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nX-A: b\r\n\r\n5\r\nhello\r\n0\r\n\r\n'
	src := s.bytes()
	mut buf := []u8{len: src.len}
	mut f := ReplyFrame{}
	mut before := u64(0)
	for i in 0 .. 3 {
		if i == 1 {
			before = allocated_bytes()
		}
		// reply_body decoded the last round's chunks in place: start over
		unsafe { C.memcpy(buf.data, src.data, src.len) }
		f.reset()
		n := frame_reply(buf, mut f, false, false, 1024) or { panic(err) }
		assert reply_body(buf, &f, n).len == 5
		assert reply_header(view(buf, 0, f.head_end), 'x-a') or { '' } == 'b'
	}
	assert allocated_bytes() - before == 0
}

// What Stream writes, framed or not, and the head Ctx.stream and Ctx.sse answer with.

fn raw_stream() Stream {
	return Stream{
		out: []u8{cap: 256}
	}
}

fn chunked_stream() Stream {
	return Stream{
		out:     []u8{cap: 256}
		chunked: true
	}
}

fn test_sse_event_lines() {
	cases := {
		'plain':        ['', '', 'hi', 'data: hi\n\n']
		'named':        ['', 'tick', '1', 'event: tick\ndata: 1\n\n']
		'with id':      ['7', 'tick', '1', 'id: 7\nevent: tick\ndata: 1\n\n']
		'empty data':   ['', '', '', 'data: \n\n']
		'lf':           ['', '', 'a\nb', 'data: a\ndata: b\n\n']
		'crlf':         ['', '', 'a\r\nb', 'data: a\ndata: b\n\n']
		'cr':           ['', '', 'a\rb', 'data: a\ndata: b\n\n']
		'trailing lf':  ['', '', 'a\n', 'data: a\ndata: \n\n']
		'blank inside': ['', '', 'a\n\nb', 'data: a\ndata: \ndata: b\n\n']
	}
	for name, c in cases {
		mut out := []u8{}
		n := sse_event_len(c[0], c[1], c[2])
		sse_event(mut out, c[0], c[1], c[2])
		assert out.bytestr() == c[3], name
		assert n == out.len, name
	}
	// what the client cannot be told is refused, not mangled
	assert sse_event_len('', 'a\nb', 'x') == -1
	assert sse_event_len('a\rb', '', 'x') == -1
	assert sse_event_len('a\x00b', '', 'x') == -1
}

fn test_stream_writes_raw() {
	mut s := raw_stream()
	s.write_string('ab')
	s.write([]u8{})
	s.write('cd'.bytes())
	s.event('e', 'x')
	s.comment('')
	s.retry(3000)
	s.end()
	s.write_string('dropped')
	assert s.out.bytestr() == 'abcdevent: e\ndata: x\n\n: \n\nretry: 3000\n\n'
	assert s.ended
}

fn test_stream_writes_chunked() {
	mut s := chunked_stream()
	s.write_string('hello')
	s.write_string('x'.repeat(26))
	s.event('', 'hi')
	s.comment('a\nb')
	s.end()
	s.end()
	assert s.out.bytestr() == '5\r\nhello\r\n1a\r\n${'x'.repeat(26)}\r\n' +
		'a\r\ndata: hi\n\n\r\n' + '9\r\n: a\n: b\n\n\r\n' + '0\r\n\r\n'
}

fn test_chunk_sizes_in_hex() {
	for n in [1, 9, 10, 15, 16, 255, 256, 4095, 65536, 1 << 24] {
		mut out := []u8{}
		chunk_head(mut out, n)
		assert out.bytestr() == '${n:x}\r\n', n.str()
	}
}

fn test_timers_and_topics_wait_for_the_engine() {
	mut s := raw_stream()
	s.after(10, fn (mut s Stream, arg u64) {}, 3)
	s.subscribe('news')
	s.publish('news', 'x'.bytes())
	s.publish_event('news', 'e', 'y')
	s.publish('', 'x'.bytes()) // no topic: nothing
	assert s.timers.len == 1 && s.timers[0].ms == 10 && s.timers[0].arg == 3
	assert s.subs.len == 1 && s.subs[0].on
	assert s.posts.len == 2 && s.posts[0].op == stream_data
		&& s.posts[1].data.bytestr() == 'event: e\ndata: y\n\n'
	s.end()
	s.after(10, fn (mut s Stream, arg u64) {}, 0) // ended: no more timers
	assert s.timers.len == 1
}

fn get_ctx(minor int, method Method) Ctx {
	mut c := Ctx.new()
	c.send_date = false
	c.head.method = method
	c.head.minor = minor
	c.head.keep_alive = true
	c.out = []u8{cap: 1024}
	c.begin([]u8{})
	return c
}

const events = &StreamHandler{}

fn test_stream_heads() {
	mut c := get_ctx(1, .get)
	c.sse(events)
	assert c.out.bytestr() == 'HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n' +
		'Cache-Control: no-cache\r\nX-Accel-Buffering: no\r\nTransfer-Encoding: chunked\r\n\r\n'
	assert voidptr(c.st) == voidptr(events) && c.st_sse && c.responded && c.wrote && !c.close_after
	// HTTP/1.0: no chunks, the connection's end is the body's
	mut d := get_ctx(0, .get)
	d.stream(200, 'text/plain', events)
	assert d.out.bytestr() == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nConnection: close\r\n\r\n'
	assert !isnil(d.st) && !d.st_sse && d.close_after
	// HEAD and statuses without a body: the head alone, no stream
	mut h := get_ctx(1, .head)
	h.stream(200, 'text/plain', events)
	assert h.out.bytestr().contains('Transfer-Encoding: chunked\r\n') && isnil(h.st)
	mut n := get_ctx(1, .get)
	n.stream(204, '', events)
	assert !n.out.bytestr().contains('Transfer-Encoding') && isnil(n.st)
}
