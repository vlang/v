module http1

import encoding.hex
import time
import crypto.sha1 as vsha1

// Only borrow static literals for read-only inputs. Decoding a chunked body needs writable storage.
fn literal_bytes(s string) []u8 {
	return unsafe { s.str.vbytes(s.len) }
}

// output_view borrows the buffer for immediate assertions before the next write.
fn output_view(buf []u8) string {
	return str_view(buf, 0, buf.len)
}

fn test_status_line_and_headers() {
	mut out := []u8{cap: 64}
	write_status_line(mut out, 200)
	write_header(mut out, 'Content-Type', 'text/plain')
	assert output_view(out) == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n'
	unsafe {
		out.len = 0
	}
	write_status_line(mut out, 599)
	assert output_view(out) == 'HTTP/1.1 599 Unknown\r\n'
	assert reason(404) == 'Not Found' && reason(413) == 'Content Too Large'
	assert !body_allowed(204) && !body_allowed(304) && !body_allowed(100) && body_allowed(200)
}

fn test_date_matches_time_formatting() ! {
	mut want := [time.http_date_len]u8{}
	mut d := DateCache{}
	mut ts := i64(0)
	for ts < 4102444800 {
		d.format(ts)
		// The fixed buffer holds exactly one HTTP date and is reused each iteration.
		unsafe { time.unix(ts).write_http_header(&want[0], want.len)! }
		assert d.text == want, ts.str()
		ts += 839_999
	}
}

fn test_date_write_allocates_nothing() {
	mut d := DateCache{}
	mut out := []u8{cap: 4096}
	d.write(mut out)
	assert output_view(out).starts_with('Date: ') && out.len == 37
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

struct ImfCase {
	secs i64
	want string
}

const test_imf_cases = [
	ImfCase{0, 'Thu, 01 Jan 1970 00:00:00 GMT'},
	ImfCase{951782400, 'Tue, 29 Feb 2000 00:00:00 GMT'},
	ImfCase{2147483648, 'Tue, 19 Jan 2038 03:14:08 GMT'},
	ImfCase{253402300799, 'Fri, 31 Dec 9999 23:59:59 GMT'},
]!

fn test_format_imf_known_epochs() {
	mut buf := [29]u8{}
	for c in test_imf_cases {
		format_imf(c.secs, &buf[0])
		got := unsafe { tos(&buf[0], 29) }
		assert got == c.want, got
	}
}

const test_imf_timestamps = [i64(0), 784111777, 951782400, 1700000000, 2147483648, 4102444799,
	253402300799]!

fn test_parse_imf_round_trip() {
	mut buf := [29]u8{}
	for secs in test_imf_timestamps {
		format_imf(secs, &buf[0])
		s := unsafe { tos(&buf[0], 29) }
		assert parse_imf(s) or { -1 } == secs, s
	}
	assert parse_imf('Sun, 06 Nov 1994 08:49:37 GMT') or { -1 } == 784111777
}

const test_malformed_imf_dates = ['Sunday, 06-Nov-94 08:49:37 GMT', 'Sun Nov  6 08:49:37 1994',
	'Sun, 06 Nov 1994 08:49:37 UTC', 'Sun, 06 Xyz 1994 08:49:37 GMT', 'Sun, 6a Nov 1994 08:49:37 GMT',
	'Sun, 06 Nov 1994 25:49:37 GMT', 'Sun, 06 Nov 1994 08:60:37 GMT', 'Sun, 06 Nov 1994 08:49:61 GMT',
	'Sun, 00 Nov 1994 08:49:37 GMT', 'Sun, 32 Nov 1994 08:49:37 GMT', '']!

fn test_parse_imf_rejects_malformed_input() {
	for bad in test_malformed_imf_dates {
		assert parse_imf(bad) == none, bad
	}
}

fn set_reply(mut buf []u8, s string) {
	buf.clear()
	append_str(mut buf, s)
}

fn reply_of(buf []u8, head bool, eof bool) !(int, ReplyFrame) {
	mut f := ReplyFrame{}
	n := frame_reply(buf, mut f, head, eof, 1024 * 1024)!
	return n, f
}

fn test_reply_with_length() {
	s := 'HTTP/1.1 200 OK\r\nContent-Length: 5\r\nContent-Type: text/plain\r\n\r\nhello'
	buf := literal_bytes(s)
	n, f := reply_of(buf, false, false)!
	assert n == s.len
	assert f.status == 200
	assert f.keep
	assert output_view(reply_body(buf, &f, n)) == 'hello'
	head := view(buf, 0, f.head_end)
	assert reply_header(head, 'content-type')? == 'text/plain'
	assert reply_header(head, 'CONTENT-LENGTH')? == '5'
	assert reply_header(head, 'x-none') == none
	// a byte short is not whole yet; the same bytes after the upstream closed are cut short
	short := view(buf, 0, buf.len - 1)
	m, _ := reply_of(short, false, false)!
	assert m == -1
	reply_of(short, false, true) or {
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
		n = frame_reply(view(all, 0, i), mut f, false, false, 1024)!
		if i < all.len {
			assert n == -1, '${i}'
		}
	}
	assert n == all.len
	assert output_view(reply_body(all, &f, n)) == 'hello, world'
}

fn test_reply_until_close() {
	s := 'HTTP/1.1 200 OK\r\n\r\nall of it'
	buf := literal_bytes(s)
	n, f := reply_of(buf, false, false)!
	assert n == -1
	assert f.until_close && !f.keep
	m, g := reply_of(buf, false, true)!
	assert m == s.len
	assert output_view(reply_body(buf, &g, m)) == 'all of it'
}

const test_bodyless_replies = ['HTTP/1.1 204 No Content\r\n\r\n',
	'HTTP/1.1 304 Not Modified\r\nContent-Length: 9\r\n\r\n']!

fn test_reply_without_body() {
	for s in test_bodyless_replies {
		n, f := reply_of(literal_bytes(s), false, false)!
		assert n == s.len
		assert f.keep
	}
	s := 'HTTP/1.1 200 OK\r\nContent-Length: 9\r\n\r\n'
	n, _ := reply_of(literal_bytes(s), true, false)!
	assert n == s.len
}

fn test_reply_interim_head() {
	s := 'HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 200 OK\r\nContent-Length: 2\r\n\r\nok'
	buf := literal_bytes(s)
	n, f := reply_of(buf, false, false)!
	assert f.interim
	assert n == 'HTTP/1.1 100 Continue\r\n\r\n'.len
	final_reply := view(buf, n, buf.len - n)
	m, g := reply_of(final_reply, false, false)!
	assert g.status == 200
	assert output_view(reply_body(final_reply, &g, m)) == 'ok'
}

struct KeepAliveCase {
	reply string
	keep  bool
}

const test_keep_alive_cases = [
	KeepAliveCase{'HTTP/1.1 200 OK\r\nConnection: close\r\nContent-Length: 0\r\n\r\n', false},
	KeepAliveCase{'HTTP/1.1 200 OK\r\nConnection: x, Close\r\nContent-Length: 0\r\n\r\n', false},
	KeepAliveCase{'HTTP/1.0 200 OK\r\nContent-Length: 0\r\n\r\n', false},
	KeepAliveCase{'HTTP/1.0 200 OK\r\nConnection: keep-alive\r\nContent-Length: 0\r\n\r\n', true},
	KeepAliveCase{'HTTP/1.1 200 OK\r\nConnection: keep-alive\r\nContent-Length: 0\r\n\r\n', true},
]!

fn test_reply_keep_alive_rules() {
	for c in test_keep_alive_cases {
		_, f := reply_of(literal_bytes(c.reply), false, false)!
		assert f.keep == c.keep, c.reply
	}
}

struct RefusedReplyCase {
	reply string
	code  int
}

const test_refused_replies = [
	RefusedReplyCase{'HTTP/2 200 OK\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 2x0 OK\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200OK\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 101 Switching\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nContent-Length: 1\r\nTransfer-Encoding: chunked\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nTransfer-Encoding: gzip\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\n', 502},
	// a bare LF or CR, or a NUL, in the head: a handler could copy it into its response
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nContent-Type: a\nSet-Cookie: x\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nContent-Type: a\rb\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nX: a\x00b\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nContent-Length: 2000000\r\n\r\n', 413},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nContent-Length: 1\r\nContent-Length: 2\r\n\r\nab', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nContent-Length: 1048576\r\n\r\n', 413},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n', 502},
	RefusedReplyCase{'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n200000\r\nxxxxxxxx', 413},
]!

fn test_reply_refused() {
	for c in test_refused_replies {
		reply_of(literal_bytes(c.reply), false, false) or {
			assert err.code() == c.code, c.reply
			continue
		}
		assert false, c.reply
	}
}

const test_reserved_fetch_headers = ['Host', 'content-length', 'Transfer-Encoding', 'CONNECTION',
	'Keep-Alive', 'Proxy-Connection', 'TE', 'Upgrade', 'Expect']!
const test_invalid_fetch_targets = ['/a b', '/a\r\nX: 1', '/\x00']!

fn test_write_fetch() {
	mut c := Ctx.new()
	c.begin(view(c.buf, 0, 0))
	c.fetch(Upstream{ id: 0 }, .post, '/users?x=1', unsafe { nil }, 7)
	c.fetch_body(literal_bytes('{"a":1}'))
	c.fetch_header('Content-Type', 'application/json')
	c.fetch_header('Bad', 'a\r\nInjected: 1') // dropped
	// the engine frames the request: these names are not the handler's to set
	for name in test_reserved_fetch_headers {
		c.fetch_header(name, 'x')
	}
	assert c.fetch_valid()
	mut out := []u8{cap: 128}
	c.write_fetch(mut out, 'api:9000')
	assert output_view(out) == 'POST /users?x=1 HTTP/1.1\r\nHost: api:9000\r\nContent-Length: 7\r\nContent-Type: application/json\r\n\r\n{"a":1}'
	assert c.deferred && c.defer_arg == 7
	// a target that would split the request line, or a method fetch cannot name
	for t in test_invalid_fetch_targets {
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
	assert output_view(out) == 'GET / HTTP/1.1\r\nHost: h\r\n\r\n'
}

fn test_reply_allocates_nothing() {
	s := 'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\nX-A: b\r\n\r\n5\r\nhello\r\n0\r\n\r\n'
	mut buf := []u8{cap: s.len}
	mut f := ReplyFrame{}
	mut before := u64(0)
	for i in 0 .. 3 {
		if i == 1 {
			before = allocated_bytes()
		}
		// reply_body decoded the last round's chunks in place: start over
		set_reply(mut buf, s)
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
	mut out := []u8{cap: 32}
	for name, c in cases {
		out.clear()
		n := sse_event_len(c[0], c[1], c[2])
		sse_event(mut out, c[0], c[1], c[2])
		assert output_view(out) == c[3], name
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
	s.write(literal_bytes('cd'))
	s.event('e', 'x')
	s.comment('')
	s.retry(3000)
	s.end()
	s.write_string('dropped')
	assert output_view(s.out) == 'abcdevent: e\ndata: x\n\n: \n\nretry: 3000\n\n'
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
	assert output_view(s.out) == '5\r\nhello\r\n1a\r\nxxxxxxxxxxxxxxxxxxxxxxxxxx\r\na\r\ndata: hi\n\n\r\n9\r\n: a\n: b\n\n\r\n0\r\n\r\n'
}

const test_chunk_sizes = [1, 9, 10, 15, 16, 255, 256, 4095, 65536, 1 << 24]!

fn test_chunk_sizes_in_hex() {
	mut out := []u8{cap: 10}
	for n in test_chunk_sizes {
		out.clear()
		chunk_head(mut out, n)
		assert output_view(out) == '${n:x}\r\n', n.str()
	}
}

fn test_timers_and_topics_wait_for_the_engine() {
	mut s := raw_stream()
	s.after(10, fn (mut s Stream, arg u64) {}, 3)
	s.subscribe('news')
	payload := literal_bytes('x')
	s.publish('news', payload)
	s.publish_event('news', 'e', 'y')
	s.publish('', payload) // no topic: nothing
	assert s.timers.len == 1 && s.timers[0].ms == 10 && s.timers[0].arg == 3
	assert s.subs.len == 1 && s.subs[0].on
	assert s.posts.len == 2 && s.posts[0].op == stream_data
		&& output_view(s.posts[1].data) == 'event: e\ndata: y\n\n'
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
	assert output_view(c.out) == 'HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\n' +
		'Cache-Control: no-cache\r\nX-Accel-Buffering: no\r\nTransfer-Encoding: chunked\r\n\r\n'
	assert voidptr(c.st) == voidptr(events) && c.st_sse && c.responded && c.wrote && !c.close_after
	// HTTP/1.0: no chunks, the connection's end is the body's
	mut d := get_ctx(0, .get)
	d.stream(200, 'text/plain', events)
	assert output_view(d.out) == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nConnection: close\r\n\r\n'
	assert !isnil(d.st) && !d.st_sse && d.close_after
	// HEAD and statuses without a body: the head alone, no stream
	mut h := get_ctx(1, .head)
	h.stream(200, 'text/plain', events)
	assert output_view(h.out).contains('Transfer-Encoding: chunked\r\n') && isnil(h.st)
	mut n := get_ctx(1, .get)
	n.stream(204, '', events)
	assert !output_view(n.out).contains('Transfer-Encoding') && isnil(n.st)
}

struct Msg {
	message string
}

fn test_request_accessors() {
	mut c :=
		test_ctx('POST /u/42/files?name=a%20b&flag&x=1+2&k%65y=v HTTP/1.1\r\nHost: h\r\nX-A: 1\r\nx-a: 2\r\nContent-Length: 3\r\n\r\n 7 ')!
	assert c.method() == .post
	assert c.path() == '/u/42/files'
	assert c.query() == 'name=a%20b&flag&x=1+2&k%65y=v'
	assert c.header('host')? == 'h'
	assert c.header('X-A')? == '1'
	mut it := c.header_values('x-a')
	mut vals := []string{}
	for {
		v := it.next() or { break }
		vals << v
	}
	assert vals == ['1', '2']
	assert c.query_param('name')? == 'a b'
	assert c.query_param('flag')? == ''
	assert c.query_param('x')? == '1 2'
	assert c.query_param('key')? == 'v'
	if _ := c.query_param('missing') {
		assert false
	}
	if _ := c.header('nope') {
		assert false
	}
	assert c.body_int()? == 7
	assert output_view(c.body()) == ' 7 '
	assert test_ctx('GET HTTP://h HTTP/1.1\r\nHost: h\r\n\r\n')!.path() == '/'
}

fn test_params() {
	mut c := test_ctx('GET /u/42 HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.param_names = ['id']
	c.params[0] = Span{
		start: c.head.path.start + 3
		len:   2
	}
	c.nparams = 1
	assert c.param('id')? == '42'
	assert c.param_int('id')? == 42
	if _ := c.param('other') {
		assert false
	}
}

// Review Focus 5: a decoded value stays correct after later decodes, even when the
// decode buffer has to grow.
fn test_decoded_values_survive_later_decodes() {
	long := '%41'.repeat(3000)
	mut c := test_ctx('GET /?a=%C3%A9t%C3%A9&b=${long} HTTP/1.1\r\nHost: h\r\n\r\n')!
	a := c.query_param('a')?
	b := c.query_param('b')?
	assert a == 'été'
	assert b == 'A'.repeat(3000)
	assert a == 'été'
	assert c.query_param('a')? == 'été'
}

fn test_chunked_body() {
	c :=
		test_ctx('POST / HTTP/1.1\r\nHost: h\r\nTransfer-Encoding: chunked\r\n\r\n2\r\n20\r\n0\r\n\r\n')!
	assert c.body_int()? == 20
}

fn test_text_response() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.text(200, 'hi')
	assert output_view(c.out) == 'HTTP/1.1 200 OK\r\nContent-Type: text/plain; charset=utf-8\r\nContent-Length: 2\r\n\r\nhi'
	assert c.status == 200 && c.responded
	c.text(500, 'again')
	assert output_view(c.out).ends_with('\r\n\r\nhi')
}

fn test_head_keeps_length_drops_body() {
	mut c := test_ctx('HEAD / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.text(200, 'hi')
	assert output_view(c.out).ends_with('Content-Length: 2\r\n\r\n')
}

fn test_connection_headers() {
	mut a := test_ctx('GET / HTTP/1.0\r\nConnection: keep-alive\r\n\r\n')!
	a.text(200, 'x')
	assert output_view(a.out).contains('Connection: keep-alive\r\n')
	mut b := test_ctx('GET / HTTP/1.1\r\nHost: h\r\nConnection: close\r\n\r\n')!
	b.text(200, 'x')
	assert output_view(b.out).contains('Connection: close\r\n') && b.close_after
	mut d := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	d.close()
	d.text(200, 'x')
	assert output_view(d.out).contains('Connection: close\r\n') && d.close_after
	mut e := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	e.text(200, 'x')
	assert !output_view(e.out).contains('Connection:')
}

fn test_extra_headers_date_and_server() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.send_date = true
	c.server = 'viltrum'
	c.set_header('X-Id', '7')
	assert c.has_header('x-id') && !c.has_header('vary')
	c.no_content(204)
	s := output_view(c.out)
	assert s.starts_with('HTTP/1.1 204 No Content\r\nX-Id: 7\r\nDate: ')
	assert s.ends_with(' GMT\r\nServer: viltrum\r\n\r\n')
	assert !s.contains('Content-Length')
}

fn test_text_int_json_bytes() {
	mut a := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	a.text_int(200, -42)
	assert output_view(a.out).ends_with('Content-Length: 3\r\n\r\n-42')
	mut b := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	b.json(200, Msg{ message: 'Hello, World!' })
	assert output_view(b.out) == 'HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: 27\r\n\r\n{"message":"Hello, World!"}'
	mut d := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	d.bytes(201, 'application/octet-stream', [u8(1), 2])
	assert output_view(d.out).starts_with('HTTP/1.1 201 Created\r\nContent-Type: application/octet-stream\r\nContent-Length: 2\r\n')
}

fn late_cb(mut c Ctx, arg u64) {
	c.text(200, 'late')
}

// A request handed to after() or fetch() is answered by its callback alone: a
// response written meanwhile would be a second one on the wire.
fn test_no_response_once_deferred() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.after(50, late_cb, 0)
	c.text(200, 'early')
	c.json(200, Msg{ message: 'early' })
	assert c.out.len == 0
	assert c.deferred && !c.responded
	mut d := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	d.fetch(Upstream{ id: 0 }, .get, '/x', late_cb, 0)
	d.text(200, 'early')
	assert d.out.len == 0
}

fn test_invalid_headers_are_dropped() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.set_header('X-A', 'v\r\nSet-Cookie: x=1')
	c.set_header('X B', 'v')
	c.set_header('X:B', 'v')
	c.set_header('', 'v')
	c.set_header('X-Ok', 'fine')
	c.bytes(200, 'text/plain\r\nX-Evil: 1', [u8(`a`)])
	o := output_view(c.out)
	assert !o.contains('Set-Cookie') && !o.contains('X B') && !o.contains('X:B')
		&& !o.contains('X-Evil')
	assert o.contains('X-Ok: fine\r\n') && o.contains('Content-Type: application/octet-stream\r\n')
}

fn test_capture_holds_the_response() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.capture = true
	c.text(201, 'captured')
	assert c.out.len == 0
	assert output_view(c.captured_body()) == 'captured'
	c.capture = false
	c.send_captured(c.captured_body(), 'x-test')
	s := output_view(c.out)
	assert s.starts_with('HTTP/1.1 201 Created\r\n')
	assert s.contains('Content-Encoding: x-test\r\n') && s.ends_with('\r\n\r\ncaptured')
}

fn mw_one(mut c Ctx) {
	c.set_header('X-1', 'a')
	c.next()
}

fn mw_two(mut c Ctx) {
	c.set_header('X-2', 'b')
	c.next()
}

fn final_handler(mut c Ctx) {
	c.text(200, 'done')
}

fn test_chain_runs_in_order() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.chain = [Handler(mw_one), Handler(mw_two), Handler(final_handler)]
	c.chain[0](mut c)
	s := output_view(c.out)
	assert s.index('X-1')? < s.index('X-2')?
	assert s.ends_with('done')
}

fn baseline_handler(mut c Ctx) {
	sum := (c.query_int('a') or { 0 }) + (c.query_int('b') or { 0 }) + (c.body_int() or { 0 })
	c.text_int(200, sum)
}

fn json_handler(mut c Ctx) {
	c.json(200, Msg{ message: 'Hello, World!' })
}

fn serve_once(mut c Ctx, raw []u8, f Frame, n int) {
	unsafe {
		c.out.len = 0
	}
	parse_head(raw, f.head_end, mut c.head) or { panic(err) }
	c.begin(view(raw, 0, n))
	c.set_body(view(raw, f.head_end, f.content_length))
	c.chain[0](mut c)
}

fn test_handler_path_allocates_nothing() {
	raw := 'POST /baseline11?a=1%33&b=42 HTTP/1.1\r\nHost: h\r\nContent-Length: 2\r\n\r\n20'.bytes()
	mut f := Frame{}
	n := frame(raw, mut f, Limits{})!
	mut c := Ctx.new()
	c.out = []u8{cap: 4096}
	for h in [Handler(baseline_handler), Handler(json_handler)] {
		c.chain = [h]
		for _ in 0 .. 100 {
			serve_once(mut c, raw, f, n)
		}
		before := allocated_bytes()
		for _ in 0 .. 10000 {
			serve_once(mut c, raw, f, n)
		}
		assert allocated_bytes() - before == 0
	}
	assert output_view(c.out).ends_with('{"message":"Hello, World!"}')
}

// A seventeenth response header is dropped, not a panic: a panic would take the
// process down, and recover cannot catch it.
fn test_seventeenth_header_is_dropped() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	for i in 0 .. 17 {
		c.set_header('X-N${i}', 'v')
	}
	c.text(200, 'ok')
	out := output_view(c.out)
	assert out.contains('X-N15: v\r\n')
	assert !out.contains('X-N16')
}

// Content-Range of a file past 10 GB has three numbers of up to 20 digits: the
// buffer it is written in holds the widest one.
fn test_content_range_of_a_huge_file() {
	mut c := test_ctx('GET / HTTP/1.1\r\nHost: h\r\n\r\n')!
	size := i64(18446744073709551) // 17 digits, each number
	s := c.content_range(size - 2, size - 1, size)
	assert s == 'bytes 18446744073709549-18446744073709550/18446744073709551'
	assert c.content_range(-1, 0, size) == 'bytes */18446744073709551'
	assert c.crange.len >= 24 + 6 + 20 + 1 + 20 + 1 + 20
}

const plain_get_request = 'GET /p HTTP/1.1\r\nHost: h\r\n\r\n'

fn get_with(headers string) !Ctx {
	return test_ctx('GET /p HTTP/1.1\r\nHost: h\r\n${headers}\r\n')!
}

fn test_method_names() {
	assert Method.get.name() == 'GET'
	assert Method.options.name() == 'OPTIONS'
	assert Method.other.name() == 'OTHER'
	c := test_ctx('PROPFIND /p HTTP/1.1\r\nHost: h\r\n\r\n')!
	assert c.method() == .other
	assert c.method_name() == 'PROPFIND'
	assert test_ctx(plain_get_request)!.method_name() == 'GET'
}

fn test_body_text_is_a_view() {
	c := test_ctx('POST /p HTTP/1.1\r\nHost: h\r\nContent-Length: 13\r\n\r\n{"name":"Ad"}')!
	assert c.body_text() == '{"name":"Ad"}'
	assert c.body_text().str == unsafe { &u8(c.body_bytes.data) }
	assert test_ctx(plain_get_request)!.body_text() == ''
}

fn test_html() {
	mut c := test_ctx(plain_get_request)!
	c.html(200, '<p>hi</p>')
	assert output_view(c.out) == 'HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\nContent-Length: 9\r\n\r\n<p>hi</p>'
}

fn test_redirect() {
	mut c := test_ctx(plain_get_request)!
	c.redirect(303, '/items?flash=saved')
	assert output_view(c.out) == 'HTTP/1.1 303 See Other\r\nContent-Length: 0\r\nLocation: /items?flash=saved\r\n\r\n'
	// a Location that would split the response is dropped, the redirect still answers
	mut bad := test_ctx(plain_get_request)!
	bad.redirect(302, '/x\r\nSet-Cookie: a=b')
	out := output_view(bad.out)
	assert !out.contains('Set-Cookie') && out.starts_with('HTTP/1.1 302 ')
}

const test_missing_cookie_names = ['sess', 'session2', 'Theme', 'dark']!

fn test_cookie_reads_every_cookie_header() {
	c := get_with('Cookie: theme=dark; session=abc123 ;  empty=\r\nCookie: q="quoted v"; flag\r\n')!
	assert c.cookie('theme')? == 'dark'
	assert c.cookie('session')? == 'abc123'
	assert c.cookie('empty')? == ''
	assert c.cookie('q')? == 'quoted v'
	assert c.cookie('flag')? == ''
	for miss in test_missing_cookie_names {
		if v := c.cookie(miss) {
			assert false, '${miss} -> ${v}'
		}
	}
	if _ := test_ctx(plain_get_request)!.cookie('a') {
		assert false
	}
}

fn test_set_cookie_defaults_are_the_safe_ones() {
	mut c := test_ctx(plain_get_request)!
	c.set_cookie(name: 'session', value: 'vt_1')
	c.no_content(204)
	assert output_view(c.out).contains('\r\nSet-Cookie: session=vt_1; Path=/; HttpOnly; SameSite=Lax\r\n')
}

fn test_set_cookie_attributes() {
	mut c := test_ctx(plain_get_request)!
	c.set_cookie(
		name:      'pref'
		value:     'a-b'
		path:      '/app'
		domain:    'example.com'
		max_age:   3600
		secure:    true
		http_only: false
		same_site: .strict
	)
	c.set_cookie(name: 'embed', value: '1', same_site: .cross_site)
	c.set_cookie(name: 'plain', value: '1', same_site: .unset, path: '')
	c.clear_cookie(name: 'session')
	c.no_content(204)
	out := output_view(c.out)
	assert out.contains('\r\nSet-Cookie: pref=a-b; Path=/app; Domain=example.com; Max-Age=3600; Secure; SameSite=Strict\r\n')
	// SameSite=None only works with Secure, so it always carries it
	assert out.contains('\r\nSet-Cookie: embed=1; Path=/; Secure; HttpOnly; SameSite=None\r\n')
	assert out.contains('\r\nSet-Cookie: plain=1; HttpOnly\r\n')
	assert out.contains('\r\nSet-Cookie: session=; Path=/; Max-Age=0; HttpOnly; SameSite=Lax\r\n')
}

fn test_invalid_cookies_are_dropped() {
	mut c := test_ctx(plain_get_request)!
	c.set_cookie(name: 'a b', value: '1')
	c.set_cookie(name: 'a', value: 'x;y')
	c.set_cookie(name: 'a', value: 'x y')
	c.set_cookie(name: 'a', value: '1', path: '/;Domain=evil')
	c.set_cookie(name: 'a', value: '1', domain: 'x\r\ny')
	c.set_cookie(name: 'big', value: 'v'.repeat(600)) // over the in-place buffer
	c.set_cookie(name: 'ok', value: '1')
	c.no_content(204)
	out := output_view(c.out)
	assert out.count('Set-Cookie') == 1 && out.contains('Set-Cookie: ok=1;')
}

fn test_header_buffer_is_reused_across_requests() {
	mut c := test_ctx(plain_get_request)!
	buf := literal_bytes(plain_get_request)
	for i in 0 .. 3 {
		c.begin(buf)
		unsafe {
			c.out.len = 0
		}
		c.set_cookie(name: 'n', value: '${i}')
		c.set_cookie(name: 'm', value: 'x${i}')
		c.no_content(204)
		out := output_view(c.out)
		assert out.contains('Set-Cookie: n=${i};') && out.contains('Set-Cookie: m=x${i};')
		assert c.nhval < 100 // started over, did not pile up
	}
}

fn test_set_allow() {
	mut c := test_ctx('DELETE /p HTTP/1.1\r\nHost: h\r\n\r\n')!
	c.allow = u16(1) << int(Method.get) | u16(1) << int(Method.head) | u16(1) << int(Method.post)
	c.set_allow()
	c.text(405, 'method not allowed')
	assert output_view(c.out).contains('\r\nAllow: GET, HEAD, POST\r\n')
	mut none_set := test_ctx('DELETE /p HTTP/1.1\r\nHost: h\r\n\r\n')!
	none_set.set_allow()
	none_set.text(405, 'x')
	assert !output_view(none_set.out).contains('\r\nAllow:')
}

fn test_helpers_allocate_nothing() {
	mut c := get_with('Cookie: theme=dark; session=abc123\r\n')!
	for _ in 0 .. 100 {
		run_helpers(mut c)
	}
	before := allocated_bytes()
	for _ in 0 .. 10000 {
		run_helpers(mut c)
	}
	assert allocated_bytes() - before == 0
}

fn run_helpers(mut c Ctx) {
	c.responded = false
	c.nextra = 0
	unsafe {
		c.out.len = 0
	}
	assert (c.cookie('session') or { '' }).len == 6
	assert c.method_name().len == 3
	assert c.body_text().len == 0
	c.set_cookie(name: 'session', value: 'abc123', max_age: 604800)
	c.allow = 7
	c.set_allow()
	c.redirect(303, '/items')
	assert c.out.len > 100
}

struct TRow {
	id      int
	message string
}

struct TPage {
	title string
	rows  []TRow
	admin bool
	tags  []string
	owner TRow
	count u8
}

fn page_of(src string, p TPage) string {
	t := parse_template(src) or { panic(err) }
	mut out := []u8{}
	t.render(mut out, p)
	return out.bytestr()
}

const tricky = '<b>"Tom" & \'Jerry\'</b>'

fn test_fields_are_escaped_unless_raw() {
	p := TPage{
		title: tricky
	}
	assert page_of('{{title}}', p) == '&lt;b&gt;&#34;Tom&#34; &amp; &#39;Jerry&#39;&lt;/b&gt;'
	assert page_of('{{{title}}}|{{& title}}', p) == tricky + '|' + tricky
	assert page_of('a{{! not shown }}b{{ missing }}c', p) == 'abc'
}

// escaped_by_runs is escape_html as it was up to v2.17.0; the pages must stay the same.
fn escaped_by_runs(s string) []u8 {
	mut out := []u8{}
	mut run := 0
	for k in 0 .. s.len {
		e := html_esc[s[k]]
		if e == 0 {
			continue
		}
		out << s[run..k].bytes()
		out << html_entities[e].bytes()
		run = k + 1
	}
	out << s[run..].bytes()
	return out
}

fn escaped(s string) []u8 {
	mut out := []u8{}
	_ = escape_html(mut out, s)
	return out
}

fn test_escape_known_pages() {
	for s, want in {
		'':                                   ''
		'"quoted" and \'quoted\'':            '&#34;quoted&#34; and &#39;quoted&#39;'
		'a & b && c':                         'a &amp; b &amp;&amp; c'
		'&amp; &lt;':                         '&amp;amp; &amp;lt;'
		'<script>alert("x")</script>':        '&lt;script&gt;alert(&#34;x&#34;)&lt;/script&gt;'
		"0123456789abcde<script src='//x'>&": '0123456789abcde&lt;script src=&#39;//x&#39;&gt;&amp;'
	} {
		assert escaped(s).bytestr() == want
		assert escaped_by_runs(s).bytestr() == want
		assert page_of('[{{title}}|{{{title}}}]', TPage{ title: s }) == '[${want}|${s}]'
	}
}

// Broken UTF-8 goes through byte for byte: stray and cut sequences, overlong forms of
// '<', a surrogate, bytes past U+10FFFF, NUL.
fn test_escape_broken_utf8() {
	for h in '80 fffe c0bc e080bc e282 eda080 f4908080 00 e2823c f09f2298'.split(' ') {
		bad := hex.decode(h)!
		for before in 0 .. 34 {
			mut b := []u8{len: before, init: `-`}
			b << bad
			b << '&<tail that fills another sixteen bytes>'.bytes()
			s := b.bytestr()
			assert escaped(s) == escaped_by_runs(s), '${h} after ${before}'
			if bad.all(it !in [`<`, `"`]) {
				assert escaped(s)[..before + bad.len] == b[..before + bad.len]
			}
		}
	}
}

fn test_escape_very_long_value() {
	line := 'plain text, then <b>"bold"</b> & \'more\'; caf\u00e9 \u20ac \U0001f600. '
	for s in [line.repeat(40000), 'x'.repeat(3_000_001), '<'.repeat(1_000_003)] {
		want := escaped_by_runs(s)
		assert escaped(s) == want
		assert page_of('{{title}}', TPage{ title: s }).bytes() == want
	}
}

// Every byte value at every place in the 16-byte turns, and strings past one chunk.
fn test_escape_every_byte_at_every_place() {
	for n in 0 .. 50 {
		for at in 0 .. n {
			for c in 0 .. 256 {
				mut s := []u8{len: n, init: u8(`a` + index % 26)}
				s[at] = u8(c)
				s[n - 1 - at] = `&`
				str := s.bytestr()
				assert escaped(str) == escaped_by_runs(str), '${n} ${at} ${c}'
			}
		}
	}
	for n in [esc_chunk - 1, esc_chunk, esc_chunk + 1, 5 * esc_chunk + 7] {
		for special in [u8(`<`), `x`] {
			s := []u8{len: n, init: if index % 3 == 0 { special } else { u8(`"`) }}
			mut out := 'head'.bytes()
			_ = escape_html(mut out, s.bytestr())
			assert out[..4].bytestr() == 'head' && out[4..] == escaped_by_runs(s.bytestr())
		}
	}
}

fn test_escape_into_a_slice_leaves_what_follows() {
	mut whole := 'ab-----------------------------------------------------------'.bytes()
	mut part := unsafe { whole[..2] }
	_ = escape_html(mut part, '<x>')
	assert part.bytestr() == 'ab&lt;x&gt;'
	assert whole[2..6].bytestr() == '----'
}

fn test_sections_loop_and_test() {
	p := TPage{
		rows:  [TRow{1, 'x<y'}, TRow{2, 'z'}]
		admin: true
		tags:  ['a', 'b&c']
		owner: TRow{7, 'me'}
		count: 3
	}
	src := '<ul>
{{#rows}}
  <li>{{id}}: {{message}}</li>
{{/rows}}
</ul>
{{#admin}}admin{{/admin}}{{^admin}}user{{/admin}}
{{#tags}}[{{.}}]{{/tags}}{{^rows}}none{{/rows}}
{{#owner}}{{id}}={{message}}{{/owner}} {{count}}'
	assert page_of(src, p) == '<ul>
  <li>1: x&lt;y</li>
  <li>2: z</li>
</ul>
admin
[a][b&amp;c]
7=me 3'
	assert page_of('{{^rows}}none{{/rows}}{{#admin}}x{{/admin}}', TPage{}) == 'none'
}

const test_invalid_templates = ['{{#rows}}', '{{/rows}}', '{{#a}}{{/b}}', '{{title', '{{}}']!

fn test_bad_templates_fail_to_parse() {
	for src in test_invalid_templates {
		if _ := parse_template(src) {
			assert false, src
		}
	}
}

// A page renders without allocating once the buffer has grown.
fn test_render_does_not_allocate() {
	t := parse_template('{{#rows}}<tr><td>{{id}}</td><td>{{message}}</td></tr>{{/rows}}') or {
		panic(err)
	}
	mut rows := []TRow{cap: 200}
	for k in 0 .. 200 {
		rows << TRow{k, 'a & b < "c"'}
	}
	p := TPage{
		rows: rows
	}
	mut out := []u8{cap: 64 * 1024}
	t.render(mut out, p)
	before := gc_heap_usage().bytes_since_gc
	for _ in 0 .. 100 {
		unsafe {
			out.len = 0
		}
		t.render(mut out, p)
	}
	assert gc_heap_usage().bytes_since_gc == before
	assert out.len > 200 * 40
}

fn fill_noise(mut out []u8, seed u32) {
	mut x := seed
	for mut byte in out {
		x = x * 1664525 + 1013904223
		byte = u8(x >> 16)
	}
}

fn test_sha1_matches_the_standard_library() {
	storage := []u8{len: 120}
	mut reference := vsha1.new()
	mut expected := []u8{len: vsha1.size}
	for n in 0 .. storage.len {
		mut src := view(storage, 0, n)
		fill_noise(mut src, u32(n + 1))
		mut d := [20]u8{}
		sha1(src.data, n, mut d)
		reference.reset()
		reference.write(src) or { panic(err) }
		reference.checksum_into(mut expected)
		assert d[..] == expected, 'length ${n}'
	}
}

fn test_ws_accept_rfc_example() {
	mut out := [28]u8{}
	ws_accept('dGhlIHNhbXBsZSBub25jZQ==', mut out)
	// Borrow the fixed output only for this comparison.
	got := unsafe { tos(&out[0], out.len) }
	assert got == 's3pPLMBiTxaQ9kYGzzhZRbK+xOo='
}

fn test_ws_key_shape() {
	assert valid_ws_key('dGhlIHNhbXBsZSBub25jZQ==')
	assert !valid_ws_key('dGhlIHNhbXBsZSBub25jZQ=')
	assert !valid_ws_key('dGhlIHNhbXBsZSBub25jZQ=x')
	assert !valid_ws_key('dGhlIHNhbXBsZSBub25jZ!==')
}

// encode_scalar writes the reference UTF-8 bytes, including surrogate test cases,
// and returns the number of bytes written.
fn encode_scalar(mut b [4]u8, r u32) int {
	if r < 0x80 {
		b[0] = u8(r)
		return 1
	}
	if r < 0x800 {
		b[0] = u8(0xc0 | r >> 6)
		b[1] = u8(0x80 | r & 0x3f)
		return 2
	}
	if r < 0x10000 {
		b[0] = u8(0xe0 | r >> 12)
		b[1] = u8(0x80 | (r >> 6) & 0x3f)
		b[2] = u8(0x80 | r & 0x3f)
		return 3
	}
	b[0] = u8(0xf0 | r >> 18)
	b[1] = u8(0x80 | (r >> 12) & 0x3f)
	b[2] = u8(0x80 | (r >> 6) & 0x3f)
	b[3] = u8(0x80 | r & 0x3f)
	return 4
}

fn utf8_ok(b []u8) bool {
	return valid_utf8(b.data, b.len)
}

fn test_valid_utf8_every_scalar_value() {
	mut b := [4]u8{}
	mut s := []u8{cap: 26}
	append_str(mut s, 'abcdefghij')
	prefix_len := s.len
	for r := u32(0); r <= 0x10ffff; r++ {
		n := encode_scalar(mut b, r)
		surrogate := r >= 0xd800 && r <= 0xdfff
		assert valid_utf8(&b[0], n) == !surrogate, 'U+${r:04X}'
		// also inside an ASCII run, so the 8-byte path hands over correctly
		if r % 4099 == 0 {
			s.trim(prefix_len)
			put(mut s, &b[0], n)
			append_str(mut s, 'klmnopqrstuv')
			assert utf8_ok(s) == !surrogate
		}
	}
}

fn test_valid_utf8_rejects_malformed() {
	bad := [
		'\x80', // lone continuation
		'\xc0\x80', // overlong NUL
		'\xc1\xbf',
		'\xe0\x80\x80', // overlong
		'\xf0\x80\x80\x80',
		'\xf4\x90\x80\x80', // past U+10FFFF
		'\xf5\x80\x80\x80',
		'\xff',
		'\xc3', // truncated
		'\xe2\x82',
		'\xf0\x9f\x98',
		'\xe2\x28\xa1', // bad continuation
	]!
	for sample in bad {
		b := literal_bytes(sample)
		assert !utf8_ok(b), b.hex()
	}
	// truncated after an 8-byte ASCII run
	s := literal_bytes('01234567\xce\xba\xe1\xbd\xb9\xcf')
	assert !utf8_ok(s)
	assert utf8_ok([]u8{})
	assert utf8_ok(literal_bytes('κόσμε, ascii and 😀'))
}

fn test_unmask_round_trips_every_length() {
	mask := [u8(0x12), 0x34, 0x56, 0x78]!
	original := []u8{len: 40}
	masked := []u8{len: 40}
	for n in 0 .. original.len {
		mut src := view(original, 0, n)
		mut b := view(masked, 0, n)
		fill_noise(mut src, u32(n + 7))
		copy(mut b, src)
		ws_unmask(b.data, n, &mask[0])
		for i in 0 .. n {
			assert b[i] == src[i] ^ mask[i & 3]
		}
		ws_unmask(b.data, n, &mask[0])
		assert b == src
	}
}

fn test_frame_header_lengths() {
	pattern := []u8{len: 256, init: u8(index)}
	payload := pattern.repeat(256)
	mut out := []u8{}
	for n in [0, 125, 126, 65535, payload.len]! {
		out.clear()
		if n == 126 {
			out.ensure_cap(payload.len + 10)
		}
		p := view(payload, 0, n)
		ws_frame(mut out, ws_binary, p.data, n)
		assert out[0] == 0x82
		h := if n < 126 {
			2
		} else if n < 65536 {
			4
		} else {
			10
		}
		assert out.len == h + n, 'length ${n}'
		assert view(out, h, n) == p
	}
	mut close_out := []u8{}
	ws_close_frame(mut close_out, 1000, 'r'.repeat(200))
	assert close_out[1] == 125 && close_out[2] == 0x03 && close_out[3] == 0xe8
	close_out.clear()
	ws_close_frame(mut close_out, 0, 'ignored')
	assert output_view(close_out) == '\x88\x00'
}

fn test_ws_close_frame_never_cuts_a_utf8_character() {
	// 122 ASCII bytes then a 2-byte character: the 125-byte control frame
	// holds the code and 123 reason bytes, so the cut would land on the
	// first half of 'é' unless it steps back to a character boundary.
	mut out := []u8{}
	ws_close_frame(mut out, 1000, 'a'.repeat(122) + 'é')
	assert out.len == 2 + 2 + 122, out.len.str()
	assert out[1] == 124 && out[2] == 0x03 && out[3] == 0xe8
	assert utf8_ok(view(out, 4, out.len - 4))
	for b in view(out, 4, out.len - 4) {
		assert b == u8(`a`)
	}
	// A 3-byte character cut after its first byte steps back the same way.
	out.clear()
	ws_close_frame(mut out, 1000, 'a'.repeat(121) + '€' + 'x')
	assert out.len == 2 + 2 + 121, out.len.str()
	assert utf8_ok(view(out, 4, out.len - 4))
	// A character that fits whole is kept even when what follows is cut.
	out.clear()
	ws_close_frame(mut out, 1000, 'a'.repeat(121) + 'é' + 'x')
	assert out.len == 2 + 2 + 123, out.len.str()
	assert utf8_ok(view(out, 4, out.len - 4))
}

fn ws_upgrade_proto(protocol string) !int {
	raw := 'GET /ws HTTP/1.1\r\nHost: h\r\nUpgrade: websocket\r\nConnection: Upgrade\r\nSec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==\r\nSec-WebSocket-Version: 13\r\nSec-WebSocket-Protocol: ${protocol}\r\n\r\n'
	mut c := test_ctx(raw)!
	h := &WsHandler{ protocols: ['chat'] }
	c.ws_upgrade(h)
	assert c.status == 101
	return c.ws_proto
}

fn test_ws_upgrade_matches_subprotocols_case_sensitively() {
	// RFC 6455 4.1: the server's value must be one the client sent, byte
	// for byte; 'Chat' is not 'chat'.
	assert ws_upgrade_proto('chat')! == 0
	assert ws_upgrade_proto('Chat')! == -1
	assert ws_upgrade_proto('CHAT')! == -1
	assert ws_upgrade_proto('other, chat')! == 0
	assert ws_upgrade_proto('other, Chat')! == -1
}

fn append_pg_length(mut b []u8, n int) {
	b << u8(n >> 24)
	b << u8(n >> 16)
	b << u8(n >> 8)
	b << u8(n)
}

// append_pg_message writes a backend message directly into the reply.
fn append_pg_message(mut b []u8, t u8, body string) {
	b << t
	append_pg_length(mut b, 4 + body.len)
	append_str(mut b, body)
}

// append_data_row writes a DataRow directly into the reply. A NULL has length -1.
fn append_data_row(mut b []u8, cols []?string) {
	mut n := 4 + 2 + 4 * cols.len
	for c in cols {
		if v := c {
			n += v.len
		}
	}
	b.ensure_cap(b.len + 1 + n)
	b << `D`
	append_pg_length(mut b, n)
	b << u8(cols.len >> 8)
	b << u8(cols.len)
	for c in cols {
		if v := c {
			append_pg_length(mut b, v.len)
			append_str(mut b, v)
		} else {
			append_pg_length(mut b, -1)
		}
	}
}

struct Person {
	id     int
	name   string
	score  f64
	active bool
	big    i64
}

const pg_ann_row = [?string('1'), 'ann', '2.5', 't', '9000000000']
const pg_null_row = [?string('2'), none, '-1', 'f', none]

fn test_rows_and_columns() {
	mut msgs := []u8{cap: 96}
	append_pg_message(mut msgs, `2`, '')
	append_data_row(mut msgs, pg_ann_row)
	append_data_row(mut msgs, pg_null_row)
	append_pg_message(mut msgs, `C`, 'SELECT 2\0')
	mut r := queried_from(msgs)
	assert r.err == .none && r.affected == 2 && r.message == ''
	assert r.next()
	assert r.cols() == 5
	assert r.col_int(0) == 1 && r.col_text(1) == 'ann' && r.col_f64(2) == 2.5 && r.col_bool(3)
	assert r.col_i64(4) == 9000000000 && !r.is_null(1)
	mut p := Person{}
	r.decode(mut p)
	assert p == Person{1, 'ann', 2.5, true, 9000000000}
	assert r.next()
	assert r.is_null(1) && r.col_text(1) == '' && r.col_int(2) == -1 && !r.col_bool(3)
	assert r.is_null(4) && r.col_i64(4) == 0 && r.is_null(5) && r.is_null(-1)
	r.decode(mut p)
	assert p == Person{2, '', -1, false, 0}
	assert !r.next()
	assert !r.next()
}

fn test_a_refused_query() {
	mut msgs := []u8{cap: 48}
	append_pg_message(mut msgs, `E`, 'SERROR\x00Mrelation "x" does not exist\x00\x00')
	mut r := queried_from(msgs)
	assert r.err == .query && r.message == 'relation "x" does not exist'
	assert !r.next()
}

fn test_command_tags() {
	mut msgs := []u8{cap: 20}
	append_pg_message(mut msgs, `C`, 'INSERT 0 7\0')
	assert queried_from(msgs).affected == 7
	msgs.clear()
	append_pg_message(mut msgs, `C`, 'UPDATE 12\0')
	assert queried_from(msgs).affected == 12
	msgs.clear()
	append_pg_message(mut msgs, `C`, 'CREATE TABLE\0')
	assert queried_from(msgs).affected == 0
}

const pg_first_row = [?string('1')]
const pg_cut_row = [?string('22')]

fn test_truncated_messages_end_the_rows() {
	mut msgs := []u8{cap: 32}
	append_data_row(mut msgs, pg_first_row)
	append_data_row(mut msgs, pg_cut_row)
	// cut inside the second row
	mut r := queried_from(view(msgs, 0, msgs.len - 1))
	assert r.next() && r.col_int(0) == 1
	assert !r.next()
	// One column claims 50 bytes (0x32), but only x follows.
	mut bad := []u8{cap: 12}
	append_pg_message(mut bad, `D`, '\x00\x01\x00\x00\x00\x32x')
	mut r2 := queried_from(bad)
	assert r2.next() && r2.cols() == 0
}

fn test_binds() {
	mut c := Ctx.new()
	c.begin([]u8{})
	c.bind_int(-42)
	c.bind_str('hi')
	c.bind_null()
	c.bind_bool(true)
	assert c.nq == 4 && output_view(c.qparams) == '-42hitrue'
	assert c.qlens[0] == 3 && c.qlens[1] == 2 && c.qlens[2] == -1 && c.qlens[3] == 4
	// no database registered: cb runs at once with .invalid, parameters dropped
	c.db_query(Statement{0, 1}, fn (mut c Ctx, arg u64) {}, 0)
	assert !c.deferred && c.queried().err == .invalid && c.nq == 0
	// too many parameters: counted, not stored
	c.begin([]u8{})
	for i in 0 .. pg_max_params + 2 {
		c.bind_int(i)
	}
	assert c.nq == pg_max_params + 2
	c.begin([]u8{})
	assert c.nq == 0 && c.qparams.len == 0
}

fn rows_of(mut out []u8, reply_literal string) Queried {
	mut r := replied_from(literal_bytes(reply_literal))
	out.clear()
	mut first := true
	for r.next() {
		if !first {
			out << `|`
		}
		first = false
		for i in 0 .. r.cols() {
			if i > 0 {
				out << `,`
			}
			append_str(mut out, if r.is_null(i) { '~' } else { r.col_text(i) })
		}
	}
	return r
}

const test_malformed_resp_frames = ['?x\r\n', '+a\rb\r\n', '$x\r\n', '$3\r\nabcde', '*z\r\n']!

const test_whole_resp_frames = ['+OK\r\n', '-ERR no\r\n', ':42\r\n', '$3\r\nabc\r\n', '$0\r\n\r\n',
	'$-1\r\n', '*-1\r\n', '*0\r\n', '*2\r\n$1\r\na\r\n:7\r\n', '*2\r\n*1\r\n+x\r\n$-1\r\n']!

fn test_resp_end() {
	for s in test_whole_resp_frames {
		b := literal_bytes(s)
		assert resp_end(b, 0) == b.len, s
		// every prefix is not whole yet
		for n in 0 .. b.len {
			assert resp_end(view(b, 0, n), 0) == -1, '${s} [..${n}]'
		}
	}
	// two replies back to back: the first ends where the second starts
	pair := literal_bytes('+OK\r\n:1\r\n')
	assert resp_end(pair, 0) == 5
	assert resp_end(pair, 5) == pair.len
	// not RESP
	for s in test_malformed_resp_frames {
		b := literal_bytes(s)
		assert resp_end(b, 0) == -2, s
	}
	mut b := []u8{cap: 52}
	for _ in 0 .. 12 {
		append_str(mut b, '*1\r\n')
	}
	append_str(mut b, ':1\r\n')
	assert resp_end(b, 0) == -2
}

fn test_replies_as_rows() {
	mut out := []u8{cap: 16}
	r1 := rows_of(mut out, '+OK\r\n')
	assert r1.err == .none && output_view(out) == 'OK'
	r2 := rows_of(mut out, ':42\r\n')
	assert r2.affected == 42 && output_view(out) == '42'
	rows_of(mut out, '$5\r\nhe\r\no\r\n')
	assert output_view(out) == 'he\r\no'
	rows_of(mut out, '$-1\r\n')
	assert output_view(out) == ''
	rows_of(mut out, '*-1\r\n')
	assert output_view(out) == ''
	// MGET with a missing key: a NULL column
	rows_of(mut out, '*3\r\n$1\r\na\r\n$-1\r\n:5\r\n')
	assert output_view(out) == 'a|~|5'
	// arrays inside the array are rows with a column each
	rows_of(mut out, '*2\r\n*2\r\n$2\r\nk1\r\n$2\r\nv1\r\n*3\r\n+k2\r\n*1\r\n:0\r\n$-1\r\n')
	assert output_view(out) == 'k1,v1|k2,~,~'
	r8 := rows_of(mut out, '-WRONGTYPE wrong kind of value\r\n')
	assert r8.err == .query && r8.message == 'WRONGTYPE wrong kind of value' && output_view(out) == ''
	// columns read as numbers too
	mut r := replied_from(literal_bytes('*1\r\n*2\r\n:7\r\n$4\r\n2.50\r\n'))
	assert r.next()
	assert r.col_int(0) == 7 && r.col_f64(1) == 2.5
	assert !r.next()
}

struct KV {
	key   string
	value int
}

fn test_reply_decode() {
	mut r := replied_from(literal_bytes('*2\r\n*2\r\n$1\r\na\r\n:1\r\n*2\r\n$1\r\nb\r\n$2\r\n22\r\n'))
	mut got := []KV{cap: 2}
	for r.next() {
		mut kv := KV{}
		r.decode(mut kv)
		// The decoded keys borrow the static reply literal.
		got << kv
	}
	assert got == [KV{'a', 1}, KV{'b', 22}]
}

const test_truncated_resp_replies = ['*3\r\n$1\r\na\r\n', '*1\r\n*2\r\n$10\r\nab', '$9\r\nabc']!

// A reply cut short is read as far as it goes, never past its end.
fn test_reply_truncated() {
	for s in test_truncated_resp_replies {
		mut r := replied_from(literal_bytes(s))
		mut n := 0
		for r.next() && n < 10 {
			for i in 0 .. r.cols() {
				_ = r.col_text(i)
			}
			n++
		}
		assert n < 10, s
	}
}

fn test_redis_binds_a_command() {
	mut c := Ctx.new()
	c.begin([]u8{})
	c.bind_str('SET')
	c.bind_str('k')
	c.bind_int(5)
	assert c.nq == 3 && output_view(c.qparams) == 'SETk5'
	c.redis(Redis{ id: 3 }, fn (mut c Context, arg u64) {}, 9)
	assert !c.deferred && c.queried().err == .invalid
}
