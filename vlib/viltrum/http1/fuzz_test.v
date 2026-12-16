module http1

import os
import rand

fn frame_and_parse(b []u8) !Head {
	mut f := Frame{}
	n := frame(b, mut f, Limits{})!
	if n < 0 {
		return error('incomplete')
	}
	mut h := Head{}
	parse_head(b, f.head_end, mut h)!
	return h
}

// Framing a front proxy might read differently than we do. Every case must be
// refused (the engine answers 4xx and closes), never silently "fixed".
fn test_rejects_ambiguous_framing() {
	bad := [
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length : 5\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nContent-Length: 6\r\n\r\nhelloo',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\nContent-Length: 5\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5, 5\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 5abc\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: +5\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0x5\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: \r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 4294967301\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 42949672965\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 1073741825\r\n\r\nhello',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 99999999999999999999999\r\n\r\nhello',
		'GET / HTTP/1.1\r\nHost: x\r\n folded: value\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\nX: a\nContent-Length: 5\r\n\r\nhello',
		'GET / HTTP/1.1\r\nHost: x\r\nX: a\rb\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\nX: a\x00b\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: a\r\nHost: b\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\nX(y): z\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding : chunked\r\n\r\n',
		'GET /a\nb HTTP/1.1\r\nHost: x\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: gzip, chunked\r\n\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked, chunked\r\n\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n',
		'POST / HTTP/1.0\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n0x5\r\nhello\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n-5\r\nhello\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n000000005\r\nhello\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhelloX0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n5\nhello\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n5 x\x00\r\nhello\r\n0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhel',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n0\r\nBad Trailer\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n0\r\n',
		' GET / HTTP/1.1\r\nHost: x\r\n\r\n',
		'GET  / HTTP/1.1\r\nHost: x\r\n\r\n',
		'GET / HTTP/1.1 \r\nHost: x\r\n\r\n',
		'G(T / HTTP/1.1\r\nHost: x\r\n\r\n',
		'GET foo HTTP/1.1\r\nHost: x\r\n\r\n',
	]
	for raw in bad {
		if _ := frame_and_parse(raw.bytes()) {
			assert false, 'accepted: ${raw.replace('\r', '\\r').replace('\n', '\\n')}'
		}
		// and the HTTP/1.1 fast path, which has no frame() in front of its parse
		mut f := Frame{}
		mut h := Head{}
		if n := frame_fast(raw.bytes(), mut f, mut h, Limits{}) {
			assert n < 0, 'fast path accepted: ${raw.replace('\r', '\\r').replace('\n', '\\n')}'
		}
	}
}

fn test_accepts_well_formed_edges() {
	ok := [
		'GET / HTTP/1.1\r\nHost: x\r\nX-Tab:\tv\t\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n',
		'POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 005\r\n\r\nhello',
		"GET / HTTP/1.1\r\nHost: x\r\nX-Ok!#$%&'*+-.^_`|~: v\r\n\r\n",
		'GET / HTTP/1.1\r\nHost: x\r\nX-Utf8: caf\xc3\xa9\r\n\r\n',
		'GET / HTTP/1.1\r\nHost: x\r\nX-Empty:\r\n\r\n',
	]
	for raw in ok {
		frame_and_parse(raw.bytes()) or { assert false, '${raw}: ${err.msg()}' }
	}
}

const fuzz_seeds = [
	'GET /hi/tunay?x=1 HTTP/1.1\r\nHost: localhost\r\nUser-Agent: t\r\n\r\n',
	'POST /echo HTTP/1.1\r\nHost: x\r\nContent-Length: 5\r\n\r\nhello',
	'OPTIONS * HTTP/1.1\r\nHost: x\r\n\r\n',
	'GET http://x/a/../b?q HTTP/1.1\r\nHost: x\r\nConnection: close\r\n\r\n',
	'POST /c HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n4;ext=1\r\nWiki\r\n5\r\npedia\r\n0\r\nX-T: 1\r\n\r\n',
]

const fuzz_tokens = [':', ' ', '\t', '\r', '\n', '\r\n', '\r\n\r\n', '\x00', '\xff', ',',
	'Content-Length: ', 'Transfer-Encoding: ', 'Host: ', 'Connection: close', '%', '?', '/../',
	'-1', '4294967296', 'HTTP/1.1', 'HTTP/1.0', ';', '0\r\n\r\n']

// Random mutations over seed requests. Invariants: no panic (V aborts on OOB), and
// every span of an accepted head lies inside the buffer.
fn test_fuzz_parse() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x1])
	for _ in 0 .. iters {
		mut b := fuzz_seeds[rand.intn(fuzz_seeds.len) or { 0 }].bytes()
		for _ in 0 .. 1 + (rand.intn(4) or { 0 }) {
			b = mutate(b)
		}
		h := frame_and_parse(b) or { continue }
		assert h.nfields <= max_fields
		assert h.path.start + h.path.len <= b.len
		assert h.query.start + h.query.len <= b.len
		for k in 0 .. h.nfields {
			f := h.fields[k]
			assert f.name.len > 0 && f.name.start + f.name.len <= b.len
			assert f.value.start + f.value.len <= b.len
		}
	}
}

// One parsed message as text, everything both parse paths fill in, to compare them.
fn parsed(n int, f Frame, h Head) string {
	mut s := '${n} ${f.head_end} ${f.content_length} ${f.chunked} ${f.expect_continue} ${h.method} ${h.method_raw} ${h.target} ${h.path} ${h.query} ${h.minor} ${h.keep_alive} ${h.host_seen} ${h.chunked} ${h.content_length} ${h.expect_continue} ${h.nfields}'
	for k in 0 .. h.nfields {
		s += ' ${h.fields[k].name}=${h.fields[k].value}'
	}
	return s
}

// The engine parses a head two ways: frame_fast (frame and parse in one pass, the
// HTTP/1.1 fast path) and frame + parse_head (HTTP/2 and HTTP/3 heads, and a request
// whose body came in a later read). Both must accept and refuse the same messages and
// read the same head from what they accept, so the two cannot drift apart. The one
// allowed difference: frame_fast may refuse a head that frame was still waiting on.
fn test_fuzz_both_parse_paths_agree() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x9])
	for _ in 0 .. iters {
		mut b := fuzz_seeds[rand.intn(fuzz_seeds.len) or { 0 }].bytes()
		for _ in 0 .. 1 + (rand.intn(4) or { 0 }) {
			b = mutate(b)
		}
		mut f1 := Frame{}
		mut h1 := Head{}
		mut slow := 'refused'
		if n := frame(b, mut f1, Limits{}) {
			slow = 'waiting'
			if f1.head_end != 0 {
				slow = if _ := parse_head(b, f1.head_end, mut h1) {
					parsed(n, f1, h1)
				} else {
					'refused'
				}
			}
		}
		mut f2 := Frame{}
		mut h2 := Head{}
		mut fast := 'refused'
		if n := frame_fast(b, mut f2, mut h2, Limits{}) {
			fast = if f2.head_end == 0 { 'waiting' } else { parsed(n, f2, h2) }
		}
		if slow == 'waiting' && fast == 'refused' {
			continue
		}
		assert slow == fast, b.bytestr()
	}
}

const reply_seeds = [
	'HTTP/1.1 200 OK\r\nContent-Length: 5\r\nContent-Type: a/b\r\n\r\nhello',
	'HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n5\r\nhello\r\n3;x\r\nabc\r\n0\r\nT: 1\r\n\r\n',
	'HTTP/1.0 200 OK\r\nConnection: keep-alive\r\nContent-Length: 2\r\n\r\nok',
	'HTTP/1.1 100 Continue\r\n\r\nHTTP/1.1 204 No Content\r\n\r\n',
	'HTTP/1.1 200 OK\r\n\r\nuntil close',
]

// Random mutations over replies from an upstream. Invariants: no panic; a reply framed
// whole and framed as it arrives a byte at a time end at the same place, with the same
// status and body; the body stays inside what was framed.
fn test_fuzz_reply() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int() / 4
	rand.seed([u32(0x5eed), 0x4])
	for _ in 0 .. iters {
		mut b := reply_seeds[rand.intn(reply_seeds.len) or { 0 }].bytes()
		for _ in 0 .. 1 + (rand.intn(4) or { 0 }) {
			b = mutate(b)
		}
		eof := rand.intn(2) or { 0 } == 1
		mut f := ReplyFrame{}
		n := frame_reply(b, mut f, false, eof, 4096) or { continue }
		if n < 0 {
			continue
		}
		assert n <= b.len && f.head_end <= n
		mut g := ReplyFrame{}
		mut m := -1
		for i in 1 .. n + 1 {
			m = frame_reply(b[..i], mut g, false, eof && i == b.len, 4096) or { -2 }
			if m != -1 {
				break
			}
		}
		if f.until_close {
			continue // whole only at eof, which the prefixes before the last are not
		}
		assert m == n, b.bytestr()
		assert g.status == f.status && g.interim == f.interim
		if !f.interim {
			mut c1 := b.clone()
			mut c2 := b[..n].clone()
			b1 := reply_body(c1, &f, n)
			b2 := reply_body(c2, &g, n)
			assert b1 == b2
			assert b1.len <= n - f.head_end
		}
	}
}

fn mutate(b []u8) []u8 {
	mut out := b.clone()
	pos := if out.len == 0 { 0 } else { rand.intn(out.len) or { 0 } }
	op := rand.intn(5) or { 0 }
	match op {
		0 {
			if out.len > 0 {
				out[pos] = u8(rand.intn(256) or { 0 })
			}
		}
		1 {
			if out.len > 0 {
				out.delete(pos)
			}
		}
		2 {
			// a local, not inline: V 0.5.2 emits the argument twice for insert_many (data
			// and len), so an inline rand call took data from one token and len from another
			tok := fuzz_tokens[rand.intn(fuzz_tokens.len) or { 0 }].bytes()
			out.insert(pos, tok)
		}
		3 {
			end := pos + (rand.intn(16) or { 0 })
			out = out[..pos].clone()
			out << b[if end < b.len { end } else { b.len }..]
		}
		else {
			out = out[..pos].clone()
		}
	}

	return out
}

// set_query makes the query string q the whole of c's request. It skips the request
// line on purpose: decoding must hold up on any bytes, not only on bytes the parser lets in.
fn set_query(mut c Ctx, q []u8) {
	c.head.query = Span{
		start: 0
		len:   q.len
	}
	c.begin(q)
}

const query_seeds = ['a=1&b=2', 'name=a%20b&flag&x=1+2&k%65y=v', 'q=%C3%A9t%C3%A9', '=v&&a==b&',
	'%41%4=%4&%zz=%%']

const query_tokens = ['%', '%4', '%41', '%4g', '%G1', '%%', '%00', '%ff', '%FF', '+', '&', '=',
	'&&', '==', 'a', 'k', '\x00', '\xff']

const query_names = ['a', 'b', 'k', 'q', 'x', 'name', 'key', '', ' ', '%', 'A']

// Random mutations over query strings. Invariants: no panic, and a decoded value is
// never longer than the query it came from.
fn test_fuzz_query_decode() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x2])
	mut c := Ctx.new()
	for _ in 0 .. iters {
		mut q := query_seeds[rand.intn(query_seeds.len) or { 0 }].bytes()
		for _ in 0 .. 1 + (rand.intn(4) or { 0 }) {
			pos := if q.len == 0 { 0 } else { rand.intn(q.len + 1) or { 0 } }
			if rand.intn(3) or { 0 } == 0 {
				tok := query_tokens[rand.intn(query_tokens.len) or { 0 }].bytes()
				q.insert(pos, tok)
			} else {
				q = mutate(q)
			}
		}
		set_query(mut c, q)
		for name in query_names {
			v := c.query_param(name) or { continue }
			assert v.len <= q.len
		}
		c.query_int('a') or {}
	}
}

// Any bytes, each sent as %XX with mixed-case hex (a space sometimes as '+'), come
// back exactly.
fn test_fuzz_query_round_trip() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	rand.seed([u32(0x5eed), 0x3])
	mut c := Ctx.new()
	hex := '0123456789abcdef0123456789ABCDEF'
	for _ in 0 .. iters {
		raw := []u8{len: rand.intn(24) or { 0 }, init: u8(rand.intn(256) or { 0 })}
		mut q := 'x=1&k='.bytes()
		for b in raw {
			if b == ` ` && rand.intn(2) or { 0 } == 0 {
				q << `+`
				continue
			}
			up := if rand.intn(2) or { 0 } == 0 { 0 } else { 16 }
			q << `%`
			q << hex[up + (b >> 4)]
			q << hex[up + (b & 0xf)]
		}
		q << '&k=second'.bytes()
		set_query(mut c, q)
		got := c.query_param('k') or {
			assert false, q.bytestr()
			return
		}
		assert got.bytes() == raw, q.bytestr()
		assert c.query_param('x')? == '1'
	}
}
