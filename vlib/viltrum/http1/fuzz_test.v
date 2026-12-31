module http1

import math.bits
import os
import rand
import rand.wyrand

// The hot path trades bounds checks and passes for speed (direct_array_access,
// memchr, a table, one writer). These tests hold each fast version to the plain one
// it replaced, on generated input, so a slip shows up as a mismatch instead of a
// silent out-of-bounds read.

const pieces = ['\r\n', '\r', '\n', ':', ': ', ' ', '\t', 'a', 'X', 'c', 'T', 'e', 'Content-Length',
	'content-length:', 'Transfer-Encoding', 'transfer-encoding: chunked', 'Expect',
	'expect:100-continue', 'chunked', '5', '\r\n\r\n', 'Host: x', '\x00', '\x7f', '\xff']!

const request_line_prefix = 'GET / HTTP/1.1\r\n'

// The fuzz fixtures use small positive bounds. Draw directly from the same
// generator as rand.intn without forwarding a second result on every byte.
@[inline]
fn scan_draw(bound int) int {
	return int(rand.u32n(u32(bound)) or { panic(err) })
}

// Supply four 16-bit candidates per random word for the unseeded scans.
// For bounds up to 256, fewer than one in 256 candidates need a retry.
struct ScanDraws {
mut:
	rng  wyrand.WyRandRNG
	word u64
	left int
}

@[inline]
fn (mut src ScanDraws) draw(bound int) int {
	size := u32(bound)
	for {
		if src.left == 0 {
			src.word = src.rng.u64()
			src.left = 4
		}
		value := u32(u16(src.word))
		src.word >>= 16
		src.left--
		if size & (size - 1) == 0 {
			return int(value & (size - 1))
		}
		// Accept only complete groups of size consecutive candidates.
		remainder := value % size
		if value - remainder + size <= 65536 {
			return int(remainder)
		}
	}
}

fn noise_head(mut b []u8, r int, mut src ScanDraws) {
	b.trim(request_line_prefix.len)
	n := src.draw(24)
	for _ in 0 .. n {
		if src.draw(8) == 0 {
			b << u8(src.draw(256))
		} else {
			append_str(mut b, pieces[src.draw(pieces.len)])
		}
	}
	if r % 2 == 0 {
		append_str(mut b, '\r\n\r\n')
	}
}

fn ref_find_head_end(buf []u8, from int) int {
	mut i := from
	for i + 3 < buf.len {
		if buf[i] == `\r` && buf[i + 1] == `\n` && buf[i + 2] == `\r` && buf[i + 3] == `\n` {
			return i + 4
		}
		i++
	}
	return -1
}

fn ref_is_tchar(c u8) bool {
	if (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || (c >= `0` && c <= `9`) {
		return true
	}
	return match c {
		`!`, `#`, `$`, `%`, `&`, `'`, `*`, `+`, `-`, `.`, `^`, `_`, `\``, `|`, `~` { true }
		else { false }
	}
}

fn test_tchar_table() {
	for c in 0 .. 256 {
		assert is_tchar(u8(c)) == ref_is_tchar(u8(c)), 'byte ${c}'
	}
}

fn test_head_end_and_framing_fields_match_the_plain_scans() {
	mut src := ScanDraws{}
	mut b := []u8{cap: 256}
	append_str(mut b, request_line_prefix)
	for r in 0 .. 100_000 {
		noise_head(mut b, r, mut src)
		// The fixed prefix keeps these offsets in bounds and in ascending order.
		// A match holds until the start moves past its first byte.
		mut expected := ref_find_head_end(b, 0)
		for from in [0, 1, 3, b.len / 2, b.len - 3, b.len]! {
			if expected >= 0 && from > expected - 4 {
				expected = ref_find_head_end(b, from)
			}
			assert find_head_end(b, from) == expected, b.hex()
		}
		mut te := Span{}
		mut cl := Span{}
		mut ex := Span{}
		framing_fields(b, mut te, mut cl, mut ex)
		assert te == header_value(b, 'transfer-encoding'), b.hex()
		assert cl == header_value(b, 'content-length'), b.hex()
		assert ex == header_value(b, 'expect'), b.hex()
	}
}

// mask_date blanks the 29-byte Date value before the output buffer is reused.
fn mask_date(mut out []u8) {
	i := str_view(out, 0, out.len).index('\r\nDate: ') or { return }
	start := i + 8
	if start + 29 > out.len {
		return
	}
	for j in start .. start + 29 {
		out[j] = `#`
	}
}

fn test_fast_writer_matches_the_slow_one() {
	statuses := [99, 100, 101, 200, 204, 301, 304, 404, 426, 500, 599, 999, 1000]!
	types := ['', 'text/plain', 'bad\r\ntype']!
	mut fast := Ctx.new()
	mut slow := Ctx.new()
	fast.out = []u8{cap: 4096}
	slow.out = []u8{cap: 4096}
	writers := [&fast, &slow]!
	body := 'b'.repeat(299)
	mut value := []u8{cap: 6}
	value << `v`
	header_names := ['X-K0', 'X-K1', 'X-K2']!
	for r in 0 .. 20_000 {
		status := statuses[r % statuses.len]
		extra_count := r % 4
		// Both writers consume the header before the next round reuses value.
		if extra_count > 0 {
			value.trim(1)
			append_int(mut value, r)
		}
		extra_value := str_view(value, 0, value.len)
		send_date := r % 3 != 0
		server := if r % 5 == 0 { 'viltrum' } else { '' }
		close_after := r % 7 == 0
		minor := if r % 11 == 0 { 0 } else { 1 }
		method := if r % 13 == 0 { Method.head } else { Method.get }
		for x in writers {
			mut c := unsafe { x }
			c.out.clear()
			c.send_date = send_date
			c.server = server
			c.close_after = close_after
			c.head.minor = minor
			c.head.method = method
			c.nextra = extra_count
			for k in 0 .. extra_count {
				c.extra[k] = HeaderPair{header_names[k], extra_value}
			}
		}
		body_len := r % (body.len + 1)
		ct := types[r % types.len]
		ce := if r % 6 == 0 { 'gzip' } else { '' }
		valid_status := status >= 100 && status <= 999
		assert fast.write_response_fast(status, ct, ce, body.str, body_len) == valid_status
		if !valid_status {
			continue
		}
		slow.write_response_slow(status, ct, ce, body.str, body_len)
		if send_date {
			// each Ctx has its own Date cache, and the second may tick between the writes
			mask_date(mut fast.out)
			mask_date(mut slow.out)
		}
		assert fast.out == slow.out, 'status ${status} round ${r}'
	}
	// no room: the fast writer declines and leaves out alone
	fast.out = []u8{cap: 10}
	assert !fast.write_response_fast(200, 'text/plain', '', c'hello', 5)
	assert fast.out.len == 0
}

// The request line and field-line scans before they went 8 bytes at a time.
fn ref_parse_request_line(buf []u8, limit int, mut h Head) !int {
	mut le := -1
	for i in 0 .. limit {
		if buf[i] == `\n` {
			return refuse(400, 'bare lf')
		}
		if buf[i] == `\r` {
			if i + 1 >= limit || buf[i + 1] != `\n` {
				return refuse(400, 'bare cr')
			}
			le = i
			break
		}
	}
	if le < 0 {
		return refuse(400, 'unterminated line')
	}
	mut sp1 := -1
	mut sp2 := -1
	for k in 0 .. le {
		c := buf[k]
		if c < 0x20 || c >= 0x7f {
			return refuse(400, 'bad request line')
		}
		if c == ` ` {
			if sp1 < 0 {
				sp1 = k
			} else if sp2 < 0 {
				sp2 = k
			} else {
				return refuse(400, 'bad request line')
			}
		}
	}
	if sp1 <= 0 || sp2 < 0 || sp2 == sp1 + 1 || sp2 == le - 1 {
		return refuse(400, 'bad request line')
	}
	for k in 0 .. sp1 {
		if !ref_is_tchar(buf[k]) {
			return refuse(400, 'bad method')
		}
	}
	h.method_raw = Span{
		start: 0
		len:   sp1
	}
	h.method = method_of(str_view(buf, 0, sp1))
	ver := str_view(buf, sp2 + 1, le - sp2 - 1)
	if ver == 'HTTP/1.1' {
		h.minor = 1
	} else if ver == 'HTTP/1.0' {
		h.minor = 0
	} else if ver.len == 8 && ver.starts_with('HTTP/') && ver[5].is_digit() && ver[6] == `.`
		&& ver[7].is_digit() {
		return refuse(505, 'http version not supported')
	} else {
		return refuse(400, 'bad version')
	}
	ts := sp1 + 1
	h.target = Span{
		start: ts
		len:   sp2 - ts
	}
	if sp2 - ts == 1 && buf[ts] == `*` {
		if h.method != .options {
			return refuse(400, 'asterisk-form without OPTIONS')
		}
		h.path = Span{
			start: ts
			len:   1
		}
		h.query = Span{
			start: sp2
			len:   0
		}
		return le
	}
	mut ps := ts
	if buf[ts] != `/` {
		t := str_view(buf, ts, sp2 - ts).to_lower()
		skip := if t.starts_with('http://') {
			7
		} else if t.starts_with('https://') {
			8
		} else {
			return refuse(400, 'bad request target')
		}
		ps = ts + skip
		for ps < sp2 && buf[ps] != `/` && buf[ps] != `?` {
			ps++
		}
	}
	mut q := ps
	for q < sp2 && buf[q] != `?` {
		q++
	}
	h.path = Span{
		start: ps
		len:   q - ps
	}
	h.query = if q < sp2 {
		Span{
			start: q + 1
			len:   sp2 - q - 1
		}
	} else {
		Span{
			start: sp2
			len:   0
		}
	}
	return le
}

// Walking backwards, each suffix inherits the next suffix's result unless
// its first byte is itself a line delimiter.
fn check_line_ends(b []u8) {
	mut expected := -3
	for from := b.len - 1; from >= 0; from-- {
		if b[from] == `\n` {
			expected = -1
		} else if b[from] == `\r` {
			expected = if from + 1 >= b.len || b[from + 1] != `\n` { -2 } else { from }
		}
		assert line_end_at(b, from, b.len) == expected, '${b.bytestr()} from ${from}'
	}
}

const line_pieces = ['GET', 'OPTIONS', 'get', ' ', '  ', '/', '?', '??', 'a=1', '&', '*', 'http://',
	'HTTPS://', 'h', 'host:1', 'x'.repeat(9), 'HTTP/1.1', 'HTTP/1.0', 'HTTP/2.0', 'HTTP/1.10',
	'\r\n', '\r', '\n', '\t', '\x00', '\x1f', '!', '~', '\x7f', '\x80', '\xff', '%41']!

fn status_of(err IError) int {
	return if err is HttpError { err.status } else { -1 }
}

fn test_request_line_and_line_end_match_the_byte_scans() {
	mut src := ScanDraws{}
	mut b := []u8{cap: 160}
	for r in 0 .. 200_000 {
		b.clear()
		// a usual line most of the time, then noise; lengths cross the 8-byte steps
		if r % 3 == 0 {
			append_str(mut b, 'GET /p')
			append_int(mut b, r % 97)
			append_str(mut b, '?a=')
			append_int(mut b, r)
			append_str(mut b, ' HTTP/1.1')
		}
		n := src.draw(12)
		for _ in 0 .. n {
			if src.draw(10) == 0 {
				b << u8(src.draw(256))
			} else {
				append_str(mut b, line_pieces[src.draw(line_pieces.len)])
			}
		}
		if r % 2 == 0 {
			append_str(mut b, '\r\nHost: x\r\n\r\n')
		}
		mut h1 := Head{}
		mut h2 := Head{}
		le1 := parse_request_line(b, b.len, mut h1) or { -status_of(err) }
		le2 := ref_parse_request_line(b, b.len, mut h2) or { -status_of(err) }
		assert le1 == le2, b.bytestr()
		if le1 >= 0 {
			assert h1.method == h2.method && h1.method_raw == h2.method_raw
				&& h1.target == h2.target && h1.path == h2.path && h1.query == h2.query
				&& h1.minor == h2.minor, b.bytestr()
		}
		check_line_ends(b)
	}
}

fn test_valid_value_matches_the_byte_scan() {
	mut src := ScanDraws{}
	special := [u8(`\r`), `\n`, 0, 0x7f, 0xff, `\t`]!
	mut storage := []u8{len: 40}
	for r in 0 .. 100_000 {
		n := src.draw(storage.len)
		for i in 0 .. n {
			storage[i] = u8(32 + src.draw(95))
		}
		if n > 0 && r % 2 == 0 {
			storage[scan_draw(n)] = special[r % special.len]
		}
		b := view(storage, 0, n)
		s := str_view(b, 0, b.len)
		ref := !b.any(it == `\r` || it == `\n` || it == 0)
		assert valid_value(s) == ref, '${b}'
	}
}

// The parser reads these literals and insert copies the tokens into its own buffer.
fn fixture_bytes(s string) []u8 {
	return unsafe { s.str.vbytes(s.len) }
}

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
	]!
	for raw in bad {
		buf := fixture_bytes(raw)
		if _ := frame_and_parse(buf) {
			assert false, 'accepted: ${raw.replace('\r', '\\r').replace('\n', '\\n')}'
		}
		// and the HTTP/1.1 fast path, which has no frame() in front of its parse
		mut f := Frame{}
		mut h := Head{}
		if n := frame_fast(buf, mut f, mut h, Limits{}) {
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
	]!
	for raw in ok {
		frame_and_parse(fixture_bytes(raw)) or { assert false, '${raw}: ${err.msg()}' }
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
	mut rng := wyrand.WyRandRNG{}
	rng.seed([u32(0x5eed), 0x1])
	mut b := []u8{cap: 192}
	for _ in 0 .. iters {
		mutate_seed(mut b, mut rng, fuzz_seeds)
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

enum ParseOutcome {
	refused
	waiting
	accepted
}

// Compare only the populated fields and the framing data shared by both paths.
fn same_message(f Frame, h Head, other Frame, rhs Head) bool {
	if f.head_end != other.head_end || f.content_length != other.content_length
		|| f.chunked != other.chunked || f.expect_continue != other.expect_continue
		|| h.method != rhs.method || h.method_raw != rhs.method_raw || h.target != rhs.target
		|| h.path != rhs.path || h.query != rhs.query || h.minor != rhs.minor
		|| h.keep_alive != rhs.keep_alive || h.host_seen != rhs.host_seen
		|| h.chunked != rhs.chunked || h.content_length != rhs.content_length
		|| h.expect_continue != rhs.expect_continue || h.nfields != rhs.nfields {
		return false
	}
	for k in 0 .. h.nfields {
		if h.fields[k] != rhs.fields[k] {
			return false
		}
	}
	return true
}

// The engine parses a head two ways: frame_fast (frame and parse in one pass, the
// HTTP/1.1 fast path) and frame + parse_head (HTTP/2 and HTTP/3 heads, and a request
// whose body came in a later read). Both must accept and refuse the same messages and
// read the same head from what they accept, so the two cannot drift apart. The one
// allowed difference: frame_fast may refuse a head that frame was still waiting on.
fn test_fuzz_both_parse_paths_agree() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	mut rng := wyrand.WyRandRNG{}
	rng.seed([u32(0x5eed), 0x9])
	mut b := []u8{cap: 192}
	for _ in 0 .. iters {
		mutate_seed(mut b, mut rng, fuzz_seeds)
		mut f1 := Frame{}
		mut h1 := Head{}
		mut slow := ParseOutcome.refused
		mut slow_len := 0
		if n := frame(b, mut f1, Limits{}) {
			slow_len = n
			slow = .waiting
			if f1.head_end != 0 {
				slow = if _ := parse_head(b, f1.head_end, mut h1) {
					ParseOutcome.accepted
				} else {
					ParseOutcome.refused
				}
			}
		}
		mut f2 := Frame{}
		mut h2 := Head{}
		mut fast := ParseOutcome.refused
		mut fast_len := 0
		if n := frame_fast(b, mut f2, mut h2, Limits{}) {
			fast_len = n
			fast = if f2.head_end == 0 { ParseOutcome.waiting } else { ParseOutcome.accepted }
		}
		if slow == .waiting && fast == .refused {
			continue
		}
		if slow == .accepted && fast == .accepted {
			assert slow_len == fast_len && same_message(f1, h1, f2, h2), b.bytestr()
		} else {
			assert slow == fast, b.bytestr()
		}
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
	mut rng := wyrand.WyRandRNG{}
	rng.seed([u32(0x5eed), 0x4])
	mut b := []u8{cap: 192}
	mut prefix := []u8{cap: 192}
	for _ in 0 .. iters {
		mutate_seed(mut b, mut rng, reply_seeds)
		eof := seeded_draw(mut rng, 2) == 1
		mut f := ReplyFrame{}
		n := frame_reply(b, mut f, false, eof, 4096) or { continue }
		if n < 0 {
			continue
		}
		assert n <= b.len && f.head_end <= n
		mut g := ReplyFrame{}
		mut m := -1
		for i in 1 .. n + 1 {
			m = frame_reply(view(b, 0, i), mut g, false, eof && i == b.len, 4096) or { -2 }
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
			// Copy the prefix before chunked decoding edits the full reply in place.
			prefix.clear()
			prefix << view(b, 0, n)
			b1 := reply_body(b, &f, n)
			b2 := reply_body(prefix, &g, n)
			assert b1 == b2
			assert b1.len <= n - f.head_end
		}
	}
}

fn begin_mutation(mut b []u8, mut rng wyrand.WyRandRNG, seeds []string) int {
	b.clear()
	append_str(mut b, seeds[seeded_draw(mut rng, seeds.len)])
	return 1 + seeded_draw(mut rng, 4)
}

fn mutation_token(mut rng wyrand.WyRandRNG, tokens []string) []u8 {
	return fixture_bytes(tokens[seeded_draw(mut rng, tokens.len)])
}

fn mutate_seed(mut b []u8, mut rng wyrand.WyRandRNG, seeds []string) {
	rounds := begin_mutation(mut b, mut rng, seeds)
	for _ in 0 .. rounds {
		mutate(mut b, mut rng)
	}
}

fn mutate(mut out []u8, mut rng wyrand.WyRandRNG) {
	pos := if out.len == 0 { 0 } else { seeded_draw(mut rng, out.len) }
	op := seeded_draw(mut rng, 5)
	match op {
		0 {
			if out.len > 0 {
				out[pos] = u8(seeded_draw(mut rng, 256))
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
			tok := mutation_token(mut rng, fuzz_tokens)
			out.insert(pos, tok)
		}
		3 {
			n := seeded_draw(mut rng, 16)
			out.delete_many(pos, if n < out.len - pos { n } else { out.len - pos })
		}
		else {
			out.trim(pos)
		}
	}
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
	mut rng := wyrand.WyRandRNG{}
	rng.seed([u32(0x5eed), 0x2])
	mut c := Ctx.new()
	mut q := []u8{cap: 128}
	for _ in 0 .. iters {
		rounds := begin_mutation(mut q, mut rng, query_seeds)
		for _ in 0 .. rounds {
			pos := if q.len == 0 { 0 } else { seeded_draw(mut rng, q.len + 1) }
			if seeded_draw(mut rng, 3) == 0 {
				tok := mutation_token(mut rng, query_tokens)
				q.insert(pos, tok)
			} else {
				mutate(mut q, mut rng)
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

// Match rand.u32n's rejection order for the small fixture bounds so the
// local generator produces the same seeded fixtures.
@[inline]
fn seeded_draw(mut rng wyrand.WyRandRNG, bound int) int {
	mask := (u32(1) << (bits.len_32(u32(bound)) + 1)) - 1
	for {
		value := int(rng.u32() & mask)
		if value < bound {
			return value
		}
	}
}

// Any bytes, each sent as %XX with mixed-case hex (a space sometimes as '+'), come
// back exactly.
fn test_fuzz_query_round_trip() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	mut rng := wyrand.WyRandRNG{}
	rng.seed([u32(0x5eed), 0x3])
	mut c := Ctx.new()
	hex := '0123456789abcdef0123456789ABCDEF'
	mut raw := []u8{len: 24}
	prefix := fixture_bytes('x=1&k=')
	suffix := fixture_bytes('&k=second')
	// Each input byte produces at most one three-byte percent escape.
	mut buf := []u8{len: prefix.len + 3 * raw.len + suffix.len}
	copy(mut buf, prefix)
	for _ in 0 .. iters {
		n := seeded_draw(mut rng, raw.len)
		for i in 0 .. n {
			raw[i] = u8(seeded_draw(mut rng, 256))
		}
		mut pos := prefix.len
		want := str_view(raw, 0, n)
		for b in want {
			if b == ` ` && seeded_draw(mut rng, 2) == 0 {
				buf[pos] = `+`
				pos++
				continue
			}
			up := if seeded_draw(mut rng, 2) == 0 { 0 } else { 16 }
			buf[pos] = `%`
			buf[pos + 1] = hex[up + (b >> 4)]
			buf[pos + 2] = hex[up + (b & 0xf)]
			pos += 3
		}
		copy(mut buf[pos..], suffix)
		q := view(buf, 0, pos + suffix.len)
		set_query(mut c, q)
		got := c.query_param('k') or {
			assert false, q.bytestr()
			return
		}
		assert got == want, q.bytestr()
		assert c.query_param('x')? == '1'
	}
}

const form_seeds = [
	'--b\r\nContent-Disposition: form-data; name="a"\r\n\r\none\r\n--b--\r\n',
	'--b\r\nContent-Disposition: form-data; name="f"; filename="x.txt"\r\nContent-Type: text/plain\r\n\r\nfile\r\n\r\n--b \t\r\nContent-Disposition: form-data; name=c\r\n\r\n\r\n--b--',
	'preamble\r\n--b\r\ncontent-disposition: FORM-DATA ; filename="" ;name = "a"\r\nX: y\r\n\r\n--b\r\r\n--b\r\n\r\nno name\r\n--b--\r\nepilogue',
]

const form_tokens = ['--b', '--b--', '\r\n--b\r\n', '\r\n', '\r', '\n', '--', '\r\n\r\n', '"',
	';', '=', ' ', '\t', ':', 'name="a"', 'filename=', 'form-data',
	'Content-Disposition: form-data; name="a"\r\n', '\x00', '/', '\\', '..', '\xff']

// Random mutations over multipart/form-data bodies and their boundary. Invariants: no
// panic; the walk ends; part data carries no delimiter; form_value and form_file
// agree with the walk.
fn test_fuzz_multipart() {
	iters := os.getenv_opt('VILTRUM_FUZZ_ITERS') or { '20000' }.int()
	mut rng := wyrand.WyRandRNG{}
	rng.seed([u32(0x5eed), 0x7])
	mut c := Ctx.new()
	mut found := 0
	for _ in 0 .. iters {
		mut body := form_seeds[seeded_draw(mut rng, form_seeds.len)].bytes()
		for _ in 0 .. seeded_draw(mut rng, 5) {
			if seeded_draw(mut rng, 2) == 0 {
				tok := form_tokens[seeded_draw(mut rng, form_tokens.len)].bytes()
				body.insert(seeded_draw(mut rng, body.len + 1), tok)
			} else {
				mutate(mut body, mut rng)
			}
		}
		bnd := ['b', 'b', 'b', '"b"', '', '-', 'b ', 'x'.repeat(71)][seeded_draw(mut rng, 8)]
		req :=
			'POST / HTTP/1.1\r\nHost: x\r\nContent-Type: multipart/form-data; boundary=${bnd}\r\n\r\n'.bytes()
		mut h := Head{}
		parse_head(req, req.len, mut h)!
		c.head = h
		c.begin(req)
		c.set_body(body)
		mut first := ?string(none)
		mut file := ?string(none)
		mut n := 0
		mut it := c.form_parts()
		for {
			p := it.next() or { break }
			n++
			assert n <= body.len
			// the data is a slice of this body, so it cannot carry the next delimiter
			assert !p.data.bytestr().contains('\r\n--${it.bnd}'), body.bytestr()
			if s := p.safe_filename() {
				assert !s.contains_any('/\\\0') && s != '..'
			}
			if p.name == 'a' && !p.is_file() && first == none {
				first = p.data.bytestr()
			}
			if p.name == 'f' && p.is_file() && file == none {
				file = p.data.bytestr()
			}
		}
		assert it.next() == none
		v := c.form_value('a')
		assert v or { '-' } == first or { '-' } && (v == none) == (first == none), body.bytestr()
		f := c.form_file('f')
		assert (f == none) == (file == none)
		if f != none {
			assert f.data.bytestr() == file or { '' }
		}
		found += n
	}
	assert found > iters / 4
}
