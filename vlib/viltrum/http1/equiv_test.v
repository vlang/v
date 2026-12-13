module http1

import rand

// The hot path trades bounds checks and passes for speed (direct_array_access,
// memchr, a table, one writer). These tests hold each fast version to the plain one
// it replaced, on generated input, so a slip shows up as a mismatch instead of a
// silent out-of-bounds read.

const pieces = ['\r\n', '\r', '\n', ':', ': ', ' ', '\t', 'a', 'X', 'c', 'T', 'e', 'Content-Length',
	'content-length:', 'Transfer-Encoding', 'transfer-encoding: chunked', 'Expect',
	'expect:100-continue', 'chunked', '5', '\r\n\r\n', 'Host: x', '\x00', '\x7f', '\xff']

fn noise_head(r int) []u8 {
	mut b := 'GET / HTTP/1.1\r\n'.bytes()
	n := rand.intn(24) or { 0 }
	for _ in 0 .. n {
		if rand.intn(8) or { 0 } == 0 {
			b << u8(rand.intn(256) or { 0 })
		} else {
			b << pieces[rand.intn(pieces.len) or { 0 }].bytes()
		}
	}
	if r % 2 == 0 {
		b << '\r\n\r\n'.bytes()
	}
	return b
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
	iters := 100_000
	for r in 0 .. iters {
		b := noise_head(r)
		for from in [0, 1, 3, b.len / 2, b.len - 3, b.len] {
			if from < 0 || from > b.len {
				continue
			}
			assert find_head_end(b, from) == ref_find_head_end(b, from), b.hex()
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

// without_date blanks the 29-byte value of a Date header.
fn without_date(out []u8) string {
	s := out.bytestr()
	i := s.index('\r\nDate: ') or { return s }
	start := i + 8
	if start + 29 > s.len {
		return s
	}
	return s[..start] + '#'.repeat(29) + s[start + 29..]
}

fn test_fast_writer_matches_the_slow_one() {
	statuses := [99, 100, 101, 200, 204, 301, 304, 404, 426, 500, 599, 999, 1000]
	types := ['', 'text/plain', 'bad\r\ntype']
	mut fast := Ctx.new()
	mut slow := Ctx.new()
	for r in 0 .. 20_000 {
		status := statuses[r % statuses.len]
		for x in [&fast, &slow] {
			mut c := unsafe { x }
			c.out = []u8{cap: 4096}
			c.send_date = r % 3 != 0
			c.server = if r % 5 == 0 { 'viltrum' } else { '' }
			c.close_after = r % 7 == 0
			c.head.minor = if r % 11 == 0 { 0 } else { 1 }
			c.head.method = if r % 13 == 0 { Method.head } else { Method.get }
			c.nextra = 0
			for k in 0 .. r % 4 {
				c.extra[k] = HeaderPair{'X-K${k}', 'v${r}'}
				c.nextra++
			}
		}
		body := 'b'.repeat(r % 300)
		ct := types[r % types.len]
		ce := if r % 6 == 0 { 'gzip' } else { '' }
		assert fast.write_response_fast(status, ct, ce, body.str, body.len) == (status >= 100
			&& status <= 999)
		if status < 100 || status > 999 {
			continue
		}
		slow.write_response_slow(status, ct, ce, body.str, body.len)
		// each Ctx has its own Date cache, and the second may tick between the writes
		assert without_date(fast.out) == without_date(slow.out), 'status ${status} round ${r}'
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
	h.method = method_of(buf[..sp1].bytestr())
	ver := buf[sp2 + 1..le].bytestr()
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
		t := buf[ts..sp2].bytestr().to_lower()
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

fn ref_line_end_at(buf []u8, from int, limit int) int {
	for i in from .. limit {
		if buf[i] == `\n` {
			return -1
		}
		if buf[i] == `\r` {
			return if i + 1 >= limit || buf[i + 1] != `\n` { -2 } else { i }
		}
	}
	return -3
}

const line_pieces = ['GET', 'OPTIONS', 'get', ' ', '  ', '/', '?', '??', 'a=1', '&', '*', 'http://',
	'HTTPS://', 'h', 'host:1', 'x'.repeat(9), 'HTTP/1.1', 'HTTP/1.0', 'HTTP/2.0', 'HTTP/1.10',
	'\r\n', '\r', '\n', '\t', '\x00', '\x1f', '!', '~', '\x7f', '\x80', '\xff', '%41']

fn status_of(err IError) int {
	return if err is HttpError { err.status } else { -1 }
}

fn test_request_line_and_line_end_match_the_byte_scans() {
	for r in 0 .. 200_000 {
		mut b := []u8{}
		// a usual line most of the time, then noise; lengths cross the 8-byte steps
		if r % 3 == 0 {
			b << 'GET /p${r % 97}?a=${r} HTTP/1.1'.bytes()
		}
		n := rand.intn(12) or { 0 }
		for _ in 0 .. n {
			if rand.intn(10) or { 0 } == 0 {
				b << u8(rand.intn(256) or { 0 })
			} else {
				b << line_pieces[rand.intn(line_pieces.len) or { 0 }].bytes()
			}
		}
		if r % 2 == 0 {
			b << '\r\nHost: x\r\n\r\n'.bytes()
		}
		mut h1 := Head{}
		mut h2 := Head{}
		le1 := parse_request_line(b, b.len, mut h1) or { -status_of(err) }
		le2 := ref_parse_request_line(b, b.len, mut h2) or { -status_of(err) }
		assert le1 == le2, '${b.bytestr()}'
		if le1 >= 0 {
			assert h1.method == h2.method && h1.method_raw == h2.method_raw
				&& h1.target == h2.target && h1.path == h2.path && h1.query == h2.query
				&& h1.minor == h2.minor, '${b.bytestr()}'
		}
		for from in 0 .. b.len {
			assert line_end_at(b, from, b.len) == ref_line_end_at(b, from, b.len), '${b.bytestr()} from ${from}'
		}
	}
}

fn test_valid_value_matches_the_byte_scan() {
	for r in 0 .. 100_000 {
		mut b := []u8{len: rand.intn(40) or { 0 }, init: u8(32 + rand.intn(95) or { 0 })}
		if b.len > 0 && r % 2 == 0 {
			b[rand.intn(b.len) or { 0 }] = [u8(`\r`), `\n`, 0, 0x7f, 0xff, `\t`][r % 6]
		}
		s := b.bytestr()
		ref := !b.any(it == `\r` || it == `\n` || it == 0)
		assert valid_value(s) == ref, '${b}'
	}
}
