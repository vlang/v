module http1

// Request head parser. It validates the head and records spans into the message
// buffer; nothing is copied. The rules are the v0.13 ones: a front proxy and we
// must never disagree about a request (smuggling), so ambiguity is refused.
import math.bits

const byte_ones = u64(0x0101010101010101)
const byte_highs = u64(0x8080808080808080)

// load8 reads the 8 bytes at p (any alignment) as a word whose lowest byte is p[0].
@[inline; unsafe]
fn load8(p &u8) u64 {
	mut w := u64(0)
	unsafe { C.memcpy(&w, p, 8) }
	$if big_endian {
		w = bits.reverse_bytes_64(w)
	}
	return w
}

// zero8 sets the high bit of each zero byte of w. Only the lowest mark is exact (a
// borrow can mark a byte above it), so callers take the lowest one and check that byte.
@[inline]
fn zero8(w u64) u64 {
	return (w - byte_ones) & ~w & byte_highs
}

// first8 is the index of the lowest marked byte of a non-zero mask.
@[inline]
fn first8(m u64) int {
	return bits.trailing_zeros_64(m) >> 3
}

pub enum Method {
	get
	head
	post
	put
	delete
	patch
	options
	connect
	trace
	other
}

pub fn method_of(s string) Method {
	return match s {
		'GET' { .get }
		'HEAD' { .head }
		'POST' { .post }
		'PUT' { .put }
		'DELETE' { .delete }
		'PATCH' { .patch }
		'OPTIONS' { .options }
		'CONNECT' { .connect }
		'TRACE' { .trace }
		else { .other }
	}
}

pub const max_fields = 32

pub struct Field {
pub:
	name  Span
	value Span
}

// Head is a parsed request head. Every Span indexes the message buffer.
pub struct Head {
pub mut:
	method     Method
	method_raw Span
	target     Span
	path       Span // len 0 means "/" (absolute-form target without a path)
	query      Span
	minor      int // the x of HTTP/1.x
	fields     [max_fields]Field
	nfields    int
	keep_alive bool
	host_seen  bool
	chunked    bool
}

// parse_head validates and indexes buf[0..head_end] (head_end is just past CRLFCRLF,
// as found by frame). Errors are HttpError.
@[direct_array_access]
pub fn parse_head(buf []u8, head_end int, mut h Head) ! {
	h.nfields = 0
	h.host_seen = false
	h.chunked = false
	mut conn_close := false
	mut conn_keep := false
	le := parse_request_line(buf, head_end, mut h)!
	mut p := le + 2
	for p < head_end - 2 {
		e := line_end_at(buf, p, head_end)
		if e < 0 {
			return line_error(e)
		}
		if buf[p] == ` ` || buf[p] == `\t` {
			return refuse(400, 'obs-fold')
		}
		// one pass finds the colon and checks the name; a missing colon is reported
		// before a bad name, as before
		mut colon := p
		mut bad_name := false
		for colon < e && buf[colon] != `:` {
			bad_name = bad_name || !tchars[buf[colon]]
			colon++
		}
		if colon == e {
			return refuse(400, 'bad header line')
		}
		if colon == p {
			return refuse(400, 'empty header name')
		}
		if bad_name {
			return refuse(400, 'bad header name')
		}
		mut vs := colon + 1
		mut ve := e
		for vs < ve && (buf[vs] == ` ` || buf[vs] == `\t`) {
			vs++
		}
		for ve > vs && (buf[ve - 1] == ` ` || buf[ve - 1] == `\t`) {
			ve--
		}
		nm := str_view(buf, p, colon - p)
		// only four names matter here, and their lengths tell them apart
		is_host := nm.len == 4 && eq_ci(nm, 'host')
		if is_host {
			// the host table has no control bytes, so this one pass is the value check too
			if ve == vs {
				return refuse(400, 'empty host')
			}
			for k in vs .. ve {
				if !hostchars[buf[k]] {
					return refuse(400, 'bad host')
				}
			}
		} else {
			for k in vs .. ve {
				c := buf[k]
				if (c < 0x20 && c != `\t`) || c == 0x7f {
					return refuse(400, 'bad header value')
				}
			}
		}
		if h.nfields == max_fields {
			return refuse(431, 'too many header fields')
		}
		name := Span{
			start: p
			len:   colon - p
		}
		value := Span{
			start: vs
			len:   ve - vs
		}
		if is_host || (nm.len == 14 && eq_ci(nm, 'content-length')) {
			for k in 0 .. h.nfields {
				if eq_ci_span(buf, h.fields[k].name, nm) {
					return refuse(400, 'duplicate framing header')
				}
			}
			if is_host {
				h.host_seen = true
			}
		} else if nm.len == 17 && eq_ci(nm, 'transfer-encoding') {
			if h.chunked {
				return refuse(400, 'duplicate transfer-encoding')
			}
			h.chunked = true
		} else if nm.len == 10 && eq_ci(nm, 'connection') {
			cf := scan_connection(buf, value)
			conn_close = conn_close || cf & 1 != 0
			conn_keep = conn_keep || cf & 2 != 0
		}
		h.fields[h.nfields] = Field{
			name:  name
			value: value
		}
		h.nfields++
		p = e + 2
	}
	if h.chunked && h.minor == 0 {
		return refuse(400, 'transfer-encoding on HTTP/1.0')
	}
	h.keep_alive = if h.minor == 1 { !conn_close } else { conn_keep && !conn_close }
}

// parse_request_line checks and indexes the request line in one pass up to its CRLF,
// and returns the index of the CR. A bare CR or LF, or no CRLF before limit, is an
// error, as is a byte outside printable ASCII. The pass goes 8 bytes at a time to the
// next byte that needs a look: a space, a control, DEL, non-ASCII or '?'.
@[direct_array_access]
fn parse_request_line(buf []u8, limit int, mut h Head) !int {
	mut sp1 := -1
	mut sp2 := -1
	mut qm := -1 // the first '?' in the target
	mut le := -1
	mut k := 0
	for k < limit {
		if k + 8 <= limit {
			w := unsafe { load8(&buf[k]) }
			// below 0x21, then 0x7f and up (adding 1 carries 0x7f into the high bit),
			// then '?'
			m := (((w - u64(0x2121212121212121)) & ~w) | (w + byte_ones) | w | zero8(w ^ u64(0x3f3f3f3f3f3f3f3f))) & byte_highs
			if m == 0 {
				k += 8
				continue
			}
			k += first8(m)
		}
		c := buf[k]
		k++
		if c > ` ` && c < 0x7f {
			if c == `?` && qm < 0 && sp1 >= 0 && sp2 < 0 {
				qm = k - 1
			}
			continue
		}
		at := k - 1
		if c == ` ` {
			if sp1 < 0 {
				sp1 = at
			} else if sp2 < 0 {
				sp2 = at
			} else {
				return refuse(400, 'bad request line')
			}
			continue
		}
		if c == `\r` {
			if k >= limit || buf[k] != `\n` {
				return refuse(400, 'bare cr')
			}
			le = at
			break
		}
		if c == `\n` {
			return refuse(400, 'bare lf')
		}
		// a request line is ASCII: raw UTF-8 in the target must be percent-encoded
		return refuse(400, 'bad request line')
	}
	if le < 0 {
		return refuse(400, 'unterminated line')
	}
	if sp1 <= 0 || sp2 < 0 || sp2 == sp1 + 1 || sp2 == le - 1 {
		return refuse(400, 'bad request line')
	}
	for j in 0 .. sp1 {
		if !is_tchar(buf[j]) {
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
		// well-formed but not 1.x; anything else (lowercase, missing or extra digits)
		// is not an HTTP-version at all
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
		// asterisk-form is for OPTIONS only (RFC 9112 3.2.4)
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
		t := str_view(buf, ts, sp2 - ts)
		skip := if has_prefix_ci(t, 'http://') {
			7
		} else if has_prefix_ci(t, 'https://') {
			8
		} else {
			return refuse(400, 'bad request target')
		}
		ps = ts + skip
		for ps < sp2 && buf[ps] != `/` && buf[ps] != `?` {
			ps++
		}
	}
	// the first '?' after the method: the authority scan above stops at one, so it is
	// never before ps
	q := if qm >= 0 { qm } else { sp2 }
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

// line_end_at finds the end of a field line: the index of the CR, or -1 bare LF, -2
// bare CR, -3 no CRLF before limit (see line_error).
// It goes 8 bytes at a time to the next CR or LF.
@[direct_array_access]
fn line_end_at(buf []u8, from int, limit int) int {
	mut i := from
	for i < limit {
		if i + 8 <= limit {
			w := unsafe { load8(&buf[i]) }
			m := zero8(w ^ u64(0x0d0d0d0d0d0d0d0d)) | zero8(w ^ u64(0x0a0a0a0a0a0a0a0a))
			if m == 0 {
				i += 8
				continue
			}
			i += first8(m)
		}
		c := buf[i]
		if c == `\n` {
			return -1
		}
		if c == `\r` {
			if i + 1 >= limit || buf[i + 1] != `\n` {
				return -2
			}
			return i
		}
		i++
	}
	return -3
}

fn line_error(code int) IError {
	return match code {
		-1 { refuse(400, 'bare lf') }
		-2 { refuse(400, 'bare cr') }
		else { refuse(400, 'unterminated line') }
	}
}

// scan_connection reads the comma-separated tokens of a Connection value.
@[direct_array_access]
fn scan_connection(buf []u8, v Span) int {
	mut flags := 0
	end := v.start + v.len
	mut i := v.start
	for i < end {
		for i < end && (buf[i] == ` ` || buf[i] == `\t` || buf[i] == `,`) {
			i++
		}
		s := i
		for i < end && buf[i] != `,` {
			i++
		}
		mut e := i
		for e > s && (buf[e - 1] == ` ` || buf[e - 1] == `\t`) {
			e--
		}
		tok := str_view(buf, s, e - s)
		if eq_ci(tok, 'close') {
			flags |= 1
		} else if eq_ci(tok, 'keep-alive') {
			flags |= 2
		}
	}
	return flags
}

// eq_ci_span compares the bytes of a with b, ignoring ASCII case on both sides.
@[direct_array_access]
fn eq_ci_span(buf []u8, a Span, b string) bool {
	if a.len != b.len {
		return false
	}
	for k in 0 .. a.len {
		if lower(buf[a.start + k]) != lower(b[k]) {
			return false
		}
	}
	return true
}

@[direct_array_access]
fn has_prefix_ci(s string, lower_lit string) bool {
	if s.len < lower_lit.len {
		return false
	}
	for k in 0 .. lower_lit.len {
		if lower(s[k]) != lower_lit[k] {
			return false
		}
	}
	return true
}
