module http1

// Request head parser. It validates the head and records spans into the message
// buffer; nothing is copied. The rules are the v0.13 ones: a front proxy and we
// must never disagree about a request (smuggling), so ambiguity is refused.
import math.bits

const byte_ones = u64(0x0101010101010101)
const byte_highs = u64(0x8080808080808080)
const lower_mask64 = u64(0x2020202020202020)
const lower_mask32 = u32(0x20202020)

// load8 reads the 8 bytes at p (any alignment) as a word whose lowest byte is p[0].
@[inline; unsafe]
fn load8(p &u8) u64 {
	w := load64(p)
	$if big_endian {
		return bits.reverse_bytes_64(w)
	}
	return w
}

@[inline; unsafe]
fn load4(p &u8) u32 {
	w := load32(p)
	$if big_endian {
		return bits.reverse_bytes_32(w)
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

@[inline]
fn stop_mask8(w u64) u64 {
	x := w & u64(0x7f7f7f7f7f7f7f7f)
	return ((~(x + u64(0x6060606060606060))) | (x + byte_ones)) & ~w & byte_highs
}

// value_end scans 16 bytes with SSE2 where available, then eight bytes and the tail.
@[direct_array_access]
fn value_end(buf []u8, from int, limit int) int {
	mut i := from
	$if amd64 && !tinyc {
		for i + 16 <= limit {
			// The loop bound guarantees a full unaligned SIMD load.
			mask := unsafe { value_stop_mask16(&buf[i]) }
			if mask == 0 {
				i += 16
				continue
			}
			i += bits.trailing_zeros_64(u64(mask))
			if buf[i] != `\t` {
				return i
			}
			i++
		}
	}
	for i + 8 <= limit {
		m := stop_mask8(unsafe { load8(&buf[i]) })
		if m == 0 {
			i += 8
			continue
		}
		i += first8(m)
		if buf[i] != `\t` {
			return i
		}
		i++
	}
	for i < limit {
		c := buf[i]
		if (c < 0x20 && c != `\t`) || c == 0x7f {
			return i
		}
		i++
	}
	return limit
}

// Head is a parsed request head. Every Span indexes the message buffer.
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
	method          Method
	method_raw      Span
	target          Span
	path            Span // len 0 means "/" (absolute-form target without a path)
	query           Span
	minor           int // the x of HTTP/1.x
	nfields         int
	content_length  int = -1
	keep_alive      bool
	host_seen       bool
	chunked         bool
	expect_continue bool
	fields          [max_fields]Field // last: a request touches only its first few
}

@[direct_array_access]
fn scan_field_name(buf []u8, start int, limit int) int {
	mut i := start
	for i + 8 <= limit {
		w := unsafe { load8(&buf[i]) }
		if (w & byte_highs) == 0 && zero8(w ^ u64(0x3a3a3a3a3a3a3a3a)) == 0 {
			if tchars[buf[i]] && tchars[buf[i + 1]] && tchars[buf[i + 2]] && tchars[buf[i + 3]]
				&& tchars[buf[i + 4]] && tchars[buf[i + 5]] && tchars[buf[i + 6]]
				&& tchars[buf[i + 7]] {
				i += 8
				continue
			}
		}
		break
	}
	for i < limit && tchars[buf[i]] {
		i++
	}
	return i
}

@[direct_array_access; inline]
fn match_known_header(buf []u8, p int, len int) int {
	match len {
		4 {
			if (unsafe { load4(&buf[p]) } | lower_mask32) == u32(0x74736f68) {
				return 1
			}
		}
		6 {
			if (unsafe { load4(&buf[p]) } | lower_mask32) == u32(0x65707865)
				&& (buf[p + 4] | 0x20) == `c` && (buf[p + 5] | 0x20) == `t` {
				return 5
			}
		}
		10 {
			if (unsafe { load8(&buf[p]) } | lower_mask64) == u64(0x697463656e6e6f63)
				&& (buf[p + 8] | 0x20) == `o` && (buf[p + 9] | 0x20) == `n` {
				return 4
			}
		}
		14 {
			if (unsafe { load8(&buf[p]) } | lower_mask64) == u64(0x2d746e65746e6f63)
				&& (unsafe { load8(&buf[p + 6]) } | lower_mask64) == u64(0x6874676e656c2d74) {
				return 2
			}
		}
		17 {
			if (unsafe { load8(&buf[p]) } | lower_mask64) == u64(0x726566736e617274)
				&& (unsafe { load8(&buf[p + 8]) } | lower_mask64) == u64(0x6e69646f636e652d)
				&& (buf[p + 16] | 0x20) == `g` {
				return 3
			}
		}
		else {}
	}

	return 0
}

// parse_head validates and indexes buf[0..head_end] (head_end is just past CRLFCRLF,
// as found by frame). Errors are HttpError.
@[direct_array_access]
pub fn parse_head(buf []u8, head_end int, mut h Head) ! {
	h.nfields = 0
	h.host_seen = false
	h.chunked = false
	h.content_length = -1
	h.expect_continue = false
	mut length_seen := false
	mut conn_close := false
	mut conn_keep := false
	le := parse_request_line(buf, head_end, mut h)!
	mut p := le + 2
	for p < head_end - 2 {
		mut colon := -1
		mut kind := 0
		if p + 4 < head_end && buf[p + 4] == `:` {
			v := unsafe { load4(&buf[p]) }
			if (v | lower_mask32) == u32(0x74736f68) {
				colon = p + 4
				kind = 1
			}
		}
		if colon < 0 && p + 10 < head_end && buf[p + 10] == `:` {
			w := unsafe { load8(&buf[p]) }
			if (w | lower_mask64) == u64(0x697463656e6e6f63) && (buf[p + 8] | 0x20) == `o`
				&& (buf[p + 9] | 0x20) == `n` {
				colon = p + 10
				kind = 4
			}
		}
		if colon < 0 {
			colon = scan_field_name(buf, p, head_end)
			if colon == p || colon == head_end || buf[colon] != `:` {
				return name_error(buf, p, head_end)
			}
			kind = match_known_header(buf, p, colon - p)
		}
		mut vs := colon + 1
		for vs < head_end && (buf[vs] == ` ` || buf[vs] == `\t`) {
			vs++
		}
		e := value_end(buf, vs, head_end)
		if e + 1 >= head_end || buf[e] != `\r` || buf[e + 1] != `\n` {
			bad := line_end_at(buf, p, head_end)
			if bad < 0 {
				return line_error(bad)
			}
			return refuse(400, if kind == 1 { 'bad host' } else { 'bad header value' })
		}
		mut ve := e
		for ve > vs && (buf[ve - 1] == ` ` || buf[ve - 1] == `\t`) {
			ve--
		}
		if kind == 1 {
			if ve == vs {
				return refuse(400, 'empty host')
			}
			for k in vs .. ve {
				if !hostchars[buf[k]] {
					return refuse(400, 'bad host')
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
		if kind == 1 {
			if h.host_seen {
				return refuse(400, 'duplicate framing header')
			}
			h.host_seen = true
		} else if kind == 2 {
			if length_seen {
				return refuse(400, 'duplicate framing header')
			}
			length_seen = true
			if ve - vs == 0 {
				return refuse(400, 'empty content-length')
			}
			mut cl := i64(0)
			for j in vs .. ve {
				if buf[j] < `0` || buf[j] > `9` {
					return refuse(400, 'bad content-length')
				}
			}
			for j in vs .. ve {
				// i64, checked every digit: in an int, 42949672965 wraps to 5.
				// Overflowing i64 is malformed (400), matching parse_content_length.
				d := i64(buf[j] - `0`)
				if cl > (max_i64 - d) / 10 {
					return refuse(400, 'bad content-length')
				}
				cl = cl * 10 + d
			}
			if cl > 1 << 30 {
				return refuse(413, 'content-length too large')
			}
			h.content_length = int(cl)
		} else if kind == 3 {
			if h.chunked {
				return refuse(400, 'duplicate transfer-encoding')
			}
			if ve - vs != 7 {
				return refuse(400, 'bad transfer-encoding')
			}
			lit := 'chunked'
			for j in 0 .. 7 {
				if buf[vs + j] | 0x20 != lit[j] {
					return refuse(400, 'bad transfer-encoding')
				}
			}
			h.chunked = true
		} else if kind == 4 {
			cf := scan_connection(buf, value)
			conn_close = conn_close || (cf & 1) != 0
			conn_keep = conn_keep || (cf & 2) != 0
		} else if kind == 5 {
			if ve - vs == 12 {
				lit := '100-continue'
				mut ok := true
				for j in 0 .. 12 {
					if buf[vs + j] | 0x20 != lit[j] {
						ok = false
						break
					}
				}
				if ok {
					h.expect_continue = true
				}
			}
		}
		h.fields[h.nfields] = Field{
			name:  name
			value: value
		}
		h.nfields++
		p = e + 2
	}
	if h.chunked && length_seen {
		return refuse(400, 'content-length with transfer-encoding')
	}
	if h.chunked && h.minor == 0 {
		return refuse(400, 'transfer-encoding on HTTP/1.0')
	}
	h.keep_alive = if h.minor == 1 { !conn_close } else { conn_keep && !conn_close }
}

fn name_error(buf []u8, p int, limit int) IError {
	e := line_end_at(buf, p, limit)
	if e < 0 {
		return line_error(e)
	}
	if buf[p] == ` ` || buf[p] == `\t` {
		return refuse(400, 'obs-fold')
	}
	for k in p .. e {
		if buf[k] == `:` {
			return refuse(400, if k == p { 'empty header name' } else { 'bad header name' })
		}
	}
	return refuse(400, 'bad header line')
}

// parse_request_line checks and indexes the request line in one pass up to its CRLF,
// and returns the index of the CR. A bare CR or LF, or no CRLF before limit, is an
// error, as is a byte outside printable ASCII. The pass goes 8 bytes at a time to the
// next byte that needs a look: a space, a control, DEL, non-ASCII or '?'.
fn parse_request_line(buf []u8, limit int, mut h Head) !int {
	mut e := HttpError{}
	le := request_line(buf, limit, mut h, mut e)
	if le < 0 {
		return refuse(e.status, e.reason)
	}
	return le
}

// request_line is parse_request_line without the Result: -2 with the reason in rej.
@[direct_array_access]
fn request_line(buf []u8, limit int, mut h Head, mut rej HttpError) int {
	mut sp1 := -1
	mut sp2 := -1
	mut qm := -1 // the first '?' in the target
	mut le := -1
	mut k := 0
	for k < limit {
		mut sse2_handled := false
		$if amd64 && !tinyc {
			if k + 16 <= limit {
				// The limit guarantees a full unaligned SIMD load.
				mask := unsafe { request_stop_mask16(&buf[k]) }
				if mask == 0 {
					k += 16
					continue
				}
				k += bits.trailing_zeros_64(u64(mask))
				sse2_handled = true
			}
		}
		if !sse2_handled && k + 8 <= limit {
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
				return rej.take(refuse(400, 'bad request line'))
			}
			continue
		}
		if c == `\r` {
			if k >= limit {
				return rej.take(refuse(400, 'unterminated line'))
			}
			if buf[k] != `\n` {
				return rej.take(refuse(400, 'bare cr'))
			}
			le = at
			break
		}
		if c == `\n` {
			return rej.take(refuse(400, 'bare lf'))
		}
		// a request line is ASCII: raw UTF-8 in the target must be percent-encoded
		return rej.take(refuse(400, 'bad request line'))
	}
	if le < 0 {
		return rej.take(refuse(400, 'unterminated line'))
	}
	if sp1 <= 0 || sp2 < 0 || sp2 == sp1 + 1 || sp2 == le - 1 {
		return rej.take(refuse(400, 'bad request line'))
	}
	h.method_raw = Span{
		start: 0
		len:   sp1
	}
	mut meth := Method.other
	mut known := false
	if sp1 == 3 {
		w := u32(buf[0]) | u32(buf[1]) << 8 | u32(buf[2]) << 16
		if w == u32(0x544547) {
			meth = .get
			known = true
		} else if w == u32(0x545550) {
			meth = .put
			known = true
		}
	} else if sp1 == 4 {
		w := unsafe { load4(&buf[0]) }
		if w == u32(0x54534f50) {
			meth = .post
			known = true
		} else if w == u32(0x44414548) {
			meth = .head
			known = true
		}
	}
	if !known {
		for j in 0 .. sp1 {
			if !is_tchar(buf[j]) {
				return rej.take(refuse(400, 'bad method'))
			}
		}
		meth = method_of(str_view(buf, 0, sp1))
	}
	h.method = meth
	mut vok := false
	if le - sp2 - 1 == 8 {
		v := unsafe { load8(&buf[sp2 + 1]) }
		if v == u64(0x312e312f50545448) {
			h.minor = 1
			vok = true
		} else if v == u64(0x302e312f50545448) {
			h.minor = 0
			vok = true
		}
	}
	if !vok {
		ver := str_view(buf, sp2 + 1, le - sp2 - 1)
		if ver.len == 8 && ver.starts_with('HTTP/') && ver[5].is_digit() && ver[6] == `.`
			&& ver[7].is_digit() {
			if ver[5] == `1` {
				// RFC 9110 2.5: 1.x served as 1.1
				h.minor = 1
				vok = true
			} else {
				return rej.take(refuse(505, 'http version not supported'))
			}
		} else {
			return rej.take(refuse(400, 'bad version'))
		}
	}
	ts := sp1 + 1
	h.target = Span{
		start: ts
		len:   sp2 - ts
	}
	if sp2 - ts == 1 && buf[ts] == `*` {
		// asterisk-form is for OPTIONS only (RFC 9112 3.2.4)
		if h.method != .options {
			return rej.take(refuse(400, 'asterisk-form without OPTIONS'))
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
			return rej.take(refuse(400, 'bad request target'))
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
	if v.len == 10 {
		w := unsafe { load8(&buf[v.start]) } | lower_mask64
		if w == u64(0x696c612d7065656b) && (buf[v.start + 8] | 0x20) == `v`
			&& (buf[v.start + 9] | 0x20) == `e` {
			return 2
		}
	}
	if v.len == 5 {
		w := unsafe { load4(&buf[v.start]) } | lower_mask32
		if w == u32(0x736f6c63) && (buf[v.start + 4] | 0x20) == `e` {
			return 1
		}
	}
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

// parse_head_fast indexes the first request head in buf and returns its end offset.
// An incomplete head returns an error with code -1.
pub fn parse_head_fast(buf []u8, mut h Head) !int {
	mut e := HttpError{}
	n := head_fast(buf, mut h, mut e)
	if n == -1 {
		return error_with_code('incomplete', -1)
	}
	if n < 0 {
		return refuse(e.status, e.reason)
	}
	return n
}

// head_fast is parse_head_fast without the Result: -1 for an incomplete head, -2 for a
// refused one with the reason in rej.
@[direct_array_access]
fn head_fast(buf []u8, mut h Head, mut rej HttpError) int {
	h.nfields = 0
	h.host_seen = false
	h.chunked = false
	h.content_length = -1
	h.expect_continue = false
	mut length_seen := false
	mut conn_close := false
	mut conn_keep := false
	le := request_line(buf, buf.len, mut h, mut rej)
	if le < 0 {
		return if rej.reason == 'unterminated line' { -1 } else { -2 }
	}
	mut p := le + 2
	for {
		if p >= buf.len {
			return -1
		}
		if buf[p] == `\r` && p + 1 >= buf.len {
			return -1
		}
		if p + 1 < buf.len && buf[p] == `\r` && buf[p + 1] == `\n` {
			head_end := p + 2
			if h.chunked && length_seen {
				return rej.take(refuse(400, 'content-length with transfer-encoding'))
			}
			if h.chunked && h.minor == 0 {
				return rej.take(refuse(400, 'transfer-encoding on HTTP/1.0'))
			}
			h.keep_alive = if h.minor == 1 { !conn_close } else { conn_keep && !conn_close }
			return head_end
		}
		mut colon := -1
		mut kind := 0
		if p + 4 < buf.len && buf[p + 4] == `:` {
			v := unsafe { load4(&buf[p]) }
			if (v | lower_mask32) == u32(0x74736f68) {
				colon = p + 4
				kind = 1
			}
		}
		if colon < 0 && p + 10 < buf.len && buf[p + 10] == `:` {
			w := unsafe { load8(&buf[p]) }
			if (w | lower_mask64) == u64(0x697463656e6e6f63) && (buf[p + 8] | 0x20) == `o`
				&& (buf[p + 9] | 0x20) == `n` {
				colon = p + 10
				kind = 4
			}
		}
		if colon < 0 {
			colon = scan_field_name(buf, p, buf.len)
			if colon == p || colon == buf.len || buf[colon] != `:` {
				if colon == buf.len {
					return -1
				}
				return rej.take(name_error(buf, p, buf.len))
			}
			kind = match_known_header(buf, p, colon - p)
		}
		mut vs := colon + 1
		for vs < buf.len && (buf[vs] == ` ` || buf[vs] == `\t`) {
			vs++
		}
		e := value_end(buf, vs, buf.len)
		if e >= buf.len {
			return -1
		}
		if e + 1 >= buf.len {
			return -1
		}
		if buf[e] != `\r` || buf[e + 1] != `\n` {
			bad := line_end_at(buf, p, buf.len)
			if bad < 0 {
				return rej.take(line_error(bad))
			}
			return rej.take(refuse(400, if kind == 1 { 'bad host' } else { 'bad header value' }))
		}
		mut ve := e
		for ve > vs && (buf[ve - 1] == ` ` || buf[ve - 1] == `\t`) {
			ve--
		}
		if kind == 1 {
			if ve == vs {
				return rej.take(refuse(400, 'empty host'))
			}
			mut k := vs
			for k + 8 <= ve {
				if !hostchars[buf[k]] || !hostchars[buf[k + 1]] || !hostchars[buf[k + 2]]
					|| !hostchars[buf[k + 3]] || !hostchars[buf[k + 4]] || !hostchars[buf[k + 5]]
					|| !hostchars[buf[k + 6]] || !hostchars[buf[k + 7]] {
					return rej.take(refuse(400, 'bad host'))
				}
				k += 8
			}
			for k < ve {
				if !hostchars[buf[k]] {
					return rej.take(refuse(400, 'bad host'))
				}
				k++
			}
		}
		if h.nfields == max_fields {
			return rej.take(refuse(431, 'too many header fields'))
		}
		name := Span{
			start: p
			len:   colon - p
		}
		value := Span{
			start: vs
			len:   ve - vs
		}
		if kind == 1 {
			if h.host_seen {
				return rej.take(refuse(400, 'duplicate framing header'))
			}
			h.host_seen = true
		} else if kind == 2 {
			if length_seen {
				return rej.take(refuse(400, 'duplicate framing header'))
			}
			length_seen = true
			if ve - vs == 0 {
				return rej.take(refuse(400, 'empty content-length'))
			}
			mut cl := 0
			if ve - vs == 1 {
				if buf[vs] < `0` || buf[vs] > `9` {
					return rej.take(refuse(400, 'bad content-length'))
				}
				cl = int(buf[vs] - `0`)
			} else if ve - vs == 2 {
				if buf[vs] < `0` || buf[vs] > `9` || buf[vs + 1] < `0` || buf[vs + 1] > `9` {
					return rej.take(refuse(400, 'bad content-length'))
				}
				cl = int(buf[vs] - `0`) * 10 + int(buf[vs + 1] - `0`)
			} else if ve - vs == 3 {
				if buf[vs] < `0` || buf[vs] > `9` || buf[vs + 1] < `0` || buf[vs + 1] > `9`
					|| buf[vs + 2] < `0` || buf[vs + 2] > `9` {
					return rej.take(refuse(400, 'bad content-length'))
				}
				cl = (int(buf[vs] - `0`) * 10 + int(buf[vs + 1] - `0`)) * 10 + int(buf[vs + 2] -
					`0`)
			} else {
				for j in vs .. ve {
					if buf[j] < `0` || buf[j] > `9` {
						return rej.take(refuse(400, 'bad content-length'))
					}
				}
				// i64, checked every digit: in an int, 42949672965 wraps to 5, and this path
				// has no frame() in front to refuse it. Overflowing i64 is malformed (400),
				// matching parse_content_length.
				mut big := i64(0)
				for j in vs .. ve {
					d := i64(buf[j] - `0`)
					if big > (max_i64 - d) / 10 {
						return rej.take(refuse(400, 'bad content-length'))
					}
					big = big * 10 + d
				}
				if big > 1 << 30 {
					return rej.take(refuse(413, 'content-length too large'))
				}
				cl = int(big)
			}
			h.content_length = cl
		} else if kind == 3 {
			if h.chunked {
				return rej.take(refuse(400, 'duplicate transfer-encoding'))
			}
			if ve - vs != 7 {
				return rej.take(refuse(400, 'bad transfer-encoding'))
			}
			lit := 'chunked'
			for j in 0 .. 7 {
				if buf[vs + j] | 0x20 != lit[j] {
					return rej.take(refuse(400, 'bad transfer-encoding'))
				}
			}
			h.chunked = true
		} else if kind == 4 {
			cf := scan_connection(buf, value)
			conn_close = conn_close || (cf & 1) != 0
			conn_keep = conn_keep || (cf & 2) != 0
		} else if kind == 5 {
			if ve - vs == 12 {
				lit := '100-continue'
				mut ok := true
				for j in 0 .. 12 {
					if buf[vs + j] | 0x20 != lit[j] {
						ok = false
						break
					}
				}
				if ok {
					h.expect_continue = true
				}
			}
		}
		h.fields[h.nfields] = Field{
			name:  name
			value: value
		}
		h.nfields++
		p = e + 2
	}
	return -1
}
