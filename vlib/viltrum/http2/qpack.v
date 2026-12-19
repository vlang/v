module http2

// QPACK (RFC 9204), HTTP/3's header compression, with the static table alone: our
// decoder announces a dynamic table capacity of 0, so a client may not refer to one,
// and our encoder never inserts. That leaves a stateless code beside HPACK's: the
// same integers, string literals, Huffman code and Fields, another static table and
// other prefixes. Nothing here allocates once out has room.

pub const qpack_ok = 0
pub const qpack_bad = -1 // a malformed block, or one using a dynamic table: QPACK_DECOMPRESSION_FAILED
pub const qpack_too_large = -2 // the list passed the size or field limit

// the static table (RFC 9204 Appendix A)
const qpack_names = [':authority', ':path', 'age', 'content-disposition', 'content-length', 'cookie',
	'date', 'etag', 'if-modified-since', 'if-none-match', 'last-modified', 'link', 'location',
	'referer', 'set-cookie', ':method', ':method', ':method', ':method', ':method', ':method',
	':method', ':scheme', ':scheme', ':status', ':status', ':status', ':status', ':status', 'accept',
	'accept', 'accept-encoding', 'accept-ranges', 'access-control-allow-headers',
	'access-control-allow-headers', 'access-control-allow-origin', 'cache-control', 'cache-control',
	'cache-control', 'cache-control', 'cache-control', 'cache-control', 'content-encoding',
	'content-encoding', 'content-type', 'content-type', 'content-type', 'content-type', 'content-type',
	'content-type', 'content-type', 'content-type', 'content-type', 'content-type', 'content-type',
	'range', 'strict-transport-security', 'strict-transport-security', 'strict-transport-security',
	'vary', 'vary', 'x-content-type-options', 'x-xss-protection', ':status', ':status', ':status',
	':status', ':status', ':status', ':status', ':status', ':status', 'accept-language',
	'access-control-allow-credentials', 'access-control-allow-credentials',
	'access-control-allow-headers', 'access-control-allow-methods', 'access-control-allow-methods',
	'access-control-allow-methods', 'access-control-expose-headers', 'access-control-request-headers',
	'access-control-request-method', 'access-control-request-method', 'alt-svc', 'authorization',
	'content-security-policy', 'early-data', 'expect-ct', 'forwarded', 'if-range', 'origin', 'purpose',
	'server', 'timing-allow-origin', 'upgrade-insecure-requests', 'user-agent', 'x-forwarded-for',
	'x-frame-options', 'x-frame-options']!
const qpack_values = ['', '/', '0', '', '0', '', '', '', '', '', '', '', '', '', '', 'CONNECT',
	'DELETE', 'GET', 'HEAD', 'OPTIONS', 'POST', 'PUT', 'http', 'https', '103', '200', '304', '404',
	'503', '*/*', 'application/dns-message', 'gzip, deflate, br', 'bytes', 'cache-control',
	'content-type', '*', 'max-age=0', 'max-age=2592000', 'max-age=604800', 'no-cache', 'no-store',
	'public, max-age=31536000', 'br', 'gzip', 'application/dns-message', 'application/javascript',
	'application/json', 'application/x-www-form-urlencoded', 'image/gif', 'image/jpeg', 'image/png',
	'text/css', 'text/html; charset=utf-8', 'text/plain', 'text/plain;charset=utf-8', 'bytes=0-',
	'max-age=31536000', 'max-age=31536000; includesubdomains',
	'max-age=31536000; includesubdomains; preload', 'accept-encoding', 'origin', 'nosniff',
	'1; mode=block', '100', '204', '206', '302', '400', '403', '421', '425', '500', '', 'FALSE',
	'TRUE', '*', 'get', 'get, post, options', 'options', 'content-length', 'content-type', 'get',
	'post', 'clear', '', "script-src 'none'; object-src 'none'; base-uri 'none'", '1', '', '',
	'', '', 'prefetch', '', '*', '1', '', '', 'deny', 'sameorigin']!
const qpack_static_len = 99

// qpack_str reads a string literal whose length has an n-bit prefix and whose Huffman
// flag is the bit above it, appending it to out; the position after it, or -1.
fn qpack_str(src []u8, p int, n int, mut out []u8) int {
	if p >= src.len {
		return -1
	}
	huff := src[p] & u8(1 << n) != 0
	l, q := read_int(src, p, n)
	if q < 0 || l > src.len - q {
		return -1
	}
	if huff {
		if !huff_decode(src, q, q + l, mut out) {
			return -1
		}
	} else if l > 0 {
		unsafe { out.push_many(&u8(src.data) + q, l) }
	}
	return q + l
}

// qpack_decode decodes the field section src (a HEADERS frame's payload) as
// Decoder.decode does a header block: names and values appended to out, their places
// in fs. qpack_bad for a malformed section or one that refers to a dynamic table;
// qpack_too_large past max_size bytes or max_block_fields fields.
pub fn qpack_decode(src []u8, mut out []u8, mut fs Fields, max_size int) int {
	fs.n = 0
	fs.size = 0
	// the prefix: Required Insert Count 0 (no dynamic table), then the Base, unused
	if src.len < 2 {
		return qpack_bad
	}
	ric, p0 := read_int(src, 0, 8)
	if p0 < 0 || ric != 0 || p0 >= src.len {
		return qpack_bad
	}
	_, p1 := read_int(src, p0, 7)
	if p1 < 0 {
		return qpack_bad
	}
	mut p := p1
	mut over := false
	for p < src.len {
		b := src[p]
		mark := out.len
		mut name_len := 0
		if b & 0x80 != 0 {
			// indexed field line: static (T set) only
			idx, q := read_int(src, p, 6)
			if q < 0 || b & 0x40 == 0 || idx >= qpack_static_len {
				return qpack_bad
			}
			p = q
			name := qpack_names[idx]
			value := qpack_values[idx]
			unsafe {
				out.push_many(name.str, name.len)
				out.push_many(value.str, value.len)
			}
			name_len = name.len
		} else if b & 0x40 != 0 {
			// literal field line with a name reference: static (T set) only
			idx, q := read_int(src, p, 4)
			if q < 0 || b & 0x10 == 0 || idx >= qpack_static_len {
				return qpack_bad
			}
			name := qpack_names[idx]
			unsafe { out.push_many(name.str, name.len) }
			name_len = name.len
			p = qpack_str(src, q, 7, mut out)
		} else if b & 0x20 != 0 {
			// literal field line with a literal name
			p = qpack_str(src, p, 3, mut out)
			name_len = out.len - mark
			if p >= 0 {
				p = qpack_str(src, p, 7, mut out)
			}
		} else {
			return qpack_bad // post-base references: a dynamic table
		}
		if p < 0 {
			return qpack_bad
		}
		value_len := out.len - mark - name_len
		size := name_len + value_len + entry_overhead
		if over || fs.n == max_block_fields || fs.size + size > max_size {
			over = true
			unsafe {
				out.len = mark
			}
			continue
		}
		fs.f[fs.n] = HField{
			name_off:  mark
			name_len:  name_len
			value_off: mark + name_len
			value_len: value_len
		}
		fs.n++
		fs.size += size
	}
	return if over { qpack_too_large } else { qpack_ok }
}

// qpack_int appends v as a QPACK prefixed integer (n prefix bits, the high bits of the
// first byte from flags), for the encoder stream and dynamic table references.
pub fn qpack_int(mut out []u8, flags u8, n int, v int) {
	write_int(mut out, flags, n, v)
}

// qpack_read_int reads a prefixed integer at src[p]: its value and the position after
// it, or -1 when it is cut short or too large.
pub fn qpack_read_int(src []u8, p int, n int) (int, int) {
	return read_int(src, p, n)
}

// qpack_begin starts a field section: Required Insert Count 0 and Base 0.
pub fn qpack_begin(mut out []u8) {
	out << u8(0)
	out << u8(0)
}

// qpack_field appends one field line: the static entry when it holds the field, a
// reference to a static name with the value as a literal, or both as literals. The
// name is written lowercased, as HTTP/3 requires; literals are Huffman coded when
// that is shorter.
pub fn qpack_field(mut out []u8, name string, value string) {
	mut name_idx := -1
	for i in 0 .. qpack_static_len {
		if name.len == qpack_names[i].len && eq_fold(name, qpack_names[i]) {
			if value == qpack_values[i]
				|| (i >= qpack_ct_first && i <= qpack_ct_last && media_eq(value, qpack_values[i])) {
				write_int(mut out, 0xc0, 6, i)
				return
			}
			if name_idx < 0 {
				name_idx = i
			}
		}
	}
	if name_idx >= 0 {
		write_int(mut out, 0x50, 4, name_idx)
	} else {
		qpack_put_str(mut out, 0x20, 3, name, true)
	}
	qpack_put_str(mut out, 0, 7, value, false)
}

// the content-type entries of the static table
const qpack_ct_first = 44
const qpack_ct_last = 54

// qpack_put_str appends the string literal s with an n-bit length prefix whose high
// bits come from flags and whose Huffman flag is the bit above it, lowercased when
// fold is set.
fn qpack_put_str(mut out []u8, flags u8, n int, s string, fold bool) {
	h := huff_size(s, fold)
	if h < s.len {
		write_int(mut out, flags | u8(1 << n), n, h)
		huff_encode(mut out, s, fold)
		return
	}
	write_int(mut out, flags, n, s.len)
	if !fold {
		unsafe { out.push_many(s.str, s.len) }
		return
	}
	for k in 0 .. s.len {
		out << fold_byte(s[k], true)
	}
}

// media_eq is whether the media types a and b are the same but for the optional
// whitespace after a ';' (RFC 9110 8.3.1): text/plain; charset=utf-8 is static entry 54.
fn media_eq(a string, b string) bool {
	mut i := 0
	mut j := 0
	for i < a.len && j < b.len && a[i] == b[j] {
		semi := a[i] == `;`
		i++
		j++
		if semi {
			for i < a.len && (a[i] == ` ` || a[i] == `\t`) {
				i++
			}
			for j < b.len && (b[j] == ` ` || b[j] == `\t`) {
				j++
			}
		}
	}
	return i == a.len && j == b.len
}

// eq_fold is whether a equals the lowercase b, ASCII case folded (same lengths).
fn eq_fold(a string, b string) bool {
	for k in 0 .. a.len {
		c := a[k]
		lower := if c >= `A` && c <= `Z` { c + 32 } else { c }
		if lower != b[k] {
			return false
		}
	}
	return true
}
