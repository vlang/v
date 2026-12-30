// Copyright (c) 2019 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module http

import time
import strings
import strconv

pub struct Cookie {
pub mut:
	name        string
	value       string
	path        string    // optional
	domain      string    // optional
	host_only   bool      // whether cookie is host-only (no Domain attribute)
	expires     time.Time // optional
	raw_expires string    // for reading cookies only. optional.
	// max_age=0 means no 'Max-Age' attribute specified.
	// max_age<0 means delete cookie now, equivalently 'Max-Age: 0'
	// max_age>0 means Max-Age attribute present and given in seconds
	max_age   int
	secure    bool
	http_only bool
	same_site SameSite
	raw       string
	unparsed  []string // Raw text of unparsed attribute-value pairs
}

// SameSite allows a server to define a cookie attribute making it impossible for
// the browser to send this cookie along with cross-site requests. The main
// goal is to mitigate the risk of cross-origin information leakage, and provide
// some protection against cross-site request forgery attacks.
//
// See https://tools.ietf.org/html/draft-ietf-httpbis-cookie-same-site-00 for details.
pub enum SameSite {
	same_site_not_set
	same_site_default_mode = 1
	same_site_lax_mode
	same_site_strict_mode
	same_site_none_mode
}

// Parses all "Cookie" values from the header `h` and
// returns the successfully parsed Cookies.
//
// if `filter` isn't empty, only cookies of that name are returned
pub fn read_cookies(h Header, filter string) []&Cookie {
	// lines := h['Cookie']
	lines := h.values(.cookie) // or {
	if lines.len == 0 {
		return []
	}
	mut cookies := []&Cookie{}
	for _, line_ in lines {
		mut line := line_.trim_space()
		mut part := ''
		for line.len > 0 {
			mut semicolon_position :=
				line.index_any(';') // Store the position of the next semicolon
			if semicolon_position >= 0 { // So, there is a semicolon, let's parse until that position
				line_parts :=
					line[..semicolon_position].split(';') // split the line only until that semicolon
				line = line[(semicolon_position + 1)..] // and then skip everything before the semicolon
				part = line_parts[0]
			} else {
				part = line
				line = ''
			}
			part = part.trim_space()
			if part.len == 0 {
				continue
			}
			mut name, mut val := part.split_once('=') or { part, '' }
			if !is_cookie_name_readable(name) {
				continue
			}
			if filter != '' && filter != name {
				continue
			}
			val = parse_cookie_value(val, true) or { continue }
			cookies << &Cookie{
				name:  name
				value: val
			}
		}
	}
	return cookies
}

// str returns the serialization of the cookie for use in a Cookie header
// (if only Name and Value are set) or a Set-Cookie response
// header (if other fields are set).
//
// If c.name is not an RFC 9110 token (letters, digits and any of !#$%&'*+-.^_`|~),
// the empty string is returned.
pub fn (c &Cookie) str() string {
	if !is_cookie_name_valid(c.name) {
		return ''
	}
	// extra_cookie_length derived from typical length of cookie attributes
	// see RFC 6265 Sec 4.1.
	extra_cookie_length := 110
	mut b := strings.new_builder(c.name.len + c.value.len + c.domain.len + c.path.len +
		extra_cookie_length)
	b.write_string(c.name)
	b.write_string('=')
	b.write_string(sanitize_cookie_value(c.value))
	if c.path.len > 0 {
		b.write_string('; Path=')
		b.write_string(sanitize_cookie_path(c.path))
	}
	if c.domain.len > 0 {
		if valid_cookie_domain(c.domain) {
			// A `domain` containing illegal characters is not
			// sanitized but simply dropped which turns the cookie
			// into a host-only cookie. A leading dot is okay
			// but won't be sent.
			mut d := c.domain
			if d[0] == `.` {
				d = d.substr(1, d.len)
			}
			b.write_string('; Domain=')
			b.write_string(d)
		} else {
			// TODO: Log invalid cookie domain warning
		}
	}
	if c.expires.year > 1600 {
		time_str := c.expires.http_header_string()
		b.write_string('; Expires=')
		b.write_string(time_str)
	}
	// TODO: Fix this. Technically a max age of 0 or less should be 0
	// We need a way to not have a max age.
	if c.max_age > 0 {
		b.write_string('; Max-Age=')
		b.write_string(c.max_age.str())
	} else if c.max_age < 0 {
		b.write_string('; Max-Age=0')
	}
	if c.http_only {
		b.write_string('; HttpOnly')
	}
	if c.secure {
		b.write_string('; Secure')
	}
	match c.same_site {
		.same_site_not_set {}
		.same_site_default_mode {
			// Skip, the default mode is obtained by not emitting the attribute.
		}
		.same_site_none_mode {
			b.write_string('; SameSite=None')
		}
		.same_site_lax_mode {
			b.write_string('; SameSite=Lax')
		}
		.same_site_strict_mode {
			b.write_string('; SameSite=Strict')
		}
	}

	return b.str()
}

fn sanitize(valid fn (u8) bool, v string) string {
	mut ok := true
	for i in 0 .. v.len {
		if valid(v[i]) {
			continue
		}
		// TODO: Warn that we're dropping the invalid byte?
		ok = false
		break
	}
	if ok {
		return v.clone()
	}
	return v.bytes().filter(valid(it)).bytestr()
}

fn sanitize_cookie_name(name string) string {
	return name.replace_each(['\n', '-', '\r', '-'])
}

// sanitize_cookie_value removes invalid cookie bytes and quotes the sanitized value
// when it contains a space or comma.
// https://tools.ietf.org/html/rfc6265#section-4.1.1
// ```
// cookie-value      = *cookie-octet / ( DQUOTE *cookie-octet DQUOTE )
// cookie-octet      = %x21 / %x23-2B / %x2D-3A / %x3C-5B / %x5D-7E
//           ; US-ASCII characters excluding CTLs,
//           ; whitespace DQUOTE, comma, semicolon,
//           ; and backslash
// ```
// We loosen this as spaces and commas are common in cookie values
// but we produce a quoted cookie-value when value contains
// a comma or space.
pub fn sanitize_cookie_value(v string) string {
	val := sanitize(valid_cookie_value_byte, v)
	// Quote a value that contains spaces or commas.
	if val.contains_any(' ,') {
		return '"${val}"'
	}
	return val
}

fn sanitize_cookie_path(v string) string {
	return sanitize(valid_cookie_path_byte, v)
}

fn valid_cookie_value_byte(b u8) bool {
	return 0x20 <= b && b < 0x7f && b != `"` && b != `;` && b != `\\`
}

fn valid_cookie_path_byte(b u8) bool {
	return 0x20 <= b && b < 0x7f && b != `;`
}

fn valid_cookie_domain(v string) bool {
	return is_cookie_domain_name(v) || is_ipv4_literal(v)
}

fn is_ipv4_literal(s string) bool {
	parts := s.split('.')
	if parts.len != 4 {
		return false
	}
	for part in parts {
		if part.len == 0 || part.len > 3 || !part.contains_only('0123456789')
			|| part.int() > 255 {
			return false
		}
	}
	return true
}

pub fn is_cookie_domain_name(_s string) bool {
	mut s := _s
	if s.len == 0 {
		return false
	}
	if s.len > 255 {
		return false
	}
	if s[0] == `.` {
		s = s.substr(1, s.len)
	}
	mut last := `.`
	mut ok := false
	mut part_len := 0
	for i, _ in s {
		c := s[i]
		if c.is_letter() {
			// No '_' allowed here (in contrast to package net).
			ok = true
			part_len++
		} else if `0` <= c && c <= `9` {
			// fine
			part_len++
		} else if c == `-` {
			// Byte before dash cannot be dot.
			if last == `.` {
				return false
			}
			part_len++
		} else if c == `.` {
			// Byte before dot cannot be dot, dash.
			if last == `.` || last == `-` {
				return false
			}
			if part_len > 63 || part_len == 0 {
				return false
			}
			part_len = 0
		} else {
			return false
		}
		last = c
	}
	if last == `-` || part_len > 63 {
		return false
	}
	return ok
}

fn parse_cookie_value(_raw string, allow_double_quote bool) !string {
	mut raw := _raw
	// Strip the quotes, if present
	if allow_double_quote && raw.len > 1 && raw[0] == `"` && raw[raw.len - 1] == `"` {
		raw = raw.substr(1, raw.len - 1)
	}
	for i in 0 .. raw.len {
		if !valid_cookie_value_byte(raw[i]) {
			return error('http.cookie: invalid cookie value')
		}
	}
	return raw
}

// is_cookie_name_valid reports whether `name` is an RFC 9110 token, which is what
// RFC 6265 requires of a cookie-name. `Cookie.str()` writes no other name: a
// separator such as `;`, `,` or `=` in it would be read back as a different cookie.
fn is_cookie_name_valid(name string) bool {
	if name == '' {
		return false
	}
	for b in name {
		if !is_token(b) {
			return false
		}
	}
	return true
}

// is_cookie_name_readable is the looser rule for a name received in a `Cookie` or
// `Set-Cookie` header: any visible ASCII byte. The parsers split on `;` and `=`, so
// neither can be part of a name, and names that peers do send, such as `foo[bar]`
// or `a:b`, are kept.
fn is_cookie_name_readable(name string) bool {
	if name == '' {
		return false
	}
	for b in name {
		if b < 33 || b > 126 {
			return false
		}
	}
	return true
}

fn parse_cookie(line string) !Cookie {
	mut parts := line.trim_space().split(';')
	if parts.len == 1 && parts[0] == '' {
		return error('malformed cookie')
	}
	parts[0] = parts[0].trim_space()
	index := parts[0].index('=') or { return error('malformed cookie') }
	// RFC 6265 §5.2: strip white space around cookie names and values.
	name := parts[0][..index].trim_space()
	raw_value := parts[0][index + 1..].trim_space()
	if !is_cookie_name_readable(name) {
		return error('malformed cookie')
	}
	value := parse_cookie_value(raw_value, true) or { return error('malformed cookie') }
	mut c := Cookie{
		name:  name
		value: value
		raw:   line
	}
	// parts[0] is the `name=value` pair read above; the attributes start after it.
	for i in 1 .. parts.len {
		parts[i] = parts[i].trim_space()
		if parts[i].len == 0 {
			continue
		}
		mut attr := parts[i]
		mut raw_val := ''
		if ind := parts[i].index('=') {
			attr = parts[i][..ind].trim_space()
			raw_val = parts[i][ind + 1..].trim_space()
		}
		lower_attr := attr.to_lower()
		val := parse_cookie_value(raw_val, false) or {
			c.unparsed << parts[i]
			continue
		}
		match lower_attr {
			'samesite' {
				lower_val := val.to_lower()
				match lower_val {
					'lax' { c.same_site = .same_site_lax_mode }
					'strict' { c.same_site = .same_site_strict_mode }
					'none' { c.same_site = .same_site_none_mode }
					else { c.same_site = .same_site_default_mode }
				}
			}
			'secure' {
				c.secure = true
				continue
			}
			'httponly' {
				c.http_only = true
				continue
			}
			'domain' {
				c.domain = val
				continue
			}
			'max-age' {
				if secs := parse_cookie_max_age(val) {
					c.max_age = if secs > 0 { secs } else { -1 }
					continue
				}
				c.unparsed << parts[i]
			}
			'expires' {
				c.raw_expires = val
				if exptime := time.parse_http_header_string(val) {
					// RFC 6265 requires cookie expiry years to be at least 1601.
					if exptime.year >= 1601 {
						c.expires = exptime
						continue
					}
				}
				c.unparsed << parts[i]
			}
			'path' {
				c.path = val
				continue
			}
			else {
				c.unparsed << parts[i]
			}
		}
	}
	return c
}

// parse_cookie_max_age returns the number of seconds in the value of a `Max-Age`
// attribute. The value has to be a decimal integer that fits in an int: an optional
// sign and digits, nothing else, and no leading zero unless the number is zero.
// `string.int()` is too lenient for that: it reads `12abc` as 12, `0x10` as 16
// and `abc` or an empty value as 0.
fn parse_cookie_max_age(val string) ?int {
	digits := if val.len > 0 && (val[0] == `-` || val[0] == `+`) { val[1..] } else { val }
	if !all_digits(digits) {
		return none
	}
	secs := strconv.atoi64(val) or { return none }
	if secs < min_int || secs > max_int || (secs != 0 && val[0] == `0`) {
		return none
	}
	return int(secs)
}
