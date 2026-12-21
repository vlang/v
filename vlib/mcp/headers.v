module mcp

import encoding.base64

// header_base64_prefix and header_base64_suffix wrap a header value that the
// 2026-07-28 Streamable HTTP transport sends Base64-encoded: a value that is
// not plain ASCII, has leading or trailing whitespace, or looks like the
// sentinel itself. The markers are case-sensitive.
const header_base64_prefix = '=?base64?'
const header_base64_suffix = '?='

// encode_header_value renders `value` as an `Mcp-Name` or `Mcp-Param-*` header
// value: as is when it is plain ASCII, as `=?base64?...?=` otherwise.
fn encode_header_value(value string) string {
	if is_plain_header_value(value) {
		return value
	}
	return header_base64_prefix + base64.encode_str(value) + header_base64_suffix
}

// is_plain_header_value reports whether `value` can go in a header unencoded:
// only printable ASCII (0x20-0x7E), no leading or trailing space, and not
// shaped like the Base64 sentinel, which would make it ambiguous. The shape
// test is the spec's literal one, a value that starts with `=?base64?` and
// ends with `?=`, so `=?base64?=`, whose markers overlap, is encoded too.
fn is_plain_header_value(value string) bool {
	for ch in value {
		if ch < 0x20 || ch > 0x7e {
			return false
		}
	}
	if value.len > 0 && (value[0] == ` ` || value[value.len - 1] == ` `) {
		return false
	}
	return !(value.starts_with(header_base64_prefix) && value.ends_with(header_base64_suffix))
}

// is_base64_sentinel reports whether a header value is wrapped in the
// `=?base64?...?=` markers.
fn is_base64_sentinel(value string) bool {
	return value.len >= header_base64_prefix.len + header_base64_suffix.len
		&& value.starts_with(header_base64_prefix) && value.ends_with(header_base64_suffix)
}

// decode_header_value reads an `Mcp-Name` or `Mcp-Param-*` value as received,
// its surrounding whitespace already trimmed. A value wrapped in the sentinel
// is decoded, and must be canonical Base64: wrong padding or a character
// outside the alphabet is an error, as is a raw value holding a character a
// header cannot carry (anything but HTAB, SP and visible ASCII). Any other
// value is taken literally.
fn decode_header_value(raw string) !string {
	for ch in raw {
		if ch != `\t` && (ch < 0x20 || ch > 0x7e) {
			return error('holds a character outside visible ASCII, space and tab')
		}
	}
	if !is_base64_sentinel(raw) {
		return raw
	}
	payload := raw[header_base64_prefix.len..raw.len - header_base64_suffix.len]
	if payload.len % 4 != 0 {
		return error('is not valid Base64: wrong length or padding')
	}
	decoded := base64.decode(payload)
	// The decoder skips what it cannot read: only a value that encodes back to
	// the same text is valid.
	if base64.encode(decoded) != payload {
		return error('is not valid Base64')
	}
	return decoded.bytestr()
}

// trim_header_ows removes the optional whitespace (SP and HTAB) that RFC 9110
// excludes from a field value.
fn trim_header_ows(value string) string {
	return value.trim(' \t')
}
