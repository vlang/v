// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module age

import encoding.base64

// armor_header is the PEM-style label that starts an armored age file.
pub const armor_header = '-----BEGIN AGE ENCRYPTED FILE-----'

// armor_footer is the PEM-style label that ends an armored age file.
pub const armor_footer = '-----END AGE ENCRYPTED FILE-----'

// armor_error builds an ASCII armor error.
fn armor_error(reason string) AgeError {
	return AgeError{
		kind:   .armor
		reason: reason
	}
}

// armor encodes an age file as strict PEM ASCII armor.
pub fn armor(data []u8) string {
	encoded := base64.encode(data)
	mut out := armor_header + '\n'
	mut offset := 0
	for offset + 64 <= encoded.len {
		out += encoded[offset..offset + 64] + '\n'
		offset += 64
	}
	if offset < encoded.len {
		out += encoded[offset..] + '\n'
	}
	out += armor_footer + '\n'
	return out
}

// is_armor_whitespace reports whether c is whitespace tolerated outside the
// armor block.
fn is_armor_whitespace(c u8) bool {
	return c == ` ` || c == `\t` || c == `\r` || c == `\n`
}

// armor_line returns the line starting at pos and the position after its
// line feed, or the end of the text when the last line has no line feed.
fn armor_line(text string, pos int) (string, int) {
	mut end := pos
	for end < text.len && text[end] != `\n` {
		end++
	}
	if end >= text.len {
		return text[pos..], end
	}
	return text[pos..end], end + 1
}

// strip_armor_cr removes the carriage return of a CRLF line ending.
fn strip_armor_cr(line string) string {
	if line.ends_with('\r') {
		return line[..line.len - 1]
	}
	return line
}

// dearmor decodes strict PEM ASCII armor into the age file it carries.
// Whitespace is tolerated before and after the armor block, and both LF and
// CRLF line endings are accepted inside it.
pub fn dearmor(text string) ![]u8 {
	start := text.index(armor_header) or { return armor_error('missing armor header') }
	for c in text[..start] {
		if !is_armor_whitespace(c) {
			return armor_error('unexpected data before armor header')
		}
	}
	mut pos := start + armor_header.len
	first, next_pos := armor_line(text, pos)
	pos = next_pos
	if strip_armor_cr(first) != '' {
		return armor_error('unexpected data after armor header')
	}
	mut lines := []string{}
	mut footer_found := false
	for pos < text.len {
		line, next := armor_line(text, pos)
		pos = next
		content := strip_armor_cr(line)
		if content == armor_footer {
			footer_found = true
			break
		}
		lines << content
	}
	if !footer_found {
		return armor_error('missing armor footer')
	}
	for c in text[pos..] {
		if !is_armor_whitespace(c) {
			return armor_error('unexpected data after armor footer')
		}
	}
	if lines.len > 0 {
		for i in 0 .. lines.len - 1 {
			if lines[i].len != 64 {
				return armor_error('armor lines must be 64 columns wide')
			}
		}
		if lines[lines.len - 1].len == 0 || lines[lines.len - 1].len > 64 {
			return armor_error('invalid last armor line')
		}
	}
	encoded := lines.join('')
	decoded := base64.decode_strict(encoded) or {
		return armor_error('invalid base64: ${err.msg()}')
	}
	if base64.encode(decoded) != encoded {
		return armor_error('non-canonical base64')
	}
	return decoded
}
