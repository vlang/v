// Copyright (c) 2026 V language contributors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module age

import crypto.hkdf
import crypto.hmac
import crypto.sha256
import encoding.base64

// version_line is the first line of every age v1 file.
const version_line = 'age-encryption.org/v1'

// mac_label is the HKDF info string used to derive the header MAC key.
const mac_label = 'header'

// Stanza is one recipient stanza of an age header: its space-separated
// arguments and its base64-decoded body.
pub struct Stanza {
pub:
	args []string
	body []u8
}

// ParsedHeader is a decoded age header together with the information needed
// to authenticate it and to locate the payload.
struct ParsedHeader {
	stanzas        []Stanza
	mac            []u8
	mac_input      []u8
	payload_offset int
}

// b64_encode encodes data with standard base64 and without padding.
fn b64_encode(data []u8) string {
	return base64.encode(data).trim_right('=')
}

// b64_decode decodes canonical standard base64 without padding.
fn b64_decode(s string) ![]u8 {
	for c in s {
		if !((c >= `A` && c <= `Z`) || (c >= `a` && c <= `z`) || (c >= `0` && c <= `9`)
			|| c == `+` || c == `/`) {
			return error('invalid base64 character')
		}
	}
	mut padded := s
	match s.len % 4 {
		0 {}
		2 { padded += '==' }
		3 { padded += '=' }
		else { return error('invalid base64 length') }
	}
	decoded := base64.decode_strict(padded)!
	if b64_encode(decoded) != s {
		return error('non-canonical base64')
	}
	return decoded
}

// read_header_line reads one LF-terminated header line at pos and returns it
// together with the position after the line feed.
fn read_header_line(data []u8, pos int) !(string, int) {
	mut end := pos
	for end < data.len && data[end] != `\n` {
		end++
	}
	if end >= data.len {
		return header_error('unexpected end of header')
	}
	line := data[pos..end].bytestr()
	return line, end + 1
}

// parse_header parses the textual age header at the start of data.
fn parse_header(data []u8) !ParsedHeader {
	mut pos := 0
	version, new_pos := read_header_line(data, pos)!
	pos = new_pos
	if version != version_line {
		return header_error('unsupported version line')
	}
	mut stanzas := []Stanza{}
	for {
		line_start := pos
		line, line_pos := read_header_line(data, pos)!
		pos = line_pos
		if line.starts_with('-> ') {
			args := line[3..].split(' ')
			for arg in args {
				if arg.len == 0 {
					return header_error('empty stanza argument')
				}
				for c in arg {
					if c < 0x21 || c > 0x7e {
						return header_error('invalid stanza argument character')
					}
				}
			}
			mut body_text := ''
			for {
				body_line, body_pos := read_header_line(data, pos)!
				pos = body_pos
				if body_line.len > 64 {
					return header_error('stanza body line is too long')
				}
				body_text += body_line
				if body_line.len < 64 {
					break
				}
			}
			body := b64_decode(body_text) or {
				return header_error('invalid stanza body: ${err.msg()}')
			}
			stanzas << Stanza{
				args: args
				body: body
			}
		} else if line.starts_with('--- ') {
			if line.len != 47 {
				return header_error('invalid MAC line')
			}
			mac := b64_decode(line[4..]) or {
				return header_error('invalid MAC encoding: ${err.msg()}')
			}
			if mac.len != 32 {
				return header_error('MAC must be 32 bytes')
			}
			if stanzas.len == 0 {
				return header_error('header has no recipient stanzas')
			}
			return ParsedHeader{
				stanzas:        stanzas
				mac:            mac
				mac_input:      data[..line_start + 3].clone()
				payload_offset: pos
			}
		} else {
			return header_error('unexpected header line')
		}
	}
	return header_error('unterminated header')
}

// build_header encodes stanzas and authenticates them with file_key.
fn build_header(stanzas []Stanza, file_key []u8) ![]u8 {
	mut text := version_line + '\n'
	for stanza in stanzas {
		text += '-> ' + stanza.args.join(' ') + '\n'
		encoded := b64_encode(stanza.body)
		mut offset := 0
		for offset + 64 <= encoded.len {
			text += encoded[offset..offset + 64] + '\n'
			offset += 64
		}
		text += encoded[offset..] + '\n'
	}
	text += '---'
	header_key := hkdf.key(sha256.new, file_key, []u8{}, mac_label, 32)!
	mac := hmac.new(header_key, text.bytes(), sha256.sum256, sha256.block_size)
	text += ' ' + b64_encode(mac) + '\n'
	return text.bytes()
}
