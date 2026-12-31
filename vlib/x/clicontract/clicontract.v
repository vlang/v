// Copyright (c) 2026 The V Authors. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module clicontract

import json2
import strings

pub const version = 'v1'

pub const exit_usage = 2
pub const exit_parse = 3
pub const exit_runtime = 4
pub const exit_io = 5
pub const exit_internal = 6

// ErrorEnvelope is the redacted, machine-readable diagnostic payload for a CLI
// failure. Human-readable text stays on stderr; this envelope is for stdout.
pub struct ErrorEnvelope {
pub:
	contract_version string = version
	code             string
	message          string
	severity         string
	subsystem        string
	file             ?string
	line             ?int
	column           ?int
	details          ?[]string
}

// error_envelope builds a redacted diagnostic envelope for a failure class,
// message, severity and subsystem.
pub fn error_envelope(code string, message string, severity string, subsystem string) ErrorEnvelope {
	return ErrorEnvelope{
		contract_version: version
		code:             code
		message:          redact_secrets(message)
		severity:         severity
		subsystem:        subsystem
	}
}

// to_json renders the envelope as one deterministic JSON object. Optional
// members that are none are omitted. Each string is filtered by redact_secrets.
pub fn (e ErrorEnvelope) to_json() string {
	mut out := strings.new_builder(e.message.len + 128)
	out.write_string('{"contract_version":')
	out.write_string(json2.encode(redact_secrets(e.contract_version)))
	out.write_string(',"code":')
	out.write_string(json2.encode(redact_secrets(e.code)))
	out.write_string(',"message":')
	out.write_string(json2.encode(redact_secrets(e.message)))
	out.write_string(',"severity":')
	out.write_string(json2.encode(redact_secrets(e.severity)))
	out.write_string(',"subsystem":')
	out.write_string(json2.encode(redact_secrets(e.subsystem)))
	if file := e.file {
		out.write_string(',"file":')
		out.write_string(json2.encode(redact_secrets(file)))
	}
	if line := e.line {
		out.write_string(',"line":')
		out.write_string('${line}')
	}
	if column := e.column {
		out.write_string(',"column":')
		out.write_string('${column}')
	}
	if details := e.details {
		out.write_string(',"details":[')
		for i, detail in details {
			if i > 0 {
				out.write_string(',')
			}
			out.write_string(json2.encode(redact_secrets(detail)))
		}
		out.write_string(']')
	}
	out.write_string('}')
	return out.str()
}

// redact_secrets replaces Bearer and Basic credentials, URL userinfo,
// sk- and ghp_ keys, and named secret values with `[REDACTED]`.
pub fn redact_secrets(s string) string {
	return redact_text(s, true)
}

fn redact_text(s string, scan_json bool) string {
	mut out := strings.new_builder(s.len + 16)
	mut i := 0
	mut nested_key := -1
	for i < s.len {
		// Scan a JSON string as one diagnostic, with its escapes decoded.
		if scan_json && s[i] == `"` {
			end := json_string_value_end(s, i)
			if end > i {
				raw := s[i..end]
				if decoded := json2.decode[string](raw) {
					masked := redact_text(decoded, false)
					out.write_string(if masked == decoded { raw } else { json2.encode(masked) })
					i = end
					continue
				}
			}
		}
		if s[i] == `:` && s[i..].starts_with('://') {
			mut end := i + 3
			for end < s.len && !s[end].is_space() && s[end] !in [`/`, `?`, `#`, `@`] {
				end++
			}
			if end < s.len && s[end] == `@` {
				out.write_string('://[REDACTED]')
				i = end
				continue
			}
		}
		value, colon, quoted_key := key_value_start(s, i)
		if value > i {
			quoted := value < s.len && s[value] == `"`
			inner := if quoted { value + 1 } else { value }
			key, nested, inner_quoted := assignment_start(s, inner)
			if nested > inner && (!quoted || inner_quoted)
				&& !s[value..nested].contains_any('\r\n') {
				out.write_string(s[i..key])
				nested_key = key
				i = key
				continue
			}
			json_field := quoted_key && colon
			if starts_structured_value(s, value, json_field) {
				out.write_string(s[i..value])
				out.write_string(if json_field { '"[REDACTED]"' } else { '[REDACTED]' })
				i = text_value_end(s, structured_value_end(s, value), true)
				continue
			}
			nested_text := i == nested_key && !json_field
			start, end := value_bounds(s, value, colon && !nested_text)
			out.write_string(s[i..start])
			out.write_string('[REDACTED]')
			i = end
			// Colon assignments retain both quotes. Skip past the closing quote
			// before scanning a diagnostic suffix, leaving JSON delimiters intact.
			if start > value {
				out.write_u8(s[end])
				i++
			}
			if value < s.len && s[value] in [`"`, `'`] {
				i = text_value_end(s, i, json_field)
			}
			continue
		}
		scheme, n := auth_token(s, i)
		if n > 0 {
			out.write_string(scheme)
			out.write_string(' [REDACTED]')
			i += n
			continue
		}
		key_len := secret_token_len(s, i)
		if key_len > 0 {
			out.write_string('[REDACTED]')
			i += key_len
			continue
		}
		out.write_u8(s[i])
		i++
	}
	return out.str()
}

fn at_word_start(s string, i int) bool {
	if i == 0 {
		return true
	}
	c := s[i - 1]
	prev := s[i - 1..i]
	return !(c.is_alnum() || prev == '_' || prev == '-')
}

fn ascii_lower(c u8) u8 {
	if c >= `A` && c <= `Z` {
		return c + 32
	}
	return c
}

fn ascii_equal_ignore_case(a u8, b u8) bool {
	return ascii_lower(a) == ascii_lower(b)
}

fn match_ascii_prefix_ignore_case(s string, i int, prefix string) bool {
	if i + prefix.len > s.len {
		return false
	}
	for j, c in prefix {
		if !ascii_equal_ignore_case(s[i + j], c) {
			return false
		}
	}
	return true
}

fn is_token_byte(s string, i int) bool {
	return s[i].is_alnum() || s[i..i + 1] in ['_', '-', '.', '~', '+', '/', '=']
}

fn auth_token(s string, i int) (string, int) {
	if !at_word_start(s, i) {
		return '', 0
	}
	mut scheme := 'Bearer'
	if match_ascii_prefix_ignore_case(s, i, 'basic') {
		// Only redact Basic in a header, since it is also a common adjective.
		header := 'authorization:'
		mut end := i
		for end > 0 && s[end - 1] in [` `, `\t`] {
			end--
		}
		if end < header.len || !match_ascii_prefix_ignore_case(s, end - header.len, header) {
			return '', 0
		}
		scheme = 'Basic'
	} else if !match_ascii_prefix_ignore_case(s, i, 'bearer') {
		return '', 0
	}
	mut j := i + scheme.len
	if j >= s.len || (s[j..j + 1] != ' ' && s[j..j + 1] != '\t') {
		return '', 0
	}
	for j < s.len && (s[j..j + 1] == ' ' || s[j..j + 1] == '\t') {
		j++
	}
	start := j
	for j < s.len && is_token_byte(s, j) {
		j++
	}
	if j - start < 4 {
		return '', 0
	}
	return scheme, j - i
}

fn secret_token_len(s string, i int) int {
	if !at_word_start(s, i) {
		return 0
	}
	mut j := 0
	if s[i..].starts_with('sk-') {
		j = i + 3
		for j < s.len && is_token_byte(s, j) {
			j++
		}
		if j - i < 8 {
			return 0
		}
		return j - i
	}
	if s[i..].starts_with('ghp_') {
		j = i + 4
		for j < s.len && (s[j].is_alnum() || s[j..j + 1] == '_') {
			j++
		}
		if j - i < 8 {
			return 0
		}
		return j - i
	}
	return 0
}

// Only a quoted JSON key can span lines before its colon.
fn key_separator(s string, start int, quoted bool) int {
	mut j := start
	for j < s.len && s[j] in [` `, `\t`] {
		j++
	}
	if quoted && j < s.len && s[j] in [`\r`, `\n`] {
		for j < s.len && s[j] in [` `, `\t`, `\r`, `\n`] {
			j++
		}
		if j == s.len || s[j] != `:` {
			return s.len
		}
	}
	return j
}

// Look ahead from the full name, including prefixes such as -- or DB_.
// Resume scanning at the matching suffix so nested colon assignments keep their context.
fn assignment_start(s string, start int) (int, int, bool) {
	for i := start; i < s.len && (s[i].is_alnum() || s[i] in [`_`, `-`]); i++ {
		if i == start || s[i - 1] in [`_`, `-`] {
			value, _, quoted := key_value_start(s, i)
			if value > i {
				return i, value, quoted
			}
		}
	}
	return 0, 0, false
}

fn key_value_start(s string, i int) (int, bool, bool) {
	if !at_word_start(s, i) && s[i - 1] !in [`_`, `-`] {
		return 0, false, false
	}
	for key in ['api_key', 'api-key', 'apikey', 'token', 'secret', 'password'] {
		if !match_ascii_prefix_ignore_case(s, i, key) {
			continue
		}
		mut j := i + key.len
		quoted := j < s.len && s[j] == `"` && name_is_quoted(s, i)
		if quoted {
			j++
		}
		j = key_separator(s, j, quoted)
		if j >= s.len || s[j] !in [`=`, `:`] {
			continue
		}
		colon := s[j] == `:`
		j++
		for j < s.len && (s[j] in [` `, `\t`] || (colon && s[j].is_space())) {
			j++
		}
		return j, colon, quoted
	}
	return 0, false, false
}

// name_is_quoted reports whether a `"` precedes the name that contains position `i`.
fn name_is_quoted(s string, i int) bool {
	mut start := i
	for start > 0 && (s[start - 1].is_alnum() || s[start - 1] in [`_`, `-`]) {
		start--
	}
	return start > 0 && s[start - 1] == `"`
}

fn value_bounds(s string, start int, colon bool) (int, int) {
	mut j := start
	if j < s.len && s[j] in [`"`, `'`] {
		quote := s[j]
		j++
		for j < s.len {
			if s[j] == quote {
				if colon { return start + 1, j }
				return start, j + 1
			}
			if s[j] == `\\` && j + 1 < s.len {
				j++
			}
			j++
		}
		// An incomplete quoted value may still contain sensitive text.
		return start, s.len
	}
	// A named value can itself include an authentication scheme.
	for scheme in ['bearer', 'basic'] {
		end := j + scheme.len
		if end < s.len && s[end] in [` `, `\t`] && match_ascii_prefix_ignore_case(s, j, scheme) {
			j = end
			for j < s.len && s[j] in [` `, `\t`] {
				j++
			}
			break
		}
	}
	return start, text_value_end(s, j, false)
}

// Punctuation belongs to the value unless it separates assignments.
fn text_value_end(s string, start int, json_field bool) int {
	mut j := start
	for j < s.len && !s[j].is_space() {
		// A quoted key can belong to a JSON object or a diagnostic. Preserve
		// object delimiters even when the next field has an arbitrary name.
		if json_field && (s[j] in [`}`, `]`] || (s[j] == `,` && j + 1 < s.len
			&& (s[j + 1] == `"` || s[j + 1].is_space()))) {
			break
		}
		if s[j] in [`,`, `;`, `&`] {
			quoted := j + 1 < s.len && s[j + 1] == `"`
			key := if quoted { j + 2 } else { j + 1 }
			mut k := key
			for k < s.len && (s[k].is_alnum() || s[k] in [`_`, `-`]) {
				k++
			}
			if k == key || (quoted && (k == s.len || s[k] != `"`)) {
				j++
				continue
			}
			if quoted {
				k++
			}
			k = key_separator(s, k, quoted)
			if k < s.len && s[k] == `=` {
				k++
				// Treat an ambiguous fragment ending in = before whitespace as padding.
				if k < s.len && s[k] in [` `, `\t`] {
					_, value, _ := assignment_start(s, key)
					if quoted || value > key {
						break
					}
				} else if k < s.len && !s[k].is_space() && s[k] !in [`=`, `,`, `;`, `&`] {
					break
				}
			} else if k < s.len && s[k] == `:` {
				break
			}
		}
		j++
	}
	return j
}

// Only scan string values separately. Quoted keys need their following separator.
fn json_string_value_end(s string, start int) int {
	mut prev := start
	for prev > 0 && s[prev - 1].is_space() {
		prev--
	}
	if prev > 0 && s[prev - 1] !in [`:`, `[`, `,`] {
		return start
	}
	_, close := value_bounds(s, start, true)
	if close == s.len {
		return start
	}
	mut next := close + 1
	for next < s.len && s[next].is_space() {
		next++
	}
	if next < s.len && s[next] in [`:`, `=`] {
		return start
	}
	return close + 1
}

// Arrays and objects can span whitespace in both diagnostics and JSON.
// Only JSON fields need special handling for numbers, booleans and null.
fn starts_structured_value(s string, i int, json_field bool) bool {
	if i >= s.len {
		return false
	}
	if s[i] in [`[`, `{`] {
		return !json_field || !s[i..].starts_with('[REDACTED]')
	}
	return json_field && (s[i].is_digit() || s[i] == `-` || s[i..].starts_with('null')
		|| s[i..].starts_with('true') || s[i..].starts_with('false'))
}

// Stop at the end of one value, ignoring delimiters inside quoted strings.
fn structured_value_end(s string, start int) int {
	mut depth := 0
	mut i := start
	for i < s.len {
		if depth == 0 && (s[i].is_space() || s[i] in [`,`, `}`, `]`, `;`, `&`]) {
			break
		}
		match s[i] {
			`"`, `'` {
				_, end := value_bounds(s, i, false)
				i = end
				continue
			}
			`{`, `[` { depth++ }
			`}`, `]` {
				depth--
				if depth == 0 {
					return i + 1
				}
			}
			else {}
		}
		i++
	}
	return i
}
