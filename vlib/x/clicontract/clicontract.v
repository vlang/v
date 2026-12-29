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
	mut out := strings.new_builder(s.len + 16)
	mut i := 0
	for i < s.len {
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
		value, colon, json_field := key_value_start(s, i)
		if value > i {
			// Let the inner assignment consume its entire value, including spaces.
			nested, _, _ := key_value_start(s, value)
			if nested > value {
				out.write_string(s[i..value])
				i = value
				continue
			}
			if json_field && starts_json_non_string(s, value) {
				out.write_string(s[i..value])
				out.write_string('"[REDACTED]"')
				i = json_value_end(s, value)
				continue
			}
			start, end := value_bounds(s, value, colon)
			out.write_string(s[i..start])
			out.write_string('[REDACTED]')
			i = end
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

fn key_value_start(s string, i int) (int, bool, bool) {
	if !at_word_start(s, i) {
		return 0, false, false
	}
	for key in ['api_key', 'api-key', 'apikey', 'token', 'secret', 'password'] {
		if !match_ascii_prefix_ignore_case(s, i, key) {
			continue
		}
		mut j := i + key.len
		quoted := i > 0 && s[i - 1] == `"` && j < s.len && s[j] == `"`
		if quoted {
			j++
		}
		for j < s.len && s[j] in [` `, `\t`] {
			j++
		}
		if j >= s.len || s[j] !in [`=`, `:`] {
			continue
		}
		colon := s[j] == `:`
		j++
		for j < s.len && (s[j] in [` `, `\t`] || (colon && s[j].is_space())) {
			j++
		}
		return j, colon, quoted && colon
	}
	return 0, false, false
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
	// Unquoted values may contain punctuation or percent-encoded bytes.
	for j < s.len && !s[j].is_space() {
		j++
	}
	return start, j
}

// Keep diagnostic forms such as Bearer tokens and single-quoted values on the text path.
fn starts_json_non_string(s string, i int) bool {
	if i >= s.len || s[i..].starts_with('[REDACTED]') {
		return false
	}
	return s[i].is_digit() || s[i] in [`-`, `[`, `{`] || s[i..].starts_with('null')
		|| s[i..].starts_with('true') || s[i..].starts_with('false')
}

// Stop at the end of one JSON value, ignoring delimiters inside nested strings.
fn json_value_end(s string, start int) int {
	mut depth := 0
	mut i := start
	for i < s.len {
		if depth == 0 && (s[i].is_space() || s[i] in [`,`, `}`, `]`]) {
			break
		}
		match s[i] {
			`"` {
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
