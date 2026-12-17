module mail

pub struct Address {
pub:
	name    string
	address string
}

// parse_address parses a single RFC 5322 address.
pub fn parse_address(s string) !Address {
	line := s.trim_space()
	if line == '' {
		return error('mail: no address found')
	}
	// Header delimiters must never appear in a single address: accepting
	// them lets `alice@example.com\r\nBcc: ...` parse and re-emit as two
	// headers via Address.string().
	if line.contains('\r') || line.contains('\n') || line.contains('\x00') {
		return error('mail: invalid address')
	}
	open_idx, close_idx := find_angle_pair(line)
	if open_idx >= 0 {
		if close_idx < 0 || close_idx < open_idx {
			return error('mail: no address found')
		}
		addr := line[open_idx + 1..close_idx].trim_space()
		if !is_valid_addr_spec(addr) {
			return error('mail: invalid address')
		}
		// The single-address API must consume the whole input: anything
		// after `>` besides whitespace/comments is a second mailbox or
		// garbage (e.g. `Alice <a@b>, Bob <c@d>`).
		trailing := line[close_idx + 1..]
		if !is_cfws_only(trailing) {
			return error('mail: invalid address')
		}
		raw_name := line[..open_idx].trim_space()
		name := parse_display_name(raw_name)!
		return Address{ name: name, address: addr }
	}
	// A stray closing bracket without an opener is malformed.
	if close_idx >= 0 {
		return error('mail: no address found')
	}
	// no angle brackets: bare addr-spec plus optional trailing CFWS.
	// Leading CFWS such as `(comment) a@b` is allowed before the addr-spec.
	lead := leading_cfws_len(line)
	if lead < 0 {
		return error('mail: invalid address')
	}
	core, trailing := split_bare_addr(line[lead..])
	if trailing != '' && !is_cfws_only(trailing) {
		return error('mail: invalid address')
	}
	if !is_valid_addr_spec(core) {
		return error('mail: invalid address')
	}
	return Address{ name: '', address: core }
}

// find_angle_pair locates the first '<' and its matching '>' outside
// quoted strings and RFC 5322 comments, reporting -1 for either when
// absent. Backslash escapes are honored so quoted pairs like `"A > B"`
// never delimit the mailbox, and comment brackets like `Alice (a < b)`
// never delimit it either.
fn find_angle_pair(s string) (int, int) {
	mut open_idx := -1
	mut close_idx := -1
	mut in_quote := false
	mut escaped := false
	mut depth := 0
	for i := 0; i < s.len; i++ {
		c := s[i]
		if escaped {
			escaped = false
			continue
		}
		if depth > 0 {
			if c == `\\` {
				escaped = true
				continue
			}
			if c == `(` {
				depth++
				continue
			}
			if c == `)` {
				depth--
				continue
			}
			continue
		}
		if c == `\\` && in_quote {
			escaped = true
			continue
		}
		if c == `"` {
			in_quote = !in_quote
			continue
		}
		if in_quote {
			continue
		}
		if c == `(` {
			depth++
			continue
		}
		if c == `)` {
			continue
		}
		if c == `<` && open_idx < 0 {
			open_idx = i
		} else if c == `>` && open_idx >= 0 && close_idx < 0 {
			close_idx = i
			break
		}
	}
	return open_idx, close_idx
}

// is_valid_addr_spec checks `addr` looks like a single addr-spec:
// exactly one `@` outside quoted strings/domain-literals, no header
// controls, spaces, or mailbox delimiters outside them.
fn is_valid_addr_spec(addr string) bool {
	if addr == '' {
		return false
	}
	for c in addr.bytes() {
		if c == `\r` || c == `\n` || c == `\x00` {
			return false
		}
	}
	mut in_quote := false
	mut in_literal := false
	mut escaped := false
	mut at_count := 0
	mut at_pos := -1
	for i := 0; i < addr.len; i++ {
		c := addr[i]
		if escaped {
			escaped = false
			continue
		}
		if in_quote {
			if c == `\\` {
				escaped = true
				continue
			}
			if c == `"` {
				in_quote = false
				continue
			}
			continue
		}
		if in_literal {
			if c == `\\` {
				escaped = true
				continue
			}
			if c == `]` {
				in_literal = false
				continue
			}
			continue
		}
		if c == `"` {
			in_quote = true
			continue
		}
		if c == `[` {
			in_literal = true
			continue
		}
		if c == `]` {
			return false
		}
		if c == `@` {
			at_count++
			at_pos = i
			continue
		}
		if c == `<` || c == `>` || c == `,` || c == `;` || c == `:` || c == ` `
			|| c == `\t` || c == `(` || c == `)` || c == `\\` {
			return false
		}
		if c < 32 || c == 127 {
			return false
		}
	}
	if in_quote || in_literal || escaped {
		return false
	}
	if at_count != 1 {
		return false
	}
	if at_pos <= 0 || at_pos >= addr.len - 1 {
		return false
	}
	return true
}

// is_cfws_only reports whether `s` holds only spaces, tabs, and RFC 5322
// comments (nested, with quoted-pair escapes). Anything else, including
// an unbalanced comment, is not trailing CFWS.
fn is_cfws_only(s string) bool {
	mut i := 0
	for i < s.len {
		c := s[i]
		if c == ` ` || c == `\t` {
			i++
			continue
		}
		if c == `(` {
			mut depth := 1
			i++
			mut esc := false
			for i < s.len && depth > 0 {
				cc := s[i]
				if esc {
					esc = false
					i++
					continue
				}
				if cc == `\\` {
					esc = true
					i++
					continue
				}
				if cc == `(` {
					depth++
				} else if cc == `)` {
					depth--
				}
				i++
			}
			if depth != 0 {
				return false
			}
			continue
		}
		return false
	}
	return true
}

// leading_cfws_len returns the length of the spaces, tabs, and RFC 5322
// comments at the start of `s`, or -1 when a leading comment is unbalanced.
fn leading_cfws_len(s string) int {
	mut i := 0
	for i < s.len {
		c := s[i]
		if c == ` ` || c == `\t` {
			i++
			continue
		}
		if c != `(` {
			break
		}
		mut depth := 1
		mut esc := false
		i++
		for i < s.len && depth > 0 {
			cc := s[i]
			if esc {
				esc = false
			} else if cc == `\\` {
				esc = true
			} else if cc == `(` {
				depth++
			} else if cc == `)` {
				depth--
			}
			i++
		}
		if depth != 0 {
			return -1
		}
	}
	return i
}

// split_bare_addr splits a bracket-less line into its addr-spec core and
// the rest. Spaces, tabs, or comments outside quoted strings and
// domain-literals start trailing CFWS; other mailbox delimiters are left
// in the core so is_valid_addr_spec rejects them.
fn split_bare_addr(line string) (string, string) {
	mut in_quote := false
	mut in_literal := false
	mut escaped := false
	for i := 0; i < line.len; i++ {
		c := line[i]
		if escaped {
			escaped = false
			continue
		}
		if in_quote {
			if c == `\\` {
				escaped = true
				continue
			}
			if c == `"` {
				in_quote = false
				continue
			}
			continue
		}
		if in_literal {
			if c == `\\` {
				escaped = true
				continue
			}
			if c == `]` {
				in_literal = false
				continue
			}
			continue
		}
		if c == `"` {
			in_quote = true
			continue
		}
		if c == `[` {
			in_literal = true
			continue
		}
		if c == `(` || c == ` ` || c == `\t` {
			return line[..i].trim_space(), line[i..]
		}
	}
	return line.trim_space(), ''
}

// parse_display_name strips RFC comments (CFWS) from a display-name,
// then unquotes one surrounding quoted-string. Controls are rejected.
fn parse_display_name(raw string) !string {
	if raw.contains('\r') || raw.contains('\n') || raw.contains('\x00') {
		return error('mail: invalid address')
	}
	stripped := strip_comments(raw).trim_space()
	if stripped == '' {
		return ''
	}
	return unquote_display_name(stripped)
}

// strip_comments removes `(...)` comments outside quoted strings,
// preserving quoted content verbatim.
fn strip_comments(s string) string {
	mut out := []u8{cap: s.len}
	mut in_quote := false
	mut escaped := false
	mut depth := 0
	for i := 0; i < s.len; i++ {
		c := s[i]
		if escaped {
			if depth == 0 {
				out << c
			}
			escaped = false
			continue
		}
		if depth > 0 {
			if c == `\\` {
				escaped = true
				continue
			}
			if c == `(` {
				depth++
				continue
			}
			if c == `)` {
				depth--
				continue
			}
			continue
		}
		if c == `\\` && in_quote {
			out << c
			escaped = true
			continue
		}
		if c == `"` {
			in_quote = !in_quote
			out << c
			continue
		}
		if in_quote {
			out << c
			continue
		}
		if c == `(` {
			depth++
			continue
		}
		if c == `)` {
			continue
		}
		out << c
	}
	return out.bytestr()
}

// unquote_display_name strips one pair of surrounding quotes and resolves
// RFC 5322 quoted-pair escapes (`\"` and `\\`).
fn unquote_display_name(s string) string {
	t := s.trim_space()
	if t.len >= 2 && t[0] == `"` && t[t.len - 1] == `"` {
		inner := t[1..t.len - 1]
		mut out := []u8{cap: inner.len}
		mut i := 0
		for i < inner.len {
			if inner[i] == `\\` && i + 1 < inner.len {
				out << inner[i + 1]
				i += 2
				continue
			}
			out << inner[i]
			i++
		}
		return out.bytestr()
	}
	return t
}

// string renders the address as an RFC 5322 mailbox. CR, LF and NUL are
// stripped from both fields first: they cannot appear in a header field,
// and re-emitting them would let a crafted name or address inject headers.
pub fn (a Address) string() string {
	name := strip_header_controls(a.name)
	address := strip_header_controls(a.address)
	if name == '' {
		return address
	}
	return '"${escape_display_name(name)}" <${address}>'
}

// strip_header_controls removes bytes that terminate or truncate a header field.
fn strip_header_controls(s string) string {
	if !s.contains('\r') && !s.contains('\n') && !s.contains('\x00') {
		return s
	}
	mut out := []u8{cap: s.len}
	for c in s.bytes() {
		if c == `\r` || c == `\n` || c == `\x00` {
			continue
		}
		out << c
	}
	return out.bytestr()
}

// escape_display_name escapes backslashes and quotes per RFC 5322 3.2.1,
// 3.2.4 and 3.4 so the rendered name round-trips through parse_address.
fn escape_display_name(s string) string {
	return s.replace('\\', '\\\\').replace('"', '\\"')
}
