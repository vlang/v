module scanner

import v.token
import v.pref

// Mode lists mode values used by scanner.
@[flag]
pub enum Mode {
	normal
	scan_comments
	skip_interpolation
}

// Diagnostic describes a lexical error at a byte offset in the current source.
pub struct Diagnostic {
pub:
	offset         int
	end            int
	severity       string
	message        string
	details        []string
	detail_offset  int = -1
	detail_message string
}

// Scanner represents scanner data used by scanner.
pub struct Scanner {
	pref               &pref.Preferences
	mode               Mode
	skip_interpolation bool
	scan_lifetimes     bool
mut:
	file           &token.File = unsafe { nil }
	insert_semi    bool
	after_dot      bool
	lifetime_probe bool
	// -1 while reading a type header, 1 at member level, deeper in nested expressions.
	member_depth       int
	member_group_depth int // parentheses and brackets inside a type body
	member_boundary    int // opening brace or last top-level member semicolon
pub mut:
	src                 string
	offset              int
	pos                 int
	lit                 string
	in_str_incomplete   bool
	in_str_inter        bool
	in_str_inter_format bool
	str_inter_cbr_depth int
	str_quote           u8
	str_parent_quotes   []u8
	str_parent_depths   []int
	diagnostics         []Diagnostic
	// line_directives makes the scanner record valid `#line` directives in its file.
	// Only the scanner that reads a whole source file for the parser turns it on.
	line_directives bool
	// line_directive_offsets lists the offsets of the `#line` directives scanned, valid
	// or not, so the parser can report the ones that are not between statements.
	line_directive_offsets []int
}

// peek_byte supports peek byte handling for Scanner.
@[direct_array_access; inline]
fn (s &Scanner) peek_byte(n int) u8 {
	idx := s.offset + n
	if idx < 0 || idx >= s.src.len {
		return 0
	}
	return s.src[idx]
}

// new_scanner supports new scanner handling for scanner.
pub fn new_scanner(prefs &pref.Preferences, mode Mode) Scanner {
	unsafe {
		return Scanner{
			pref:               prefs
			mode:               mode
			skip_interpolation: mode.has(.skip_interpolation)
			scan_lifetimes:     !isnil(prefs) && (prefs.is_fmt || 'ownership' in prefs.user_defines)
		}
	}
}

// skip_block_to resumes scanning at `offset`, right after the `}` that closes
// a top-level block whose contents the caller does not need to lex (the
// FastC declaration passes record function bodies once and skip them in the
// later passes); the scanner state is what scanning that `}` leaves.
pub fn (mut s Scanner) skip_block_to(offset int) {
	s.offset = offset
	s.pos = offset - 1
	s.lit = ''
	s.insert_semi = true
	s.after_dot = false
	s.member_depth = 0
	s.member_group_depth = 0
	s.member_boundary = 0
}

// init resets the scanner for src, ignoring a leading UTF-8 byte order mark.
pub fn (mut s Scanner) init(file &token.File, src string) {
	// Keep the original buffer and byte positions for source spans and diagnostics.
	s.offset = if src.starts_with('\xef\xbb\xbf') { 3 } else { 0 }
	s.pos = s.offset
	s.lit = ''
	s.insert_semi = false
	s.after_dot = false
	s.lifetime_probe = false
	s.member_depth = 0
	s.member_group_depth = 0
	s.member_boundary = 0
	s.in_str_incomplete = false
	s.in_str_inter = false
	s.in_str_inter_format = false
	s.str_inter_cbr_depth = 0
	s.str_quote = 0
	s.str_parent_quotes = []u8{}
	s.str_parent_depths = []int{}
	s.diagnostics = []Diagnostic{}
	s.line_directives = false
	s.line_directive_offsets = []int{}
	s.file = unsafe { file }
	s.src = src
}

fn (mut s Scanner) error(message string, offset int) {
	s.diagnostics << Diagnostic{
		offset:  offset
		end:     offset + 1
		message: message
	}
}

fn (mut s Scanner) error_span(message string, start int, end int) {
	s.diagnostics << Diagnostic{
		offset:  start
		end:     end
		message: message
	}
}

fn (mut s Scanner) error_with_details(message string, offset int, details []string) {
	s.diagnostics << Diagnostic{
		offset:  offset
		end:     offset + 1
		message: message
		details: details
	}
}

fn (mut s Scanner) warning(message string, offset int) {
	s.diagnostics << Diagnostic{
		offset:   offset
		end:      offset + 1
		severity: 'warning:'
		message:  message
	}
}

fn (mut s Scanner) error_with_detail_position(message string, offset int, detail_message string, detail_offset int) {
	s.diagnostics << Diagnostic{
		offset:         offset
		end:            offset + 1
		message:        message
		detail_offset:  detail_offset
		detail_message: detail_message
	}
}

@[inline]
fn (s &Scanner) source_lit(start int, end int) string {
	if end <= start {
		return ''
	}
	unsafe {
		return tos(s.src.str + start, end - start)
	}
}

// scan_char_literal reads scan char literal input for scanner.
fn (mut s Scanner) scan_char_literal(quote u8) token.Token {
	start := s.pos
	s.offset++
	mut closed := false
	for s.offset < s.src.len {
		c2 := s.src[s.offset]
		if c2 == quote {
			closed = true
			break
		}
		if c2 == `\\` {
			if s.offset + 1 >= s.src.len {
				s.error('unterminated escape in character literal', s.offset)
				s.offset = s.src.len
				break
			}
			s.offset += 2
			continue
		}
		s.offset++
	}
	mut end := s.offset
	if s.offset < s.src.len && s.src[s.offset] == quote {
		end = s.offset
		s.offset++
	}
	if !closed {
		s.error('unterminated character literal', start)
	}
	s.lit = s.source_lit(s.pos + 1, end)
	if quote == `\`` && closed {
		s.validate_char_literal(start, s.pos + 1, end)
	}
	s.insert_semi = true
	return .char
}

fn (mut s Scanner) validate_char_literal(start int, content_start int, content_end int) {
	content := s.source_lit(content_start, content_end)
	details := ['use quotes for strings, backticks for characters']
	if content.len == 0 {
		s.error_with_details('invalid empty character literal ``', start, details)
		return
	}
	if content.contains('\n') {
		s.error_with_details(r'invalid character literal, use `\n` instead', start, details)
		return
	}
	mut parts := []string{}
	mut offset := content_start
	for offset < content_end {
		part_start := offset
		if s.src[offset] == `\\` {
			escape := s.src[offset + 1]
			if !is_known_string_escape(escape) {
				s.error('`${escape.ascii_str()}` unknown escape sequence', offset + 2)
				return
			}
			before_errors := s.diagnostics.len
			s.check_string_escape(offset)
			if s.diagnostics.len > before_errors {
				return
			}
			offset = s.char_literal_escape_end(offset, content_end)
			// A character can be spelled as its UTF-8 bytes (`\xe2\x98\x85`, `\342\230\205`),
			// the same as in a string, so those escapes together are still one character.
			if lead := s.char_literal_escape_byte(part_start, offset) {
				offset = s.char_literal_utf8_escapes_end(lead, offset, content_end)
			}
		} else {
			offset = int_min(content_end, offset + utf8_char_len(s.src[offset]))
		}
		parts << s.source_lit(part_start, offset)
	}
	if parts.len > 1 {
		formatted_parts := parts.map('`${it}`').join(', ')
		s.error_with_details('invalid character literal `${content}` => `${content}` ([${formatted_parts}]) (more than one character)', start, details)
	}
}

// char_literal_escape_end returns where the escape that starts at the backslash at
// `offset` ends. An octal escape is exactly three octal digits, which is how string
// literals decode it; without three, the backslash escapes only the next character.
fn (s &Scanner) char_literal_escape_end(offset int, content_end int) int {
	extra := match s.src[offset + 1] {
		`x` {
			2
		}
		`u` {
			4
		}
		`U` {
			8
		}
		else {
			if s.char_literal_octal_escape_at(offset, content_end) { 2 } else { 0 }
		}
	}
	return int_min(content_end, offset + 2 + extra)
}

fn (s &Scanner) char_literal_octal_escape_at(offset int, content_end int) bool {
	if offset + 3 >= content_end {
		return false
	}
	for i in 1 .. 4 {
		c := s.src[offset + i]
		if c < `0` || c > `7` {
			return false
		}
	}
	return true
}

// char_literal_escape_byte returns the byte that a `\xHH` or three-digit octal escape
// spanning `start` to `end` stands for.
fn (s &Scanner) char_literal_escape_byte(start int, end int) ?u8 {
	if end - start != 4 {
		return none
	}
	escape := s.src[start + 1]
	mut value := 0
	if escape == `x` {
		for i in start + 2 .. end {
			if !s.src[i].is_hex_digit() {
				return none
			}
			value = value * 16 + int(string_escape_hex_value(s.src[i]))
		}
	} else if escape >= `0` && escape <= `7` {
		for i in start + 1 .. end {
			if s.src[i] < `0` || s.src[i] > `7` {
				return none
			}
			value = value * 8 + int(s.src[i] - `0`)
		}
	} else {
		return none
	}
	if value > 0xff {
		return none
	}
	return u8(value)
}

// char_literal_utf8_escapes_end extends a byte escape holding the UTF-8 lead byte `lead`
// over the continuation byte escapes that complete its character, and returns where
// they end. The bytes have to be one well-formed UTF-8 sequence: if they are missing, are
// not continuation bytes, or spell an overlong form, a surrogate or a code point above
// U+10FFFF, the escape stays on its own.
fn (s &Scanner) char_literal_utf8_escapes_end(lead u8, offset int, content_end int) int {
	continuation_bytes := if lead >= 0xc2 && lead <= 0xdf {
		1
	} else if lead >= 0xe0 && lead <= 0xef {
		2
	} else if lead >= 0xf0 && lead <= 0xf4 {
		3
	} else {
		0
	}
	if continuation_bytes == 0 {
		return offset
	}
	mut code_point := u32(lead) & (u32(0x7f) >> (continuation_bytes + 1))
	mut end := offset
	for _ in 0 .. continuation_bytes {
		if end + 1 >= content_end || s.src[end] != `\\` {
			return offset
		}
		next_end := s.char_literal_escape_end(end, content_end)
		b := s.char_literal_escape_byte(end, next_end) or { return offset }
		if b < 0x80 || b > 0xbf {
			return offset
		}
		code_point = (code_point << 6) | u32(b & 0x3f)
		end = next_end
	}
	// The same range `check_string_escape` enforces for `\u`/`\U`, plus the smallest code
	// point each length may encode, which rules out overlong forms.
	shortest_form_minimum := [u32(0x80), 0x800, 0x10000][continuation_bytes - 1]
	if code_point < shortest_form_minimum || code_point > 0x10ffff
		|| (code_point >= 0xd800 && code_point <= 0xdfff) {
		return offset
	}
	return end
}

// record_line_directive notes the offset of the `#line` directive just scanned, and
// records it in the file when it is valid, so the lines after it report their logical
// location. A malformed directive is reported by the parser instead.
fn (mut s Scanner) record_line_directive() {
	if s.lit.len > 4 && s.lit[4] !in [` `, `\t`] {
		return
	}
	s.line_directive_offsets << s.pos
	if isnil(s.file) || s.lit.len < 5 {
		return
	}
	line, file := token.parse_line_directive(s.lit[5..]) or { return }
	unsafe { s.file.add_line_directive(s.pos, line, file) }
}

// current_file returns current file data for Scanner.
pub fn (s &Scanner) current_file() &token.File {
	return unsafe { s.file }
}

// scan supports scan handling for Scanner.
@[direct_array_access]
pub fn (mut s Scanner) scan() token.Token {
	if s.in_str_incomplete {
		s.in_str_incomplete = false
		s.pos = s.offset
		s.string_literal(false, s.str_quote)
		s.lit = s.source_lit(s.pos, s.offset)
		if !s.in_str_inter {
			s.restore_parent_string_interpolation()
		}
		return .string
	}
	follows_dot := s.after_dot
	s.after_dot = false
	start:
	s.whitespace()
	if s.offset >= s.src.len {
		s.offset = s.src.len
		s.lit = ''
		if s.insert_semi {
			s.insert_semi = false
			return .semicolon
		}
		return .eof
	}
	c := s.src[s.offset]
	s.pos = s.offset
	s.lit = ''
	preserve_insert_semi := s.insert_semi
	s.insert_semi = false
	if c == `\n` {
		// A continuation inside () or [] is not the start of another member.
		if s.member_depth == 1 && s.member_group_depth == 0 { s.member_boundary = s.pos }
		s.lit = ''
		return .semicolon
	} else if c == `/` {
		c2 := s.peek_byte(1)
		if c2 == `/` || c2 == `*` {
			if preserve_insert_semi {
				s.insert_semi = true
			}
			s.comment()
			if !s.mode.has(.scan_comments) {
				unsafe {
					goto start
				}
			}
			s.lit = s.source_lit(s.pos, s.offset)
			return .comment
		} else if c2 == `=` {
			s.offset += 2
			return .div_assign
		}
		s.offset++
		return .div
	} else if c >= `0` && c <= `9` {
		s.number()
		s.lit = s.source_lit(s.pos, s.offset)
		s.insert_semi = true
		return .number
	} else if (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || c == `_` || c == `@` {
		s.offset++
		if c == `@` && s.peek_byte(0) == `[` {
			if s.member_depth > 0 { s.member_group_depth++ }
			s.offset++
			return .attribute
		}
		// Scan the name in locals: a store to the offset field per byte cannot
		// be kept out of the loop, since the source bytes could alias it.
		src := s.src
		mut off := s.offset
		for off < src.len {
			if identifier_tail_bytes[src[off]] {
				off++
				continue
			}
			break
		}
		s.offset = off
		s.lit = s.source_lit(s.pos, s.offset)
		// Only a following quote can make a name a literal prefix.
		if s.offset < s.src.len && (s.src[s.offset] == `'` || s.src[s.offset] == `"`) {
			if s.lit == 'c' {
				quote := s.src[s.offset]
				s.pos = s.offset
				tok := s.scan_char_literal(quote)
				s.lit = 'c:${s.lit}'
				return tok
			}
			if s.lit == 'r' {
				quote := s.src[s.offset]
				s.offset++
				if !s.in_str_inter {
					s.str_quote = quote
				}
				s.string_literal(true, quote)
				s.lit = s.source_lit(s.pos, s.offset)
				s.insert_semi = true
				return .string
			}
			if s.lit == 'js' {
				quote := s.src[s.offset]
				s.offset++
				nested_interpolation := s.in_str_inter && !s.skip_interpolation
				if nested_interpolation {
					s.begin_nested_string_interpolation(quote)
				} else if !s.in_str_inter {
					s.str_quote = quote
				}
				s.string_literal(false, quote)
				s.lit = s.source_lit(s.pos, s.offset)
				if nested_interpolation && !s.in_str_inter {
					s.restore_parent_string_interpolation()
				}
				s.insert_semi = true
				return .string
			}
		}
		tok := token.Token.from_string_tinyv(s.lit)
		// FastC reads tokens without a parser, so it receives an escaped keyword
		// (`@type`, `@none`) as the plain identifier it names; `@FILE` and the other
		// compile-time values are not keywords and keep their `@`.
		if c == `@` && tok == .name && s.lit.len > 1 && !isnil(s.pref) && s.pref.backend == 'fastc'
			&& token.Token.from_string_tinyv(s.lit[1..]).is_keyword() {
			s.lit = s.lit[1..]
		}
		if s.scan_lifetimes && !s.lifetime_probe && s.member_depth == 0 && !follows_dot
			&& tok in [.key_struct, .key_union, .key_interface]
			&& s.lifetime_name_starts(s.lifetime_after(s.offset)) {
			s.member_depth = -1
		}
		// `module` and `type` end a line only as identifiers (`owner := module`).
		if tok in [.key_break, .key_continue, .key_nil, .key_none, .key_return, .key_false, .key_true,
			.name, .key_module, .key_type]
			|| (follows_dot && tok.is_keyword()) {
			s.insert_semi = true
		}
		return tok
	} else if c == `'` || c == `"` {
		if c == `'` && !s.lifetime_probe {
			if end := s.lifetime_name_end() {
				if !s.scan_lifetimes {
					s.error_span('explicit lifetimes require `-ownership`', s.pos, end)
				}
				s.offset = end
				s.lit = s.source_lit(s.pos, end)
				s.insert_semi = true
				return .lifetime
			}
		}
		s.offset++
		nested_interpolation := s.in_str_inter && !s.skip_interpolation
		if nested_interpolation {
			s.begin_nested_string_interpolation(c)
		} else if !s.in_str_inter {
			s.str_quote = c
		}
		s.string_literal(s.in_str_inter || (s.offset >= 2 && s.src[s.offset - 2] == `r`), c)
		s.lit = s.source_lit(s.pos, s.offset)
		if nested_interpolation && !s.in_str_inter {
			s.restore_parent_string_interpolation()
		}
		s.insert_semi = true
		return .string
	} else if c == `\`` {
		return s.scan_char_literal(c)
	}
	s.lit = ''
	s.offset++
	match c {
		`.` {
			c2 := s.peek_byte(0)
			if c2 >= `0` && c2 <= `9` {
				s.number()
				s.lit = s.source_lit(s.pos, s.offset)
				s.insert_semi = true
				return .number
			} else if c2 == `.` {
				s.offset++
				if s.peek_byte(0) == `.` {
					s.offset++
					return .ellipsis
				}
				return .dotdot
			}
			s.after_dot = true
			return .dot
		}
		`:` {
			if s.peek_byte(0) == `=` {
				s.offset++
				return .decl_assign
			}
			return .colon
		}
		`!` {
			c2 := s.peek_byte(0)
			if c2 == `=` {
				s.offset++
				return .ne
			} else if c2 == `i` {
				c3 := s.peek_byte(1)
				c4 := s.peek_byte(2)
				c4_is_space := c4 == ` ` || c4 == `\t`
				if c3 == `n` && c4_is_space {
					s.offset += 2
					return .not_in
				} else if c3 == `s` && c4_is_space {
					s.offset += 2
					return .not_is
				}
			}
			s.insert_semi = true
			return .not
		}
		`=` {
			if s.peek_byte(0) == `=` {
				s.offset++
				return .eq
			}
			return .assign
		}
		`+` {
			c2 := s.peek_byte(0)
			if c2 == `+` {
				s.offset++
				return .inc
			} else if c2 == `=` {
				s.offset++
				return .plus_assign
			}
			return .plus
		}
		`-` {
			c2 := s.peek_byte(0)
			if c2 == `-` {
				s.offset++
				return .dec
			} else if c2 == `=` {
				s.offset++
				return .minus_assign
			}
			return .minus
		}
		`%` {
			if s.peek_byte(0) == `=` {
				s.offset++
				return .mod_assign
			}
			return .mod
		}
		`*` {
			if s.peek_byte(0) == `*` {
				s.offset++
				if s.peek_byte(0) == `=` {
					s.offset++
					return .power_assign
				}
				return .power
			}
			if s.peek_byte(0) == `=` {
				s.offset++
				return .mul_assign
			}
			return .mul
		}
		`^` {
			if s.peek_byte(0) == `=` {
				s.offset++
				return .xor_assign
			}
			return .xor
		}
		`&` {
			c2 := s.peek_byte(0)
			if c2 == `&` {
				if s.peek_byte(1) == `=` {
					s.offset += 2
					return .and_assign
				}
				s.offset++
				return .and
			} else if c2 == `=` {
				s.offset++
				return .and_assign
			}
			return .amp
		}
		`|` {
			c2 := s.peek_byte(0)
			if c2 == `|` {
				if s.peek_byte(1) == `=` {
					s.offset += 2
					return .or_assign
				}
				s.offset++
				return .logical_or
			} else if c2 == `=` {
				s.offset++
				return .or_assign
			}
			return .pipe
		}
		`<` {
			c2 := s.peek_byte(0)
			if c2 == `<` {
				s.offset++
				if s.peek_byte(0) == `=` {
					s.offset++
					return .left_shift_assign
				}
				return .left_shift
			} else if c2 == `=` {
				s.offset++
				return .le
			} else if c2 == `-` {
				s.offset++
				return .arrow
			}
			return .lt
		}
		`>` {
			c2 := s.peek_byte(0)
			if c2 == `>` {
				s.offset++
				c3 := s.peek_byte(0)
				if c3 == `>` {
					s.offset++
					if s.peek_byte(0) == `=` {
						s.offset++
						return .right_shift_unsigned_assign
					}
					return .right_shift_unsigned
				} else if c3 == `=` {
					s.offset++
					return .right_shift_assign
				}
				return .right_shift
			} else if c2 == `=` {
				s.offset++
				return .ge
			}
			return .gt
		}
		`#` {
			if s.peek_byte(0) == `[` {
				if s.member_depth > 0 { s.member_group_depth++ }
				s.offset++
				// gated index `a#[..]`; the parser reads the marker from lit
				s.lit = '#'
				return .lsbr
			}
			// Let the format checker diagnose the flag without consuming the rest of the line.
			if s.in_str_inter_format {
				s.lit = '#'
				return .hash
			}
			start := s.offset
			for s.offset < s.src.len && s.src[s.offset] != `\n` {
				s.offset++
			}
			s.lit = s.source_lit(start, s.offset).trim_space()
			s.insert_semi = true
			if s.line_directives && s.lit.starts_with('line') {
				s.record_line_directive()
			}
			return .hash
		}
		`~` {
			return .bit_not
		}
		`,` {
			return .comma
		}
		`$` {
			if s.in_str_inter {
				return .str_dollar
			}
			return .dollar
		}
		`{` {
			if s.member_depth < 0 {
				s.member_depth = 1
				s.member_group_depth = 0
				s.member_boundary = s.pos
			} else if s.member_depth > 0 {
				s.member_depth++
			}
			if s.in_str_inter {
				s.str_inter_cbr_depth++
			}
			return .lcbr
		}
		`}` {
			if s.member_depth > 0 {
				s.member_depth--
				if s.member_depth == 0 { s.member_group_depth = 0 }
			}
			if s.in_str_inter {
				s.str_inter_cbr_depth--
				if s.str_inter_cbr_depth == 0 {
					s.in_str_incomplete = true
					s.in_str_inter = false
					s.in_str_inter_format = false
				}
			}
			s.insert_semi = true
			return .rcbr
		}
		`(` {
			if s.member_depth > 0 { s.member_group_depth++ }
			return .lpar
		}
		`)` {
			if s.member_group_depth > 0 { s.member_group_depth-- }
			s.insert_semi = true
			return .rpar
		}
		`[` {
			if s.member_depth > 0 { s.member_group_depth++ }
			s.lit = ''
			return .lsbr
		}
		`]` {
			if s.member_group_depth > 0 { s.member_group_depth-- }
			s.insert_semi = true
			return .rsbr
		}
		`;` {
			if s.member_depth == 1 && s.member_group_depth == 0 { s.member_boundary = s.pos }
			return .semicolon
		}
		`?` {
			s.insert_semi = true
			return .question
		}
		else {
			if c >= 0x80 {
				end := int_min(s.pos + utf8_char_len(c), s.src.len)
				character := s.source_lit(s.pos, end)
				s.offset = end
				s.error('invalid character `${character}`', s.pos)
				return .unknown
			}
			s.error('unknown character `${c.ascii_str()}`', s.pos)
			return .unknown
		}
	}
}

// lifetime_name_end recognizes annotations at reference and generic boundaries.
// Complete string expressions take precedence outside unambiguous type contexts.
fn (s &Scanner) lifetime_name_end() ?int {
	src := s.src
	start := s.offset
	mut end := start + 1
	if end >= src.len || !(src[end].is_letter() || src[end] == `_`) { return none }
	for end < src.len && identifier_tail_bytes[src[end]] { end++ }
	if end < src.len && src[end] == `'` { return none }
	left := s.lifetime_before(start)
	right := s.lifetime_after(end)
	if left < 0 || right >= src.len { return none }
	opening := if src[left] in [`[`, `,`] { s.lifetime_generic_opening(left) } else { -1 }
	generic := opening >= 0 && src[right] in [`,`, `]`]
	mut_parameter := s.lifetime_after_mut_parameter(left)
	reference := right > end && (src[right].is_letter() || src[right] in [`_`, `[`, `&`, `?`, `!`,
		`(`])
		&& (src[left] == `&` || mut_parameter)
	if !generic && !reference { return none }
	if (generic && s.lifetime_declaration(opening, false))
		|| (reference && (mut_parameter || s.lifetime_reference_type(left))) {
		return end
	}
	// Without ownership, only unambiguous declaration contexts should produce lifetime tokens.
	if !s.scan_lifetimes && !isnil(s.pref) { return none }
	if s.lifetime_closed_string(generic) { return none }
	return end
}

// lifetime_after skips the same whitespace and comments as the ordinary scanner.
fn (s &Scanner) lifetime_after(start int) int {
	mut i := start
	for i < s.src.len {
		if s.src[i].is_space() {
			i++
			continue
		}
		if i + 1 >= s.src.len || s.src[i] != `/` { break }
		if s.src[i + 1] == `/` {
			i += 2
			for i < s.src.len && s.src[i] != `\n` { i++ }
		} else if s.src[i + 1] == `*` {
			i += 2
			mut depth := 1
			for i < s.src.len && depth > 0 {
				if i + 1 < s.src.len && s.src[i..i + 2] == '/*'
					&& (i + 2 >= s.src.len || s.src[i + 2] != `/`) {
					depth++
					i += 2
				} else if i + 1 < s.src.len && s.src[i..i + 2] == '*/' {
					depth--
					i += 2
				} else {
					i++
				}
			}
		} else {
			break
		}
	}
	return i
}

// lifetime_before walks token boundaries inside a type or generic argument list.
fn (s &Scanner) lifetime_before(start int) int {
	mut i := start - 1
	mut crossed_line := false
	for i >= 0 {
		if s.src[i].is_space() {
			if s.src[i] == `\n` { crossed_line = true }
			i--
			continue
		}
		if i > 0 && s.src[i - 1..i + 1] == '*/' {
			i -= 2
			mut depth := 1
			for i >= 0 && depth > 0 {
				if i > 0 && s.src[i - 1..i + 1] == '*/' {
					depth++
					i -= 2
				} else if i > 0 && s.src[i - 1..i + 1] == '/*' {
					depth--
					i -= 2
				} else {
					i--
				}
			}
			continue
		}
		if crossed_line {
			mut line := i
			for line > 0 && s.src[line - 1] != `\n` { line-- }
			if comment := s.src[line..i + 1].index('//') {
				i = line + comment - 1
				crossed_line = false
				continue
			}
		}
		break
	}
	return i
}

fn (s &Scanner) lifetime_word_before(end int) (string, int) {
	mut i := end
	for i >= 0 && identifier_tail_bytes[s.src[i]] { i-- }
	return s.src[i + 1..end + 1], i + 1
}

// lifetime_literal_end reports whether a string or character literal ends at `i`, which a walk
// back over types must not enter: types hold no literals, and the brackets in one (`'][', 'x]'`)
// are text. The apostrophe of a lifetime comes before its name instead.
fn (s &Scanner) lifetime_literal_end(i int) bool {
	c := s.src[i]
	return c == `"` || c == `\`` || (c == `'` && !s.lifetime_name_starts(i + 1))
}

fn (s &Scanner) lifetime_name_starts(i int) bool {
	return i < s.src.len && (s.src[i].is_letter() || s.src[i] == `_`)
}

fn (s &Scanner) lifetime_generic_opening(left int) int {
	mut depth := 0
	mut i := left
	for i >= 0 {
		c := s.src[i]
		if s.lifetime_literal_end(i) {
			return -1
		}
		if c == `]` {
			depth++
		} else if c == `[` {
			if depth == 0 {
				prev := s.lifetime_before(i)
				if prev >= 0 && (identifier_tail_bytes[s.src[prev]] || s.src[prev] == `]`) {
					if s.src[prev] != `]` {
						owner, _ := s.lifetime_word_before(prev)
						if token.Token.from_string_tinyv(owner).is_keyword() {
							return -1
						}
					}
					return i
				}
				return -1
			}
			depth--
		} else if depth == 0 && c in [`{`, `}`, `;`] {
			return -1
		}
		i = s.lifetime_before(i)
	}
	return -1
}

// lifetime_member recognizes a field or method name after a member boundary,
// including inline access modifiers, attributes and grouped names. A comma or
// named argument in a call does not start a member declaration.
fn (s &Scanner) lifetime_member(name_start int) bool {
	// A leading infix operator can continue the previous line's initializer.
	if s.member_depth != 1 || name_start <= s.member_boundary { return false }
	if s.lifetime_before(name_start) <= s.member_boundary { return true }
	// Reuse the lexer for the prefix so comments and attribute literals cannot
	// masquerade as commas, modifiers or closing brackets.
	mut look := new_scanner(s.pref, .skip_interpolation)
	look.init(s.file, s.src)
	look.offset = s.member_boundary + 1
	look.lifetime_probe = true
	mut tok := look.scan()
	for look.pos < name_start {
		if tok == .attribute {
			mut depth := 1
			for depth > 0 {
				tok = look.scan()
				if tok == .eof || look.pos >= name_start { return false }
				if tok in [.attribute, .lsbr] {
					depth++
				} else if tok == .rsbr {
					depth--
				}
			}
			tok = look.scan()
			continue
		}
		if tok !in [.key_pub, .key_mut, .key_volatile, .key_global, .key_module] { break }
		// Keywords can also be field names, for example `mut, y int`.
		mut next := look
		if next.scan() == .comma { break }
		was_pub := tok == .key_pub
		tok = look.scan()
		if was_pub && tok == .name && look.lit == 'module_mut' {
			tok = look.scan()
		}
		if tok == .colon {
			tok = look.scan()
		}
	}
	// Only a comma-separated list of names can precede the candidate.
	for tok == .name || tok.is_keyword() {
		if look.pos == name_start { return look.diagnostics.len == 0 }
		if look.pos > name_start || look.scan() != .comma { return false }
		tok = look.scan()
	}
	return false
}

fn (s &Scanner) lifetime_declaration(opening int, parameters bool) bool {
	mut i := s.lifetime_before(opening)
	for i >= 0 {
		name, start := s.lifetime_word_before(i)
		if name.len == 0 { return false }
		i = s.lifetime_before(start)
		if i >= 0 && s.src[i] == `.` {
			i = s.lifetime_before(i)
			continue
		}
		word, _ := s.lifetime_word_before(i)
		if s.lifetime_member(start) { return true }
		// Outside a type body a bare name from the previous statement cannot declare a function.
		if parameters && i >= 0 && s.src[i] != `)` {
			return word == 'fn'
		}
		if word in ['fn', 'struct', 'interface', 'type', 'union']
			|| s.lifetime_reference_type(start) {
			return true
		}
		if i >= 0 && s.src[i] in [`[`, `,`] {
			outer := s.lifetime_generic_opening(i)
			return outer >= 0 && outer < opening && s.lifetime_declaration(outer, false)
		}
		return false
	}
	return false
}

fn (s &Scanner) lifetime_reference_type(left int) bool {
	mut prev := s.lifetime_before(left)
	// Pointer, option and array prefixes belong to the same type position.
	for prev >= 0 {
		if s.src[prev] in [`&`, `?`, `!`] {
			prev = s.lifetime_before(prev)
			continue
		}
		if s.src[prev] == `]` {
			mut depth := 1
			prev = s.lifetime_before(prev)
			// `[]` indexes nothing: it starts a type, also in an expression (`[]&'a T{}`).
			if prev >= 0 && s.src[prev] == `[` { return true }
			for prev >= 0 && depth > 0 {
				if s.src[prev] == `]` {
					depth++
				} else if s.src[prev] == `[` {
					depth--
				}
				prev = s.lifetime_before(prev)
			}
			// Include the map prefix when walking back from a value type.
			if prev >= 0 {
				prefix, start := s.lifetime_word_before(prev)
				if prefix == 'map' { prev = s.lifetime_before(start) }
			}
			continue
		}
		break
	}
	if prev < 0 { return false }
	if s.src[prev] == `=` {
		mut alias := s.lifetime_before(prev)
		if alias >= 0 && s.src[alias] == `]` {
			mut depth := 1
			alias = s.lifetime_before(alias)
			for alias >= 0 && depth > 0 {
				if s.src[alias] == `]` {
					depth++
				} else if s.src[alias] == `[` {
					depth--
				}
				alias = s.lifetime_before(alias)
			}
		}
		_, start := s.lifetime_word_before(alias)
		before := s.lifetime_before(start)
		word, _ := s.lifetime_word_before(before)
		return word == 'type'
	}
	if s.src[prev] == `)` {
		mut opening := s.lifetime_before(prev)
		mut depth := 1
		for opening >= 0 {
			if s.src[opening] == `)` {
				depth++
			} else if s.src[opening] == `(` {
				depth--
			}
			if depth == 0 { break }
			opening = s.lifetime_before(opening)
		}
		if opening < 0 { return false }
		return s.lifetime_parameter_list(opening)
	}
	name, start := s.lifetime_word_before(prev)
	if name.len > 0 && token.Token.from_string_tinyv(name) == .name {
		// In `p && 'a ...`, p may also be the left operand of logical AND.
		// Give declared fields and parameters priority over a possible string.
		if s.src[left] != `&` || left == 0 || s.src[left - 1] != `&` { return true }
		if s.member_group_depth == 0 && s.lifetime_member(start) { return true }
		// Parameter modifiers precede the name. Newlines can separate parameters too.
		mut param_start := start
		prev = s.lifetime_before(param_start)
		for prev >= 0 {
			modifier, modifier_start := s.lifetime_word_before(prev)
			if modifier !in ['mut', 'shared', 'atomic'] { break }
			param_start = modifier_start
			prev = s.lifetime_before(param_start)
		}
		if prev < 0 || (s.src[prev] !in [`(`, `,`] && !s.src[prev + 1..param_start].contains('\n')) {
			return false
		}
	} else if prev < 0 || s.src[prev] !in [`(`, `,`] {
		return false
	}
	// C declarations and function types may have unnamed parameters.
	mut depth := 0
	for prev >= 0 {
		c := s.src[prev]
		if c == `)` {
			depth++
		} else if c == `(` {
			if depth == 0 {
				return s.lifetime_parameter_list(prev)
			}
			depth--
		} else if depth == 0 && c in [`{`, `}`, `;`] {
			return false
		}
		prev = s.lifetime_before(prev)
	}
	return false
}

fn (s &Scanner) lifetime_parameter_list(opening int) bool {
	mut owner := s.lifetime_before(opening)
	if owner >= 0 && s.src[owner] == `]` {
		mut depth := 1
		owner = s.lifetime_before(owner)
		for owner >= 0 {
			if s.src[owner] == `]` {
				depth++
			} else if s.src[owner] == `[` {
				depth--
			}
			if depth == 0 { break }
			owner = s.lifetime_before(owner)
		}
		return owner >= 0 && s.lifetime_declaration(owner, true)
	}
	word, _ := s.lifetime_word_before(owner)
	return word == 'fn' || s.lifetime_declaration(opening, true)
}

fn (s &Scanner) lifetime_after_mut_parameter(left int) bool {
	name, start := s.lifetime_word_before(left)
	if name == 'mut' { return true }
	if name.len == 0 { return false }
	prev := s.lifetime_before(start)
	if prev < 0 { return false }
	word, _ := s.lifetime_word_before(prev)
	return word == 'mut'
}

// lifetime_closed_string uses the ordinary lexer to recognize an entire string,
// including escapes and interpolation, then checks its expression continuation.
// It never decides that a quote closes a string merely because it is on this line.
fn (s &Scanner) lifetime_closed_string(generic bool) bool {
	mut look := new_scanner(s.pref, .skip_interpolation)
	look.init(s.file, s.src)
	look.offset = s.offset
	look.lifetime_probe = true
	if look.scan() != .string || look.diagnostics.len > 0 { return false }
	// A name right after the apostrophe: it starts another lifetime, or a string.
	if s.lifetime_name_starts(look.offset) { return false }
	text := s.src[s.offset + 1..look.offset - 1]
	if generic && !text.contains('//') && !text.contains('/*') {
		// As a list of lifetimes and types, the text up to the apostrophe either ends before
		// the closing bracket, and the apostrophe is the one of another lifetime
		// (`['a, 'b]`), or continues after it, and the apostrophe starts a literal, which
		// cannot come right after the bracket. `m['a, b']` and `m['a]']` are neither.
		list := text.all_before(']')
		if list.len == text.len || text[list.len + 1..].trim_space() == '' {
			return true
		}
	}
	// A closed string before any generic closing bracket cannot be the prefix
	// of a completed lifetime suffix. Its operator need not inspect the RHS.
	short_string := !text.contains(']')
	mut first := true
	mut endings := []token.Token{}
	if generic { endings << .rsbr }
	mut complete := true
	mut selector := false
	for {
		tok := look.scan()
		if look.diagnostics.len > 0 { return false }
		if first && short_string && (tok.is_infix() || tok.is_postfix() || tok.is_assignment()) {
			return true
		}
		first = false
		if tok == .eof { return endings.len == 0 && complete }
		if tok == .semicolon {
			if endings.len == 0 { return complete }
			continue
		}
		if selector {
			if tok != .name && !tok.is_keyword() { return false }
			selector = false
			complete = true
			continue
		}
		if tok.is_postfix() { continue }
		if tok.is_infix() || tok.is_assignment() {
			complete = false
			continue
		}
		match tok {
			.name, .number, .string, .char, .key_true, .key_false, .key_none {
				if complete {
					// V allows the next statement to begin on this same line.
					return endings.len == 0 && tok == .name
				}
				complete = true
			}
			.lpar, .lsbr, .lcbr {
				// The block of a statement whose condition or range the string ends:
				// `if m['a] b'] {`.
				if tok == .lcbr && endings.len == 0 && complete { return true }
				endings << match tok {
					.lpar { token.Token.rpar }
					.lsbr { .rsbr }
					else { .rcbr }
				}
				complete = false
			}
			.rpar, .rsbr, .rcbr {
				if endings.len > 0 {
					if endings.last() != tok { return false }
					endings.delete_last()
				} else if tok == .rcbr {
					return complete
				}
				complete = true
			}
			.dot {
				if !complete { return false }
				selector = true
			}
			.not, .question {}
			.comma, .colon, .dotdot, .key_as { complete = false }
			.key_if, .key_else, .key_match, .key_or, .key_unsafe, .key_mut, .key_shared,
			.key_return, .key_assert {
				complete = false
			}
			else { return false }
		}
	}
	return false
}

@[direct_array_access]
fn (mut s Scanner) whitespace() {
	src := s.src
	mut off := s.offset
	for off < src.len {
		c := src[off]
		if c == ` ` || c == `\t` || c == `\r` {
			off++
			continue
		} else if c == `\n` {
			if s.insert_semi {
				break
			}
			off++
			continue
		}
		break
	}
	s.offset = off
}

@[direct_array_access]
fn (mut s Scanner) line() {
	src := s.src
	mut off := s.offset
	for off < src.len {
		if src[off] == `\n` {
			break
		}
		off++
	}
	s.offset = off
}

@[direct_array_access]
fn (mut s Scanner) comment() {
	s.offset++
	if s.offset >= s.src.len {
		return
	}
	c := s.src[s.offset]
	if c == `/` {
		s.line()
	} else if c == `*` {
		s.offset++
		mut ml_comment_depth := 1
		for s.offset < s.src.len {
			c2 := s.src[s.offset]
			c3 := s.peek_byte(1)
			if c2 == `\n` {
				s.offset++
			} else if c2 == `/` && c3 == `*` && s.peek_byte(2) != `/` {
				// A `/*` only opens a nested comment when it is not immediately
				// followed by `/`. This keeps the `//*/` / `/*/` idioms (used to
				// close a block comment) from being misread as a nested opener.
				s.offset += 2
				ml_comment_depth++
			} else if c2 == `*` && c3 == `/` {
				s.offset += 2
				ml_comment_depth--
				if ml_comment_depth == 0 {
					break
				}
			} else {
				s.offset++
			}
		}
		if ml_comment_depth > 0 {
			s.error('unterminated multiline comment', s.pos + 1)
		}
	}
}

@[direct_array_access]
fn (mut s Scanner) string_literal(scan_as_raw bool, c_quote u8) {
	if scan_as_raw {
		mut closed := false
		for s.offset < s.src.len {
			c := s.src[s.offset]
			if c == c_quote {
				closed = true
				break
			}
			if c == `\n` {
				s.offset++
				continue
			}
			s.offset++
		}
		if s.offset < s.src.len {
			s.offset++
		}
		if !closed {
			s.error('unterminated raw string literal', s.pos)
		}
		return
	}
	for s.offset < s.src.len {
		if !s.skip_interpolation || !s.in_str_inter {
			// Only escapes, interpolations and the closing quote end a run of
			// literal bytes here; skip such a run in locals.
			src := s.src
			mut off := s.offset
			for off < src.len {
				b := src[off]
				if b == `\\` || b == `$` || b == c_quote {
					break
				}
				off++
			}
			s.offset = off
			if off >= src.len {
				break
			}
		}
		c := s.src[s.offset]
		if c == `\\` {
			if s.offset + 1 >= s.src.len {
				s.error('unterminated escape in string literal', s.offset)
				s.offset = s.src.len
				return
			}
			s.check_string_escape(s.offset)
			s.offset += 2
			continue
		} else if c == `\n` {
			s.offset++
			continue
		} else if c == `$` && s.peek_byte(1) == `{` {
			s.in_str_inter = true
			if s.skip_interpolation {
				s.str_inter_cbr_depth++
				s.offset += 2
				continue
			} else {
				return
			}
		} else if s.skip_interpolation && s.in_str_inter {
			if c == `{` {
				s.str_inter_cbr_depth++
			} else if c == `}` {
				s.str_inter_cbr_depth--
				if s.str_inter_cbr_depth == 0 {
					s.in_str_inter = false
				}
			}
		} else if c == c_quote && !s.in_str_inter {
			s.offset++
			return
		}
		s.offset++
	}
	if s.src[s.pos..].count('\n') > 1 {
		s.error_with_detail_position('unfinished string literal', s.src.len, 'literal started here',
			s.pos)
	} else {
		s.error('unfinished string literal', s.src.len)
	}
}

fn (mut s Scanner) begin_nested_string_interpolation(quote u8) {
	s.str_parent_quotes << s.str_quote
	s.str_parent_depths << s.str_inter_cbr_depth
	s.in_str_inter = false
	s.str_inter_cbr_depth = 0
	s.str_quote = quote
}

fn (mut s Scanner) restore_parent_string_interpolation() {
	if s.str_parent_quotes.len == 0 {
		return
	}
	last := s.str_parent_quotes.len - 1
	s.str_quote = s.str_parent_quotes[last]
	s.str_inter_cbr_depth = s.str_parent_depths[last]
	s.str_parent_quotes.delete_last()
	s.str_parent_depths.delete_last()
	s.in_str_inter = true
}

fn (mut s Scanner) check_string_escape(backslash_offset int) {
	escape_offset := backslash_offset + 1
	escape := s.src[escape_offset]
	if !is_known_string_escape(escape) {
		s.error('`${escape.ascii_str()}` unknown escape sequence', escape_offset)
		return
	}
	digits, message := match escape {
		`4`...`7` {
			if s.char_literal_octal_escape_at(backslash_offset, s.src.len) {
				s.error_span(r'octal escape exceeds the maximum byte value `\377`', backslash_offset, backslash_offset + 4)
			}
			return
		}
		`x` { 2, r'`\x` used without two following hex digits' }
		`u` { 4, r'`\u` incomplete 16 bit unicode character value' }
		`U` { 8, r'`\U` incomplete 32 bit unicode character value' }
		else { return }
	}
	mut value := u32(0)
	for i in 0 .. digits {
		index := escape_offset + 1 + i
		if index >= s.src.len || !s.src[index].is_hex_digit() {
			s.error(message, escape_offset)
			return
		}
		value = (value << 4) | string_escape_hex_value(s.src[index])
	}
	if escape != `x` && (value > 0x10ffff || (value >= 0xd800 && value <= 0xdfff)) {
		end := escape_offset + 1 + digits
		literal := s.source_lit(backslash_offset, end)
		s.error('invalid unicode point `${literal}`', end)
	}
}

fn is_known_string_escape(c u8) bool {
	return (c >= `0` && c <= `9`) || c == `\n`
		|| c in [`x`, `u`, `e`, `n`, `r`, `t`, `v`, `a`, `f`, `b`, `\\`, `\``, `$`, `@`, `?`, `{`,
			`}`, `'`, `"`, `U`]
}

fn string_escape_hex_value(c u8) u32 {
	if c >= `0` && c <= `9` {
		return u32(c - `0`)
	}
	if c >= `a` && c <= `f` {
		return u32(c - `a`) + 10
	}
	return u32(c - `A`) + 10
}

@[direct_array_access]
fn (mut s Scanner) number() {
	if s.offset + 1 < s.src.len && s.src[s.offset] == `0` {
		c := s.peek_byte(1)
		if c == `b` || c == `B` {
			s.offset += 2
			diagnostics_before := s.diagnostics.len
			digits := s.consume_digits(2)
			if s.diagnostics.len > diagnostics_before {
				s.consume_invalid_numeric_suffix()
				return
			}
			if s.offset < s.src.len && s.src[s.offset].is_alnum() {
				s.error('this binary number has unsuitable digit `${s.src[s.offset].ascii_str()}`',
					s.offset)
				s.consume_invalid_numeric_suffix()
			} else if digits == 0 {
				s.error('number part of this binary is not provided', s.pos + 1)
			}
			return
		} else if c == `x` || c == `X` {
			s.offset += 2
			diagnostics_before := s.diagnostics.len
			digits := s.consume_digits(16)
			if s.diagnostics.len > diagnostics_before {
				s.consume_invalid_numeric_suffix()
				return
			}
			if s.offset < s.src.len && s.src[s.offset].is_alnum() {
				s.error('this hexadecimal number has unsuitable digit `${s.src[s.offset].ascii_str()}`',
					s.offset)
				s.consume_invalid_numeric_suffix()
			} else if digits == 0 {
				s.error('number part of this hexadecimal is not provided', s.pos + 1)
			}
			return
		} else if c == `o` || c == `O` {
			s.offset += 2
			diagnostics_before := s.diagnostics.len
			digits := s.consume_digits(8)
			if s.diagnostics.len > diagnostics_before {
				s.consume_invalid_numeric_suffix()
				return
			}
			if s.offset < s.src.len && s.src[s.offset].is_alnum() {
				s.error('this octal number has unsuitable digit `${s.src[s.offset].ascii_str()}`',
					s.offset)
				s.consume_invalid_numeric_suffix()
			} else if digits == 0 {
				s.error('number part of this octal is not provided', s.pos + 1)
			}
			return
		}
	}
	// For a leading-dot float such as .5, scan() already consumed the dot.
	mut has_fraction := s.pos < s.offset
	s.consume_digits(10)
	if !has_fraction && s.offset < s.src.len && s.src[s.offset] == `.` && s.peek_byte(1) != `.` {
		next := s.peek_byte(1)
		if (next >= `0` && next <= `9`) || next == `e` || next == `E` {
			has_fraction = true
			s.offset++
			if next >= `0` && next <= `9` {
				s.consume_digits(10)
			}
		} else if next == 0 || next.is_space() || next in [`,`, `;`, `)`, `]`, `}`] {
			has_fraction = true
			s.offset++
			s.warning('float literals should have a digit after the decimal point, e.g. `1.0`',
				s.offset)
		}
	}
	mut has_exponent := false
	mut exponent_has_no_digits := false
	mut exponent_pos := 0
	if s.offset < s.src.len && (s.src[s.offset] == `e` || s.src[s.offset] == `E`) {
		has_exponent = true
		exponent_pos = s.offset
		s.offset++
		if s.offset < s.src.len && (s.src[s.offset] == `+` || s.src[s.offset] == `-`) {
			s.offset++
		}
		if s.consume_digits(10) == 0 {
			if s.in_str_inter_format {
				s.offset = exponent_pos
				return
			}
			exponent_has_no_digits = true
		}
	}
	if s.offset < s.src.len && s.src[s.offset] == `.` && s.peek_byte(1).is_digit() {
		message := if has_exponent {
			'exponential part should be integer'
		} else if has_fraction {
			'too many decimal points in number'
		} else {
			''
		}
		if message.len > 0 {
			s.error(message, s.offset)
			s.offset++
			s.consume_digits(10)
		}
	}
	if !s.in_str_inter_format && !s.is_interpolation_format_number() && s.offset < s.src.len
		&& s.src[s.offset].is_letter() {
		invalid_digit_offset := s.offset
		invalid_digit := s.src[s.offset]
		s.consume_invalid_numeric_suffix()
		invalid_ident := s.number_prefixed_identifier_name(s.pos, s.offset)
		if exponent_has_no_digits {
			s.error('this number has unsuitable digit `${invalid_digit.ascii_str()}`',
				invalid_digit_offset)
		} else if invalid_ident.len > 0 {
			message := 'identifier name `${invalid_ident}` cannot start with a number'
			s.error_span(message, s.pos, s.offset)
		} else {
			s.error('this number has unsuitable digit `${invalid_digit.ascii_str()}`',
				invalid_digit_offset)
		}
	} else if exponent_has_no_digits {
		s.error('exponent has no digits', exponent_pos)
	}
}

fn (s &Scanner) number_prefixed_identifier_name(start int, end int) string {
	if end <= start || !s.src[start].is_digit() {
		return ''
	}
	mut ident_start := start
	for ident_start < end && (s.src[ident_start].is_digit() || s.src[ident_start] == `_`) {
		ident_start++
	}
	if ident_start >= end || !s.src[ident_start].is_letter() {
		return ''
	}
	for i in ident_start .. end {
		if !s.src[i].is_alnum() && s.src[i] != `_` {
			return ''
		}
	}
	if s.next_non_space_char(end) !in [`:`, `=`, `,`, `)`, `]`, `}`, `.`, `;`, 0] {
		return ''
	}
	return s.source_lit(start, end)
}

fn (s &Scanner) next_non_space_char(start int) u8 {
	for i in start .. s.src.len {
		if s.src[i] !in [` `, `\t`, `\r`, `\n`] {
			return s.src[i]
		}
	}
	return 0
}

fn (s &Scanner) is_interpolation_format_number() bool {
	if !s.in_str_inter || s.pos <= 0 {
		return false
	}
	mut index := s.pos - 1
	for index >= 0 && s.src[index] in [` `, `\t`] {
		index--
	}
	if index >= 0 && s.src[index] in [`+`, `-`] {
		index--
		for index >= 0 && s.src[index] in [` `, `\t`] {
			index--
		}
	}
	return index >= 0 && s.src[index] == `:`
}

fn (mut s Scanner) consume_invalid_numeric_suffix() {
	for s.offset < s.src.len && (s.src[s.offset].is_alnum() || s.src[s.offset] == `_`) {
		s.offset++
	}
}

@[direct_array_access]
fn (mut s Scanner) consume_digits(base int) int {
	mut digits := 0
	mut previous_underscore := false
	mut invalid_separator := false
	for s.offset < s.src.len {
		c := s.src[s.offset]
		// Decimal digits are by far the most common case, so test them inline
		// instead of paying a digit_value call per byte.
		mut is_digit := false
		if c >= `0` && c <= `9` {
			is_digit = int(c - `0`) < base
		} else if base == 16 {
			is_digit = (c >= `a` && c <= `f`) || (c >= `A` && c <= `F`)
		}
		if is_digit {
			digits++
			previous_underscore = false
			s.offset++
			continue
		}
		if c == `_` {
			if digits == 0 || previous_underscore {
				s.error('separator `_` is only valid between digits in a numeric literal',
					s.offset)
				invalid_separator = true
			}
			previous_underscore = true
			s.offset++
			continue
		}
		break
	}
	if previous_underscore && !invalid_separator {
		s.error('numeric literal cannot end with a separator', s.offset - 1)
	}
	return digits
}

@[inline]
fn digit_value(c u8) int {
	if c >= `0` && c <= `9` {
		return int(c - `0`)
	}
	if c >= `a` && c <= `f` {
		return int(c - `a`) + 10
	}
	if c >= `A` && c <= `F` {
		return int(c - `A`) + 10
	}
	return 256
}

// compile_value is the value given with `-d name=value`, if any.
pub fn (s &Scanner) compile_value(name string) ?string {
	return s.pref.compile_values[name] or { return none }
}
