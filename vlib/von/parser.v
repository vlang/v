module von

import strconv
import strings

enum TokenKind {
	ident
	str
	boolean
	null
	integer
	uinteger
	number
	enum_lit
	colon
	comma
	lcbr
	rcbr
	labr
	rabr
	comment
	eof
}

struct Token {
mut:
	kind   TokenKind
	val    string
	ival   i64
	uval   u64
	fval   f64
	line   int
	column int
}

struct Scanner {
mut:
	text   string
	pos    int
	line   int = 1
	column int = 1
}

fn (mut s Scanner) advance() {
	if s.pos < s.text.len {
		if s.text[s.pos] == `\n` {
			s.line++
			s.column = 1
		} else {
			s.column++
		}
		s.pos++
	}
}

fn (s &Scanner) err(detail string) Error {
	return Error{
		line:   s.line
		column: s.column
		detail: detail
	}
}

fn (mut s Scanner) scan_all() ![]Token {
	mut tokens := []Token{}
	for s.pos < s.text.len {
		c := s.text[s.pos]
		if c.is_space() {
			s.advance()
			continue
		}
		start_line, start_col := s.line, s.column
		if c == `/` && s.pos + 1 < s.text.len && s.text[s.pos + 1] == `/` {
			s.advance()
			s.advance()
			start := s.pos
			for s.pos < s.text.len && s.text[s.pos] != `\n` {
				s.advance()
			}
			tokens << Token{.comment, s.text[start..s.pos], 0, 0, 0, start_line, start_col}
			continue
		}
		if c == `'` || c == `"` {
			if s.pos + 2 < s.text.len && s.text[s.pos + 1] == c && s.text[s.pos + 2] == c {
				val := s.scan_multiline_string()!
				tokens << Token{.str, val, 0, 0, 0, start_line, start_col}
			} else {
				val := s.scan_string()!
				tokens << Token{.str, val, 0, 0, 0, start_line, start_col}
			}
			continue
		}
		if c == u8(96) { // ASCII backtick
			val := s.scan_char_literal()!
			tokens << Token{.integer, '`${val.ascii_str()}`', i64(val), 0, 0, start_line, start_col}
			continue
		}
		if (c >= `0` && c <= `9`)
			|| (c == `-` && s.pos + 1 < s.text.len && s.text[s.pos + 1].is_digit()) {
			mut tok := s.scan_number()!
			tok.line = start_line
			tok.column = start_col
			tokens << tok
			continue
		}
		if c == `.` && s.pos + 1 < s.text.len
			&& (s.text[s.pos + 1].is_letter() || s.text[s.pos + 1] == `_`) {
			val := s.scan_ident()
			tokens << Token{.enum_lit, val, 0, 0, 0, start_line, start_col}
			continue
		}
		if c.is_letter() || c == `_` {
			val := s.scan_ident()
			mut kind := TokenKind(.ident)
			if val == 'true' || val == 'false' {
				kind = .boolean
			} else if val == 'null' {
				kind = .null
			}
			tokens << Token{kind, val, 0, 0, 0, start_line, start_col}
			continue
		}
		mut kind := TokenKind(.eof)
		if c == `:` {
			kind = .colon
		} else if c == `,` {
			kind = .comma
		} else if c == `{` {
			kind = .lcbr
		} else if c == `}` {
			kind = .rcbr
		} else if c == `[` {
			kind = .labr
		} else if c == `]` {
			kind = .rabr
		} else {
			return s.err('unexpected character "${c.ascii_str()}"')
		}
		s.advance()
		tokens << Token{kind, c.ascii_str(), 0, 0, 0, start_line, start_col}
	}
	tokens << Token{.eof, 'eof', 0, 0, 0, s.line, s.column}
	return tokens
}

fn (mut s Scanner) scan_string() !string {
	delim := s.text[s.pos]
	s.advance()
	mut out := strings.new_builder(32)
	mut run_start := s.pos
	for s.pos < s.text.len {
		c := s.text[s.pos]
		if c == delim {
			out.write_string(s.text[run_start..s.pos])
			s.advance()
			return out.str()
		}
		if c == `\\` {
			out.write_string(s.text[run_start..s.pos])
			s.advance()
			if s.pos >= s.text.len {
				return s.err('unterminated string escape')
			}
			esc := s.text[s.pos]
			match esc {
				`\\` { out.write_u8(`\\`) }
				`'` { out.write_u8(`'`) }
				`"` { out.write_u8(`"`) }
				`n` { out.write_u8(`\n`) }
				`r` { out.write_u8(`\r`) }
				`t` { out.write_u8(`\t`) }
				`u` {
					if s.pos + 4 >= s.text.len {
						return s.err('incomplete \\u escape sequence')
					}
					hex := s.text[s.pos + 1..s.pos + 5]
					for h in hex.bytes() {
						if !((h >= `0` && h <= `9`) || (h >= `a` && h <= `f`)
							|| (h >= `A` && h <= `F`)) {
							return s.err('invalid \\u escape sequence "\\u${hex}"')
						}
					}
					cp := strconv.parse_uint(hex, 16, 16) or {
						return s.err('invalid \\u escape sequence "\\u${hex}"')
					}
					if cp > 255 {
						return s.err('\\u escape must be <= 0x00ff, got "\\u${hex}"')
					}
					out.write_u8(u8(cp))
					s.pos += 4
				}
				else { return s.err('unknown escape sequence "\\${esc.ascii_str()}"') }
			}
			s.advance()
			run_start = s.pos
			continue
		}
		if c == `\n` {
			return s.err('unterminated string')
		}
		s.advance()
	}
	return s.err('unterminated string')
}

fn (mut s Scanner) scan_multiline_string() !string {
	delim := s.text[s.pos]
	s.advance()
	s.advance()
	s.advance()
	start := s.pos
	for s.pos + 2 < s.text.len {
		if s.text[s.pos] == delim && s.text[s.pos + 1] == delim && s.text[s.pos + 2] == delim {
			val := s.text[start..s.pos]
			s.advance()
			s.advance()
			s.advance()
			return val
		}
		s.advance()
	}
	return s.err('unterminated multiline string')
}

fn (mut s Scanner) scan_char_literal() !u8 {
	s.advance()
	if s.pos >= s.text.len {
		return s.err('unterminated char literal')
	}
	ch := s.text[s.pos]
	s.advance()
	if s.pos >= s.text.len || s.text[s.pos] != u8(96) {
		return s.err('unterminated char literal')
	}
	s.advance()
	return ch
}

fn (mut s Scanner) scan_ident() string {
	start := s.pos
	s.advance()
	for s.pos < s.text.len {
		c := s.text[s.pos]
		if c.is_letter() || c.is_digit() || c == `_` || c == `.` || c == `-` {
			s.advance()
		} else {
			break
		}
	}
	return s.text[start..s.pos]
}

fn (mut s Scanner) scan_number() !Token {
	start := s.pos
	mut negative := false
	if s.text[s.pos] == `-` {
		negative = true
		s.advance()
	}
	if s.text[s.pos] == `0` && s.pos + 1 < s.text.len
		&& s.text[s.pos + 1] in [`x`, `X`, `o`, `O`, `b`, `B`] {
		if negative {
			return s.err('radix literals cannot be negative')
		}
		s.advance()
		s.advance()
		digits_start := s.pos
		for s.pos < s.text.len && (s.text[s.pos].is_hex_digit() || s.text[s.pos] == `_`) {
			s.advance()
		}
		if s.pos == digits_start {
			return s.err('invalid radix literal')
		}
		val := s.text[start..s.pos]
		u := strconv.parse_uint(val.replace('_', ''), 0, 64) or {
			return s.err('invalid integer "${val}"')
		}
		return Token{.uinteger, val, 0, u, 0, 0, 0}
	}
	for s.pos < s.text.len && s.text[s.pos].is_digit() {
		s.advance()
	}
	mut is_float := false
	if s.pos + 1 < s.text.len && s.text[s.pos] == `.` && s.text[s.pos + 1].is_digit() {
		is_float = true
		s.advance()
		for s.pos < s.text.len && s.text[s.pos].is_digit() {
			s.advance()
		}
	}
	if s.pos < s.text.len && (s.text[s.pos] == `e` || s.text[s.pos] == `E`) {
		is_float = true
		s.advance()
		if s.pos < s.text.len && (s.text[s.pos] == `+` || s.text[s.pos] == `-`) {
			s.advance()
		}
		digits_start := s.pos
		for s.pos < s.text.len && s.text[s.pos].is_digit() {
			s.advance()
		}
		if s.pos == digits_start {
			return s.err('invalid float exponent')
		}
	}
	val := s.text[start..s.pos]
	if is_float {
		f := strconv.atof64(val) or { return s.err('invalid float "${val}"') }
		return Token{.number, val, 0, 0, f, 0, 0}
	}
	if n := strconv.atoi64(val.clone()) {
		return Token{.integer, val, n, 0, 0, 0, 0}
	}
	if u := strconv.parse_uint(val.clone(), 10, 64) {
		return Token{.uinteger, val, 0, u, 0, 0, 0}
	}
	return s.err('invalid integer "${val}"')
}

pub struct Pos {
pub:
	line   int
	column int
}

struct Parser {
mut:
	tokens    []Token
	pos       int
	last_line int
	doc       Document
}

fn (mut p Parser) peek() Token {
	return p.tokens[p.pos]
}

fn (mut p Parser) next() Token {
	tok := p.tokens[p.pos]
	if p.pos + 1 < p.tokens.len {
		p.pos++
	}
	if tok.kind != .comment {
		p.last_line = tok.line
	}
	return tok
}

fn err_at(tok Token, detail string) Error {
	return Error{
		line:   tok.line
		column: tok.column
		detail: detail
	}
}

// parse parses VON text into a Document.
pub fn parse(text string) !Document {
	return parse_document_at(text, '')
}

fn parse_document_at(text string, path string) !Document {
	mut scanner := Scanner{ text: text }
	tokens := scanner.scan_all() or {
		mut e := err as Error
		e.path = path.clone()
		return e
	}
	mut p := Parser{ tokens: tokens }
	return parse_document(mut p) or {
		mut e := err as Error
		e.path = path.clone()
		return e
	}
}

fn parse_document(mut p Parser) !Document {
	for p.peek().kind == .comment {
		p.doc.header_comments << p.next().val
	}
	root := p.peek()
	if root.kind != .ident || !is_plain_ident(root.val) {
		return err_at(root, 'expected root identifier')
	}
	p.next()
	open := p.next()
	if open.kind != .lcbr {
		return err_at(open, 'expected "{" after root "${root.val}"')
	}
	fields := p.parse_fields('', 1)!
	for p.peek().kind == .comment {
		p.next()
	}
	if p.peek().kind != .eof {
		return err_at(p.peek(), 'unexpected token "${p.peek().val}" after document')
	}
	p.doc.root = root.val
	p.doc.fields = fields
	return p.doc
}

fn (mut p Parser) parse_fields(prefix string, depth int) ![]Field {
	mut fields := []Field{}
	mut seen := map[string]bool{}
	mut leading := []string{}
	for {
		tok := p.peek()
		if tok.kind == .comment {
			p.next()
			if tok.line == p.last_line && fields.len > 0 {
				fields[fields.len - 1].trailing_comment = tok.val
			} else {
				leading << tok.val
			}
			continue
		}
		if tok.kind == .comma {
			p.next()
			continue
		}
		if tok.kind == .rcbr {
			p.next()
			return fields
		}
		if tok.kind == .eof {
			return err_at(tok, 'unterminated object')
		}
		if tok.kind !in [.ident, .str] {
			return err_at(tok, 'expected field name')
		}
		key_tok := p.next()
		colon := p.next()
		if colon.kind != .colon {
			return err_at(colon, 'expected ":" after field "${key_tok.val}"')
		}
		if key_tok.val == '' {
			return err_at(key_tok, 'empty field name')
		}
		if key_tok.val in seen {
			return err_at(key_tok, 'duplicate field "${key_tok.val}"')
		}
		seen[key_tok.val] = true
		field_path := if prefix == '' { key_tok.val } else { '${prefix}.${key_tok.val}' }
		val := p.parse_value(field_path, depth)!
		fields << Field{
			name:             key_tok.val
			value:            val
			line:             key_tok.line
			column:           key_tok.column
			leading_comments: leading.clone()
		}
		leading = []string{}
		after := p.peek()
		if after.kind == .comma || after.kind == .rcbr || after.kind == .comment {
			continue
		}
		if after.kind == .eof {
			return err_at(after, 'unterminated object')
		}
		if after.kind !in [.ident, .str] {
			return err_at(after, 'expected "," or "}" after field "${key_tok.val}"')
		}
	}
}

fn (mut p Parser) parse_value(path string, depth int) !Value {
	if depth > max_depth {
		return err_at(p.peek(), 'exceeded maximum nesting depth ${max_depth}')
	}
	tok := p.peek()
	p.doc.positions[path] = Pos{tok.line, tok.column}
	match tok.kind {
		.str {
			p.next()
			return Value(tok.val)
		}
		.ident, .enum_lit {
			p.next()
			return Value(tok.val)
		}
		.boolean {
			p.next()
			return Value(tok.val == 'true')
		}
		.null {
			p.next()
			return Value(null)
		}
		.integer {
			p.next()
			return Value(tok.ival)
		}
		.uinteger {
			p.next()
			return Value(tok.uval)
		}
		.number {
			p.next()
			return Value(tok.fval)
		}
		.labr {
			p.next()
			return p.parse_array(path, depth + 1)
		}
		.lcbr {
			p.next()
			return Value(p.parse_fields(path, depth + 1)!)
		}
		else {
			return err_at(tok, 'expected a value')
		}
	}
}

fn (mut p Parser) parse_array(path string, depth int) !Value {
	mut items := []Value{}
	for {
		tok := p.peek()
		if tok.kind == .comma {
			p.next()
			continue
		}
		if tok.kind == .rabr {
			p.next()
			return Value(items)
		}
		if tok.kind == .eof {
			return err_at(tok, 'unterminated array')
		}
		elem_path := '${path}[${items.len}]'
		items << p.parse_value(elem_path, depth)!
		after := p.peek()
		if after.kind == .comma || after.kind == .rabr {
			continue
		}
		if after.kind == .eof {
			return err_at(after, 'unterminated array')
		}
		return err_at(after, 'expected "," or "]" in array')
	}
}
