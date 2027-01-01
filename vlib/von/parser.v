module von

import strconv
import strings

enum TokenKind {
	ident
	str
	boolean
	integer
	uinteger
	number
	colon
	comma
	lcbr
	rcbr
	labr
	rabr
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
		if c == `/` && s.pos + 1 < s.text.len && s.text[s.pos + 1] == `/` {
			for s.pos < s.text.len && s.text[s.pos] != `\n` {
				s.advance()
			}
			continue
		}
		start_line, start_col := s.line, s.column
		if c == `'` || c == `"` {
			val := s.scan_string()!
			tokens << Token{.str, val, 0, 0, 0, start_line, start_col}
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
		if c.is_letter() || c == `_` {
			val := s.scan_ident()
			mut kind := TokenKind(.ident)
			if val == 'true' || val == 'false' {
				kind = .boolean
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
	if s.text[s.pos] == `-` {
		s.advance()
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
	if n := strconv.atoi64(val) {
		return Token{.integer, val, n, 0, 0, 0, 0}
	}
	if u := strconv.parse_uint(val, 10, 64) {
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
	path      string
	tokens    []Token
	pos       int
	positions map[string]Pos
}

fn (mut p Parser) peek() Token {
	return p.tokens[p.pos]
}

fn (mut p Parser) next() Token {
	tok := p.tokens[p.pos]
	if p.pos + 1 < p.tokens.len {
		p.pos++
	}
	return tok
}

fn (p &Parser) err_at(tok Token, detail string) Error {
	return Error{
		path:   p.path
		line:   tok.line
		column: tok.column
		detail: detail
	}
}

// parse parses VON text into a Document.
pub fn parse(text string) !Document {
	doc, _ := parse_with_positions(text, '')!
	return doc
}

fn parse_with_positions(text string, path string) !(Document, map[string]Pos) {
	mut scanner := Scanner{ text: text }
	tokens := scanner.scan_all()!
	mut p := Parser{
		path:      path
		tokens:    tokens
		positions: map[string]Pos{}
	}
	doc := p.parse_document()!
	return doc, p.positions
}

fn (mut p Parser) parse_document() !Document {
	root := p.peek()
	if root.kind != .ident || !is_plain_ident(root.val) {
		return p.err_at(root, 'expected root identifier')
	}
	p.next()
	open := p.next()
	if open.kind != .lcbr {
		return p.err_at(open, 'expected "{" after root "${root.val}"')
	}
	fields := p.parse_fields('', 1)!
	if p.peek().kind != .eof {
		return p.err_at(p.peek(), 'unexpected token "${p.peek().val}" after document')
	}
	return Document{
		root:   root.val
		fields: fields
	}
}

fn (mut p Parser) parse_fields(prefix string, depth int) ![]Field {
	mut fields := []Field{}
	mut seen := map[string]bool{}
	for {
		tok := p.peek()
		if tok.kind == .comma {
			p.next()
			continue
		}
		if tok.kind == .rcbr {
			p.next()
			return fields
		}
		if tok.kind == .eof {
			return p.err_at(tok, 'unterminated object')
		}
		if tok.kind !in [.ident, .str] {
			return p.err_at(tok, 'expected field name')
		}
		key_tok := p.next()
		colon := p.next()
		if colon.kind != .colon {
			return p.err_at(colon, 'expected ":" after field "${key_tok.val}"')
		}
		if key_tok.val == '' {
			return p.err_at(key_tok, 'empty field name')
		}
		if key_tok.val in seen {
			return p.err_at(key_tok, 'duplicate field "${key_tok.val}"')
		}
		seen[key_tok.val] = true
		field_path := if prefix == '' { key_tok.val } else { '${prefix}.${key_tok.val}' }
		val := p.parse_value(field_path, depth)!
		fields << Field{
			name:   key_tok.val
			value:  val
			line:   key_tok.line
			column: key_tok.column
		}
		after := p.peek()
		if after.kind == .comma || after.kind == .rcbr {
			continue
		}
		if after.kind == .eof {
			return p.err_at(after, 'unterminated object')
		}
		if after.kind !in [.ident, .str] {
			return p.err_at(after, 'expected "," or "}" after field "${key_tok.val}"')
		}
	}
}

fn (mut p Parser) parse_value(path string, depth int) !Value {
	if depth > max_depth {
		return p.err_at(p.peek(), 'exceeded maximum nesting depth ${max_depth}')
	}
	tok := p.peek()
	p.positions[path] = Pos{tok.line, tok.column}
	match tok.kind {
		.str {
			p.next()
			return Value(tok.val)
		}
		.ident {
			p.next()
			return Value(tok.val)
		}
		.boolean {
			p.next()
			return Value(tok.val == 'true')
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
			fields := p.parse_fields(path, depth + 1)!
			mut obj := map[string]Value{}
			for f in fields {
				obj[f.name] = f.value
			}
			return Value(obj)
		}
		else {
			return p.err_at(tok, 'expected a value')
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
			return p.err_at(tok, 'unterminated array')
		}
		elem_path := '${path}[${items.len}]'
		items << p.parse_value(elem_path, depth)!
		after := p.peek()
		if after.kind == .comma || after.kind == .rabr {
			continue
		}
		if after.kind == .eof {
			return p.err_at(after, 'unterminated array')
		}
		return p.err_at(after, 'expected "," or "]" in array')
	}
}
