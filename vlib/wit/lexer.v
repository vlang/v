module wit

// TokKind is the kind of a token.
pub enum TokKind {
	eof
	ident
	integer
	version
	punct
}

// Token is a lexical element of a WIT document.
pub struct Token {
pub:
	kind    TokKind
	val     string // identifiers are stored without their `%` prefix
	escaped bool   // the identifier was written with a `%` prefix
	pos     WitPos
}

// Lexer splits a WIT document into tokens.
pub struct Lexer {
	src string
mut:
	idx        int
	line       int = 1
	line_start int
}

// new_lexer returns a lexer for `src`.
pub fn new_lexer(src string) Lexer {
	return Lexer{
		src: src
	}
}

fn (l Lexer) pos_at(idx int) WitPos {
	return WitPos{
		line:   l.line
		column: idx - l.line_start + 1
	}
}

fn (l Lexer) peek_at(offset int) u8 {
	return if l.idx + offset < l.src.len { l.src[l.idx + offset] } else { 0 }
}

// next_byte skips one byte and keeps track of lines.
fn (mut l Lexer) next_byte() {
	if l.src[l.idx] == `\n` {
		l.line++
		l.line_start = l.idx + 1
	}
	l.idx++
}

// skip_block_comment skips a block comment. Block comments nest.
fn (mut l Lexer) skip_block_comment() ! {
	pos := l.pos_at(l.idx)
	mut depth := 0
	for l.idx < l.src.len {
		if l.src[l.idx] == `/` && l.peek_at(1) == `*` {
			depth++
			l.idx += 2
		} else if l.src[l.idx] == `*` && l.peek_at(1) == `/` {
			depth--
			l.idx += 2
			if depth == 0 {
				return
			}
		} else {
			l.next_byte()
		}
	}
	return wit_error(pos, 'error_syntax', 'unterminated block comment')
}

// tokenize returns all tokens of the document, ending with an `.eof` token.
pub fn (mut l Lexer) tokenize() ![]Token {
	mut toks := []Token{}
	for l.idx < l.src.len {
		c := l.src[l.idx]
		if c in [` `, `\t`, `\n`, `\r`] {
			l.next_byte()
			continue
		}
		if c == `/` && l.peek_at(1) == `/` {
			for l.idx < l.src.len && l.src[l.idx] != `\n` {
				l.idx++
			}
			continue
		}
		if c == `/` && l.peek_at(1) == `*` {
			l.skip_block_comment()!
			continue
		}
		pos := l.pos_at(l.idx)
		if c == `-` && l.peek_at(1) == `>` {
			toks << Token{
				kind: .punct
				val:  '->'
				pos:  pos
			}
			l.idx += 2
			continue
		}
		if c in [`{`, `}`, `(`, `)`, `,`, `:`, `;`, `=`, `<`, `>`, `.`, `/`, `@`] {
			toks << Token{
				kind: .punct
				val:  c.ascii_str()
				pos:  pos
			}
			l.idx++
			continue
		}
		if c.is_digit() {
			after := if toks.len > 0 && toks.last().kind == .punct { toks.last().val } else { '' }
			toks << if after in ['@', '='] { l.version() } else { l.integer()! }
			continue
		}
		if c == `%` || c == `_` || c.is_letter() {
			toks << l.identifier()!
			continue
		}
		mut end := l.idx + 1
		for end < l.src.len && l.src[end] & 0xC0 == 0x80 {
			end++
		}
		return wit_error(pos, 'error_syntax', 'unexpected character `${l.src[l.idx..end]}`')
	}
	toks << Token{
		kind: .eof
		pos:  l.pos_at(l.idx)
	}
	return toks
}

fn is_word_byte(c u8) bool {
	return c.is_alnum() || c in [`_`, `-`]
}

// version scans a semantic version. Its syntax is checked by `validate`.
fn (mut l Lexer) version() Token {
	start := l.idx
	for l.idx < l.src.len && (l.src[l.idx].is_alnum() || l.src[l.idx] in [`.`, `-`, `+`]) {
		if l.src[l.idx] == `.` && !l.peek_at(1).is_alnum() && l.peek_at(1) != `-` {
			// the `.` of `use a:b/c@1.0.0.{d}`
			break
		}
		l.idx++
	}
	return Token{
		kind: .version
		val:  l.src[start..l.idx]
		pos:  l.pos_at(start)
	}
}

fn (mut l Lexer) integer() !Token {
	start := l.idx
	for l.idx < l.src.len && l.src[l.idx].is_digit() {
		l.idx++
	}
	if is_word_byte(l.peek_at(0)) {
		return wit_error(l.pos_at(start), 'error_invalid_identifier', 'identifiers cannot start with a digit')
	}
	return Token{
		kind: .integer
		val:  l.src[start..l.idx]
		pos:  l.pos_at(start)
	}
}

fn (mut l Lexer) identifier() !Token {
	pos := l.pos_at(l.idx)
	escaped := l.src[l.idx] == `%`
	if escaped {
		l.idx++
	}
	start := l.idx
	for l.idx < l.src.len && is_word_byte(l.src[l.idx]) {
		if l.src[l.idx] == `-` && l.peek_at(1) == `>` {
			break
		}
		l.idx++
	}
	name := l.src[start..l.idx]
	if name == '_' && !escaped {
		return Token{
			kind: .punct
			val:  name
			pos:  pos
		}
	}
	if problem := identifier_problem(name) {
		return wit_error(pos, 'error_invalid_identifier', 'invalid identifier `${name}`: ${problem}')
	}
	return Token{
		kind:    .ident
		val:     name
		escaped: escaped
		pos:     pos
	}
}

// identifier_problem returns why `name` is not a valid WIT identifier, or none.
// Identifiers are words separated by single hyphens. Each word starts with a letter, and
// its letters are all lowercase or all uppercase.
fn identifier_problem(name string) ?string {
	if name == '' {
		return 'it is empty'
	}
	for word in name.split('-') {
		if word == '' {
			return 'it has a `-` that does not separate two words'
		}
		if word.contains('_') {
			return '`_` is not allowed'
		}
		if !word[0].is_letter() {
			return 'the word `${word}` does not start with a letter'
		}
		if word != word.to_lower() && word != word.to_upper() {
			return 'the word `${word}` mixes lowercase and uppercase letters'
		}
	}
	return none
}
