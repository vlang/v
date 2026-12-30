module device

// The host reserves four padding bytes and four extra token slots per file.
struct Token {
	start u32
	end   u32
	kind  u32
}

// Single-byte punctuation uses its ASCII value.
enum Kind as u32 {
	eof
	name = 256
	number
	float_lit
	string_lit
	rune_lit
	bad
	declare
	eq
	ne
	le
	ge
	inc
	dec
	add_assign
	sub_assign
	or_assign
	logical_and
	logical_or
	append
	right_shift
	arrow
	instance_range
	template_import
}

fn digit(c u32) bool {
	return c >= `0` && c <= `9`
}

fn hex_digit(c u32) u32 {
	if digit(c) {
		return c - `0`
	}
	lower := c | 32
	if lower >= `a` && lower <= `f` {
		return lower - `a` + 10
	}
	return 16
}

fn letter(c u32) bool {
	return (c >= `a` && c <= `z`) || (c >= `A` && c <= `Z`) || c == `_`
}

fn pair_kind(c u32, next u32) u32 {
	if c == `+` && next == `+` { return u32(Kind.inc) }
	if c == `-` && next == `-` { return u32(Kind.dec) }
	if c == `&` && next == `&` { return u32(Kind.logical_and) }
	if c == `|` && next == `|` { return u32(Kind.logical_or) }
	if c == `<` && next == `-` { return u32(Kind.arrow) }
	if c == `>` && next == `>` { return u32(Kind.right_shift) }
	if c == `<` && next == `<` { return u32(Kind.append) }
	if next == `=` {
		if c == `:` { return u32(Kind.declare) }
		if c == `=` { return u32(Kind.eq) }
		if c == `!` { return u32(Kind.ne) }
		if c == `<` { return u32(Kind.le) }
		if c == `>` { return u32(Kind.ge) }
		if c == `+` { return u32(Kind.add_assign) }
		if c == `-` { return u32(Kind.sub_assign) }
		if c == `|` { return u32(Kind.or_assign) }
	}
	return c
}

// Each GPU worker owns [begin, end) and the padding immediately following it.
// Return whether the file needs the conditional declaration pass.
fn tokenize(src []u8, mut tokens []Token, begin u32, end u32) bool {
	mut conditional := false
	mut cursor := begin
	mut p := begin
	for p < end {
		start := p
		c := u32(src[p])
		p++
		mut kind := c
		if c == ` ` || c == `\n` || c == `\t` || c == `\r` {
			continue
		}
		if c == `/` && src[p] == `/` {
			for p < end && src[p] != `\n` { p++ }
			continue
		}
		if c == `/` && src[p] == `*` {
			p++
			mut depth := u32(1)
			for p < end && depth != 0 {
				if src[p] == `/` && src[p + 1] == `*` {
					depth++
					p += 2
				} else if src[p] == `*` && src[p + 1] == `/` {
					depth--
					p += 2
				} else {
					p++
				}
			}
			if depth == 0 { continue }
			kind = u32(Kind.bad)
		} else if c == `r` && (src[p] == `'` || src[p] == `"`) {
			quote := src[p]
			p++
			for p < end && src[p] != quote { p++ }
			kind = u32(Kind.bad)
			if p < end {
				kind = u32(Kind.string_lit)
				p++
			}
		} else if letter(c) {
			for letter(src[p]) || digit(src[p]) { p++ }
			kind = u32(Kind.name)
		} else if digit(c) {
			kind = u32(Kind.number)
			if c == `0` && src[p] == `x` {
				p++
				for hex_digit(src[p]) < 16 { p++ }
			} else {
				octal := c == `0` && src[p] == `o`
				if octal { p++ }
				for digit(src[p]) || src[p] == `_` { p++ }
				if !octal && src[p] == `.` && digit(src[p + 1]) {
					kind = u32(Kind.float_lit)
					p++
					for digit(src[p]) || src[p] == `_` { p++ }
				}
				if !octal && (src[p] == `e` || src[p] == `E`) {
					kind = u32(Kind.float_lit)
					p++
					if src[p] == `+` || src[p] == `-` { p++ }
					for digit(src[p]) { p++ }
				}
			}
		} else if c == `'` || c == `"` || c == 96 {
			for p < end && src[p] != c {
				if src[p] == `\\` && p + 1 < end { p++ }
				p++
			}
			kind = u32(Kind.bad)
			if p < end {
				kind = u32(Kind.string_lit)
				if c == 96 { kind = u32(Kind.rune_lit) }
				p++
			}
		} else if c == 0 {
			kind = u32(Kind.bad)
		} else {
			kind = pair_kind(c, src[p])
			if kind != c { p++ }
		}
		if kind == `$` { conditional = true }
		tokens[cursor] = Token{start, p, kind}
		cursor++
	}
	mut j := u32(0)
	for j < 4 {
		tokens[cursor + j] = Token{end, end, u32(Kind.eof)}
		j++
	}
	return conditional
}

// A sentinel above the byte range represents an unsupported escape.
fn escaped_byte(ch u32) u32 {
	if ch == `n` { return 10 }
	if ch == `r` { return 13 }
	if ch == `t` { return 9 }
	if ch == `\\` || ch == `'` || ch == `"` || ch == 96 || ch == `$` { return ch }
	return 256
}

const bad_rune = u32(0x110000)

// Accept exactly one UTF-8 scalar or one of the supported byte escapes.
fn rune_value(src []u8, token Token) u32 {
	start := token.start + 1
	end := token.end - 1
	if start >= end { return bad_rune }
	first := u32(src[start])
	if first == `\\` {
		if end != start + 2 { return bad_rune }
		ch := escaped_byte(src[start + 1])
		if ch > 255 { return bad_rune }
		return ch
	}
	if first < 128 {
		if end != start + 1 { return bad_rune }
		return first
	}
	if first < 0xc2 || first > 0xf4 { return bad_rune }
	mut length := u32(2)
	if first >= 0xe0 { length++ }
	if first >= 0xf0 { length++ }
	if end - start != length { return bad_rune }
	mut value := first & (127 >> length)
	mut p := start + 1
	for p < end {
		next := u32(src[p])
		if (next & 0xc0) != 0x80 { return bad_rune }
		value = (value << 6) | (next & 63)
		p++
	}
	if (length == 3 && value < 0x800) || (length == 4 && value < 0x10000)
		|| (value >= 0xd800 && value <= 0xdfff) || value > 0x10ffff {
		return bad_rune
	}
	return value
}

fn same_spelling(src []u8, a Token, b Token) bool {
	if a.start == a.end || b.start == b.end { return a.start == b.start && a.end == b.end }
	if a.end - a.start != b.end - b.start { return false }
	mut i := u32(0)
	for i < a.end - a.start {
		if src[a.start + i] != src[b.start + i] { return false }
		i++
	}
	return true
}

// Both readers load portable files before C backend files. An override
// must repeat the whole header, including the opening brace. Check for
// malformed tokens even in the body that this backend will not emit.
fn override_end(src []u8, tokens []Token, start u32, body u32, candidate u32) u32 {
	mut i := start
	mut j := candidate
	for i < body {
		if tokens[j].kind == 0 || tokens[i].kind != tokens[j].kind
			|| !same_spelling(src, tokens[i], tokens[j]) {
			return 0
		}
		i++
		j++
	}
	mut depth := u32(1)
	for depth != 0 {
		kind := tokens[j].kind
		if kind == 0 || kind == u32(Kind.bad) { return 0 }
		if kind == `{` { depth++ }
		if kind == `}` { depth-- }
		j++
	}
	return j
}

@[noinline]
fn spelling(src []u8, t Token, text string) bool {
	if t.kind != u32(Kind.name) || t.end - t.start != u32(text.len) { return false }
	mut j := u32(0)
	for j < u32(text.len) {
		if src[t.start + j] != text[j] { return false }
		j++
	}
	return true
}

// The driver sets no user defines. Return the token of the integer
// default so indexing and expression emission accept the same operands.
fn integer_default(src []u8, tokens []Token, i u32) u32 {
	if tokens[i].kind == `$` && spelling(src, tokens[i + 1], 'd')
		&& tokens[i + 2].kind == `(` && tokens[i + 3].kind == u32(Kind.string_lit)
		&& tokens[i + 4].kind == `,` && tokens[i + 5].kind == u32(Kind.number)
		&& tokens[i + 6].kind == `)` {
		return i + 5
	}
	return 0
}

// Startup calls may have a comma-separated list of string literals.
// Leave the closing parenthesis or the first unexpected token for the indexer.
fn string_arguments_end(tokens []Token, first u32) u32 {
	mut i := first
	if tokens[i].kind != u32(Kind.string_lit) { return i }
	i++
	for tokens[i].kind == `,` && tokens[i + 1].kind == u32(Kind.string_lit) {
		i += 2
	}
	return i
}

// Return the token following a local name or a module-qualified name.
fn name_end(tokens []Token, first u32) u32 {
	if tokens[first].kind != u32(Kind.name) { return 0 }
	if tokens[first + 1].kind == `.` && tokens[first + 2].kind == u32(Kind.name) {
		return first + 3
	}
	return first + 1
}

// Locate a single named argument of a local or qualified cast. The
// declaration worker checks the target type before reserving a startup slot.
fn named_cast_end(tokens []Token, first u32) u32 {
	open := name_end(tokens, first)
	if open == 0 || tokens[open].kind != `(` { return 0 }
	last := name_end(tokens, open + 1)
	if last == 0 || tokens[last].kind != `)` { return 0 }
	return last
}

// Evaluate built-in target names separately from optional build defines.
// Return 2 for unknown names so the caller can report a diagnostic.
fn target_predicate(src []u8, t Token) u32 {
	if spelling(src, t, 'macos') || spelling(src, t, 'arm64') { return 1 }
	if spelling(src, t, 'windows') || spelling(src, t, 'linux') || spelling(src, t, 'ios')
		|| spelling(src, t, 'solaris') || spelling(src, t, 'amd64') || spelling(src, t, 'i386')
		|| spelling(src, t, 'test') || spelling(src, t, 'native') || spelling(src, t, 'freestanding')
		|| spelling(src, t, 'syscalls') || spelling(src, t, 'prod') || spelling(src, t, 'prealloc')
		|| spelling(src, t, 'tinyc') || spelling(src, t, 'freebsd')
		|| spelling(src, t, 'js') || spelling(src, t, 'wasm') {
		return 0
	}
	return 2
}

// Return the next operand of a literal-only string sum. The indexer and
// literal emitter walk the same sequence without allocating a startup slot.
fn next_literal(tokens []Token, i u32) u32 {
	if tokens[i + 1].kind == `+` && tokens[i + 2].kind == u32(Kind.string_lit) {
		return i + 2
	}
	return 0
}

fn last_literal(tokens []Token, first u32) u32 {
	mut i := first
	mut next := next_literal(tokens, i)
	for next != 0 {
		i = next
		next = next_literal(tokens, i)
	}
	return i
}
