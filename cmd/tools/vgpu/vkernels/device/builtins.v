module device

// Source offsets are below 32 MiB. A separate module tag lets built-in
// declarations share one scope without using a user import token as its id.
const builtin_scope = u32(1 << 30)
const channel_types = u32(1)
const attribute_types = u32(2)
const interpolation_types = u32(4)
const array_types = u32(8)

fn builtin_source(src []u8, name Token) u32 {
	if name.kind != u32(Kind.name) { return 0 }
	first := src[name.start]
	if first == `C` && spelling(src, name, 'ChanState') { return channel_types }
	if first == `A` {
		if spelling(src, name, 'AttributeKind') { return attribute_types }
		if spelling(src, name, 'ArrayFlags') { return array_types }
	}
	if first == `V` && spelling(src, name, 'VAttribute') { return attribute_types }
	if first == `S` && spelling(src, name, 'StrIntpType') { return interpolation_types }
	return 0
}

// Retain the real declarations, including enum initializers and @[flag].
// The files also contain imports, methods and channel stubs that are not
// part of the built-in type namespace. Preserve source spans for diagnostics.
@[noinline]
fn builtin_declarations(src []u8, mut tokens []Token, begin u32, end u32, group u32) bool {
	if !spelling(src, tokens[begin], 'module') || !spelling(src, tokens[begin + 1], 'builtin') {
		return false
	}
	mut out := begin + 2
	mut i := out
	mut depth := u32(0)
	for tokens[i].kind != 0 {
		if tokens[i].kind == `{` { depth++ }
		if tokens[i].kind == `}` && depth > 0 { depth-- }
		if depth != 0 || !spelling(src, tokens[i], 'pub')
			|| (!spelling(src, tokens[i + 1], 'enum') && !spelling(src, tokens[i + 1], 'struct'))
			|| builtin_source(src, tokens[i + 2]) != group {
			i++
			continue
		}
		mut start := i
		if i >= begin + 6 && tokens[i - 4].kind == `@` && tokens[i - 3].kind == `[`
			&& spelling(src, tokens[i - 2], 'flag') && tokens[i - 1].kind == `]` {
			start -= 4
		}
		i += 3
		if tokens[i].kind != `{` { return false }
		for tokens[i].kind != `}` {
			if tokens[i].kind == 0 { return false }
			i++
		}
		i++
		for start < i {
			tokens[out] = tokens[start]
			out++
			start++
		}
	}
	if out == begin + 2 { return false }
	mut j := u32(0)
	for j < 4 {
		tokens[out + j] = Token{end, end, u32(Kind.eof)}
		j++
	}
	return true
}

// The per-file scratch words are consumed before generic expansion reuses
// the instruction buffer. Request only files not supplied on a prior pass.
fn missing_builtins(files []u32, work []u32, count u32) u32 {
	mut needed := u32(0)
	mut loaded := u32(0)
	mut f := u32(0)
	for f < count {
		tag := files[count + 1 + f]
		if (tag & builtin_scope) != 0 {
			loaded |= tag
		} else {
			needed |= work[files[f] + 1]
		}
		f++
	}
	return needed & ~loaded
}
