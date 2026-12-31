module device

// Before indexing, the instruction buffer is scratch. The first n words
// hold one flag per file (at its source offset), followed by declaration
// and instance tables, then three words per output token at offset 5*n.
// No file can displace another file's import tokens or EOF padding.
struct Generics {
mut:
	src       []u8
	files     []u32
	tokens    []Token
	work      []u32
	n         u32
	count     u32
	first     u32
	instances u32
	next      u32
	err       u32
	pos       u32
}

// The lexer supplies four EOF tokens. Each successive lookahead is
// guarded by the preceding token so it never reads into the next file.
fn type_arity(tokens []Token, i u32) u32 {
	if tokens[i].kind != u32(Kind.name) || tokens[i + 1].kind != `[` { return 0 }
	mut n := u32(0)
	mut j := i + 2
	for n < 9 && tokens[j].kind == u32(Kind.name) {
		n++
		if tokens[j + 1].kind == `]` { return n }
		if tokens[j + 1].kind != `,` { break }
		j += 2
	}
	return 0
}

// Skip ordinary a[i] indexing. Single arguments occur in a type
// application (capitalized) or a call followed by parentheses.
fn application(src []u8, tokens []Token, i u32) u32 {
	n := type_arity(tokens, i)
	if n == 1 && tokens[i + 4].kind != `(` {
		c := src[tokens[i].start]
		if c < `A` || c > `Z` { return 0 }
	}
	return n
}

const template_flag = u32(16)

fn file_features(src []u8, tokens []Token, begin u32) u32 {
	mut features := u32(0)
	mut i := begin
	for tokens[i].kind != 0 {
		if (features & template_flag) == 0 && application(src, tokens, i) != 0 {
			features |= template_flag
		}
		features |= builtin_source(src, tokens[i])
		i++
	}
	return features
}

fn generic_error(mut g Generics, i u32, err u32) {
	g.err = err
	g.pos = g.tokens[i].start
}

fn generic_module(g Generics, file u32) u32 {
	return g.files[g.count + 1 + file] & 0x7fffffff
}

// A declaration stores its full token interval, name (receiver type for
// methods), file, owning declaration and number of concrete instances.
const decl_words = u32(6)
const instance_words = u32(11)

// Explicit generic methods with the same name and arity are candidates
// until the body worker knows the receiver. Give them a shared name and
// let normal method lookup select by receiver, just as for scalar methods.
fn method_family(g Generics, name u32, file u32) u32 {
	mut d := g.first
	for d < g.instances {
		candidate := g.work[d + 1]
		if g.work[d + 4] == d && g.tokens[candidate - 1].kind == `)`
			&& generic_module(g, g.work[d + 3]) == generic_module(g, file)
			&& same_spelling(g.src, g.tokens[candidate], g.tokens[name])
			&& type_arity(g.tokens, candidate) == type_arity(g.tokens, name) {
			return d
		}
		d += decl_words
	}
	return 0
}

fn module_template(g Generics, name u32, mod_id u32) u32 {
	mut d := g.first
	for d < g.instances {
		if g.work[d + 4] == d && g.tokens[g.work[d + 1] - 1].kind != `)` && generic_module(g, g.work[d + 3]) == mod_id
			&& same_spelling(g.src, g.tokens[g.work[d + 1]], g.tokens[name]) {
			return d
		}
		d += decl_words
	}
	return 0
}

fn generic_owner(g Generics, name u32, file u32) u32 {
	qualified := name >= g.files[file] + 2 && g.tokens[name - 1].kind == `.`
	mut key := name
	if qualified {
		key -= 2
	} else {
		owner := module_template(g, name, generic_module(g, file))
		if owner != 0 { return owner }
	}
	found := find_import(g.src, g.tokens, g.files[file], g.tokens[key], !qualified)
	if found.first == 0 {
		if qualified { return method_family(g, name, file) }
		return 0
	}
	id := module_for_path(g.src, g.tokens, g.files, g.count, found.first, found.last)
	if id == 0 { return 0 }
	return module_template(g, name, id)
}

// Expansion removes the original declaration. Retain its spelling and
// source position in the selection so later lookups can find all instances.
fn bind_template_imports(mut g Generics, file u32) {
	mut i := imports_start(g.src, g.tokens, g.files[file])
	for spelling(g.src, g.tokens[i], 'import') {
		spec := read_import(g.src, g.tokens, i + 1)
		if spec.next == 0 { return }
		if spec.items != 0 {
			id := module_for_path(g.src, g.tokens, g.files, g.count, i + 1, spec.last)
			mut j := spec.items
			for id != 0 && j < spec.next - 1 {
				owner := module_template(g, j, id)
				if owner != 0 {
					name := g.work[owner + 1]
					if name < g.work[owner] + 2 || !spelling(g.src, g.tokens[name - 2], 'pub') {
						generic_error(mut g, j, 9)
						return
					}
					t := g.tokens[name]
					g.tokens[j] = Token{t.start, t.end, u32(Kind.template_import)}
				}
				j += 2
			}
		}
		i = spec.next
	}
}

fn collect_templates(mut g Generics, file u32) {
	begin := g.files[file]
	mut i := begin
	mut depth := u32(0)
	for g.tokens[i].kind != 0 {
		if g.tokens[i].kind == `{` { depth++ }
		if g.tokens[i].kind == `}` && depth != 0 { depth-- }
		if depth != 0 || (!spelling(g.src, g.tokens[i], 'fn') && !spelling(g.src, g.tokens[i], 'struct')) {
			i++
			continue
		}
		mut name := i + 1
		mut method := g.tokens[name].kind == `(`
		mut explicit_method := false
		if method {
			name++
			if spelling(g.src, g.tokens[name], 'mut') { name++ }
			if g.tokens[name].kind != u32(Kind.name) {
				i++
				continue
			}
			name++
			if g.tokens[name].kind == `&` { name++ }
			if g.tokens[name].kind == u32(Kind.name) && g.tokens[name + 1].kind == `)`
				&& type_arity(g.tokens, name + 2) > 1 {
				name += 2
				method = false
				explicit_method = true
			}
		}
		arity := type_arity(g.tokens, name)
		if arity == 0 {
			i++
			continue
		}
		mut param := name + 2
		for param <= name + 2 * arity {
			mut prev := name + 2
			for prev < param {
				if same_spelling(g.src, g.tokens[prev], g.tokens[param]) {
					generic_error(mut g, param, 3)
					return
				}
				prev += 2
			}
			param += 2
		}
		mut start := i
		if start > begin && spelling(g.src, g.tokens[start - 1], 'pub') { start-- }
		for start > begin && g.tokens[start - 1].kind == `]` {
			mut a := start - 1
			for a > begin && g.tokens[a].kind != `[` { a-- }
			if a == begin || g.tokens[a - 1].kind != `@` { break }
			start = a - 1
		}
		i = name + 2 * arity + 2
		if method {
			if g.tokens[i].kind != `)` || g.tokens[i + 1].kind != u32(Kind.name) {
				generic_error(mut g, i, 3)
				return
			}
			i += 2
		}
		mut expand := method || arity > 1
		if spelling(g.src, g.tokens[name - 1], 'struct') {
			expand = true
			if g.tokens[i].kind != `{` {
				generic_error(mut g, i, 3)
				return
			}
		} else {
			if g.tokens[i].kind != `(` {
				generic_error(mut g, i, 3)
				return
			}
			for g.tokens[i].kind != `{` {
				if application(g.src, g.tokens, i) != 0 { expand = true }
				if g.tokens[i].kind == 0 || g.tokens[i].kind == u32(Kind.bad)
					|| spelling(g.src, g.tokens[i], 'struct') {
					generic_error(mut g, i, 3)
					return
				}
				i++
			}
		}
		depth = 1
		i++
		for depth != 0 {
			kind := g.tokens[i].kind
			if kind == 0 {
				generic_error(mut g, i, 6)
				return
			}
			if kind == u32(Kind.bad) {
				generic_error(mut g, i, 1)
				return
			}
			if kind == `{` { depth++ }
			if kind == `}` { depth-- }
			i++
		}
		// Leave single-parameter scalar functions to the existing
		// specialization path, which also supports T{} and sizeof(T).
		if !expand { continue }
		d := g.instances
		if d + decl_words > 5 * g.n {
			generic_error(mut g, name, 11)
			return
		}
		if !method && !explicit_method && module_template(g, name, generic_module(g, file)) != 0 {
			generic_error(mut g, name, 4)
			return
		}
		g.work[d] = start
		g.work[d + 1] = name
		g.work[d + 2] = i
		g.work[d + 3] = file
		g.work[d + 4] = d
		if method { g.work[d + 4] = 0 }
		if explicit_method {
			family := method_family(g, name, file)
			if family != 0 { g.work[d + 4] = family }
		}
		g.work[d + 5] = 0
		g.instances += decl_words
	}
}

fn bound_arg(g Generics, i u32, params u32, inst u32) u32 {
	if inst != 0 && g.tokens[i].kind == u32(Kind.name) {
		mut j := u32(0)
		for g.tokens[params + 1 + 2 * j].kind != `]` {
			if same_spelling(g.src, g.tokens[i], g.tokens[params + 2 + 2 * j]) {
				return g.work[inst + 2 + j]
			}
			j++
		}
	}
	return i
}

// Each instance holds its owner, ordinal and up to nine argument tokens.
// Identical requests, including recursive references, share one instance.
fn concrete_instance(mut g Generics, owner u32, name u32, arity u32, params u32, inst u32) u32 {
	if arity != type_arity(g.tokens, g.work[owner + 1]) {
		generic_error(mut g, name, 3)
		return 0
	}
	mut p := g.instances
	for p < g.next {
		if g.work[p] == owner {
			mut j := u32(0)
			for j < arity {
				arg := bound_arg(g, name + 2 + 2 * j, params, inst)
				if !same_spelling(g.src, g.tokens[g.work[p + 2 + j]], g.tokens[arg]) { break }
				j++
			}
			if j == arity { return p }
		}
		p += instance_words
	}
	ordinal := g.work[owner + 5]
	if p + instance_words > 5 * g.n || ordinal >= 4 {
		generic_error(mut g, name, 11)
		return 0
	}
	g.work[p] = owner
	g.work[p + 1] = ordinal
	mut j := u32(0)
	for j < arity {
		g.work[p + 2 + j] = bound_arg(g, name + 2 + 2 * j, params, inst)
		j++
	}
	g.work[owner + 5]++
	g.next += instance_words
	return p
}

fn save_token(mut g Generics, cursor u32, token Token) {
	slot := 5 * g.n + cursor * 3
	g.work[slot] = token.start
	g.work[slot + 1] = token.end
	g.work[slot + 2] = token.kind
}

// A zero-width name is distinct from every source identifier. Its byte
// position in the definition header identifies this particular instance. Even a one-letter
// name with one parameter occupies at least four bytes (A[T]).
fn expand_span(mut g Generics, file u32, start u32, end u32, params u32, inst u32, emit bool) {
	mut i := start
	mut cursor := g.work[g.files[file]]
	for i < end {
		mut token := g.tokens[bound_arg(g, i, params, inst)]
		arity := application(g.src, g.tokens, i)
		if arity != 0 {
			mut owner := u32(0)
			if inst != 0 && i == params {
				owner = g.work[inst]
			} else {
				owner = generic_owner(g, i, file)
			}
			if owner != 0 {
				p := concrete_instance(mut g, owner, i, arity, params, inst)
				if g.err != 0 { return }
				at := g.tokens[g.work[owner + 1]].start + g.work[p + 1]
				token = Token{at, at, u32(Kind.name)}
				i += 2 * arity + 1
			}
		}
		if emit {
			if cursor >= g.files[file + 1] - 4 {
				generic_error(mut g, i, 11)
				return
			}
			save_token(mut g, cursor, token)
			cursor++
		}
		i++
	}
	if emit { g.work[g.files[file]] = cursor }
}

// Find concrete uses outside templates first. The growing instance queue
// then discovers types forwarded through fields, methods and factories.
fn specialize_templates(mut g Generics) {
	mut file := u32(0)
	g.first = g.n
	g.instances = g.first
	for file < g.count {
		if g.work[g.files[file]] != 0 {
			collect_templates(mut g, file)
			if g.err != 0 { return }
		}
		file++
	}
	if g.instances == g.first { return }
	file = 0
	for file < g.count {
		bind_template_imports(mut g, file)
		if g.err != 0 { return }
		file++
	}
	g.next = g.instances
	mut d := g.first
	for d < g.instances {
		if g.work[d + 4] == 0 {
			name := g.work[d + 1]
			owner := generic_owner(g, name, g.work[d + 3])
			if owner == 0 || type_arity(g.tokens, name) != type_arity(g.tokens, g.work[owner + 1]) {
				generic_error(mut g, name, 3)
				return
			}
			g.work[d + 4] = owner
		}
		d += decl_words
	}
	mut phase := u32(0)
	for phase < 2 {
		emit := phase == 1
		file = 0
		d = g.first
		for file < g.count {
			begin := g.files[file]
			if g.work[begin] != 0 {
				if emit { g.work[begin] = begin }
				mut i := begin
				for d < g.instances && g.work[d + 3] == file {
					expand_span(mut g, file, i, g.work[d], 0, 0, emit)
					if g.err != 0 { return }
					i = g.work[d + 2]
					d += decl_words
				}
				mut end := i
				for g.tokens[end].kind != 0 { end++ }
				expand_span(mut g, file, i, end, 0, 0, emit)
				if g.err != 0 { return }
			}
			file++
		}
		mut p := g.instances
		for p < g.next {
			d = g.first
			for d < g.instances {
				if g.work[d + 4] == g.work[p] {
					file = g.work[d + 3]
					start := g.work[d]
					end := g.work[d + 2]
					if emit {
						// Give each clone a disjoint interval of the original
						// declaration's ARM64 instruction budget.
						base := g.tokens[start].start * 8
						size := (g.tokens[end - 1].end * 8 - base) / g.work[g.work[p] + 5]
						offset := base + size * g.work[p + 1]
						cursor := g.work[g.files[file]]
						if cursor >= g.files[file + 1] - 4 {
							generic_error(mut g, start, 11)
							return
						}
						save_token(mut g, cursor, Token{offset, offset + size, u32(Kind.instance_range)})
						g.work[g.files[file]]++
					}
					expand_span(mut g, file, start, end, g.work[d + 1], p, emit)
					if g.err != 0 { return }
				}
				d += decl_words
			}
			p += instance_words
		}
		phase++
	}
	file = 0
	for file < g.count {
		mut i := g.files[file]
		end := g.work[i]
		if end != 0 {
			for i < end {
				slot := 5 * g.n + i * 3
				g.tokens[i] = Token{g.work[slot], g.work[slot + 1], g.work[slot + 2]}
				i++
			}
			pos := g.files[file + 1] - 4
			for i < end + 4 {
				g.tokens[i] = Token{pos, pos, 0}
				i++
			}
		}
		file++
	}
}
