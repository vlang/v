module device

// Only the path identifies a module. Qualifiers and selected names belong
// to the importing file and must stay out of the host's source request.
struct ImportSpec {
	last      u32
	qualifier u32
	items     u32
	next      u32
}

fn import_path_end(tokens []Token, first u32) u32 {
	mut i := first
	for tokens[i + 1].kind == `.` && tokens[i + 2].kind == u32(Kind.name) { i += 2 }
	return i
}

// A zero next index denotes a malformed import. The first argument token
// follows the import keyword, so a valid path never starts at index zero.
fn read_import(src []u8, tokens []Token, first u32) ImportSpec {
	if tokens[first].kind != u32(Kind.name) { return ImportSpec{0, 0, 0, 0} }
	last := import_path_end(tokens, first)
	if spelling(src, tokens[last + 1], 'as') {
		q := last + 2
		if tokens[q].kind != u32(Kind.name) || spelling(src, tokens[q], 'import')
			|| spelling(src, tokens[q], 'fn') {
			return ImportSpec{0, 0, 0, 0}
		}
		return ImportSpec{last, q, 0, q + 1}
	}
	if tokens[last + 1].kind != `{` { return ImportSpec{last, last, 0, last + 1} }
	mut i := last + 2
	for tokens[i].kind == u32(Kind.name) || tokens[i].kind == u32(Kind.template_import) {
		i++
		if tokens[i].kind != `,` { break }
		i++
	}
	if i == last + 2 || tokens[i].kind != `}` { return ImportSpec{0, 0, 0, 0} }
	return ImportSpec{last, last, last + 2, i + 1}
}

fn imports_start(src []u8, tokens []Token, begin u32) u32 {
	mut i := begin
	if tokens[i].kind == `@` && tokens[i + 1].kind == `[` && spelling(src, tokens[i + 2], 'has_globals')
		&& tokens[i + 3].kind == `]` {
		i += 4
	}
	if spelling(src, tokens[i], 'module') && tokens[i + 1].kind == u32(Kind.name) { i += 2 }
	return i
}

@[noinline]
fn module_for_path(src []u8, tokens []Token, files []u32, count u32, first u32, last u32) u32 {
	mut file := u32(0)
	for file < count {
		id := files[count + 1 + file] & 0x7fffffff
		file++
		if id == 0 || (id & builtin_scope) != 0 { continue }
		if id == first { return id }
		if import_path_end(tokens, id) - id != last - first { continue }
		mut i := u32(0)
		for i <= last - first && same_spelling(src, tokens[first + i], tokens[id + i]) { i += 2 }
		if i > last - first { return id }
	}
	return 0
}

// A template's zero-width concrete names occupy the four positions
// starting at the original declaration name (see expand_span).
fn selects_name(src []u8, item Token, name Token) bool {
	if item.kind == u32(Kind.template_import) && name.start == name.end {
		return name.start >= item.start && name.start - item.start < 4
	}
	return same_spelling(src, item, name)
}

// Return the first matching token as well as its module path. The indexer
// uses the token position to reject ambiguous selections before body work.
struct ImportMatch {
	first u32
	last  u32
	item  u32
}

@[noinline]
fn find_import(src []u8, tokens []Token, begin u32, name Token, selected bool) ImportMatch {
	mut i := imports_start(src, tokens, begin)
	for spelling(src, tokens[i], 'import') {
		spec := read_import(src, tokens, i + 1)
		if spec.next == 0 { break }
		if !selected && same_spelling(src, tokens[spec.qualifier], name) {
			return ImportMatch{i + 1, spec.last, spec.qualifier}
		}
		if selected && spec.items != 0 {
			mut j := spec.items
			for j < spec.next - 1 {
				if selects_name(src, tokens[j], name) { return ImportMatch{i + 1, spec.last, j} }
				j += 2
			}
		}
		i = spec.next
	}
	return ImportMatch{0, 0, 0}
}
