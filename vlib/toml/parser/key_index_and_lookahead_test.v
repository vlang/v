module parser

import toml.ast
import toml.scanner
import toml.token

fn test_lookahead_only_reads_requested_tokens() {
	mut source := scanner.new_simple_text('a = 1')!
	mut parser := new_parser(Config{ scanner: &source })
	parser.init()!
	assert source.state().pos == 1
	assert parser.peek(2)!.kind == .assign
	assert source.state().pos == 3
	assert parser.peek(1)!.kind == .whitespace
	assert source.state().pos == 3
	expected := [
		token.Kind.bare,
		.whitespace,
		.assign,
		.whitespace,
		.number,
		.eof,
	]
	for kind in expected {
		parser.next()!
		assert parser.tok.kind == kind
	}
}

fn test_key_index_preserves_segments_and_duplicate_removal() {
	mut index := KeyIndex{}
	quoted := DottedKey(['a.b', 'c'])
	dotted := DottedKey(['a', 'b.c'])
	index.add(quoted)
	index.add(quoted)
	assert index.has(quoted)
	assert !index.has(dotted)
	assert index.remove(quoted)
	assert index.has(quoted)
	assert index.remove(quoted)
	assert !index.has(quoted)
	assert !index.remove(quoted)
}

fn test_key_index_owns_its_path_segments() {
	mut index := KeyIndex{}
	mut key := DottedKey(['table', 'field'])
	index.add(key)
	key[1] = 'changed'
	assert index.has(DottedKey(['table', 'field']))
	assert !index.has(key)
}

fn test_key_index_checks_hash_collisions_structurally() {
	key := DottedKey(['table', 'value'])
	other := DottedKey(['other', 'value'])
	mut index := KeyIndex{}
	index.add(other)
	index.heads[key.hash()] = index.heads[other.hash()]
	assert !index.has(key)
	assert !index.remove(key)
	index.add(key)
	assert index.has(key)
	assert index.remove(key)
	assert index.heads[key.hash()] == index.heads[other.hash()]
}

fn test_key_index_parent_excludes_root_and_single_segment() {
	mut index := KeyIndex{}
	root := DottedKey(['table', 'root'])
	key := DottedKey(['table', 'root', 'child', 'value'])
	index.add(DottedKey(['table']))
	index.add(root)
	assert !index.has_parent(key, root)
	index.add(DottedKey(['table', 'root', 'child']))
	assert index.has_parent(key, root)
	assert !index.has_parent(root, root)
}

fn test_repeated_paths_share_storage_and_keep_multiplicity() {
	mut index := KeyIndex{}
	key := DottedKey(['entry', 'name'])
	for _ in 0 .. 10000 {
		index.add(key)
	}
	assert index.keys.len == 1
	assert index.parts.len == key.len
	for _ in 0 .. 10000 {
		assert index.has(key)
		assert index.remove(key)
	}
	assert !index.has(key)
	assert !index.remove(key)
}

fn test_index_release_preserves_borrowed_text() {
	key := DottedKey(['table'.clone(), 'field'.clone()])
	mut index := KeyIndex{}
	index.add(key)
	index.free()
	assert key == DottedKey(['table', 'field'])
}

fn test_key_index_reset_preserves_other_entries_and_reuses_storage() {
	mut index := KeyIndex{}
	first := DottedKey(['a', 'b', 'c'])
	second := DottedKey(['a', 'd'])
	quoted := DottedKey(['a.b', 'c'])
	index.add(first)
	index.add(second)
	index.add(quoted)
	index.reset(DottedKey(['a', 'b']))
	assert !index.has(first)
	assert !index.remove(first)
	assert index.has(second)
	assert index.has(quoted)
	index.add(first)
	assert index.has(first)
	assert index.keys.len == 3
	index.reset(DottedKey(['a']))
	assert !index.has(first)
	assert !index.has(second)
	assert index.has(quoted)
}

fn test_public_nested_contents_preserves_the_next_header_for_continuation() {
	mut source := scanner.new_simple_text('name = "first"\n[[group.items]]\nname = "second"\n[[group.items]]\nname = "third"\n')!
	mut p := new_parser(Config{ scanner: &source })
	p.init()!
	values := p.double_array_of_tables_contents(DottedKey(['group', 'items']))!
	assert values.len == 1
	first := values[0] as map[string]ast.Value
	assert (first['name'] or { panic('missing first name') }).str() == '"first"'
	assert p.tok.kind == .lsbr
	assert p.peek_tok.kind == .lsbr
	// The normal table caller suppresses one next() after an array body returns.
	p.skip_next = true
	p.root_table()!
	assert p.tok.kind == .eof
	group := (p.root_map['group'] or { panic('missing group') }) as map[string]ast.Value
	remaining := (group['items'] or { panic('missing items') }) as []ast.Value
	assert remaining.len == 2
	second := remaining[0] as map[string]ast.Value
	third := remaining[1] as map[string]ast.Value
	assert (second['name'] or { panic('missing second name') }).str() == '"second"'
	assert (third['name'] or { panic('missing third name') }).str() == '"third"'
}
