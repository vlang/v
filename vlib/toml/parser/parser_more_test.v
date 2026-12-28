module parser

import toml.ast
import toml.scanner
import toml.token

fn test_dotted_key_starts_with_requires_all_target_segments() {
	assert DottedKey(['a', 'b']).starts_with(DottedKey(['a']))
	assert !DottedKey(['a']).starts_with(DottedKey(['a', 'b']))
	assert !DottedKey(['a', 'b']).starts_with(DottedKey(['a', 'c']))
}

fn test_quoted_from_a_one_character_token() {
	q := quoted_from_token(token.Token{ lit: '"' })
	assert q.text == '"'
}

fn test_public_value_and_array_parsing() {
	mut source := scanner.new_simple_text('[1, 2]3') or { panic(err) }
	mut p := new_parser(Config{ scanner: &source })
	p.init()!
	p.next()!
	arr := p.array()!
	assert arr.len == 2
	p.next()!
	value := p.value()!
	assert value is ast.Number
	assert p.eof().pos.len == 1
}

fn test_empty_key_paths_are_no_ops() {
	mut source := scanner.new_simple_text('') or { panic(err) }
	mut p := new_parser(Config{ scanner: &source })
	p.init()!
	p.allocate_table([])!
	t := p.find_sub_table([])!
	assert t.len == 0
	mut tbl := map[string]ast.Value{}
	p.allocate_in_table(mut tbl, [])!
	assert tbl.len == 0
	assert !is_all_tables(map[string]ast.Value{}, [])
}
