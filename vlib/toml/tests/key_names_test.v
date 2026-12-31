import toml
import toml.to

fn json_of(text string) string {
	doc := toml.parse_text(text) or { panic('${err.msg()}\nin:\n${text}') }
	return to.json(doc.to_any())
}

fn assert_refused(texts []string) {
	for text in texts {
		if doc := toml.parse_text(text) {
			assert false, 'accepted:\n${text}\nas ${to.json(doc)}'
		}
	}
}

// The scanner splits bare keys like `_1` and `-3` into several tokens.
fn test_dotted_keys_with_a_multi_token_first_part_in_inline_tables() {
	assert json_of('a = { _1.b = 5 }') == '{ "a": { "_1": { "b": 5 } } }'
	assert json_of('a = { --2 . b = 5, _1st = 6 }') == '{ "a": { "--2": { "b": 5 }, "_1st": 6 } }'
	assert json_of('a = [ { 1-2.b.c = 1.5 } ]') == '{ "a": [ { "1-2": { "b": { "c": 1.5 } } } ] }'
	assert_refused(['a = { _1 x.b = 5 }', 'a = { x y = 5 }'])
}

fn test_dotted_keys_with_a_multi_token_first_part_in_array_of_tables_headers() {
	assert json_of('[[_1.b]]\nx = 1\n[[ _1 . b ]]\nx = 2') == '{ "_1": { "b": [ { "x": 1 }, { "x": 2 } ] } }'
	assert json_of('[[1-2.b]]\nx = 1') == '{ "1-2": { "b": [ { "x": 1 } ] } }'
	assert json_of('[[_1.b]]\n[_1.b.c]\nx = 1\n[[_1.b]]\n[ _1 . b.-2]\nx = 2') == '{ "_1": { "b": [ { "c": { "x": 1 } }, { "-2": { "x": 2 } } ] } }'
	assert json_of('[[_1]]\nx = 1') == '{ "_1": [ { "x": 1 } ] }'
	assert_refused(['[[_1 x.b]]', '[[x y]]'])
}

fn test_a_plus_sign_is_not_part_of_a_bare_key() {
	assert_refused(['1-+1 = 1', '1-2-+3 = 1', '1-+1.b = 1', '[1-+1]', '[[1-+1]]', 'a = { 1-+1 = 1 }',
		'_+1 = 1', 'a+1 = 1', '+1 = 1', '+1-2 = 1', '1e+5 = 1', 'a.+1 = 1', '[+1]', '[[+1.b]]',
		'a = { +1 = 1 }'])
	assert json_of('1-1 = 1\n1-2.3 = 2\n2024-01-02 = 3\n1-a_true = 4') == '{ "1-1": 1, "1-2": { "3": 2 }, "2024-01-02": 3, "1-a_true": 4 }'
}

fn test_empty_and_blank_quoted_keys_are_found() {
	doc := toml.parse_text('"" = 8\n" " = 9\n[t]\n"" = [1, 2]\n[t.s."".u]\nx = 3')!
	root := doc.to_any()
	for path, want in {
		'""':         8
		"''":         8
		'" "':        9
		't.""[1]':    2
		't.s."".u.x': 3
	} {
		assert doc.value(path).int() == want, path
		assert root.value(path).int() == want, path
		assert doc.value_opt(path)!.int() == want, path
		assert root.value_opt(path)!.int() == want, path
	}
	// An empty name selects a key, not the table itself.
	assert doc.value('t.s.u') == toml.null
	assert doc.value('t.s.""."".x') == toml.null
	assert root.value('t.s.""."".x') == toml.null
	assert toml.parse_dotted_key('a."".\' \'.b')! == ['a', '', ' ', 'b']
}
