import toml

const nested = 'data = [[1, 2], [3, 4]]\n"it\'s" = 5\n\'say "hi"\' = 6\n"list[0]" = 7\n"" = 8\n[t]\n"a.b" = [{ c = 9 }]'

fn both(path string) []toml.Any {
	doc := toml.parse_text(nested) or { panic(err) }
	return [doc.value(path), doc.to_any().value(path)]
}

// see https://github.com/vlang/v/issues/37472
fn test_an_index_after_an_index() {
	for v in both('data[1][0]') {
		assert v.int() == 3
	}
	for path in ['data[1].[0]', 'data.[1][0]', 'data.[1].[0]'] {
		for v in both(path) {
			assert v.int() == 3
		}
	}
	for v in both('t."a.b"[0].c') {
		assert v.int() == 9
	}
}

// see https://github.com/vlang/v/issues/37473
fn test_an_invalid_index_finds_nothing() {
	doc := toml.parse_text(nested)!
	for index in ['[-1]', '[x]', '[]', '[0', '[0]x', '[0]]', '[1x]', '[+1]', '[99999999999999999999]',
		'[2]', '[0][2]', '[0][0][0]'] {
		for v in both('data${index}') {
			assert v == toml.null, index
		}
		if v := doc.value_opt('data${index}') {
			assert false, '${index} gave ${v}'
		}
	}
}

// see https://github.com/vlang/v/issues/37474 and https://github.com/vlang/v/issues/37475
fn test_quoted_keys_are_taken_as_they_are() {
	for path, want in {
		'"it\'s"':      5
		'\'say "hi"\'': 6
		'"list[0]"':    7
		'""':           8
	} {
		for v in both(path) {
			assert v.int() == want, path
		}
	}
	assert toml.parse_dotted_key('"it\'s".b')! == ["it's", 'b']
}

struct Names {
	dotted  string    @[toml: 'app.name']
	index   int       @[toml: 'n[0]']
	bare    string    @[toml: plain]
	skipped string    @[skip]
	inner   InnerName @[toml: "in ner"]
}

struct InnerName {
	x int @[toml: 'x.y']
}

// see https://github.com/vlang/v/issues/37476
fn test_attribute_names_are_keys_for_both_directions() {
	names := Names{'demo', 3, 'p', 's', InnerName{4}}
	text := toml.encode(names)
	assert text == '"app.name" = "demo"\n"n[0]" = 3\nplain = "p"\n"in ner" = { "x.y" = 4 }'
	assert toml.decode[Names](text)! == Names{
		...names
		skipped: ''
	}
}
