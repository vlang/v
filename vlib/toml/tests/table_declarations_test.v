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

// see https://github.com/vlang/v/issues/37465
fn test_table_defined_after_its_sub_table() {
	assert json_of('[a.b.c]\nx = 1\n[a.b]\ny = 2\n[a]\nz = 3') == '{ "a": { "b": { "c": { "x": 1 }, "y": 2 }, "z": 3 } }'
	assert json_of('[a.b]\n[x]\na.b = 1') == '{ "a": { "b": { } }, "x": { "a": { "b": 1 } } }'
	assert_refused(['[a.b]\n[a.b]', '[a.b.c]\n[a.b]\n[a.b]', '[a]\nb.c.d = 1\n[a.b]', 'a.b = 1\n[a]',
		'[a]\nb = 1\n[a.b]', '[a.b.c]\n[a]\nb.c.d = 1'])
}

// see https://github.com/vlang/v/issues/37466
fn test_sub_tables_of_an_array_of_tables_are_merged() {
	assert json_of('[[a]]\n[a.b.c]\nx = 1\n[a.b]\ny = 2\n[[a]]\n[a.b]\ny = 3') == '{ "a": [ { "b": { "c": { "x": 1 }, "y": 2 } }, { "b": { "y": 3 } } ] }'
	assert_refused(['[[a]]\n[a.b]\n[a.b]', '[[a]]\nb = 1\n[a.b]', '[[a]]\nb.c = 1\n[a.b]',
		'[[a.b]]\n[a.b.c]\n[a.b.c]'])
}

// see https://github.com/vlang/v/issues/37467 and https://github.com/vlang/v/issues/37468
fn test_duplicate_keys_are_refused() {
	assert_refused(['a.b = 1\na.b = 2', '[[t]]\na.b = 1\na.b = 2', '[[a.b]]\nx = 1\nx = 2',
		'[[a.b]]\n[a.b.c]\nx = 1\nx = 2', 'a.b = 1\na.b.c = 2'])
	assert json_of('[[a.b]]\nx = 1\n[[a.b]]\nx = 2') == '{ "a": { "b": [ { "x": 1 }, { "x": 2 } ] } }'
}

// see https://github.com/vlang/v/issues/37469
fn test_empty_table_below_an_array_of_tables() {
	assert json_of('[[a.b]]\n[a.b.c]\n[z]') == '{ "a": { "b": [ { "c": { } } ] }, "z": { } }'
	assert_refused(['[[a.b]] x = 1'])
}

fn test_dotted_assignment_cannot_extend_explicit_array_child() {
	assert_refused(['[[a]]\n[a.b.c]\n[a.b]\nc.d = 1', '[[a.b]]\n[a.b.c.d]\n[a.b.c]\nd.e = 1'])
}
