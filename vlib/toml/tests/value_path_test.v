import toml

const value_path_toml = '[a]\nb = 1\narr = [1, 2]\n[[t]]\nx = 5\n'

fn test_doc_value_invalid_paths_return_null() {
	doc := toml.parse_text(value_path_toml)!
	// Indexing past a scalar must not return the parent table.
	assert doc.value('a.b.c') == toml.null
	// Indexing a table as an array must not panic.
	assert doc.value('[0]') == toml.null
	assert doc.value('a.b[0]') == toml.null
}

fn test_any_value_invalid_paths_return_null() {
	doc := toml.parse_text(value_path_toml)!
	any := doc.to_any()
	assert any.value('a.b.c') == toml.null
	assert any.value('[0]') == toml.null
	assert any.value('a.b[0]') == toml.null
}

fn test_value_valid_paths_still_resolve() {
	doc := toml.parse_text(value_path_toml)!
	assert doc.value('a.b').int() == 1
	assert doc.value('a.arr[1]').int() == 2
	assert doc.value('t[0].x').int() == 5
	any := doc.to_any()
	assert any.value('a.b').int() == 1
	assert any.value('a.arr[1]').int() == 2
	assert any.value('t[0].x').int() == 5
}

fn test_value_opt_invalid_path_returns_error() {
	doc := toml.parse_text(value_path_toml)!
	if _ := doc.value_opt('a.b.c') {
		assert false, 'value_opt should fail for a path through a scalar'
	}
}
