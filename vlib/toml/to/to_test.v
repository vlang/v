module to

import toml

fn test_json_of_null() {
	assert json(toml.Any(toml.Null{})) == 'null'
}

fn test_json_of_scalars() {
	assert json(toml.Any(true)) == 'true'
	assert json(toml.Any(5)) == '5'
	assert json(toml.Any(i64(-5))) == '-5'
	assert json(toml.Any(u64(5))) == '5'
	assert json(toml.Any(1.5)) == '1.5'
	assert json(toml.Any(f32(1.5))) == '1.5'
	assert json(toml.Any('x')) == '"x"'
}

fn test_json_of_temporal_values() {
	assert json(toml.Any(toml.Date{'2026-01-02'})) == '"2026-01-02"'
	assert json(toml.Any(toml.Time{'01:02:03'})) == '"01:02:03"'
	assert json(toml.Any(toml.DateTime{'2026-01-02T01:02:03Z'})) == '"2026-01-02T01:02:03Z"'
}

fn test_json_of_containers() {
	assert json(toml.Any([toml.Any(1), toml.Any(2)])) == '[ 1, 2 ]'
	assert json(toml.Any(map[string]toml.Any{
		'a': toml.Any(1)
	})) == '{ "a": 1 }'
}

fn test_json_of_doc_escapes_strings_and_normalizes_numbers() {
	// `json` of a `Doc` returned the AST `str()`, which does not escape the
	// decoded text of strings and keys, and copies TOML numbers as they are
	// (issue #37479).
	doc := toml.parse_text("path = 'C:\\temp'\nsize = 1_000\nhex = 0xff\nplus = +5")!
	assert json(doc) == '{ "path": "C:\\\\temp", "size": 1000, "hex": 255, "plus": 5 }'
	assert json(doc) == json(doc.to_any())
	quoted := toml.parse_text('"a\\"b" = \'c\\d\'')!
	assert json(quoted) == '{ "a\\"b": "c\\\\d" }'
}
