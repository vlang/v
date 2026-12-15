import os
import toml
import toml.to

fn test_parse() {
	toml_file :=
		os.real_path(os.join_path(os.dir(@FILE), 'testdata', os.file_name(@FILE).all_before_last('.'))) +
			'.toml'
	toml_doc := toml.parse_file(toml_file) or { panic(err) }

	toml_json := to.json(toml_doc)
	out_file :=
		os.real_path(os.join_path(os.dir(@FILE), 'testdata', os.file_name(@FILE).all_before_last('.'))) +
			'.out'
	out_file_json := os.read_file(out_file) or { panic(err) }
	println(toml_json)
	assert toml_json == out_file_json
}

fn test_json_any_array() {
	toml_doc := toml.parse_text('values = ["one", "two"]') or { panic(err) }
	json_value := to.json_any(toml_doc.value('values'))
	assert json_value.json_str() == '["one","two"]'
}

const fprefix = os.join_path(os.dir(@FILE), 'testdata', 'json_encoding_test')

fn test_parse_json_encoding() {
	toml_doc := toml.parse_file(os.real_path(fprefix + '.toml'))!

	toml_json := to.json(toml_doc)
	println(toml_json)

	out_file_json := os.read_file(os.real_path(fprefix + '.out'))!
	assert toml_json == out_file_json
}
