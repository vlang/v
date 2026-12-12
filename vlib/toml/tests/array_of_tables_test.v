import os
import toml
import toml.to

const toml_table_text = '
[[products]]
name = "Hammer"
sku = 738594937

[[products]]  # empty table within the array

[[products]]
name = "Nail"
sku = 284758393

color = "gray"'

fn test_tables() {
	mut toml_doc := toml.parse_text(toml_table_text) or { panic(err) }

	toml_json := to.json(toml_doc)

	assert toml_json == os.read_file(os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_1_level_test')) +
		'.out') or { panic(err) }
}

const toml_text = '[[a]]
    [[a.b]]
        [a.b.c]
            d = "val0"
    [[a.b]]
        [a.b.c]
            d = "val1"
'

fn test_nested_array_of_tables() {
	mut toml_doc := toml.parse_text(toml_text) or { panic(err) }

	toml_json := to.json(toml_doc)

	eprintln(toml_json)
	assert toml_json == os.read_file(os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_array_test')) +
		'.out') or { panic(err) }
}

fn test_array_of_tables_edge_case_1() {
	toml_file :=
		os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_edge_case_1_test')) +
			'.toml'
	toml_doc := toml.parse_file(toml_file) or { panic(err) }

	toml_json := to.json(toml_doc)
	out_file :=
		os.real_path(os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_edge_case_1_test')) +
			'.out'
	out_file_json := os.read_file(out_file) or { panic(err) }
	println(toml_json)
	assert toml_json == out_file_json
}

const fprefix = os.join_path(os.dir(@FILE), 'testdata', 'array_of_tables_edge_case_2_test')

fn test_array_of_tables_edge_case_2() {
	toml_doc := toml.parse_file(os.real_path(fprefix + '.toml'))!

	toml_json := to.json(toml_doc)

	out_file_json := os.read_file(os.real_path(fprefix + '.out'))!
	println(toml_json)
	assert toml_json == out_file_json
}
