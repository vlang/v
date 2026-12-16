import os
import toml
import toml.to
import toml.ast

const empty_toml_document = toml.Doc{
	ast: &ast.Root(unsafe { nil })
}

const toml_text_with_utf8_bom = os.read_file(os.real_path(os.join_path(os.dir(@FILE), 'testdata',

	'toml_with_utf8_bom' + '.toml'))) or { panic(err) }
const toml_text_with_utf16_bom = os.read_file(os.real_path(os.join_path(os.dir(@FILE), 'testdata',

	'toml_with_utf16_bom' + '.toml'))) or { panic(err) }
const toml_text_with_utf32_bom = os.read_file(os.real_path(os.join_path(os.dir(@FILE), 'testdata',

	'toml_with_utf32_bom' + '.toml'))) or { panic(err) }

fn test_toml_with_bom() {
	toml_doc := toml.parse_text(toml_text_with_utf8_bom) or { panic(err) }
	toml_json := to.json(toml_doc)
	_ = toml_json

	title := toml_doc.value('title')
	assert title == toml.Any('TOML Example')
	assert title as string == 'TOML Example'

	owner := toml_doc.value('owner') as map[string]toml.Any
	any_name := owner.value('name')
	assert any_name.string() == 'Tom Preston-Werner'

	database := toml_doc.value('database') as map[string]toml.Any
	db_serv := database['server'] or {
		panic('could not access "server" index in "database" variable')
	}
	assert db_serv as string == '192.168.1.1'

	// Re-cycle bad_toml_doc
	mut bad_toml_doc := empty_toml_document
	bad_toml_doc = toml.parse_text(toml_text_with_utf16_bom) or {
		println('     ${err.msg()}')
		assert true
		empty_toml_document
	}

	bad_toml_doc = toml.parse_text(toml_text_with_utf32_bom) or {
		println('     ${err.msg()}')
		assert true
		empty_toml_document
	}
	_ = bad_toml_doc
}

fn test_bom_is_only_a_header_at_document_start() {
	bom := '\xef\xbb\xbf'
	document := toml.parse_text('${bom}value = "${bom}"')!
	assert document.value('value').string() == bom
	invalid := ['value=1\n${bom}next=2', ' ${bom}value=1']
	for text in invalid {
		if _ := toml.parse_text(text) {
			assert false, text
		}
	}
}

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

// Instructions for developers:
// The large (1MB) TOML file can be obtained by doing:
// `wget https://gist.githubusercontent.com/Larpon/89b0e3d94c6903851ff15559e5df7a05/raw/62a1f87a4e37bf157f2e0bfb32d85d840c98e422/large_toml_file_test.toml`
// `mv large_toml_file_test.toml vlib/toml/tests/testdata/`

const large_toml_path = os.join_path_single(@VEXEROOT,
	'vlib/toml/tests/testdata/large_toml_file_test.toml')

fn test_large_file() {
	if !os.exists(large_toml_path) {
		eprintln('skipping ${@FILE} since ${large_toml_path} is missing.')
		return
	}
	println('Testing parsing of large (${os.file_size(large_toml_path)} bytes) "${large_toml_path}"...')
	_ := toml.parse_file(large_toml_path) or { panic(err) }
	assert true
}
