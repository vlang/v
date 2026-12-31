module main

import os

fn test_first_input_supplies_defaults_even_when_it_imports_another_package() {
	root := os.join_path(os.real_path(os.dir(@FILE)), 'tests', 'ambiguous_b.proto')
	files := load_schemas(PbgenOptions{ inputs: [root] })!
	res := resolve_files(files, '')!
	assert res.errors.len == 0, res.errors.join_lines()
	assert res.module == 'two'
	assert res.package == 'two'
	assert emit_codec(res).contains('module two')
	overridden := resolve_files(files, 'api')!
	assert overridden.module == 'api'
	assert overridden.package == 'two'
}
