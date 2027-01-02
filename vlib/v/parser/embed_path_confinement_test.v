module parser

import os
import v.pref

fn test_embed_file_rejects_absolute_and_escaping_paths() {
	mut prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	p.parse_text('embed_confinement_case.v', "fn main() { println(\$embed_file('C:/Windows/win.ini').to_string()) }")
	assert p.diagnostics.any(it.message.contains('absolute paths are not allowed')), p.diagnostics.str()
	mut p2 := Parser.new(prefs)
	p2.parse_text('embed_confinement_case.v',
		"fn main() { println(\$embed_file('../../../../../../Windows/win.ini').to_string()) }")
	assert p2.diagnostics.any(it.message.contains('path escapes the project root')), p2.diagnostics.str()
}

fn test_embed_file_keeps_local_and_current_file_paths() {
	root := os.join_path(os.vtmp_dir(), 'v_parser_embed_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, "fn main() { println(\$embed_file('data.txt').to_string()) }")!
	os.write_file(os.join_path(root, 'data.txt'), 'ok')!
	mut prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	p.parse_file(source_path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	os.write_file(source_path, 'fn main() { println(\$embed_file(@FILE).to_string()) }')!
	mut p2 := Parser.new(prefs)
	p2.parse_file(source_path)
	assert p2.diagnostics.len == 0, p2.diagnostics.str()
}
