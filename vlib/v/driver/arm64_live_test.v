module driver

import crypto.sha256
import os
import v.parser
import v.pref
import v.token

fn test_arm64_live_host_records_parsed_source_when_file_changes_during_build() {
	root := os.join_path(os.vtmp_dir(), 'arm64_live_sources_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	before := 'module main\nfn main() { println("before") }\n'
	os.write_file(path, before)!
	mut p := parser.Parser.new(pref.new_preferences())
	p.keep_source_texts = true
	p.parse_files_with_starts([path])
	p.release_source_storage()
	defer { p.release_source_texts() }
	os.write_file(path, before.replace('before', 'after'))!
	host := arm64_live_host(p.a, '', [path], @VEXE, [], root)
	digest := sha256.sum256(before.bytes()).map(it.str()).join(',')
	assert host.contains('{{' + digest + '}, 1},')
	output := os.join_path(root, 'image')
	arm64_live_verify_sources(p.a, [path], output)
	assert !os.exists(output + '.key')
	os.mkdir(output + '.verify')!
	arm64_live_verify_sources(p.a, [path], output)
	assert os.read_bytes(output + '.key')! == sha256.sum256(sha256.sum256(before.bytes()))
}

fn test_arm64_live_arithmetic_edit_requires_unchanged_context() {
	source := 'module main\nfn draw() {\n if true {\n x := 12*4*5\n //return\n }\n}\n'
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_text('main.v', source)
	mut decls := []int{}
	for i, node in a.nodes {
		if node.kind == .fn_decl { decls << i }
	}
	changed := source.replace('12*4*5', '8 + 3*7')
	edit := arm64_live_edit(a, decls, source, changed) or { panic('expected an incremental edit') }
	assert edit.expr == '8 + 3*7'
	assert edit.return_block == -1
	hidden := arm64_live_edit(a, decls, source, changed.replace('//return', 'return')) or { panic('expected an incremental edit') }
	assert hidden.return_block >= 0
	for expr in ['next()', '1 / 0', '012', '1+', '1.0', '1234567890', 'a*3', '12\n return'] {
		assert arm64_live_edit(a, decls, source, source.replace('12*4*5', expr)) == none
	}
	assert arm64_live_edit(a, decls, source, changed.replace('true', 'false')) == none
	assert arm64_live_edit(a, decls, source, changed + 'fn extra() {}') == none
}

fn test_arm64_live_standalone_return() {
	for line in ['  return\n', '  //return\n', ''] {
		source := 'module main\nfn draw() {\n if true {\n //x := 12*4*211\n' + line + ' }\n println(1)\n}\n'
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_text('main.v', source)
		mut decls := []int{}
		for i, node in a.nodes {
			if node.kind == .fn_decl { decls << i }
			// Transformed if branches have fresh blocks without source positions.
			if node.kind == .block { a.nodes[i].pos = token.Pos{} }
		}
		active := '  return\n'
		replacement := if line == active { '  //return\n' } else { active }
		next := source.replace(line + ' }', replacement + ' }')
		edit := arm64_live_edit(a, decls, source, next) or { panic(source) }
		assert edit.return_block >= 0 && edit.rhs == -1
		assert arm64_live_edit(a, decls, source, next.replace('println(1)', 'println(2)')) == none
	}
}
