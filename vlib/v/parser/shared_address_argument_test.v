module parser

import os
import v.pref
import v.workers

fn test_shared_address_argument_reports_one_actionable_diagnostic() {
	declaration := 'fn worker(shared values &map[string]int) {}\n'
	mut cases := []string{cap: 2}
	for i, argument in ['shared &values', 'shared & values'] {
		cases << 'fn check_${i}() {
 shared values := map[string]int{}
 task := spawn worker(${argument})
 task.wait()
}
'
	}
	source := declaration + cases.join('')
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('shared_address_argument.v', source)
	assert p.diagnostics.len == cases.len, p.diagnostics.str()
	mut prefs := pref.new_preferences()
	prefs.is_fmt = true
	mut formatter := Parser.new(prefs)
	ast := formatter.parse_text('shared_address_argument.v', source)
	assert formatter.diagnostics.len == 0, formatter.diagnostics.str()
	mut addresses := []int{cap: cases.len}
	for node in ast.nodes {
		if node.kind == .prefix && node.value == 'shared' && node.children_count == 1 {
			child := ast.child_node(&node, 0)
			if child.kind == .prefix && child.op == .amp {
				addresses << node.pos.offset
			}
		}
	}
	mut offset := declaration.len
	for i, code in cases {
		next_offset := offset + code.len
		diagnostic := p.diagnostics[i]
		assert diagnostic.pos.offset >= offset && diagnostic.pos.offset < next_offset, code
		assert diagnostic.message == 'shared address arguments are not supported; remove `&` from the shared parameter type and argument'
		assert addresses.any(it >= offset && it < next_offset), code
		offset = next_offset
	}
}

fn test_shared_identifier_bitwise_arguments_still_parse() {
	source := 'fn consume(value int) {}
fn main() {
 shared := 3
 mask := 1
 consume(shared & mask)
 consume(shared & 1)
 consume(shared &mask)
}
'
	mut p := Parser.new(pref.new_preferences())
	ast := p.parse_text('shared_identifier_bitwise.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert ast.nodes.filter(it.kind == .infix && it.op == .amp).len == 3
}

fn test_global_shared_identifier_bitwise_arguments_still_parse() {
	for global_first in [false, true] {
		declaration := '__global shared int = 3\n'
		body := 'fn consume(value int) {}\nfn main() { consume(shared & 1) }\n'
		mut p := Parser.new(pref.new_preferences())
		ast := p.parse_text('shared_global.v', if global_first {
			declaration + body
		} else {
			body + declaration
		})
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert ast.nodes.filter(it.kind == .infix && it.op == .amp).len == 1
	}
}

fn test_sibling_global_shared_identifier_bitwise_arguments_still_parse() {
	root := os.join_path(os.vtmp_dir(), 'shared_global_sibling_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	declaration := os.join_path(root, 'global.v')
	use := os.join_path(root, 'use.v')
	padding := u8(`\n`).repeat(40_000)
	os.write_file(declaration, 'module main\n__global shared int = 3\n' + padding)!
	os.write_file(use, 'module main\nfn consume(value int) {}\nfn main() { consume(shared & 1) }\n' + padding)!
	padding_source := 'module main\n' + padding
	mut paths := [use]
	for i in 0 .. 2 {
		path := os.join_path(root, 'padding_${i}.v')
		os.write_file(path, padding_source)!
		paths << path
	}
	paths << declaration
	for parallel in [false, true] {
		mut p := Parser.new(pref.new_preferences())
		if parallel { p.a.worker_pool = workers.new(3) }
		_, used_parallel := p.parse_files_dispatch(paths, parallel)
		assert used_parallel == parallel
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert p.a.nodes.filter(it.kind == .infix && it.op == .amp).len == 1
		p.release_source_storage()
		assert p.batch_source_buffers.len == 0
		p.a.close_workers()
	}
}
