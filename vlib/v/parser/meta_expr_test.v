module parser

import os
import v.pref
import v.workers

fn test_meta_expressions_keep_the_source_expression_for_later_evaluation() {
	prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	a := p.parse_text('meta.v', 'const answer = $comptime(sum(6))\nfn sum(n int) int { return n + 1 }\nfn main() { assert answer == 7 }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.has_meta_requests
	mut found := false
	for node in a.nodes {
		if node.kind == .paren && node.value == '__v3_comptime' {
			assert node.children_count == 1
			assert a.child_node(&node, 0).kind == .call
			found = true
		}
	}
	assert found
}

fn test_meta_expressions_are_available_without_a_flag() {
	prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	a := p.parse_text('meta.v', 'const answer = $comptime(42)\nfn main() { println(answer) }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.has_meta_requests
}

fn test_meta_statement_is_kept_at_the_top_level() {
	prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	a := p.parse_text('meta.v', '$comptime(validate())\nfn validate() { assert true }\nfn main() {}')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut found := false
	for node in a.nodes {
		if node.kind == .expr_stmt && node.children_count == 1 {
			child := a.child_node(&node, 0)
			if child.kind == .paren && child.value == '__v3_comptime' {
				found = true
			}
		}
	}
	assert found
}

fn test_meta_expression_has_one_parenthesized_operand() {
	prefs := pref.new_preferences()
	for expression in ['$comptime 1', '$comptime()', '$comptime(1, 2)'] {
		mut p := Parser.new(prefs)
		p.parse_text('meta.v', 'const value = ${expression}\nfn main() { println(value) }')
		assert p.diagnostics.any(it.severity !in ['warning:', 'notice:']), expression
	}
}

fn test_meta_detection_uses_parsed_syntax() {
	for source in [
		'// $comptime(42) and @[comptime]\nfn main() {}',
		'fn main() { text := "\$comptime(42) and @[comptime]" }',
		'$if false { const hidden = $comptime(42) }\nfn main() {}',
	] {
		mut p := Parser.new(pref.new_preferences())
		a := p.parse_text('ordinary.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert !a.has_meta_requests, source
	}
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('attributed.v', '@[comptime]\nfn value() int { return 42 }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.has_meta_requests
}

fn test_meta_requests_survive_parallel_file_merging() ! {
	root := os.join_path(os.vtmp_dir(), 'meta_parse_parallel_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut paths := []string{}
	padding := '// padding\n'.repeat(15_000)
	for i in 0 .. 4 {
		path := os.join_path(root, 'part_${i}.v')
		declaration := if i == 3 {
			'const answer = $comptime(42)\n'
		} else {
			'fn part_${i}() {}\n'
		}
		os.write_file(path, 'module main\n${declaration}${padding}')!
		paths << path
	}
	mut p := Parser.new(pref.new_preferences())
	defer {
		p.release_source_storage()
		p.a.close_workers()
	}
	p.a.worker_pool = workers.new(3)
	_, was_parallel := p.parse_files_dispatch(paths, true)
	assert was_parallel
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert p.a.has_meta_requests
}
