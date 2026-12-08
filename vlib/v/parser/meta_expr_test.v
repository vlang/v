module parser

import v.pref

fn test_meta_expressions_keep_the_source_expression_for_later_evaluation() {
	mut prefs := pref.new_preferences()
	prefs.is_meta = true
	mut p := Parser.new(prefs)
	a := p.parse_text('meta.v', 'const answer = $comptime(sum(6))\nfn sum(n int) int { return n + 1 }\nfn main() { assert answer == 7 }')
	assert p.diagnostics.len == 0, p.diagnostics.str()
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

fn test_meta_expressions_require_the_explicit_flag() {
	prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	p.parse_text('meta.v', 'const answer = $comptime(42)\nfn main() { println(answer) }')
	assert p.diagnostics.any(it.message.contains('requires `-meta`'))
}

fn test_meta_statement_is_kept_at_the_top_level() {
	mut prefs := pref.new_preferences()
	prefs.is_meta = true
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
	mut prefs := pref.new_preferences()
	prefs.is_meta = true
	for expression in ['$comptime 1', '$comptime()', '$comptime(1, 2)'] {
		mut p := Parser.new(prefs)
		p.parse_text('meta.v', 'const value = ${expression}\nfn main() { println(value) }')
		assert p.diagnostics.any(it.severity !in ['warning:', 'notice:']), expression
	}
}
