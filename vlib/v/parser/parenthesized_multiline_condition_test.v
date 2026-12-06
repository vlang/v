module parser

import v.pref

fn test_parenthesized_multiline_condition_keeps_outer_infix() {
	conditions := [
		'(one == 1 // one\n || two == 2) // two\n && three == 3',
		'(\n one == 1 // one\n || two == 2\n) // two\n && three == 3',
		'(\n one == 1\n || two == 2\n)\n && three == 3',
		'(\n one == 1\n || two == 2 // before close\n)\n && three == 3',
	]
	mut cases := []string{cap: conditions.len}
	for i, condition in conditions {
		cases << 'fn check_${i}(one int, two int, three int) { if ${condition} { println(1) } }\n'
	}
	source := cases.join('')
	for is_fmt in [false, true] {
		mut prefs := pref.new_preferences()
		prefs.is_fmt = is_fmt
		mut p := Parser.new(prefs)
		a := p.parse_text('parenthesized_multiline.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		if_nodes := a.nodes.filter(it.kind == .if_expr)
		assert if_nodes.len == conditions.len
		mut offset := 0
		for i, node in if_nodes {
			next_offset := offset + cases[i].len
			assert node.pos.offset >= offset && node.pos.offset < next_offset, conditions[i]
			cond := a.node(a.children[node.children_start])
			assert cond.kind == .infix
			assert cond.op == .logical_and
			left := a.node(a.children[cond.children_start])
			assert left.kind == .paren
			inner := a.node(a.children[left.children_start])
			assert inner.kind == .infix
			assert inner.op == .logical_or
			offset = next_offset
		}
	}
}
