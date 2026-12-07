module parser

import v.pref

fn test_struct_initializer_accepts_a_newline_before_its_brace() {
	mut p := Parser.new(pref.new_preferences())
	for i, name in ['Edit', 'platform.Edit', 'Edit[int]', 'platform.Edit[int]'] {
		start := p.a.nodes.len
		a := p.parse_text('initializer_${i}.v', 'fn main() { edits << ${name}\n { offset, count } }')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert a.nodes[start..].count(it.kind == .struct_init) == 1, name
	}
}

fn test_newline_brace_keeps_control_flow_and_explicit_statement_boundaries() {
	matches := {
		'fn main() { if Enabled\n {} }':                                  0
		'fn main() { _ = Edit;\n { println(1) } }':                       0
		'fn main() {\n\tmatch (2)\n\t{\n\t\t2 {}\n\t\telse {}\n\t}\n}\n': 1
	}
	mut p := Parser.new(pref.new_preferences())
	for source, expected_matches in matches {
		start := p.a.nodes.len
		a := p.parse_text('boundary.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert !a.nodes[start..].any(it.kind == .struct_init), source
		assert a.nodes[start..].count(it.kind == .match_stmt) == expected_matches, source
	}
}

fn test_address_of_collection_named_receiver_keeps_expression_diagnostics() {
	mut p := Parser.new(pref.new_preferences())
	for name in ['array', 'map', 'chan'] {
		start := p.a.nodes.len
		a := p.parse_text('address_${name}.v', 'fn main() { ${name} := Holder{}; _ = &${name}.object }')
		assert p.diagnostics.len == 0, p.diagnostics.str()
		assert a.nodes[start..].any(it.kind == .selector && it.value == 'object'), name
	}
}
