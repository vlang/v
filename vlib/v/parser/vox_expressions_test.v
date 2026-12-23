module parser

import v.flat
import v.pref

fn parse_vox_expression_cases(filename string, bodies []string) [][]flat.Node {
	mut snippets := []string{cap: bodies.len}
	for i, body in bodies {
		snippets << 'fn case_${i}() { ${body} }\n'
	}
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text(filename, snippets.join(''))
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut case_nodes := [][]flat.Node{cap: bodies.len}
	mut offset := 0
	for snippet in snippets {
		end := offset + snippet.len
		case_nodes << a.nodes.filter(it.pos.offset >= offset && it.pos.offset < end)
		offset = end
	}
	return case_nodes
}

fn test_struct_initializer_accepts_a_newline_before_its_brace() {
	names := ['Edit', 'platform.Edit', 'Edit[int]', 'platform.Edit[int]']
	bodies := names.map('edits << ${it}\n { offset, count }')
	case_nodes := parse_vox_expression_cases('initializers.v', bodies)
	for i, name in names {
		assert case_nodes[i].count(it.kind == .struct_init) == 1, name
	}
}

fn test_newline_brace_keeps_control_flow_and_explicit_statement_boundaries() {
	matches := {
		'if Enabled\n {}':                                  0
		'_ = Edit;\n { println(1) }':                       0
		'\n\tmatch (2)\n\t{\n\t\t2 {}\n\t\telse {}\n\t}\n': 1
	}
	bodies := matches.keys()
	case_nodes := parse_vox_expression_cases('boundaries.v', bodies)
	for i, body in bodies {
		assert !case_nodes[i].any(it.kind == .struct_init), body
		assert case_nodes[i].count(it.kind == .match_stmt) == matches[body], body
	}
}

fn test_address_of_collection_named_receiver_keeps_expression_diagnostics() {
	names := ['array', 'map', 'chan']
	bodies := names.map('${it} := Holder{}; _ = &${it}.object')
	case_nodes := parse_vox_expression_cases('collection_receivers.v', bodies)
	for i, name in names {
		assert case_nodes[i].any(it.kind == .selector && it.value == 'object'), name
	}
}
