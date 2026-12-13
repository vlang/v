module eval

import v.flat
import v.parser

fn test_comptime_keeps_colliding_resolved_module_identities() {
	for main_first in [true, false] {
		mut e := create()
		mut p := parser.Parser.new(&e.prefs)
		main_source := 'module main\nimport a.helper as ah\nimport b.helper as bh\nconst first = ah.value()\nconst second = bh.value()\n'
		if main_first {
			p.parse_text('main.v', main_source)
		}
		p.parse_text('a/helper.v', 'module helper\npub fn value() int { return 11 }\n')
		second_start := p.a.nodes.len
		p.parse_text('b/helper.v', 'module helper\npub fn value() int { return 23 }\n')
		// Reproduce the resolver's canonicalization of a colliding second module.
		for i in second_start .. p.a.nodes.len {
			node := p.a.nodes[i]
			if node.kind == .module_decl {
				p.a.set_node(flat.NodeId(i), flat.Node{ ...node, value: 'b.helper' })
			}
		}
		if !main_first {
			p.parse_text('main.v', main_source)
		}
		for i, node in p.a.nodes {
			if node.kind == .import_decl && node.value == 'a.helper' {
				p.a.set_node(flat.NodeId(i), flat.Node{ ...node, value: 'helper' })
			}
		}
		assert p.diagnostics.len == 0, p.diagnostics.str()
		e.prepare_comptime(p.a)!
		mut values := []Value{}
		for node in p.a.nodes {
			if node.kind == .const_field && node.value in ['first', 'second'] {
				values << e.evaluate_comptime(p.a.child(&node, 0), 'main', 'main.v', 0)!
			}
		}
		assert values == [Value(i64(11)), Value(i64(23))]
	}
}

fn test_comptime_preserves_standalone_parser_dotted_imports() {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('main.v', 'module main\nimport outer.helper as source\nconst answer = source.value()\n')
	p.parse_text('helper.v', 'module helper\npub fn value() int { return 37 }\n')
	e.prepare_comptime(p.a)!
	for node in p.a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			result := e.evaluate_comptime(p.a.child(&node, 0), 'main', 'main.v', 0)!
			assert result == Value(i64(37))
			return
		}
	}
	assert false, 'missing constant'
}
