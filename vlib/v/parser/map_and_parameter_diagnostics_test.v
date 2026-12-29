module parser

import v.pref

fn test_map_key_requires_colon_and_recovers_at_the_value() {
	for literal in ["{'a' 1, 'b': 2}", "map[string]int{'a' 1, 'b': 2}"] {
		mut p := Parser.new(pref.new_preferences())
		a := p.parse_text('missing_colon.v', 'fn main() { println(${literal}) }')
		assert p.diagnostics.len == 1, p.diagnostics.str()
		assert p.diagnostics[0].message == 'expected `:` after map key'
		assert a.nodes.any(it.kind == .map_init && it.children_count == 4)
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('spread.v', "fn main() { a := {'a': 1}; println({...a, 'b': 2}) }")
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_struct_keyword_as_parameter_name() {
	for params in ['struct int', 'a, struct int'] {
		for is_fmt in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.is_fmt = is_fmt
			mut p := Parser.new(prefs)
			p.parse_text('params.v', 'fn f(${params}) {}')
			if is_fmt {
				assert p.diagnostics.len == 0, p.diagnostics.str()
			} else {
				assert p.diagnostics.len == 1, p.diagnostics.str()
				assert p.diagnostics[0].message == 'unexpected keyword `struct`, expecting name'
			}
		}
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('valid.c.v', 'fn C.use_lock(lock voidptr)\nfn f(type int, shared int) {}')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}
