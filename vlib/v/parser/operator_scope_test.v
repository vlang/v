module parser

import v.pref

fn test_operator_overloads_do_not_collide_across_modules() {
	mut p := Parser.new(pref.new_preferences())
	for name in ['first', 'second'] {
		source := 'module ${name}\nstruct Color {}\nfn (a Color) + (b Color) Color { return a }\n'
		p.parse_text('${name}.v', source)
		assert p.diagnostics.len == 0, p.diagnostics.str()
	}
}

fn test_duplicate_operator_overloads_in_one_file_are_rejected() {
	source := 'struct Color {}\nfn (a Color) + (b Color) Color { return a }\nfn (a Color) + (b Color) Color { return b }\n'
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('duplicate_operator.v', source)
	assert p.diagnostics.len == 1, p.diagnostics.str()
	assert p.diagnostics[0].message == 'cannot duplicate operator overload `+`'
	assert p.diagnostics[0].line == 3
}
