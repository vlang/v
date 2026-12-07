module parser

import v.pref

const parenthesized_if_condition_error = 'the condition of an `if` cannot start with a parenthesized `if` expression; assign it to a variable first'

fn test_if_condition_rejects_leading_parenthesized_if() {
	mut cases := []string{cap: 10}
	for cond in ['(if a { b } else { c })', '((if a { b } else { c }))', '(if a { 1 } else { 2 }) < 2',
		'(if a { b } else { c } && b)', '(\n\tif a {\n\t\tb\n\t} else {\n\t\tc\n\t})'] {
		for header in ['if', 'if b {} else if'] {
			cases << 'fn check_${cases.len}(a bool, b bool, c bool) { ${header} ${cond} {} }\n'
		}
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('rejected_if_conditions.v', cases.join(''))
	assert p.diagnostics.len == cases.len, p.diagnostics.str()
	mut line := 1
	for i, source in cases {
		next_line := line + source.count('\n')
		diagnostic := p.diagnostics[i]
		assert diagnostic.line >= line && diagnostic.line < next_line, '${source}: ${diagnostic}'
		assert diagnostic.message == parenthesized_if_condition_error, '${source}: ${diagnostic}'
		line = next_line
	}
}

fn test_if_condition_error_points_at_nested_if() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('if_parenthesized_if_condition_position.v', 'fn f(a bool) {\n\tif ((if a { true } else { false })) {}\n}\n')
	diagnostics := p.diagnostics
	assert diagnostics.len == 1, diagnostics.str()
	assert diagnostics[0].line == 2
	assert diagnostics[0].column == 7
}

fn test_if_condition_accepts_other_parenthesized_conditions() {
	conditions := ['(a)', '(a && b) || c', '(match a { true { b } else { c } })']
	mut source := 'fn f(a bool, b bool, c bool) {\n'
	for cond in conditions {
		source += '\tif ${cond} {}\n'
	}
	source += '}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('accepted_if_conditions.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.filter(it.kind == .if_expr).len == conditions.len
}

fn test_translated_if_condition_keeps_leading_parenthesized_if() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('if_parenthesized_if_condition_translated.v', '@[translated]\nmodule main\nfn f(a bool, b bool, c bool) { if (if a { b } else { c }) {} }\n')
	diagnostics := p.diagnostics
	assert diagnostics.len == 0, diagnostics.str()
}
