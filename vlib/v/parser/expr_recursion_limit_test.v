module parser

import v.pref

fn parse_expr_source(source string, is_fmt bool) &Parser {
	mut prefs := pref.new_preferences()
	prefs.is_fmt = is_fmt
	mut p := Parser.new(prefs)
	p.parse_text('expr_depth_case.v', source)
	return p
}

fn test_nested_expression_recursion_is_bounded() {
	cases := [
		'fn main() { println(' + '('.repeat(5000) + '1' + ')'.repeat(5000) + ') }',
		'fn main() { println(' + '!'.repeat(10000) + 'true) }',
		'fn main() { println(' + '*'.repeat(5000) + 'x) }',
		'fn f(x int) int { return x }\nfn main() { println(' + 'f('.repeat(2000) + '1' + ')'.repeat(2000) + ') }',
	]
	for source in cases {
		p := parse_expr_source(source, false)
		assert p.diagnostics.any(it.message == 'expr level > 100'), p.diagnostics.str()
	}
}

fn test_moderate_expression_nesting_is_accepted() {
	p := parse_expr_source('fn main() { println(' + '('.repeat(20) + '1' + ')'.repeat(20) + ') }',
		false)
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_fmt_bounds_long_infix_chain_without_diagnostics() {
	source := 'fn main() { println(' + '1+'.repeat(20000) + '1) }'
	p := parse_expr_source(source, true)
	assert p.diagnostics.len == 0, p.diagnostics.str()
}
