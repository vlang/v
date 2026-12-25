module parser

import v.pref

fn test_contextless_rejects_unsupported_declarations() {
	cases := [
		'@[contextless] struct Item {}',
		'@[contextless] type Callback = fn ()',
		'@[contextless: true] fn build() {}',
		'struct Item {}\n@[contextless] fn (a Item) + (b Item) Item { return a }',
	]
	for declaration in cases {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('contextless_invalid.v', '${declaration}\n')
		assert p.diagnostics.any(it.message.contains('@[contextless]')), '${declaration}\n${p.diagnostics}'
	}
}

fn test_contextless_lowers_the_entry_boundary() {
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('contextless.v', '@[contextless]
fn read() int { return 1 }
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	function := a.nodes.filter(it.kind == .fn_decl)[0]
	statements := a.children_of(function)
	assert a.node(statements[0]).kind == .decl_assign
	assert a.node(statements[1]).kind == .expr_stmt
	assert a.node(statements[2]).kind == .defer_stmt
	assert a.node(statements[3]).kind == .return_stmt
}

fn test_contextless_is_kept_by_the_formatter() {
	mut preferences := pref.new_preferences()
	preferences.is_fmt = true
	mut formatter := Parser.new(preferences)
	a := formatter.parse_text('contextless_fmt.v', '@[contextless]
fn read() int { return 1 }
')
	assert formatter.diagnostics.len == 0, formatter.diagnostics.str()
	function := a.nodes.filter(it.kind == .fn_decl)[0]
	statements := a.children_of(function)
	assert statements.len == 1
	assert a.node(statements[0]).kind == .return_stmt
}
