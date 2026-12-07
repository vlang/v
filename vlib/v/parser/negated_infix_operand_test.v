module parser

import os
import v.pref

fn parse_diagnostics(name string, source string) []string {
	root := os.join_path(os.vtmp_dir(), 'negated_infix_operand_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, '${name}.v')
	os.write_file(path, 'module main\nfn main() {\n${source}\n}\n') or { panic(err) }
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(path)
	return p.diagnostics.map(it.message)
}

// V 0.5.2 accepts a negated right operand after a binary minus, and rejects only a literal
// that is negated twice.
fn test_negated_right_operand_of_minus_is_accepted() {
	expressions := ['5 - -a', 'c - -1.2', 'a - - b', '5 - - 3', '-a - -b', 'a - (-b)', 'x - -y - -y',
		'5 - - - a', '5 - (-(5))', 'x - -y']
	mut source := 'module main\nfn main() {\n'
	for expr in expressions {
		source += '\t_ = ${expr}\n'
	}
	source += '}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('negated_infix_operand_accepted.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.filter(it.kind == .assign).len == expressions.len
}

fn test_minus_control_expressions_are_accepted() {
	for expr in ['- -5', "'\${a - -b}'", 'x-y'] {
		diagnostics := parse_diagnostics('accepted', '_ = ${expr}')
		assert diagnostics.len == 0, '`${expr}`: ${diagnostics}'
	}
}

fn test_postfix_decrement_still_parses() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('decrement.v', 'module main\nfn main() {\nmut x := 1\nx--\n_ = x--y\n}\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_literal_negated_twice_is_rejected() {
	expressions := ['5 - - -5', '5 - -(3)', '5 - - (((-5)))', '5.0 - -(1.2)']
	mut source := 'module main\n'
	for i, expr in expressions {
		source += 'fn check_${i}() {\n_ = ${expr}\n}\n'
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('negated_infix_operand_rejected.v', source)
	assert p.diagnostics.len == expressions.len, p.diagnostics.str()
	for i, expr in expressions {
		diagnostic := p.diagnostics[i]
		assert diagnostic.line == 3 + i * 3, '`${expr}`: ${diagnostic}'
		assert diagnostic.message == 'invalid expression: unexpected token `-`', '`${expr}`: ${diagnostic}'
	}
}
