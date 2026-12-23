module parser

import v.pref

fn test_if_guard_accepts_parenthesized_optional_dereferences() {
	expressions := ['*value', '(*value)', '(((*value)))', '(*holder.get())']
	mut source := 'fn main() {\n'
	for expr in expressions {
		source += '\tif item := ${expr} { _ = item }\n'
	}
	source += '}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('if_guard_parenthesized_deref.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	assert a.nodes.filter(it.kind == .if_expr).len == expressions.len
}

fn test_if_guard_rejects_other_parenthesized_expression_shapes() {
	mut cases := []string{cap: 5}
	for expr in ['(values[0])', '(maybe())', '(value)', '(!value)', '(&value)'] {
		cases << 'fn check_${cases.len}() { if item := ${expr} { _ = item } }\n'
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('if_guard_parenthesized_invalid.v', cases.join(''))
	message := 'if guard condition expression is illegal, it should return an Option'
	mut offset := 0
	for source in cases {
		next_offset := offset + source.len
		assert p.diagnostics.any(it.message == message && it.pos.offset >= offset
			&& it.pos.offset < next_offset), '${source}: ${p.diagnostics}'
		offset = next_offset
	}
}
