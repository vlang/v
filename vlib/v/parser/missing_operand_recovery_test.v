module parser

import v.pref

fn test_stray_tokens_cannot_fill_a_missing_operand() {
	for token, statement in {
		'=':  "println(Aa{name: = 'v'})"
		':=': 'a := := f()'
		':':  'a := :\nprintln(a)'
		'==': 'if == { println(1) }'
		']':  'return ]'
		')':  'assert )'
	} {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('operand.v', 'fn main() {\n${statement}\n}\n')
		assert p.diagnostics.len > 0, statement
		assert p.diagnostics[0].line == 2
		assert p.diagnostics[0].message == 'invalid expression: unexpected token `${token}`'
	}
}

fn test_valid_delimiters_and_equality_after_operands() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('operand.v', "fn main() {\nitems := {'a': [1, 2]}\nassert (items['a'][0] == 1)\n}\n")
	assert p.diagnostics.len == 0, p.diagnostics.str()
}

fn test_trailing_comma_in_cast_and_dump() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('trailing_comma.v', 'fn main() {\nprintln(u8(1,),)\ndump(1,)\na := f64(\n2,\n)\ndump(\na,\n)\n}\n')
	assert p.diagnostics.len == 0, p.diagnostics.str()
}
