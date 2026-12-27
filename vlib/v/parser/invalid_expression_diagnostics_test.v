module parser

import v.pref

// test_malformed_expressions_report_parse_errors checks that unexpected tokens
// which cannot start an expression, missing separators, and malformed type or
// declaration syntax produce parser diagnostics instead of silent `0` nodes.
fn test_malformed_expressions_report_parse_errors() {
	cases := [
		'fn main() { a := (1 + 2)) }',
		'fn main() { a := [1, 2]] }',
		'fn main() { a := 1; b := a == ) }',
		"fn main() { a := ['x']; println(a == )) }",
		'fn f() string { return ) }',
		'fn f() string { return : }',
		"fn main() { mut s := ''; s = () }",
		'fn f(a ...int) int { return a.len }; fn main() { println(f(1, ==, 2)) }',
		"fn main() { println({'a' 1}) }",
		'fn main() { a := := 1 }',
		"struct Aa { name string }; fn main() { println(Aa{ name: = 'v' }) }",
		"struct Aa { name string }; fn main() { println(Aa{ name: : 'v' }) }",
		"fn main() { ['a'] = ['b'] }",
		'struct Aa { x int + }',
		'struct Aa { x ( }',
		'struct Aa { mut mut: x int }',
		'struct Aa { @: x int }',
		'enum Ab { 1 2 }',
		'interface Ii { 3 }',
		'const aa',
		'import os\nmodule main\nfn main() { println(os.args.len) }',
		'const n = 2\nstruct Aa { x [n]int\n y [nint }',
		'struct Aa { x [64 - sizeof(u64]u8 }',
		'fn main() { a := [1, 2]!; println(a == [1, 2]! !) }',
		'struct Aa { m map[]int }',
		'fn f(struct int) int { return 1 }',
		'fn f() struct {}',
		'struct Aa { x ?[int }',
		'const aa = )',
		"fn main() { println('\${)}') }",
		'struct Aa { x int = ) }',
		'struct Aa { x int }; fn main() { println(Aa{ x: ) }) }',
		'enum Ee { a = ) }',
		"fn main() { println({'a': )}) }",
		'type Ss = int | string\nfn main() { a := Ss(1); println(a is ) }',
		'fn main() { a := [1, 2]; println(a[1 +]) }',
		'fn main() { if ) { println(1) } }',
		'fn main() { match ) { 1 {} else {} } }',
		'fn main() { assert ) }',
		'fn main() { x := 1; match x { == { println(1) } else {} } }',
		'fn main() { println([==]) }',
		'fn main() { defer { ) }; println(1) }',
		'fn f() int { return ] }',
		'fn main() { mut a := 1; a = == }',
		'fn main() { if == { println(1) } }',
		'fn main() { a := :; println(a) }',
	]
	mut prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	for i, source in cases {
		p.parse_text('invalid_expr_${i}.v', source)
		assert p.diagnostics.len > 0, 'expected error for: ${source}'
		assert p.diagnostics[0].severity.len == 0, '${source}: ${p.diagnostics.str()}'
		p.diagnostics.clear()
	}
}

// test_valid_comma_less_array_and_multiline_cast_stay_accepted guards the
// parser guards against rejecting intentional V syntax.
fn test_valid_comma_less_array_and_multiline_cast_stay_accepted() {
	source := 'fn main() {\n\ta := [1 2]\n\tb := u64(a.len\n\t)\n\tprintln(a, b)\n}\n'
	mut prefs := pref.new_preferences()
	mut p := Parser.new(prefs)
	p.parse_text('valid_forms.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
}
