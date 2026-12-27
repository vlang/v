module parser

import v.flat
import v.pref

fn parse_recovery_errors(source string) []Diagnostic {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('missing_operand_recovery_test.v', source)
	assert p.diagnostics.len > 0, 'expected a diagnostic for: ${source}'
	return p.diagnostics
}

fn parse_recovery_source(source string) &flat.FlatAst {
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('missing_operand_recovery_test.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return a
}

// These cases cover the parser recovery cluster where a missing operand or
// stray closing/operator token was previously swallowed as an empty expression
// (and later emitted as `0` or invalid C).
fn test_missing_operand_and_stray_closer_diagnostics() {
	cases := [
		'const aa = )\n',
		'struct Aa {\n\tx int = )\n}\n',
		'struct Aa {\n\tx int\n}\nfn main() {\n\t_ = Aa{x: )}\n}\n',
		'enum Ee {\n\ta = )\n}\n',
		"fn main() {\n\tprintln({'a': )})\n}\n",
		'fn main() {\n\ta := [1, 2]\n\tprintln(a[1 +])\n}\n',
		'fn main() {\n\tif ) {\n\t\tprintln(1)\n\t}\n}\n',
		'fn main() {\n\tmatch ) {\n\t\t1 { println(1) }\n\t\telse { println(2) }\n\t}\n}\n',
		'fn main() {\n\tassert )\n}\n',
		'fn main() {\n\tx := 1\n\tmatch x {\n\t\t== { println(1) }\n\t\telse { println(2) }\n\t}\n}\n',
		'fn main() {\n\tprintln([==])\n}\n',
		'fn main() {\n\tdefer {\n\t\t)\n\t}\n\tprintln(1)\n}\n',
		'fn f() int {\n\treturn ]\n}\n',
		'fn main() {\n\tmut a := 1\n\ta = ==\n\tprintln(a)\n}\n',
		'fn main() {\n\tif == {\n\t\tprintln(1)\n\t}\n}\n',
		'fn main() {\n\ta := :\n\tprintln(a)\n}\n',
		"fn main() {\n\tprintln('\${)}')\n}\n",
	]
	expected_tokens := [')', ')', ')', ')', ')', ']', ')', ')', ')', '==', '==', ')', ']', '==',
		'==', ':', ')']
	for i, source in cases {
		diags := parse_recovery_errors(source)
		message := 'invalid expression: unexpected token `${expected_tokens[i]}`'
		assert diags.any(it.message == message), '${source}\n${diags.str()}'
	}
}

fn test_type_and_parameter_recovery_diagnostics() {
	cases := [
		'struct Aa {\n\tx ?[int\n}\n',
		'struct Aa {\n\tm map[]int\n}\n',
		'type Foo = map[]string\n',
		'type Ss = int | string\nfn main() {\n\ta := Ss(1)\n\tprintln(a is )\n}\n',
		'fn f() struct {\n}\n',
		'fn f(struct int) int {\n\treturn 1\n}\n',
		'fn f(for int) int {\n\treturn 1\n}\n',
	]
	messages := [
		'expected `]` to close array type',
		'map key type is missing: use `map[KeyType]ValueType`',
		'map key type is missing: use `map[KeyType]ValueType`',
		'expected type after `is`',
		'anonymous `struct` type cannot be used as a function return type',
		'cannot use keyword `struct` as a variable name',
		'cannot use keyword `for` as a variable name',
	]
	for i, source in cases {
		diags := parse_recovery_errors(source)
		assert diags.any(it.message == messages[i]), '${source}\n${diags.str()}'
	}
}

fn test_valid_nearby_syntax_still_parses() {
	sources := [
		'struct Aa {\n\tx ?[2]int\n\tm map[string]int\n\td int = 1\n}\n',
		'type Foo = map[string]int\n',
		'type Bar = struct {\n\tx int\n}\n',
		'fn f(type int, lock []int, select int) int {\n\treturn type\n}\n',
		"fn main() {\n\ta := [1, 2]\n\tprintln(a[1], {'a': 2}, '\${a}')\n\tassert a[0] == 1\n\tif a.len == 2 {\n\t\tmatch a[0] {\n\t\t\t1 { println('one') }\n\t\t\telse { println('other') }\n\t\t}\n\t}\n}\n",
	]
	for source in sources {
		_ := parse_recovery_source(source)
	}
}
