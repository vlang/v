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

// An entry that ends with its line has an empty value, which the parser reports only when the
// braces are surely a map. Otherwise the checker decides: they can be another construct.
fn test_map_entry_without_colon_that_ends_with_its_line() {
	for literal in ["{\n'a'\n'b': 2\n}", "{\n'a': 1\n'b'\n}", "map[string]int{\n'a'\n'b': 2\n}",
		"map[string]int{\n'a'\n}", "{\n...m\n'a'\n}"] {
		mut p := Parser.new(pref.new_preferences())
		a := p.parse_text('missing_value.v', 'fn main() { x := ${literal} }')
		assert p.diagnostics.len == 1, literal + p.diagnostics.str()
		assert p.diagnostics[0].message == 'expected `:` after map key'
		assert a.nodes.any(it.kind == .map_init), literal
	}
	for literal in ["{\n'a'\n'b'\n}", '{\nf()\nf()\n}', '{\nx == 1\nx == 2\n}'] {
		mut p := Parser.new(pref.new_preferences())
		a := p.parse_text('no_values.v', 'fn main() { println(${literal}) }')
		assert p.diagnostics.len == 0, literal + p.diagnostics.str()
		assert a.nodes.any(it.kind == .map_init && it.children_count == 4), literal
	}
	// The checker does not see the entries in a generic function or method, or in a `$for` body.
	for code in ["fn f[T](x T) { println({\n'a'\n}) }", "fn (b Box[T]) f() { println({\n'a'\n}) }",
		'fn main() { \$for f in A.fields { m := {\nf.name\n} } }',
		'fn main() { \$for m in A.methods { println({\nm.name\n}) } }',
		"fn main() { \$for f in A.fields { g := fn () { println({\n'a'\n}) } } }"] {
		mut p := Parser.new(pref.new_preferences())
		p.parse_text('unseen.v', code)
		assert p.diagnostics.len == 1, code + p.diagnostics.str()
		assert p.diagnostics[0].message == 'expected `:` after map key'
	}
	// After the loop the checker decides again.
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('after_loop.v', "fn main() { \$for f in A.fields { println(f.name) } println({\n'a'\n}) }")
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
