module parser

import v.pref

// The duplicate-method diagnostic is answered from a per-file map instead of
// a scan over every AST node, so it must still see both declarations of one
// file and must forget them when the same parser moves on to the next file.
fn test_duplicate_methods_are_tracked_per_file() {
	mut p := Parser.new(pref.new_preferences())

	p.parse_text('first.v',
		'struct Foo {}\nfn (f Foo) bar() int {\n\treturn 1\n}\nfn (f Foo) bar() int {\n\treturn 2\n}\nfn (f Foo) baz() {}\n')
	assert p.diagnostics.len == 1, p.diagnostics.str()
	assert p.diagnostics[0].message == 'duplicate method `bar`'
	assert p.diagnostics[0].line == 5

	// The same receiver and method name in another file is that file's own
	// first declaration, not a duplicate of the previous file's.
	p.parse_text('second.v', 'struct Foo {}\nfn (f Foo) bar() int {\n\treturn 3\n}\n')
	assert p.diagnostics.len == 1, p.diagnostics.str()

	// Different receivers with the same method name are distinct methods.
	p.parse_text('third.v',
		'struct A {}\nstruct B {}\nfn (a A) run() {}\nfn (b B) run() {}\nfn run() {}\n')
	assert p.diagnostics.len == 1, p.diagnostics.str()
}
