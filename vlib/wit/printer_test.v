module wit

// roundtrip checks that printing and parsing a document gives an equal document.
fn roundtrip(src string) string {
	doc := parse(src) or { panic('${err}\n${src}') }
	printed := doc.str()
	reparsed := parse(printed) or { panic('${err}\n${printed}') }
	assert reparsed == doc, printed
	assert reparsed.str() == printed
	return printed
}

// The AST comparison ignores positions, but nothing else.
fn test_ast_comparison() {
	doc := fn (src string) WitDoc {
		return parse('package p:q; ${src}') or { panic(err) }
	}
	a := doc('interface i { f: func() -> result<u32>; }')
	assert a == doc('\n\ninterface   i { f: func() -> result<u32>; }')
	assert a != doc('interface i { f: func() -> result<u32, string>; }')
	assert a != doc('interface i { f: func() -> result; }')
	assert a != doc('interface i { f: async func() -> result<u32>; }')
	assert a != doc('interface i { @unstable(feature = x) f: func() -> result<u32>; }')
}

fn test_types() {
	for typ in ['result', 'result<u32>', 'result<_, u32>', 'result<u32, string>', 'future', 'stream',
		'future<u8>', 'stream<u8>', 'list<u8>', 'list<u8, 4>', 'tuple<u32>', 'tuple<u32, r>', 'own<r>',
		'borrow<r>', 'option<option<r>>', 'map<string, u32>', 'error-context', '%string', 'r'] {
		printed := roundtrip('package p:q; interface i { type t = ${typ}; }')
		assert printed.contains('type t = ${typ};'), printed
	}
}

fn test_include() {
	printed := roundtrip('package p:q;
world a { import x: func(); import y: func(); }
world b { include a with { y as z, x as w } export q: func(); }
world c { @unstable(feature = f) include wasi:cli/imports@0.2.8; }')
	assert printed.contains('\tinclude a with { y as z, x as w }\n')
	assert printed.contains('\t@unstable(feature = f)\n\tinclude wasi:cli/imports@0.2.8;\n')
}

fn test_world() {
	printed := roundtrip('package p:q@1.0.0;
use wasi:io/poll@0.2.8 as io;
use t;
@since(version = 1.0.0)
world w {
	use t.{pt, pt as pt2};
	@since(version = 1.0.0)
	type n = u32;
	resource res { @unstable(feature = f) m: func(); }
	@since(version = 1.0.0) @deprecated(version = 1.0.0)
	import a: interface { @unstable(feature = f) f: func(p: n); use t.{pt}; }
	@unstable(feature = z)
	export f: async func() -> n;
	export b: interface {}
	import foo:bar/baz@1.0.0;
	import t;
}')
	assert printed.contains('\t@since(version = 1.0.0)\n\t@deprecated(version = 1.0.0)\n\timport a: interface {\n\t\t@unstable(feature = f)\n\t\tf: func(p: n);\n')
	assert !printed.contains('interface w')
	assert printed.contains('\t@unstable(feature = z)\n\texport f: async func() -> n;\n')
	assert printed.contains('\timport foo:bar/baz@1.0.0;\n')
}

fn test_keywords_are_escaped() {
	printed := roundtrip('package %use:%interface@1.0.0;
interface %record {
	record %type { %func: u32, %a: %list }
	enum %list { %enum, %string }
	flags %flags { %static }
	variant %variant { %result(%type), %own }
	resource %resource { %constructor: func(%as: borrow<%resource>); }
	%import: func() -> %type;
}
interface b { use %record.{%type as %with}; use a:%world/%package.{%func}; }
world %world { import %record; export %export: func(); include %type with { %async as %from } }')
	assert printed.contains('%constructor: func(%as: borrow<%resource>);')
	assert !printed.contains('%a:')
}

fn test_items() {
	printed := roundtrip('package p:q@1.2.3;
interface i {
	record empty {}
	flags none {}
	resource a;
	resource b {}
	resource c { constructor(); constructor(x: u32) -> result<c>; s: static async func(x: c) -> c; }
	variant v { x(list<u8>), y }
	use j.{};
}')
	assert printed.contains('\t\ts: static async func(x: c) -> c;\n')
}
