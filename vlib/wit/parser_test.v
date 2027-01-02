module wit

fn expect_parse_error(src string, code string) {
	parse(src) or {
		assert err is WitError
		assert err.msg().contains(' ${code}: '), '${src}: ${err}'
		return
	}
	assert false, 'expected ${code} for ${src}'
}

fn interface_items(body string) []WitItem {
	doc := parse('package p:q; interface i { ${body} }') or { panic('${err}: ${body}') }
	return doc.interfaces[0].items
}

fn test_comments() {
	doc := parse('// é\npackage p:q; /* a /* nested */ b */\n/// docs\ninterface i { /**/ }') or {
		panic(err)
	}
	assert doc.interfaces.len == 1
	expect_parse_error('package p:q; /* open', 'error_syntax')
	expect_parse_error('package p:q; /* /* */', 'error_syntax')
}

fn test_versions() {
	doc := parse('package p:q@1.0.0-rc.1+build.5;
use wasi:io/poll@0.2.8 as io;
interface i { use a:b/c@1.0.0-rc.1.{t}; }
world w { import foo:bar/baz@1.0.0; export wasi:cli/run@0.2.0; include a:b/w@2.0.0; }') or {
		panic(err)
	}
	assert doc.package.version == '1.0.0-rc.1+build.5'
	assert doc.uses[0].path.version == '0.2.8'
	assert doc.uses[0].local_name() == 'io'
	use_ := doc.interfaces[0].items[0].use_ or { panic('no use') }
	assert use_.path == WitPath{
		namespace: 'a'
		package:   'b'
		name:      'c'
		version:   '1.0.0-rc.1'
	}
	path := doc.worlds[0].imports[0].path or { panic('no path') }
	assert path.str() == 'foo:bar/baz@1.0.0'
	export := doc.worlds[0].exports[0].path or { panic('no path') }
	assert export.str() == 'wasi:cli/run@0.2.0'
	assert doc.worlds[0].includes[0].path.str() == 'a:b/w@2.0.0'
}

fn test_world_items() {
	doc := parse('package p:q;
world w {
	use t.{pt as p};
	type n = u32;
	record r { a: n }
	resource res { m: func(); }
	import f: async func(x: p) -> n;
	export api: interface { use t.{pt}; g: func(); }
}') or { panic(err) }
	w := doc.worlds[0]
	assert doc.interfaces.len == 0
	assert w.items.map(it.kind) == [.use, .type_alias, .record, .resource]
	f := w.imports[0].func or { panic('no function') }
	assert f.is_async && f.params.len == 1
	api := w.exports[0].inline or { panic('no interface') }
	assert api.items.len == 2
}

fn test_trailing_commas() {
	items := interface_items('f: func(x: u32,) -> tuple<u32,>; record r { a: u32, } flags fl { a, }
	enum e { a, } variant v { a(u32), } use j.{a, b as c,};')
	assert items.len == 6
	f := items[0].func or { panic('no function') }
	assert f.results[0].str() == 'tuple<u32>'
}

fn test_functions() {
	items := interface_items('a: async func(); resource r {
		constructor(x: u32) -> result<r, string>;
		%constructor: func();
		s: static async func();
	}')
	a := items[0].func or { panic('no function') }
	assert a.is_async
	r := items[1].resource or { panic('no resource') }
	assert r.methods[0].is_constructor && r.methods[0].results.len == 1
	assert !r.methods[1].is_constructor && r.methods[1].name == 'constructor'
	assert r.methods[2].is_static && r.methods[2].is_async
}

// Escaped identifiers are the same name as unescaped ones, but never a keyword.
fn test_escaped_identifiers() {
	items := interface_items('type %foo = %u32; type t = u32; %record: func(%type: foo);')
	foo := items[0].type_def or { panic('no alias') }
	assert foo.name == 'foo'
	assert foo.typ == named_type('u32')
	t := items[1].type_def or { panic('no alias') }
	assert t.typ == prim_type('u32')
	f := items[2].func or { panic('no function') }
	assert f.name == 'record' && f.params[0].name == 'type'
}

fn test_syntax_errors() {
	for body in ['f: func(x: u32 y: u32);', 'record r { a: u32 b: u32 }', 'enum e { a b }',
		'enum e { a; b }', 'f: (x: u32) -> u32;', 'f: func()', 'f: func(), g: func();',
		'f: func() -> (u32, u32);', 'f: func() -> (a: u32);', 'type t = (u32);', 'type t = list;',
		'type t = option;', 'type t = own<u32>;', 'record record { a: u32 }', 'f: func(string: u32);',
		'@since f: func();', '@other(version = 1.0.0) f: func();', 'f: static func();', 'use j;',
		'f: func(,);', ';', 'type t = list<u8, 99999999999>;'] {
		expect_parse_error('package p:q; interface i { ${body} }', 'error_syntax')
	}
	expect_parse_error('package p:q; interface i {', 'error_syntax')
	expect_parse_error('package p:q; world w { foo; }', 'error_syntax')
	expect_parse_error('package p:q; world w { include a with { b }; }', 'error_syntax')
	expect_parse_error('package p:q; package p:r;', 'error_unsupported')
}

fn test_malformed_identifiers() {
	for name in ['a_b', 'x--y', '%%a', '1z', 'a-', 'aB', 'a-1b', '%', '%_'] {
		expect_parse_error('package p:q; interface i { ${name}: func(); }', 'error_invalid_identifier')
	}
}

fn test_unsupported_syntax() {
	expect_parse_error('package a:b { interface i {} }', 'error_unsupported')
	expect_parse_error('package a:b; package c:d { interface i {} }', 'error_unsupported')
	expect_parse_error('package a:b:c;', 'error_unsupported')
	expect_parse_error('package a:b/c;', 'error_unsupported')
}

fn test_type_nesting_limit() {
	nested := fn (depth int) string {
		return 'package p:q; interface i { type t = ${'list<'.repeat(depth - 1)}u8${'>'.repeat(depth - 1)}; }'
	}
	doc := parse(nested(max_type_depth)) or { panic(err) }
	validate(doc) or { panic(err) }
	reparsed := parse(doc.str()) or { panic(err) }
	assert reparsed == doc
	expect_parse_error(nested(max_type_depth + 1), 'error_nesting_too_deep')
	expect_parse_error(nested(100_000), 'error_nesting_too_deep')
}
