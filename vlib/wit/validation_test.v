module wit

fn expect_valid(src string) {
	doc := parse(src) or { panic('${err}\n${src}') }
	validate(doc) or { panic('${err}\n${src}') }
}

fn expect_validate_error(src string, code string) {
	doc := parse(src) or { panic('${err}\n${src}') }
	validate(doc) or {
		assert err is WitError
		assert err.msg().contains(' ${code}: '), 'expected ${code}, got: ${err.msg()}'
		return
	}
	panic('expected ${code}, validation passed for ${src}')
}

// Features can be used before the version that introduced them, and by items without a gate.
fn test_validate_gates() {
	expect_valid('package p:q@0.3.0;

@since(version = 0.2.0)
interface a {
	type x = u32;
}

@since(version = 0.1.0)
interface b {
	use a.{x};
	y: func() -> x;
}

interface c {
	use a.{x};
	@unstable(feature = fast)
	@deprecated(version = 0.4.0)
	z: func() -> x;
}
')
	expect_validate_error('package p:q@0.3.0; interface a { @since(version = 0.3.1) f: func(); }', 'error_invalid_attribute')
	expect_validate_error('package p:q; interface a { @since(version = 0.3.1) f: func(); }', 'error_invalid_attribute')
	expect_validate_error('package p:q@1.0.0; interface a { @deprecated(version = 0.3.1) f: func(); }', 'error_invalid_attribute')
	expect_validate_error('package p:q@1.0.0; interface a { @since(version = 1) f: func(); }', 'error_invalid_version')
}

fn test_validate_unknown_interface_use() {
	expect_validate_error('package p:q;

interface b {
	use nope.{x};
}
', 'error_unknown_interface')
}

fn test_validate_unresolved_use() {
	expect_validate_error('package p:q;

interface base {
	x: func() -> u32;
}

interface derived {
	use base.{missing};
}
', 'error_unresolved_use')
}

fn test_validate_not_a_resource() {
	expect_validate_error('package p:q;

interface i {
	type handle = u32;
	take: func(h: own<handle>) -> u32;
}
', 'error_not_a_resource')
}

fn test_validate_duplicate_constructor() {
	expect_validate_error('package p:q;

interface i {
	resource r {
		constructor(a: u32);
		constructor(b: u32);
	}
}
', 'error_duplicate_constructor')
}

fn test_validate_static_takes_resource() {
	expect_valid('package p:q;

interface i {
	resource r {
		merge: static func(x: r, y: borrow<r>) -> r;
	}
}
')
}

fn test_validate_containers_ok() {
	src := 'package p:q;

interface i {
	resource handle {
		constructor();
	}
	a: func() -> future<string>;
	b: func() -> stream<u8>;
	m: func() -> map<string, u32>;
	t: func(h: borrow<handle>) -> own<handle>;
}
'
	doc := parse(src) or { panic(err) }
	validate(doc) or { panic(err) }
}

fn test_validate_unknown_include() {
	expect_validate_error('package p:q;

world base {
	import x: func() -> u32;
}

world derived {
	include missing;
}
', 'error_unknown_include')
}

fn test_validate_unresolved_include_item() {
	expect_validate_error('package p:q;

world base {
	import x: func() -> u32;
}

world derived {
	include base with { nope as renamed }
}
', 'error_unresolved_include')
}

fn test_validate_bad_package_version() {
	expect_validate_error('package p:q@1.0;

interface i {
	f: func() -> u32;
}
', 'error_invalid_package_version')
}

fn test_validate_multi_interface_ok() {
	src2 := 'package example:demo@0.1.0;

@since(version = 0.1.0)
interface types {
	resource handle {
		constructor();
		read: func() -> string;
		make: static func() -> u32;
	}
	take: func(h: own<handle>) -> u32;
}

@since(version = 0.1.0)
interface api {
	use types.{handle};
	go: func() -> handle;
}

world app {
	export api;
}
'
	doc := parse(src2) or { panic(err) }
	validate(doc) or { panic(err) }
}

fn test_validate_use_alias_ok() {
	src := 'package p:q;

interface base {
	type number = u32;
}

interface api {
	use base.{number as count};
	f: func(x: count) -> count;
}
'
	doc := parse(src) or { panic(err) }
	validate(doc) or { panic(err) }
	// the generated bindings must resolve the alias instead of voidptr
	gen := doc.to_v() or { panic(err) }
	assert gen.contains('pub type Count = Number'), gen
	assert gen.contains('pub fn f(x Count) Count'), gen
	assert !gen.contains('voidptr'), gen
}

fn test_validate_use_of_func_is_an_error() {
	for use in ['x', 'x as y'] {
		expect_validate_error('package p:q;

interface base {
	x: func() -> u32;
}

interface api {
	use base.{${use}};
}
', 'error_not_a_type')
	}
}

fn test_validate_absent_result_payload_ok() {
	src := 'package p:q;

interface api {
	f: func() -> result<_, string>;
	g: func() -> result<u32>;
	h: func() -> result;
}
'
	doc := parse(src) or { panic(err) }
	validate(doc) or { panic(err) }
}

// `_` is only valid as the first argument of a result with an error type.
fn test_underscore_is_not_a_type() {
	for typ in ['_', 'result<_>', 'result<u32, _>', 'result<_, _>', 'list<_>'] {
		if _ := parse('package p:q; interface i { f: func(x: ${typ}); }') {
			assert false, typ
		}
	}
}

fn test_validate_valid_documents() {
	for src in [
		// external interfaces
		'interface i { use wasi:io/poll@0.2.8.{pollable}; f: func(x: borrow<pollable>) -> pollable; }',
		'world w { import foo:bar/baz@1.0.0; export foo:bar/baz@1.0.0; include wasi:cli/imports@0.2.8; }',
		'use wasi:io/poll@0.2.8; use wasi:io/streams@0.2.8 as s; world w { import poll; import s; }',
		// resources through aliases and `use`
		'interface i { resource a; type b = a; type c = b; f: func(x: borrow<c>, y: own<c>); }
		interface j { use i.{c as d}; f: func(x: borrow<d>); }',
		// declarations after their first use
		'interface i { f: func(x: count); use j.{number as count}; } interface j { type number = u32; }',
		// the same names in different scopes
		'interface i { type t = u32; f: func(); } interface j { record t { x: u32 } f: func(); }
		world w { import f: func(x: u32); export f: func(x: u32); import i: interface { type t = u8; } import i; }',
		// a resource can take types that contain it
		'interface i { record r { a: own<res> } resource res { constructor(r: r); m: func(x: r); } }',
		'interface i { resource r { constructor() -> result<r, string>; %constructor: func(); } }',
		// types of worlds
		'interface i { type t = u32; } world w { use i.{t}; record r { x: t } import f: func(x: r); }',
		// includes
		'world a { import x: func(); import i; } world b { import i; include a with { x as y } import x: func(); } interface i {}',
		'use i as j; interface i { type t = u32; } interface k { use j.{t}; f: func(x: t); } world w { import j; }',
	] {
		expect_valid('package p:q;\n${src}')
	}
	for version in ['1.0.0-rc.1+build.5', '0.3.0-rc-2025-09-16', '1.2.3-alpha.1'] {
		expect_valid('package p:q@${version}; interface i { type t = u32; } interface j { use p:q/i@${version}.{t}; }')
	}
}

fn test_validate_invalid_documents() {
	for src, code in {
		// names are only visible in their scope
		'interface i { type t = u32; } interface j { f: func(x: t); }':                            'error_unknown_type'
		'interface i { type t = u32; } world w { import f: func(x: t); }':                         'error_unknown_type'
		'interface i { type t = u32; } interface j { use i.{t as u}; f: func(x: t); }':            'error_unknown_type'
		'world w { type t = u32; import i: interface { f: func(x: t); } }':                        'error_unknown_type'
		'interface i { use i2:x/types.{xx}; f: func(x: yy); } interface types { type yy = u32; }': 'error_unknown_type'
		'interface i { f: func(x: f); }':                                                          'error_not_a_type'
		// unknown interfaces and worlds
		'world w { import nope; }':                                                                'error_unknown_interface'
		'world w { export w; }':                                                                   'error_unknown_interface'
		'use nope as i; interface j {}':                                                           'error_unknown_interface'
		'world w { include i; } interface i {}':                                                   'error_unknown_include'
		'world a { import i; } world b { include a with { i as j } } interface i {}':              'error_unresolved_include'
		// duplicate names
		'world w { export f: func(); export f: func(); }':                                         'error_duplicate_name'
		'interface i {} world w { import i; import i; }':                                          'error_duplicate_name'
		'world w { type f = u32; import f: func(); }':                                             'error_duplicate_name'
		'world a { import f: func(); } world w { include a; import f: func(); }':                  'error_duplicate_name'
		'interface i {} world i {}':                                                               'error_duplicate_name'
		'use i as j; interface i {} interface j {}':                                               'error_duplicate_name'
		'interface i { enum e { a, a } }':                                                         'error_duplicate_name'
		'interface i { flags e { a, a } }':                                                        'error_duplicate_name'
		'interface i { variant e { a, a(u32) } }':                                                 'error_duplicate_name'
		'interface i { record e { a: u32, a: u32 } }':                                             'error_duplicate_name'
		'interface i { f: func(a: u32, a: u32); }':                                                'error_duplicate_name'
		'interface i { f: func(); %f: func(); }':                                                  'error_duplicate_name'
		'interface i { type t = u32; t: func(); }':                                                'error_duplicate_name'
		'interface i { type t = u32; } interface j { use i.{t as u}; type u = u8; }':              'error_duplicate_name'
		'interface i { resource r { m: func(self: u32); } }':                                      'error_duplicate_name'
		// cycles
		'interface i { type a = b; type b = list<a>; }':                                           'error_cyclic_type'
		'interface i { record a { x: option<a> } }':                                               'error_cyclic_type'
		'interface i { use j.{x}; type y = u32; } interface j { use i.{y}; type x = u32; }':       'error_cyclic_dependency'
		'world a { include b; } world b { include a; }':                                           'error_cyclic_dependency'
		// types
		'interface i { enum e {} }':                                                               'error_empty_type'
		'interface i { variant v {} }':                                                            'error_empty_type'
		'interface i { type t = list<u8, 0>; }':                                                   'error_empty_type'
		'interface i { type t = map<list<u8>, u8>; }':                                             'error_invalid_map_key'
		'interface i { resource r; record a { x: borrow<r> } f: func() -> option<a>; }':           'error_borrow_in_result'
		'interface i { resource r { constructor() -> r; } }':                                      'error_invalid_constructor'
		'interface i { resource r { constructor() -> result<u32>; } }':                            'error_invalid_constructor'
	} {
		expect_validate_error('package p:q;\n${src}', code)
	}
	for version in ['1.0', '01.2.3', '1.0.0-01', '1.0.0.1'] {
		expect_validate_error('package p:q@${version};', 'error_invalid_package_version')
	}
	expect_validate_error('package p:q; world w { import a:b/c@1.0; }', 'error_invalid_version')
}

// One file of a package can refer to the other files.
fn test_validate_partial() {
	doc := parse('interface i { use types.{t}; f: func(x: t); } world w { import other; include base; }') or {
		panic(err)
	}
	validate(doc, partial: true) or { panic(err) }
	if _ := validate(doc) {
		assert false
	}
	invalid := parse('interface i { use types.{t}; f: func(x: u); }') or { panic(err) }
	if _ := validate(invalid, partial: true) {
		assert false
	}
}

fn error_position(src string) (string, int, int) {
	doc := parse(src) or {
		if err is WitError {
			return err.code, err.line, err.column
		}
		return '', 0, 0
	}
	validate(doc) or {
		if err is WitError {
			return err.code, err.line, err.column
		}
	}
	return '', 0, 0
}

fn test_errors_have_positions() {
	for src, expected in {
		'package p:q;\ninterface i {\n\tf: func(x: nope);\n}':             'error_unknown_type 3 13'
		'package p:q;\ninterface i {\n\tenum e { a, b,\n\t\ta }\n}':       'error_duplicate_name 4 3'
		'package p:q;\ninterface i {\n\tf: (x: u32);\n}':                  'error_syntax 3 5'
		'package p:q;\n/* a\n */ interface i { /* /* */':                  'error_syntax 3 19'
		'package p:q;\ninterface i { a_b: func(); }':                      'error_invalid_identifier 2 15'
		'package p:q;\nworld w {\n\timport f: func();\n\timport nope;\n}': 'error_unknown_interface 4 9'
	} {
		code, line, column := error_position(src)
		assert '${code} ${line} ${column}' == expected, src
	}
	parse('package p:q;\n$') or {
		assert err.msg() == '2:1: error_syntax: unexpected character `$`'
		return
	}
	assert false
}
