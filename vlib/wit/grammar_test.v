module wit

import os

const tmp_dir = os.join_path(os.vtmp_dir(), 'wit_grammar_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(tmp_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(tmp_dir) or {}
}

fn grammar_roundtrip(src string) string {
	doc := parse(src) or { panic(err) }
	printed := doc.str()
	doc2 := parse(printed) or { panic('reparse failed: ${err}\n${printed}') }
	assert doc2 == doc, printed
	p2 := doc2.str()
	assert p2 == printed, 'print must be stable'
	return printed
}

fn grammar_codegen_compiles(name string, src string) string {
	doc := parse(src) or { panic(err) }
	gen := doc.to_v() or { panic(err) }
	path := os.join_path(tmp_dir, '${name}.v')
	os.write_file(path, gen) or { panic(err) }
	res := os.exec([@VEXE, '-check', path])
	assert res.exit_code == 0, res.output
	return gen
}

fn test_grammar_resource_roundtrip() {
	src := 'package p:q;

interface i {
	resource file {
		constructor(path: string);
		read: func() -> string;
		make: static func() -> u32;
	}
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('constructor(path: string);')
	assert printed.contains('static')
	gen := grammar_codegen_compiles('resource', src)
	assert gen.contains('pub struct File')
}

fn test_grammar_async_surface() {
	src := 'package p:q;

interface i {
	a: func() -> future<string>;
	b: func() -> stream<u8>;
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('future<string>')
	gen := grammar_codegen_compiles('async', src)
	assert gen.contains('pub fn a')
	assert gen.contains('pub fn b')
}

fn test_grammar_map() {
	src := 'package p:q;

interface i {
	m: func() -> map<string, u32>;
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('map<string, u32>')
	gen := grammar_codegen_compiles('map', src)
	assert gen.contains('pub fn m')
}

fn test_grammar_use() {
	src := 'package p:q;

interface base {
	type x = u32;
}

interface derived {
	use base.{x};
	y: func(a: x) -> u32;
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('use base.{x};')
	gen := grammar_codegen_compiles('use', src)
	// single-file codegen: both interfaces land in one namespace
	assert gen.contains('pub type X_ = u32')
	assert gen.contains('pub fn y(a X_) u32')
}

fn test_grammar_use_as() {
	src := 'package p:q;

interface base {
	type x = u32;
}

interface derived {
	use base.{x as y};
	z: func(a: y) -> u32;
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('use base.{x as y};')
	gen := grammar_codegen_compiles('use_as', src)
	assert gen.contains('pub type Y_ = X_')
	assert gen.contains('pub fn z(a Y_) u32')
}

fn test_grammar_world_roundtrip() {
	src := 'package example:demo@0.1.0;

world app {
	import log: func(msg: string);
	export run: func() -> u32;
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('import log: func(msg: string);')
	assert printed.contains('export run: func() -> u32;')
	gen := grammar_codegen_compiles('world', src)
	assert gen.contains('pub fn log(msg string) {')
	assert gen.contains('pub fn run() u32 {')
}

fn test_grammar_include_roundtrip() {
	src := 'package p:q;

world base {
	import x: func() -> u32;
	export y: func() -> u32;
}

world derived {
	include base;
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('include base;')
	grammar_codegen_compiles('include', src)
	validate(parse(src) or { panic(err) }) or { panic(err) }
}

fn test_grammar_include_with_roundtrip() {
	src := 'package p:q;

world base {
	import x: func() -> u32;
}

world derived {
	include base with { x as renamed }
}
'
	printed := grammar_roundtrip(src)
	assert printed.contains('include base with { x as renamed }')
	grammar_codegen_compiles('include_with', src)
	validate(parse(src) or { panic(err) }) or { panic(err) }
}

fn test_grammar_attrs_roundtrip() {
	src := 'package p:q@0.2.0;

@since(version = 0.1.0)
interface i {
	@since(version = 0.1.0)
	@deprecated(version = 0.2.0)
	old: func() -> u32;
}
'
	doc := parse(src) or { panic(err) }
	printed := doc.str()
	assert printed.contains('@since(version = 0.1.0)')
	assert printed.contains('@deprecated(version = 0.2.0)')
	grammar_roundtrip(src)
	gen := grammar_codegen_compiles('attrs', src)
	assert gen.contains('pub fn old')
}
