module wit

import os

const tmp_dir = os.join_path(os.vtmp_dir(), 'wit_gen_v_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir_all(tmp_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(tmp_dir) or {}
}

// generate returns the V code for a document, and checks that V accepts it.
fn generate(name string, src string) string {
	doc := parse('package p:q;\n${src}') or { panic('${err}\n${src}') }
	validate(doc) or { panic('${err}\n${src}') }
	gen := doc.to_v() or { panic('${err}\n${src}') }
	path := os.join_path(tmp_dir, '${name}.v')
	os.write_file(path, gen) or { panic(err) }
	res := os.exec([@VEXE, '-check', path])
	assert res.exit_code == 0, '${res.output}\n${gen}'
	return gen
}

fn expect_lines(gen string, lines ...string) {
	for line in lines {
		assert '\n${gen}\n'.contains('\n${line}\n'), '`${line}` is not in:\n${gen}'
	}
}

fn test_primitive_types() {
	gen := generate('prims', 'interface api {
	f: func(a: s8, b: s16, c: s32, d: s64, e: u8, g: u16, h: u32, i: u64, j: f32, k: f64, l: char, m: bool, n: string);
}')
	expect_lines(gen, 'pub fn f(a i8, b i16, c i32, d i64, e u8, g u16, h u32, i u64, j f32, k f64, l rune, m bool, n string) {')
}

fn flags_of(count int) string {
	return []string{len: count, init: 'x${index}'}.join(', ')
}

// The representation of flags is the smallest unsigned integer that has enough bits.
fn test_flags() {
	gen := generate('flags', 'interface api {
	flags f8 { ${flags_of(8)} }
	flags f9 { ${flags_of(9)} }
	flags fl17 { ${flags_of(17)} }
	flags fl32 { ${flags_of(32)} }
	flags fl64 { ${flags_of(64)} }
	flags none {}
	f: func(x: fl64) -> f8;
}')
	expect_lines(gen, 'pub type F8 = u8', 'pub const f8_x7 = F8(0x80)', 'pub type F9 = u16',
		'pub type Fl17 = u32', 'pub type Fl32 = u32', 'pub const fl32_x31 = Fl32(0x80000000)',
		'pub type Fl64 = u64', 'pub const fl64_x63 = Fl64(0x8000000000000000)', 'pub type None = u8',
		'pub fn f(x Fl64) F8 {')
	doc := parse('package p:q; interface i { flags big { ${flags_of(65)} } }') or { panic(err) }
	doc.to_v() or {
		assert err.msg().contains('error_unsupported'), err.msg()
		return
	}
	assert false
}

// WIT identifiers that are V keywords must be renamed in the generated
// bindings: `mut` as a parameter name would be read as a modifier.
fn test_keyword_identifiers() {
	gen := generate('keywords', 'interface api {
	inspect: func(mut: u32, %type: string) -> u32;
	record point { mut: u32, %type: string }
	enum choice { none, %interface }
	flags match { %type, in }
	return: func(fn: %type, go: u32) -> match;
	record %type { self: u8 }
	resource lock { select: func(mut: u32); spawn: static func(or: u8); str: func(); free: func(x: u8); }
}')
	expect_lines(gen, 'pub fn inspect(mut_ u32, type_ string) u32 {', '\tmut_ u32', '\ttype_ string',
		'\tnone_', '\tinterface_', 'pub const match_in = Match(0x2)', 'pub fn return_(fn_ Type, go_ u32) Match {',
		'pub fn (mut self Lock) select_(mut_ u32) {', 'pub fn lock_spawn(or_ u8) {',
		'pub fn (mut self Lock) str_() {', 'pub fn (mut self Lock) free_(x u8) {')
}

// Names that V or its runtime declare cannot be declared again.
fn test_builtin_names() {
	gen := generate('builtins', 'interface api {
	print: func(panic: string, %string: u32, map: u32, %u8: u32, error: string, rune: u32, int: u32);
	println: func(); error: func() -> u32; panic: func(); exit: func(); copy: func(); init: func();
	main: func(); %u32: func(); %string: func(); map: func(); malloc: func(); new-node: func();
	size-t: func(); gc-collect: func(); array: func();
	uint: func(); u7: func(); i1: func(); i24: func(uint: u32, u7: u32);
}
interface types {
	record %option { a: %error }
	type %error = %string;
	record %string { a: u32 }
	type array2 = %u32-x;
	type %u32-x = %result;
	enum %result { %string, map, error }
}')
	expect_lines(gen, 'pub fn print_(panic_ string, string_ u32, map_ u32, u8_ u32, error string, rune_ u32, int_ u32) {',
		'pub fn init_() {', 'pub fn main_() {', 'pub fn string_() {', 'pub fn new_node_() {',
		'pub fn uint_() {', 'pub fn u7_() {', 'pub fn i1_() {', 'pub fn i24_(uint_ u32, u7 u32) {',
		'pub type Error_ = String', 'pub struct Option_ {', 'pub struct String {')
}

fn test_short_and_uppercase_names() {
	gen := generate('short', 'interface api {
	record r { a: u32 }
	type t = u32;
	variant v { a, b(t) }
	flags HTTP-X { READ, WRITE-only }
	record URL { HREF: string }
	GET: func(ID: u32, a: r, b: v) -> HTTP-X;
	enum E { AA, bb }
}')
	expect_lines(gen, 'pub struct R_ {', 'pub type T_ = u32', 'pub type V_ = V_a | V_b', 'pub type Http_x = u8',
		'pub const http_x_write_only = Http_x(0x2)', '\thref string', 'pub fn get(id u32, a R_, b V_) Http_x {',
		'pub enum E_ {', '\taa')
}

// The second use of a name is qualified with the interface.
fn test_same_names_in_scopes() {
	gen := generate('scopes', 'interface a {
	record point { x: u32 }
	get: func(p: point);
}
interface b {
	type point = string;
	type n = string;
	get: func(p: point, q: n);
}
interface c {
	use a.{point, point as n};
	get: func(p: point, q: n);
}
world w {
	import get: func(p: string);
	export get: func(p: string);
	import log: interface { get: func(); type point = bool; f: func(p: point); }
}')
	expect_lines(gen, 'pub struct Point {', 'pub fn get(p Point) {', 'pub type B_point = string',
		'pub fn b_get(p B_point, q N_) {', 'pub type C_n = Point', 'pub fn c_get(p Point, q C_n) {',
		'pub fn w_get(p string) {', 'pub fn w_get_2(p string) {', 'pub type Log_point = bool',
		'pub fn log_get() {', 'pub fn f(p Log_point) {')
}

// Names that are joined from two WIT names can collide with other names.
fn test_joined_names() {
	gen := generate('joined', 'interface api {
	resource file { open: static func(); constructor(); }
	file-open: func();
	new-file: func();
	flags a-b { c }
	flags a { b-c }
	a-b-c: func();
	variant ab { cd(u32), ef }
	record ab-cd { x: tuple<u32, u32>, y: list<tuple<u32, u32>> }
	record tuple-u32-u32 { x: u32 }
}')
	expect_lines(gen, 'pub fn file_open() {', 'pub fn api_file_open() {', 'pub fn new_file() {',
		'pub fn api_new_file() File {', 'pub fn a_b_c() {', 'pub const api_a_b_c = A_b(0x1)',
		'pub const api_a_b_c_2 = A_(0x1)', 'pub struct Ab_cd {', 'pub struct Api_ab_cd {',
		'pub type Ab = Api_ab_cd | Ab_ef', '\tx Tuple_u32_u32_2', '\ty []Tuple_u32_u32_2')
}

// V options and results cannot be nested, and results only exist as function results.
fn test_options_and_results() {
	gen := generate('results', 'interface api {
	enum code { x, y }
	type res = result<u32, code>;
	type opt = option<u32>;
	a: func(x: option<u32>, y: list<option<u32>>) -> option<u32>;
	b: func() -> option<option<u32>>;
	c: func() -> result<u32, code>;
	d: func() -> result<_, string>;
	e: func() -> result;
	f: func() -> result<option<u32>>;
	g: func() -> result<result<u32, code>, string>;
	h: func(x: result<u32, code>, y: result, z: res, w: opt) -> res;
	i: func() -> option<result<_, code>>;
	j: func() -> list<result<u32>>;
	k: func() -> result<u32, list<u8, 4>>;
	l: func(x: result<list<u8, 4>, map<string, u8>>);
	record r1 { a: result<u32, code>, b: option<option<u8>>, c: res }
	variant v1 { a(option<u32>), b(result) }
}')
	expect_lines(gen, 'pub type Res = Result_u32_code', 'pub type Opt = Option_u32',
		'pub fn a(x ?u32, y []?u32) ?u32 {', 'pub fn b() ?Option_u32 {', '// c fails with a `Code_error`.',
		'pub fn c() !u32 {', '// d fails with a `String_error`.', 'pub fn d() ! {', 'pub fn e() ! {',
		'pub fn f() !Option_u32 {', 'pub fn g() !Result_u32_code {', '// h fails with a `Code_error`.',
		'pub fn h(x Result_u32_code, y Result, z Res, w Opt) !u32 {', 'pub fn i() ?Result_void_code {',
		'pub fn j() []Result_u32 {', '// k fails with a `Array_4_u8_error`.', 'pub struct Array_4_u8_error {',
		'pub fn l(x Result_array_4_u8_map_string_u8) {', 'pub struct Code_error {', '\tvalue Code',
		'pub type Result_u32_code = Result_u32_code_ok | Result_u32_code_err')
	assert !gen.contains('voidptr')
}

fn test_composite_types() {
	gen := generate('composite', 'interface api {
	a: func(x: tuple<u32, string>, y: tuple<u32, u32>) -> tuple<u32, string>;
	b: func(x: list<u8, 4>) -> list<list<u8, 4>, 2>;
	c: func() -> map<string, option<u32>>;
	d: func(x: future<u32>, y: stream, z: error-context) -> future<u32>;
	e: async func();
}')
	expect_lines(gen, 'pub fn a(x Tuple_u32_string, y Tuple_u32_u32) Tuple_u32_string {', '\tf1 string',
		'pub fn b(x [4]u8) [2][4]u8 {', 'pub fn c() map[string]?u32 {',
		'pub fn d(x Future_u32, y Stream, z Error_context) Future_u32 {',
		'// Future_u32 is opaque: V has no counterpart for `future<u32>`.', '// e is an async function in WIT.')
	assert !gen.contains('voidptr')
}

fn test_resources() {
	gen := generate('resources', 'interface api {
	resource conn { constructor(%init: list<u8>); send: func(x: borrow<conn>) -> conn; }
	resource pool { constructor() -> result<pool, string>; take: static func(x: pool) -> option<conn>; }
	type handle = conn;
	f: func(x: borrow<handle>, y: own<conn>, z: list<borrow<conn>>, w: conn);
}
interface user { use api.{conn as link}; f: func(x: borrow<link>) -> link; }')
	expect_lines(gen, 'pub fn new_conn(init []u8) Conn {', 'pub fn (mut self Conn) send(x &Conn) Conn {',
		'// new_pool fails with a `String_error`.', 'pub fn new_pool() !Pool {', 'pub fn pool_take(x Pool) ?Conn {',
		'pub fn f(x &Handle, y Conn, z []&Conn, w Conn) {', 'pub type Link = Conn', 'pub fn user_f(x &Link) Link {')
}

// External types are opaque. An interface of another package is not the local one with the
// same name, and its types have nothing to do with types of that name.
fn test_external_types() {
	gen := generate('external', 'interface types { type xx = u32; record pollable { z: string } f: func(x: pollable); }
interface i {
	use other:pkg/types.{xx};
	use wasi:io/poll@0.2.8.{pollable};
	use wasi:io/error@0.2.8.{error as io-error};
	g: func(a: xx, b: borrow<pollable>) -> result<_, io-error>;
}')
	expect_lines(gen, 'pub type Xx = u32', 'pub fn f(x Pollable) {', 'pub fn g(a Types_xx, b &Poll_pollable) ! {',
		'// Types_xx is opaque: `xx` of `other:pkg/types` is not in the document.', 'pub struct Types_xx {}',
		'pub struct Poll_pollable {}', 'pub type Io_error = Error_')
}

fn test_worlds() {
	gen := generate('worlds', 'interface i { record point { x: u32 } }
world w {
	use i.{point};
	record line { from-p: point, to: point }
	resource canvas { draw: func(l: line); }
	import wasi:cli/environment@0.2.8;
	import log: func(m: string);
	export run: func(c: borrow<canvas>) -> line;
	export api: interface { use i.{point}; area: func(p: list<point>) -> f64; }
}')
	expect_lines(gen, 'pub struct Line {', 'pub fn (mut self Canvas) draw(l Line) {', 'pub fn log(m string) {',
		'pub fn run(c &Canvas) Line {', 'pub fn area(p []Point) f64 {')
}

fn test_invalid_documents_are_rejected() {
	doc := parse('package p:q; interface i { f: func(x: nope); }') or { panic(err) }
	doc.to_v() or {
		assert err is WitError
		assert err.msg().contains('error_unknown_type')
		return
	}
	assert false
}

// The generated types can be built and used.
fn test_generated_code_runs() {
	gen := generate('runs', 'interface api {
	enum code { denied }
	flags perms { read, write }
	record point { x: s32, tag: option<string> }
	variant shape { circle(point), empty }
	type res = result<option<u32>, code>;
	resource file { read: func(at: tuple<u32, string>) -> result<list<u8>, code>; }
	area: func(s: shape, p: perms, r: res) -> result<u32, code>;
}')
	main_ := "
fn main() {
	s := Shape(Shape_circle{ value: Point{ x: -1, tag: 'a' } })
	if s is Shape_circle {
		println(s.value.x)
	}
	println(u8(perms_read | perms_write))
	r := Res(Result_option_u32_code(Result_option_u32_code_ok{ value: u32(3) }))
	println(r is Result_option_u32_code_ok)
	t := Tuple_u32_string{ f0: 1, f1: 'b' }
	println(t.f1)
	fail() or {
		if err is Code_error {
			println(err.value)
		}
	}
}

fn fail() ! {
	return Code_error{ value: .denied }
}
"
	path := os.join_path(tmp_dir, 'program.v')
	os.write_file(path, gen + main_) or { panic(err) }
	res := os.exec([@VEXE, 'run', path])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space().split_into_lines() == ['-1', '3', 'true', 'b', 'denied'], res.output
}
