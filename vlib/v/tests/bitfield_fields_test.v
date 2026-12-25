module tests

import os

fn bitfield_test_dir(name string) string {
	dir := os.join_path(os.vtmp_dir(), 'v_bitfield_${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir) or { panic(err) }
	return dir
}

fn run_v_source(dir string, source string) !string {
	path := os.join_path(dir, 'main.v')
	exe := os.join_path(dir, 'main' + if os.user_os() == 'windows' { '.exe' } else { '' })
	os.write_file(path, source)!
	compile := os.exec([@VEXE, '-gc', 'none', '-o', exe, path])
	assert compile.exit_code == 0, compile.output
	res := os.exec([exe])
	assert res.exit_code == 0, res.output
	return res.output
}

fn expect_bitfield_error(dir string, source string, expected string) ! {
	path := os.join_path(dir, 'bad.v')
	exe := os.join_path(dir, 'bad' + if os.user_os() == 'windows' { '.exe' } else { '' })
	os.write_file(path, source)!
	compile := os.exec([@VEXE, '-gc', 'none', '-o', exe, path])
	assert compile.exit_code != 0, 'expected compilation to fail for: ${source}'
	assert compile.output.contains(expected), 'expected `${expected}` in:\n${compile.output}'
}

fn test_bitfield_fields_read_write_and_defaults() {
	dir := bitfield_test_dir('basic')
	defer {
		os.rmdir_all(dir) or {}
	}
	out := run_v_source(dir, 'module main

struct Flags {
mut:
	a    u32 : 4
	b    u8 : 3 = 2
	c    bool : 1
	d    i8 : 3 = -2
	big  u64 : 40
	tail u8
	x, y u8 : 3
}

fn main() {
	mut f := Flags{}
	assert f.a == 0
	assert f.b == 2
	assert !f.c
	assert f.d == -2
	assert f.big == 0
	assert f.tail == 0
	f.a = 15
	f.c = true
	f.d = -4
	f.big = 0xabcdef1234
	f.tail = 9
	f.x = 5
	f.y = 6
	assert f.a == 15
	assert f.c
	assert f.d == -4
	assert f.big == 0xabcdef1234
	assert f.tail == 9
	assert f.x == 5
	assert f.y == 6
	assert f.b == 2
	f.a = 0x1f
	assert f.a == 15
	assert sizeof(Flags) > 0
	assert __offsetof(Flags, tail) > 0
	println("ok")
}
')!
	assert out.trim_space() == 'ok'
}

fn test_bitfield_fields_match_c_layout() {
	dir := bitfield_test_dir('c_layout')
	defer {
		os.rmdir_all(dir) or {}
	}
	c_header := 'typedef struct Bf {
	unsigned int a : 4;
	unsigned int b : 3;
	int n;
} Bf;
static size_t bf_size(void) { return sizeof(Bf); }
static unsigned int bf_get_a(void* p) { return ((Bf*)p)->a; }
static unsigned int bf_get_b(void* p) { return ((Bf*)p)->b; }
static int bf_get_n(void* p) { return ((Bf*)p)->n; }
static void bf_set_a(void* p, unsigned int v) { ((Bf*)p)->a = v; }
'
	os.write_file(os.join_path(dir, 'bf.h'), c_header)!
	out := run_v_source(dir, '#include "@DIR/bf.h"

fn C.bf_size() usize
fn C.bf_get_a(voidptr) u32
fn C.bf_get_b(voidptr) u32
fn C.bf_get_n(voidptr) i32
fn C.bf_set_a(voidptr, u32)

struct Bf {
mut:
	a u32 : 4
	b u32 : 3
	n i32
}

fn main() {
	assert sizeof(Bf) == C.bf_size()
	mut v := Bf{}
	p := voidptr(&v)
	v.a = 13
	v.b = 5
	v.n = -7
	assert C.bf_get_a(p) == 13
	assert C.bf_get_b(p) == 5
	assert C.bf_get_n(p) == -7
	C.bf_set_a(p, 9)
	assert v.a == 9
	println("ok")
}
')!
	assert out.trim_space() == 'ok'
}

fn test_bitfield_fields_compile_errors() {
	dir := bitfield_test_dir('errors')
	defer {
		os.rmdir_all(dir) or {}
	}
	cases := [
		['struct Bad { a u32 : 0 }', 'bitfield width must be between 1 and 64 bits'],
		['struct Bad { a u32 : 65 }', 'bitfield width must be between 1 and 64 bits'],
		['struct Bad { a u32 : x }', 'bitfield width must be a positive integer literal'],
		['struct Bad { a u8 : 9 }', 'width 9 exceeds 8 bits'],
		['struct Bad { a bool : 2 }', 'bool bitfield `a` must have width 1'],
		['struct Bad { a f32 : 4 }', 'requires an integer or bool base type'],
		['struct Bad { a string : 4 }', 'requires an integer or bool base type'],
		['struct Bad { a u32 : 4 = 16 }', 'does not fit in unsigned bitfield `a`'],
		['struct Bad { a i8 : 3 = 4 }', 'does not fit in signed bitfield `a`'],
		['@[size: 8]\nstruct Bad { a u32 : 4 }', 'explicit layout cannot be combined with bitfields'],
	]
	for case in cases {
		expect_bitfield_error(dir, 'module main\n${case[0]}\nfn main() {}', case[1])!
	}
}

fn test_bitfield_fields_fmt_roundtrip() {
	dir := bitfield_test_dir('fmt')
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, 'fmt.v')
	original := 'module main\n\nstruct Flags {\nmut:\n\ta u32 : 4\n\tb u8 : 3 = 2\n}\n'
	os.write_file(path, original)!
	first := os.exec([@VEXE, 'fmt', '-w', path])
	assert first.exit_code == 0, first.output
	formatted := os.read_file(path)!
	assert formatted.contains('a u32 : 4'), formatted
	assert formatted.contains('b u8 : 3 = 2'), formatted
	second := os.exec([@VEXE, 'fmt', '-l', path])
	assert second.exit_code == 0, second.output
}
