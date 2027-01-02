module main

import os
import time
import v.cmdexec

const c_abi_codegen_root = os.join_path(os.vtmp_dir(), 'c_abi_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(block_value_root) or {}
	os.rmdir_all(c_abi_codegen_root) or {}
}

fn c_abi_codegen(msvc bool) !string {
	root := os.join_path(c_abi_codegen_root, if msvc { 'msvc' } else { 'native' })
	output := os.join_path(root, 'output.c')
	if os.is_file(output) {
		return os.read_file(output)!
	}
	input := os.join_path(root, 'sources')
	os.mkdir_all(input)!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'c_abi_probes' }")!
	os.write_file(os.join_path(root, 'probe.h'), 'enum {\n\tprobe_one = 1\n};\n')!
	os.write_file(os.join_path(root, 'point.h'), 'typedef struct Point {\n\tint x;\n} Point;\n')!
	mut sources := {
		'enum': '#include "@VMODROOT/probe.h"

enum Wide {
	small = 1
	big   = 1099511627776
	after
}

enum Symbolic {
	narrow = int(C.probe_one) + 2
	wide   = int(C.probe_one) + 2 ** 40
}

enum Lowest {
	wide   = 1099511627776
	lowest = -2147483648
}

enum Narrow {
	a
	b = 5
	c
}

fn main() {
	println(int(Wide.big) + int(Wide.after) + int(Symbolic.wide) + int(Narrow.c))
	println(i64(Lowest.lowest))
}
'
		'cast': '#include "@VMODROOT/point.h"

@[typedef]
struct C.Point {
	x int
}

type PointAlias = C.Point

struct Plain {
	x int
}

type PlainAlias = Plain

fn take_point(p PointAlias) int {
	return p.x
}

fn main() {
	p := PointAlias(C.Point{
		x: 7
	})
	src := &p
	copied := PointAlias(*src)
	plain := Plain{
		x: 3
	}
	plain_ref := &plain
	plain_copy := PlainAlias(*plain_ref)
	println(take_point(PointAlias(*src)) + copied.x + plain_copy.x)
}
'
	}
	if msvc {
		sources['consts'] = "const esc = `\\e`
const from_define = \$d('cgen_msvc_const_init', 'three')

fn main() {
	println(int(esc))
	println(from_define)
}
"
	}
	mut calls := []string{cap: sources.len}
	for name, source in sources {
		entry := 'probe_${name}'
		assert source.contains('fn main() {'), name
		os.write_file(os.join_path(input, '${name}.c.v'), source.replace_once('fn main() {',
			'fn ${entry}() {'))!
		calls << '\t${entry}()'
	}
	os.write_file(os.join_path(input, 'main.v'), 'fn main() {\n${calls.join('\n')}\n}\n')!
	flags := if msvc { ['-os', 'windows', '-cc', 'msvc'] } else { []string{} }
	compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', ...flags, '-o', output, input], '', {
		'VFLAGS': ''
	})
	if compiled.exit_code != 0 {
		os.rm(output) or {}
	}
	assert compiled.exit_code == 0, compiled.output
	return os.read_file(output)!
}

// MSVC reads the GNU escape `'\e'` as `'e'`, and rejects a string's compound literal as a
// file-scope initializer, so a `$d` string constant is assigned when the program starts.
fn test_msvc_consts_avoid_gnu_escapes_and_static_string_literals() {
	code := c_abi_codegen(true)!
	assert !code.contains("'\\e'")
	assert code.contains('#define main__esc (27)')
	assert code.contains('string main__from_define;')
	assert !code.contains('string main__from_define =')
	assert code.contains('main__from_define = ')
}

// MSVC gives every enumerator the type `int` and truncates a wider value, so a plain
// enum that can hold a value outside `int` is written as `#define`d 64 bit constants.
// GCC, Clang and TinyCC widen the enumeration, so their C keeps the enumeration.
fn test_plain_enum_values_wider_than_c_int_keep_64_bits_for_msvc() {
	msvc_c := c_abi_codegen(true)!
	wide_decl := 'typedef i64 main__Wide;
#define Wide____internal_symbol_macro_small ((main__Wide)(1))
#define Wide__big ((main__Wide)(1099511627776))
#define Wide__after ((main__Wide)(1099511627777))
'
	symbolic_decl := 'typedef i64 main__Symbolic;
#define Symbolic__narrow ((main__Symbolic)(((i64)(((i64)(probe_one)) + (2)))))
#define Symbolic__wide ((main__Symbolic)(((i64)(((i64)(probe_one)) + (1099511627776)))))
'
	// `2147483648` is unsigned for MSVC, so its negation would stay positive.
	lowest_decl := 'typedef i64 main__Lowest;
#define Lowest__wide ((main__Lowest)(1099511627776))
#define Lowest__lowest ((main__Lowest)((-2147483647 - 1)))
'
	narrow_decl := 'typedef enum {
	Narrow__a = 0,
	Narrow__b = 5,
	Narrow__c = 6
} main__Narrow;
'
	assert msvc_c.contains(wide_decl)
	assert msvc_c.contains(symbolic_decl)
	assert msvc_c.contains(lowest_decl)
	assert msvc_c.contains(narrow_decl)
	native_c := c_abi_codegen(false)!
	assert native_c.contains('\tWide__big = 1099511627776,\n')
	assert native_c.contains('\tSymbolic__wide = ((i64)(((i64)(probe_one)) + (1099511627776)))\n')
	assert native_c.contains(narrow_decl)
	// Clang's MSVC mode applies MSVC's enumerator rules; check the values it computes.
	clang := os.find_abs_path_of_executable('clang') or { return }
	probe := os.join_path(c_abi_codegen_root, 'msvc', 'probe.c')
	os.write_file(probe, 'typedef long long i64;
#include "probe.h"
${wide_decl}${symbolic_decl}${lowest_decl}${narrow_decl}_Static_assert(Wide__big == 1099511627776LL, "Wide.big");
_Static_assert(Wide__after == 1099511627777LL, "Wide.after");
_Static_assert(Symbolic__wide == 1099511627777LL, "Symbolic.wide");
_Static_assert(Lowest__lowest < 0, "Lowest.lowest");
_Static_assert(Narrow__c == 6, "Narrow.c");
') or {
		panic(err)
	}
	checked := os.exec([clang, '-target', 'x86_64-pc-windows-msvc', '-fsyntax-only', probe])
	assert checked.exit_code == 0, checked.output
}

// A cast whose operand already has the target's C struct type emits the operand: C casts
// only to scalar types, and MSVC rejects `(Point)(value)` (C2440) that GCC and Clang accept.
// The MSVC lowering drops such casts only for the struct typedefs that V itself writes,
// so a C struct from a header kept its cast.
fn test_struct_cast_to_its_own_c_type_emits_the_value() {
	for msvc in [true, false] {
		c := c_abi_codegen(msvc)!
		assert c.contains('Point p = ((Point){.x = 7});'), 'msvc=${msvc}'
		assert c.contains('Point copied = (*src);'), 'msvc=${msvc}'
		assert c.contains('take_point((*src))'), 'msvc=${msvc}'
		assert c.contains('main__Plain plain_copy = (*plain_ref);'), 'msvc=${msvc}'
		assert !c.contains('(Point)('), 'msvc=${msvc}'
		assert !c.contains('(main__Plain)('), 'msvc=${msvc}'
	}
}

const darwin_x64_guard = '#if defined(__APPLE__) && defined(__x86_64__)'

// darwin_x64_program_symbols are the SDK-renamed functions reached by the
// standalone C bindings in darwin_x64_symbols_project.
const darwin_x64_program_symbols = {
	'fdopendir': '_fdopendir$INODE64'
	'fstat':     '_fstat$INODE64'
	'lstat':     '_lstat$INODE64'
	'opendir':   '_opendir$INODE64'
	'readdir':   '_readdir$INODE64'
	'realpath':  '_realpath$DARWIN_EXTSN'
	'select':    '_select$1050'
	'stat':      '_stat$INODE64'
}

fn darwin_x64_symbols_project() !string {
	root := os.join_path(os.vtmp_dir(), 'darwin_x64_symbols_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	// Importing os brings in fd_poll.h, which lets the SDK own libc declarations.
	// Keep these bindings standalone so the test exercises V's generated prototypes.
	os.write_file(os.join_path(root, 'main.c.v'), '@[typedef]
struct C.DIR {}
struct C.dirent {}
struct C.stat {}
@[typedef]
struct C.fd_set {}
struct C.timeval {}

fn C.fdopendir(fd i32) &C.DIR
fn C.fstat(fd i32, buf &C.stat) i32
fn C.lstat(const_path &char, buf &C.stat) i32
fn C.opendir(const_path &char) &C.DIR
fn C.readdir(dir &C.DIR) &C.dirent
fn C.realpath(const_path &char, resolved &char) &char
fn C.select(nfds i32, readfds &C.fd_set, writefds &C.fd_set, exceptfds &C.fd_set, timeout &C.timeval) i32
fn C.stat(const_path &char, buf &C.stat) i32

fn main() {
	// Only compiled to objects; null arguments avoid depending on SDK struct layouts.
	C.fdopendir(-1)
	C.fstat(0, unsafe { nil })
	C.lstat(c".", unsafe { nil })
	C.opendir(c".")
	C.readdir(unsafe { nil })
	C.realpath(c".", unsafe { nil })
	C.select(0, unsafe { nil }, unsafe { nil }, unsafe { nil }, unsafe { nil })
	C.stat(c".", unsafe { nil })
}
')!
	return root
}

fn generate_darwin_x64_symbols_c(root string, target_os string) ![]string {
	c_source := os.join_path(root, '${target_os}.c')
	// MSVC cannot generate the macOS and Linux C requested by this probe.
	environment := if os.getenv('VFLAGS').contains('msvc') {
		{
			'VFLAGS': ''
		}
	} else {
		map[string]string{}
	}
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-os', target_os, '-gc', 'none',
		'-o', c_source, os.join_path(root, 'main.c.v')], '', environment)
	assert result.exit_code == 0, result.output
	return os.read_lines(c_source)!
}

fn undefined_symbols(object string) []string {
	result := cmdexec.run('nm', ['-u', object])
	assert result.exit_code == 0, result.output
	return result.output.split_into_lines().map(it.trim_space())
}

fn test_macos_prototypes_link_the_x86_64_sdk_symbols() {
	root := darwin_x64_symbols_project()!
	defer { os.rmdir_all(root) or {} }
	lines := generate_darwin_x64_symbols_c(root, 'macos')!
	assert lines.all(!it.starts_with('#include') || it == '#include "${os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h').replace('\\', '/')}"'), 'macOS output is expected to be headerless'
	for name, symbol in darwin_x64_program_symbols {
		label := ' __asm__("${symbol}");'
		mut idx := -1
		for i, line in lines {
			if line.ends_with(label) && line.contains(' ${name}(') {
				idx = i
				break
			}
		}
		assert idx > 0, 'no x86_64 SDK symbol for `${name}`'
		assert lines[idx - 1] == darwin_x64_guard, name
		assert lines[idx + 1] == '#else', name
		assert lines[idx + 2] == lines[idx].all_before(label) + ';', name
		assert lines[idx + 3] == '#endif', name
	}
	linux_lines := generate_darwin_x64_symbols_c(root, 'linux')!
	assert !linux_lines.any(it.contains('__asm__("_stat$INODE64")'))
	$if !macos {
		return
	}
	// Compile the same C for both macOS architectures with the SDK's compiler and
	// check what it links: Intel gets the 64-bit inode variants, arm64 the plain names.
	for arch in ['x86_64', 'arm64'] {
		object := os.join_path(root, '${arch}.o')
		build := cmdexec.run('cc', ['-arch', arch, '-w', '-c', '-o', object,
			os.join_path(root, 'macos.c')])
		assert build.exit_code == 0, build.output
		symbols := undefined_symbols(object)
		for name, symbol in darwin_x64_program_symbols {
			if arch == 'x86_64' {
				assert symbol in symbols, '${arch}: ${symbols}'
				assert '_${name}' !in symbols, '${arch}: ${symbols}'
			} else {
				assert '_${name}' in symbols, '${arch}: ${symbols}'
				assert !symbols.any(it.contains('$')), '${arch}: ${symbols}'
			}
		}
	}
}

const block_value_root = os.join_path(os.vtmp_dir(), 'line_directive_block_value_${os.getpid()}')

// The value of `unsafe { m[1] }` follows several lowered C statements without V positions.
const block_value_source = 'struct Big {
	values [64]int
}

fn read_unsafe(m map[int]Big) Big {
	value := unsafe { m[1] }
	return value
}

fn later(m map[int]Big) Big {
	value := m[1] or { Big{} }
	return value
}

fn main() {
	m := map[int]Big{}
	println(read_unsafe(m).values[0] + later(m).values[0])
}
'

// c_line_positions maps each line of a C file to the V line that its `#line`
// directives give it, as the C preprocessor counts them (0 without a V line).
fn c_line_positions(c_source string, v_file string) []int {
	mut positions := []int{}
	mut current := 0
	for line in c_source.split_into_lines() {
		if line.starts_with('#line ') {
			fields := line.fields()
			current = if fields.len >= 3 && fields[2].trim('"').ends_with(v_file) {
				fields[1].int() - 1
			} else {
				0
			}
			positions << 0
			continue
		}
		if current > 0 {
			current++
		}
		positions << current
	}
	return positions
}

fn test_statement_expression_values_keep_their_statement_line() {
	os.mkdir_all(block_value_root)!
	source := os.join_path(block_value_root, 'block_value.v')
	output := os.join_path(block_value_root, 'block_value.c')
	os.write_file(source, block_value_source)!
	// `-race` supports Linux, macOS, FreeBSD/amd64 and NetBSD/amd64 hosts, not Windows.
	flags := $if windows { ['-g'] } $else { ['-g', '-race'] }
	for flag in flags {
		res := cmdexec.run(@VEXE, [flag, '-nocache', '-o', output, source])
		assert res.exit_code == 0, res.output
		c_source := os.read_file(output)!
		lines := c_source.split_into_lines()
		positions := c_line_positions(c_source, 'block_value.v')
		start := lines.index('main__Big read_unsafe(map m) {')
		assert start >= 0, c_source
		mut checked := 0
		for i in start + 1 .. lines.len {
			if lines[i] == '}' {
				break
			}
			if lines[i].starts_with('#') {
				continue
			}
			// The whole body of `read_unsafe` is on V lines 5 to 8.
			assert positions[i] in [5, 6, 7, 8], '${flag}: `${lines[i]}` is on V line ${positions[i]}'
			checked++
		}
		assert checked > 0
	}
}
