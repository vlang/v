module main

import os
import time
import v.cmdexec

const c_abi_codegen_root = os.join_path(os.vtmp_dir(), 'c_abi_codegen_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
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

enum Narrow {
	a
	b = 5
	c
}

fn main() {
	println(int(Wide.big) + int(Wide.after) + int(Symbolic.wide) + int(Narrow.c))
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
#define Wide____v3_internal_symbol_macro_small ((main__Wide)(1))
#define Wide__big ((main__Wide)(1099511627776))
#define Wide__after ((main__Wide)(1099511627777))
'
	symbolic_decl := 'typedef i64 main__Symbolic;
#define Symbolic__narrow ((main__Symbolic)(((i64)(((i64)(probe_one)) + (2)))))
#define Symbolic__wide ((main__Symbolic)(((i64)(((i64)(probe_one)) + (1099511627776)))))
'
	narrow_decl := 'typedef enum {
	Narrow__a = 0,
	Narrow__b = 5,
	Narrow__c = 6,
} main__Narrow;
'
	assert msvc_c.contains(wide_decl)
	assert msvc_c.contains(symbolic_decl)
	assert msvc_c.contains(narrow_decl)
	native_c := c_abi_codegen(false)!
	assert native_c.contains('\tWide__big = 1099511627776,\n')
	assert native_c.contains('\tSymbolic__wide = ((i64)(((i64)(probe_one)) + (1099511627776))),\n')
	assert native_c.contains(narrow_decl)
	// Clang's MSVC mode applies MSVC's enumerator rules; check the values it computes.
	clang := os.find_abs_path_of_executable('clang') or { return }
	probe := os.join_path(c_abi_codegen_root, 'msvc', 'probe.c')
	os.write_file(probe, 'typedef long long i64;
#include "probe.h"
${wide_decl}${symbolic_decl}${narrow_decl}_Static_assert(Wide__big == 1099511627776LL, "Wide.big");
_Static_assert(Wide__after == 1099511627777LL, "Wide.after");
_Static_assert(Symbolic__wide == 1099511627777LL, "Symbolic.wide");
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
