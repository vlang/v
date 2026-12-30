import os
import v.cmdexec
import v.tempname

fn test_foreign_global_preserves_local_and_parameter_bindings() ! {
	os.find_abs_path_of_executable('gcc') or { return }
	fixture := os.join_path(@VEXEROOT, 'vlib/v/compiler_tests/testdata/foreign_global_shadow')
	root := os.join_path(os.vtmp_dir(), 'foreign_global_shadow_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	copy := os.join_path(root, 'fixture')
	os.cp_all(fixture, copy, true)!
	old_modules := os.getenv_opt('VMODULES')
	os.setenv('VMODULES', os.join_path(copy, 'deps'), true)
	defer {
		if previous := old_modules {
			os.setenv('VMODULES', previous, true)
		} else {
			os.unsetenv('VMODULES')
		}
	}
	modes := $if linux && (amd64 || arm64) {
		[[]string{}, ['-syscalls'], ['-syscalls', '-vlibc']]
	} $else { [[]string{}] }
	for index, mode in modes {
		binary := os.join_path(root, 'probe_${index}')
		mut arguments := ['-no-retry-compilation', '-cc', 'gcc', '-o', binary]
		arguments << mode
		arguments << os.join_path(copy, 'app')
		built := cmdexec.run(@VEXE, arguments)
		assert built.exit_code == 0, built.output
		run := cmdexec.run(binary, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'foreign globals preserve local, parameter, loop, closure, callback and receiver bindings\n', run.output
	}
}

// platform_c_names_header is ordinary C code that a project shares with the
// generated translation unit. It uses only the names V defines before it: `__v_int`
// and `__v_uint` for V's `int`/`uint`, and the legacy `isize`/`usize` typedefs.
const platform_c_names_header = 'typedef struct {
	__v_int value;
	__v_uint length;
} c_names_pair;

static __v_int c_names_scale(__v_int x) {
	return x * 3;
}

static __v_uint c_names_next(__v_uint n) {
	return n + 1;
}

static c_names_pair c_names_make_pair(__v_int value, __v_uint length) {
	c_names_pair pair;
	pair.value = value;
	pair.length = length;
	return pair;
}

static __v_int c_names_pair_sum(c_names_pair* pair) {
	return pair->value + (__v_int)pair->length;
}

static i64 c_names_legacy_isize(void) {
	isize value = 64;
	return value - 2;
}

static i64 c_names_legacy_usize(void) {
	usize value = sizeof(usize);
	return (i64)value;
}
'

const platform_c_names_root = os.join_path(os.vtmp_dir(), 'platform_int_c_names_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(platform_c_names_root) or {}
}

// Build on first use so either test can run alone and both inspect the same program.
fn build_platform_c_names_fixture() !string {
	root := platform_c_names_root
	exe := os.join_path(root, 'main') + $if windows { '.exe' } $else { '' }
	if os.is_file(exe) {
		return exe
	}
	os.mkdir_all(root)!
	header := os.join_path(root, 'names.h')
	os.write_file(header, platform_c_names_header)!
	header_c := header.replace('\\', '/')
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

#include "${header_c}"

@[typedef]
struct C.c_names_pair {
	value  int
	length uint
}

fn C.c_names_scale(x i64) i64
fn C.c_names_next(n uint) uint
fn C.c_names_make_pair(value i64, length uint) C.c_names_pair
fn C.c_names_pair_sum(pair &C.c_names_pair) i64
fn C.c_names_legacy_isize() i64
fn C.c_names_legacy_usize() i64

fn add(a int, b int) int {
	return a + b
}

fn main() {
	big := i64(1) << 40
	assert C.c_names_scale(big) == big * 3
	assert C.c_names_next(uint(big)) == uint(big) + 1
	pair := C.c_names_make_pair(big, uint(big) * 2)
	assert pair.value == big
	assert pair.length == uint(big) * 2
	assert C.c_names_pair_sum(&pair) == big * 3
	assert C.c_names_legacy_isize() == 62
	assert C.c_names_legacy_usize() == i64(sizeof(voidptr))
	assert add(40, 2) == 42
	println("ok")
}
')!
	compile := cmdexec.run_in_merged_with_env(@VEXE, ['-keepc', '-o', exe, source], '', {
		'VTMP': root
	})
	assert compile.exit_code == 0, compile.output
	return exe
}

fn test_c_code_uses_the_generated_platform_int_names() {
	exe := build_platform_c_names_fixture()!
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
}

fn test_native_c_output_defines_the_names_before_user_headers() {
	build_platform_c_names_fixture()!
	root := platform_c_names_root
	header_c := os.join_path(root, 'names.h').replace('\\', '/')
	retained := os.ls(root)!.filter(it.starts_with('main.') && it.ends_with('.tmp.c'))
	assert retained.len == 1, 'expected one retained C file, got ${retained}'
	code := os.read_file(os.join_path(root, retained[0]))!
	int_ct := if sizeof(voidptr) == 8 { 'i64' } else { 'i32' }
	int_typedef := 'typedef ${int_ct} __v_int;\n'
	uint_typedef := 'typedef size_t __v_uint;\n'
	int_index := code.index(int_typedef) or { -1 }
	uint_index := code.index(uint_typedef) or { -1 }
	include_index := code.index('#include "${header_c}"') or { -1 }
	assert int_index >= 0, 'native C output has no __v_int typedef'
	assert uint_index >= 0, 'native C output has no __v_uint typedef'
	assert include_index >= 0, 'the user header is not included'
	assert int_index < include_index, '__v_int is defined after the user header'
	assert uint_index < include_index, '__v_uint is defined after the user header'
	// The C typedefs of the deprecated V names outlive the V types themselves.
	assert code.contains('typedef ptrdiff_t isize;\n')
	assert code.contains('typedef size_t usize;\n')
	// The typedef is an alias, not a new spelling: generated signatures keep the
	// native `i64`/`i32`. That is what makes `__v_int` ABI-neutral.
	assert code.contains('${int_ct} add(${int_ct} a, ${int_ct} b)')
}

// A program with no `#include` at all still gets the names: the typedefs are not
// part of the system-libc preamble any more.
fn test_c_code_without_includes_gets_the_names() {
	root := os.join_path(os.vtmp_dir(), 'platform_int_c_names_insert_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	header := os.join_path(root, 'names.h')
	os.write_file(header, 'static i64 c_names_inserted_int(void) {
	__v_int value = 60;
	return value + 2;
}

static i64 c_names_inserted_isize(void) {
	isize value = 50;
	return value + 3;
}

static i64 c_names_inserted_usize(void) {
	usize value = sizeof(usize);
	return (i64)value;
}
')!
	header_c := header.replace('\\', '/')
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

#insert "${header_c}"

fn C.c_names_inserted_int() i64
fn C.c_names_inserted_isize() i64
fn C.c_names_inserted_usize() i64

fn main() {
	assert C.c_names_inserted_int() == 62
	assert C.c_names_inserted_isize() == 53
	assert C.c_names_inserted_usize() == i64(sizeof(voidptr))
	println("ok")
}
')!
	exe := os.join_path(root, 'main') + $if windows { '.exe' } $else { '' }
	compile := os.exec([@VEXE, '-o', exe, source])
	assert compile.exit_code == 0, compile.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
}
