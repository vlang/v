module fastc

import os
import time
import v.cmdexec
import v.pref

fn declaration_abi_run_c(name string, source string) {
	root := os.join_path(os.vtmp_dir(), 'fastc_declaration_abi_${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(path, source) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-Werror=incompatible-pointer-types',
		'-o', program, path])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_target_globals_initialize_only_when_vinit_is_called() {
	$if !macos && !linux {
		return
	}
	mut prefs := pref.new_preferences()
	prefs.target_libc_headers = true
	definition := fastc_target_startup_definition(prefs, true)
	declaration_abi_run_c('startup', '#include <stddef.h>\n#include <stdlib.h>\n' + r'
static int allocations_ready;
static int initialized;
void v_fastc_init_globals(void) {
	if (!allocations_ready) abort();
	initialized = 42;
}
' + definition + r'
int main(void) {
	if (initialized != 0) abort();
	allocations_ready = 1;
	_vinit(0, NULL);
	if (initialized != 42) abort();
	return 0;
}
')
}

const declaration_target_abi_root = os.join_path(os.vtmp_dir(),
	'fastc_target_abi_${os.getpid()}_${time.now().unix_nano()}')

const declaration_abi_ptrdiff_source = $embed_file('testdata/declaration_abi/target_ptrdiff.vv').to_string()

fn testsuite_end() {
	os.rmdir_all(declaration_target_abi_root) or {}
}

fn declaration_target_abi_program() !string {
	root := declaration_target_abi_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	for name, fixture in {
		'target_constness': $embed_file('testdata/declaration_abi/target_constness.vv').to_string()
		'target_write':     $embed_file('testdata/declaration_abi/target_write.vv').to_string()
		'target_ptrdiff':   declaration_abi_ptrdiff_source
	} {
		os.write_file(os.join_path(root, '${name}.v'), fixture.replace_once('fn main() {',
			'fn check_${name}() {'))!
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_TARGET_ABI_CASE") }
	if selected == unsafe { nil } { panic("missing target ABI test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"target_constness" { check_target_constness() }
		"target_write" { check_target_write() }
		"target_ptrdiff" { check_target_ptrdiff() }
		"all_cases" {
			check_target_constness()
			println("target_constness")
			check_target_write()
			println("target_write")
			check_target_ptrdiff()
			println("target_ptrdiff")
		}
		else { panic("unknown target ABI test case") }
	}
}
')!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.target_libc_headers = true
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	source := generate_files([root], prefs)!
	// Vinix's VINIX_V_RUNTIME declarations intentionally omit const on V definitions.
	contract := '#include <stddef.h>\nvoid *native_copy(void *, void *, size_t);\n'
	support := $embed_file('testdata/declaration_abi/target_constness.c').to_string()
	generated := os.join_path(root, 'main.c')
	os.write_file(generated, contract + source + support +
		'\nptrdiff_t native_difference(void) { return -15; }\n')!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-Werror=incompatible-pointer-types',
		'-o', program, generated])
	assert build.exit_code == 0, build.output
	return program
}

fn run_declaration_target_abi_case(name string) {
	program := declaration_target_abi_program() or { panic(err) }
	batch := os.getenv('VTEST_ONLY_FN') == ''
	completed := '${program}.passed'
	if batch && os.is_file(completed) {
		return
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_TARGET_ABI_CASE': if batch { 'all_cases' } else { name }
	})
	assert run.exit_code == 0, '${name}: ${run.output}'
	if batch {
		assert run.output.split_into_lines() == ['target_constness', 'target_write', 'target_ptrdiff'], run.output
		os.write_file(completed, '') or { panic(err) }
	}
}

fn test_fastc_target_exports_match_unqualified_target_header_prototypes() {
	$if macos || linux {
		run_declaration_target_abi_case('target_constness')
	}
}

fn test_fastc_target_native_prototypes_match_exported_write_constness_and_abi() {
	$if macos || linux {
		program := declaration_target_abi_program() or { panic(err) }
		source := os.read_file(os.join_path(os.dir(program), 'main.c')) or { panic(err) }
		assert source.contains('extern ptrdiff_t write(i32, voidptr, usize);'), source
		assert !source.contains('extern ptrdiff_t write(i32, const void*'), source
		run_declaration_target_abi_case('target_write')
	}
}

fn test_fastc_interpolates_native_pointer_differences() {
	$if macos || linux {
		mut prefs := pref.new_preferences()
		prefs.vroot = @VEXEROOT
		source := generate(declaration_abi_ptrdiff_source, 'ptrdiff.c.v', prefs) or { panic(err) }
		assert source.contains('extern ptrdiff_t native_difference('), source
		declaration_abi_run_c('ptrdiff', '#include <stddef.h>\n' + source +
			'\nptrdiff_t native_difference(void) { return -15; }\n')
		program := declaration_target_abi_program() or { panic(err) }
		target := os.read_file(os.join_path(os.dir(program), 'main.c')) or { panic(err) }
		assert target.contains('extern ptrdiff_t native_difference('), target
		run_declaration_target_abi_case('target_ptrdiff')
	}
}
