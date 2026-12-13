module fastc

import os
import time
import v.pref
import v.cmdexec

fn test_conditional_native_includes_preserve_parallel_units() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_conditional_include_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'value.h'), '#define CONDITIONAL_VALUE 42\n')!
	os.write_file(os.join_path(root, 'helper.c.v'), fastc_conditional_macro_source)!
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { assert helper() == 42 }\n')!
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	prefs.ccompiler = 'tinyc'
	prefs.backend = 'fastc'
	generation := generate_files_with_source_paths([root], prefs)!
	assert generation.units.unit_starts.len > 2
	run_fastc_conditional_include_case('conditional_macro')!
	assert !fastc_conditional_directives_only(['#if 1\nint value;\n#endif\n'])
	assert !fastc_conditional_directives_only(['#if 1\n#define VALUE 42\nint value;\n#endif\n'])
	// Macro-only blocks are shared like the unconditional directives hoisted to the head.
	assert fastc_conditional_directives_only(['#if 1\n#define VALUE 42\n#else\n#undef VALUE\n#endif\n'])
}

// A conditional block that defines an implementation macro before an include keeps one
// owner: a copy in every unit would define the header's functions in each.
fn test_conditional_implementation_include_keeps_one_owner() ! {
	assert !fastc_conditional_directives_only(['#if 1\n#define VALUE_IMPLEMENTATION\n#include "value.h"\n#endif\n'])
	assert fastc_conditional_directives_only(['#if 1\n#include "value.h"\n#endif\n'])
	run_fastc_conditional_include_case('implementation_owner')!
}

fn test_struct_spread_from_result_call_with_named_arguments_and_fallback() ! {
	run_fastc_conditional_include_case('spread_result')!
	if os.find_abs_path_of_executable('clang') != none {
		root := os.join_path(fastc_conditional_include_root, 'clang')
		os.mkdir_all(root)!
		os.write_file(os.join_path(root, 'main.v'), fastc_conditional_spread_source +
			'\nfn main() { check_spread_result() }\n')!
		suffix := $if windows { '.exe' } $else { '' }
		program := os.join_path(root, 'program${suffix}')
		built := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'clang', '-nocache', '-o', program,
			root])
		assert built.exit_code == 0, built.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
}

const fastc_conditional_include_root = os.join_path(os.real_path(os.vtmp_dir()),
	'fastc_conditional_include_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_conditional_include_root) or {}
}

fn fastc_conditional_include_program() !string {
	root := fastc_conditional_include_root
	suffix := $if windows { '.exe' } $else { '' }
	program := os.join_path(root, 'program${suffix}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'value.h'), '#define CONDITIONAL_VALUE 42\n')!
	os.write_file(os.join_path(root, 'conditional_macro.c.v'), fastc_conditional_macro_source)!
	os.write_file(os.join_path(root, 'implementation.h'), 'int conditional_value(void);
#ifdef VALUE_IMPLEMENTATION
int conditional_value(void) { return 42; }
#endif
')!
	os.write_file(os.join_path(root, 'conditional_implementation.c.v'), fastc_conditional_implementation_source)!
	os.write_file(os.join_path(root, 'spread_result.v'), fastc_conditional_spread_source)!
	os.write_file(os.join_path(root, 'main.v'), r'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_CONDITIONAL_INCLUDE_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	name := unsafe { cstring_to_vstring(selected) }
	all_probes := name == "all_probes"
	if name == "conditional_macro" || all_probes {
		if all_probes { println("conditional_macro") }
		assert helper() == 42
		if !all_probes { return }
	}
	if name == "implementation_owner" || all_probes {
		if all_probes { println("implementation_owner") }
		assert implementation_value() == 42
		if !all_probes { return }
	}
	if name != "spread_result" && !all_probes { panic("unknown test case") }
	if all_probes { println("spread_result") }
	check_spread_result()
	if all_probes { println("end") }
}
')!
	// Use multiple workers so that an implementation included by more than one unit fails to link.
	built := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-cc', 'tcc', '-nocache', '-o',
		program, root], '', {
		'VJOBS': '4'
	})
	assert built.exit_code == 0, built.output
	return program
}

fn run_fastc_conditional_include_case(name string) ! {
	program := fastc_conditional_include_program()!
	$if macos || linux {
		if os.getenv('VTEST_ONLY_FN') == '' {
			completed := program + '.passed'
			if !os.is_file(completed) {
				run := cmdexec.run_in_merged_with_env(program, [], '', {
					'FASTC_CONDITIONAL_INCLUDE_CASE': 'all_probes'
				})
				assert run.exit_code == 0, run.output
				assert run.output.split_into_lines() == ['conditional_macro', 'implementation_owner',
					'spread_result', 'end'], run.output
				os.write_file(completed, '')!
			}
			return
		}
	}
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_CONDITIONAL_INCLUDE_CASE': name
	})
	assert run.exit_code == 0, run.output
}

const fastc_conditional_macro_source = r'module main
#if defined(__TINYC__)
#include "@DIR/value.h"
#else
#include "@DIR/value.h"
#endif
fn helper() int { return C.CONDITIONAL_VALUE }
'

const fastc_conditional_implementation_source = r'module main
#if 1
#define VALUE_IMPLEMENTATION
#include "@DIR/implementation.h"
#endif
fn C.conditional_value() int
fn implementation_value() int { return C.conditional_value() }
'

const fastc_conditional_spread_source = r'module main
struct Box { value int enabled bool }
@[params]
struct Config { value int }
fn make(config Config) !Box {
	if config.value < 0 { return error("negative") }
	return Box{value: config.value, enabled: true}
}
fn recover() Box {
	return Box{
		...make(value: -1) or { Box{value: 19} }
		enabled: true
	}
}
fn check_spread_result() {
	value := Box{
		...make(value: 7) or { panic(err) }
		enabled: false
	}
	assert value.value == 7
	assert !value.enabled
	assert recover() == Box{value: 19, enabled: true}
}
'
