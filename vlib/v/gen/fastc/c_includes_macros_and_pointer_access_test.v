module fastc

import os
import time
import v.cmdexec
import v.pref

const c_errno_local_source = r'module main
#include <errno.h>

fn main() {
	C.errno = 23
	mut errno := C.errno
	C.errno = 0
	assert errno == 23
	errno += 1
	assert errno == 24
	C.errno = errno
	assert C.errno == 24
	println(errno)
}
'

fn test_fastc_local_errno_does_not_collide_with_c_library_macro() {
	mut prefs := pref.new_preferences()
	prefs.building_v = true
	c_source := generate(c_errno_local_source, 'errno_local.c.v', prefs) or { panic(err) }
	assert c_source.contains(' __vf_keyword_errno = (errno);'), c_source
	assert c_source.contains('errno=__vf_keyword_errno;'), c_source
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_errno_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.c.v'), c_errno_local_source) or { panic(err) }
	program := os.join_path(root, 'program')
	compiled := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'tcc', '-gc', 'none', '-nocache', '-o',
		program, root])
	assert compiled.exit_code == 0, compiled.output
	executed := cmdexec.run(program, [])
	assert executed.exit_code == 0, executed.output
	assert executed.output == '24\n'
}

const pointer_member_param_source = 'module main

struct Foo {
	a int = 7
}

fn show(p &Foo) int {
	return p.a
}

fn main() {
	x := &Foo{}
	println(show(x))
}
'

// run_pointer_member_fastc_program compiles `source` with the fastc backend, runs it,
// and returns its stdout. A clang `.`/`->` mismatch surfaces as a build failure.
fn run_pointer_member_fastc_program(name string, source string) !string {
	root := os.join_path(os.vtmp_dir(), 'fastc_${name}_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), source)!
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	if build.exit_code != 0 {
		return error('fastc build failed: ${build.output}')
	}
	run := cmdexec.run(program, [])
	if run.exit_code != 0 {
		return error('fastc program failed: ${run.output}')
	}
	return run.output
}

const pointer_member_nested_unsafe_source = 'module main

struct Foo {
	a int = 7
	b int = 3
}

fn main() {
	x := &Foo{}
	y := x
	w := unsafe { unsafe { *y }.b + unsafe { *y }.a }
	u := unsafe { unsafe { *y }.b }
	println(w)
	println(u)
}
'

// The nested `unsafe` form is accepted by fastc only; the native checker rejects it, so this
// fixture is fastc-specific input and must not be copied into a native-backend test.
fn test_fastc_nested_unsafe_deref_member_access_groups_each_block() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('nested_unsafe_deref', pointer_member_nested_unsafe_source) or {
		panic(err)
	}
	// Each nested block's dereference is grouped on its own: 3 + 7 and 3.
	assert output.split_into_lines() == ['10', '3']
}

const pointer_index_unsafe_deref_source = 'module main

fn main() {
	arr := [1, 2, 3]
	y := &arr
	v := unsafe { *y }[1]
	w := unsafe { *y }[2] + 10
	println(v)
	println(w)
}
'

fn test_fastc_unsafe_deref_index_access_groups_the_deref() {
	$if !macos && !linux {
		return
	}
	output := run_pointer_member_fastc_program('unsafe_deref_index', pointer_index_unsafe_deref_source) or {
		panic(err)
	}
	assert output.split_into_lines() == ['2', '13']
}

fn test_fastc_pointer_param_member_access_builds_from_a_single_file() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_param_file_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_param_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '7', run.output
}

const pointer_member_nested_value_source = 'module main

struct Inner {
	a int = 3
}

struct Outer {
	sub Inner
}

fn main() {
	p := &Outer{}
	println(p.sub.a)
}
'

// The receiver `p.sub` is a value struct reached through a pointer local, so the final `.`
// must stay `.`. Typing the receiver from the pointer local alone would emit `->` here.
fn test_fastc_pointer_local_nested_value_member_keeps_dot() {
	$if !macos && !linux {
		return
	}
	// Single-file build: folder-mode builds do not reach this emission path.
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_nested_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_nested_value_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '3', run.output
}

const pointer_member_call_root_source = 'module main

struct Foo {
	a int = 5
}

fn make_foo() &Foo {
	return &Foo{}
}

fn main() {
	p := &Foo{}
	println(make_foo().a)
	println(unsafe { p }.a)
}
'

// The receiver `make_foo()` is a call root that only full receiver inference types as a pointer.
// The `unsafe { p }` receiver is a parenthesized root typed the same way. Both must emit `->`.
// Typing the receiver through the member-access path alone would emit `.` on a pointer.
fn test_fastc_pointer_call_and_unsafe_roots_emit_arrow() {
	$if !macos && !linux {
		return
	}
	// Single-file build: folder-mode builds do not reach this emission path.
	root := os.join_path(os.vtmp_dir(), 'fastc_pointer_call_root_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, pointer_member_call_root_source) or { panic(err) }
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-gc', 'none', '-o',
		program, source_file], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':                   @VEXE
		'VFLAGS':                 ''
		'VOSARGS':                ''
		'V_MACOS_V3_NO_FALLBACK': '1'
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5\n5', run.output
}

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

const native_include_path_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

fn test_native_owner_keeps_symlinked_and_parent_relative_headers() ! {
	$if !macos {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_native_owner_paths_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'include'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_owner_paths' }")!
	header := os.join_path(root, 'native.h')
	// Clang accepts this block; TinyCC must consume the explicit V binding only.
	os.write_file(header, 'static int native_value(void) { return ((int (^)(void))^{ return 42; })(); }\n')!
	os.symlink(header, os.join_path(root, 'alias.h'))!
	for include in ['alias.h', 'include/../native.h'] {
		os.write_file(os.join_path(root, 'main.c.v'), 'module main\n' +
			'#flag darwin -framework Foundation\n' +
			'#include "@VMODROOT/${include}"\n' +
			'fn C.native_value() i32\nfn main() { assert C.native_value() == 42 }\n')!
		program := os.join_path(root, 'program')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program,
			root], '', native_include_path_compiler_env)
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
}

fn test_native_constant_from_another_file_header_keeps_the_module_headers() ! {
	$if !macos {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_native_module_constants_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'native_module_constants' }")!
	os.write_file(os.join_path(root, 'native.h'), '#undef NATIVE_LIMIT\n#define NATIVE_LIMIT 4\nstatic int native_value(void) { return 42; }\n')!
	// A default that applies only without the other header: the program compiles
	// either way, with another value.
	os.write_file(os.join_path(root, 'limits.h'), '#ifndef NATIVE_LIMIT\n#define NATIVE_LIMIT 2\n#endif\n')!
	os.write_file(os.join_path(root, 'main.c.v'), 'module main\n' +
		'#flag darwin -framework Foundation\n' + '#include "@VMODROOT/native.h"\n' +
		'fn C.native_value() i32\n' +
		'fn main() {\n\tassert C.native_value() == 42\n\tassert native_limit() == 4\n}\n')!
	program := os.join_path(root, 'program')
	// The file that reads the constant has a header of its own, but the constant
	// comes from the header that the other file includes for a declared function.
	// An include in a V file does not establish where its constants come from, so
	// the headers of the module stay in the TinyCC program.
	for include in ['<stdio.h>', '"@VMODROOT/limits.h"'] {
		os.write_file(os.join_path(root, 'limits.c.v'), 'module main\n' + '#include ${include}\n' +
			'fn native_limit() int {\n\treturn C.NATIVE_LIMIT\n}\n')!
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program,
			root], '', native_include_path_compiler_env)
		assert build.exit_code == 0, build.output
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
	}
}

fn test_native_include_paths_resolve_dir_like_the_emitted_directive() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_native_include_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'webgl'))!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'webgl', 'native.c.v')
	os.write_file(source, 'module webgl\n')!
	prefs := pref.new_preferences()
	header := fastc_native_quoted_include_path('include "@DIR/native.h"', source, prefs) or {
		panic('missing quoted include')
	}
	assert header == os.join_path(os.real_path(os.join_path(root, 'webgl')), 'native.h')
	emitted := fastc_resolve_c_pseudo_paths('include "@DIR/native.h"', prefs.vroot, source)
	assert emitted == 'include "${header}"'
}

fn test_fastc_includes_headers_staged_beside_a_symlinked_v_source() ! {
	$if windows {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_staged_include_${os.getpid()}')
	original := os.join_path(root, 'original')
	project := os.join_path(root, 'app')
	staged := os.join_path(project, 'bridge')
	os.mkdir_all(original)!
	os.mkdir_all(staged)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(original, 'bridge.c.v')
	os.write_file(source, 'module bridge\n#include "@DIR/native.h"\n#include "original.h"\npub fn value() int { return C.BRIDGE_VALUE }\n')!
	os.symlink(source, os.join_path(staged, 'bridge.c.v'))!
	os.write_file(os.join_path(staged, 'native.h'), '#define BRIDGE_VALUE 42\n')!
	os.write_file(os.join_path(original, 'original.h'), '')!
	os.write_file(os.join_path(project, 'main.v'), 'module main\nimport bridge\nfn main() { assert bridge.value() == 42 }\n')!
	output := os.join_path(root, 'program.c')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-o', output, project], '', native_include_path_compiler_env)
	assert build.exit_code == 0, build.output
	generated := os.read_file(output)!
	assert generated.contains('#include "${os.join_path(staged, 'native.h')}"')
	assert generated.contains('#include "${os.join_path(original, 'original.h')}"')
}

fn test_fastc_emits_native_dependencies_before_their_importers() ! {
	prefs := pref.new_preferences()
	mut sources := []FastcSourceFile{}
	inputs := {
		'consumer.c.v': 'module consumer\nimport provider as _\n#include "consumer.h"\n'
		'provider.c.v': 'module provider\n#include "provider.h"\n'
	}
	for path in ['consumer.c.v', 'provider.c.v'] {
		text := inputs[path]
		sources << FastcSourceFile{
			path:   path
			source: text
			header: fastc_scan_source_header(text, path, prefs)!
		}
	}
	// Discovery can present the consumer first. Resolve the V import edge
	// before emitting its include, without inspecting either native header.
	generated, _, _ := generate_source_files(sources, map[string]string{}, prefs)!
	provider := generated.index('#include "provider.h"') or { panic('provider include missing') }
	consumer := generated.index('#include "consumer.h"') or { panic('consumer include missing') }
	assert provider < consumer
}

fn test_fastc_pkgconfig_preserves_the_argument_and_flag_boundaries() ! {
	$if windows {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_pkgconfig_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	tool := os.join_path(root, 'pkg-config')
	os.write_file(tool, '#!/bin/sh\n[ "$#" -eq 2 ] && [ "$1" = "--cflags" ] && [ "$2" = "some library" ] || exit 1\nprintf \'%s\\n\' \'-I"some directory" -DFOO=1\'\n')!
	os.chmod(tool, 0o700)!
	old_path := os.getenv_opt('PATH')
	os.setenv('PATH', root, true)
	defer {
		if value := old_path {
			os.setenv('PATH', value, true)
		} else {
			os.unsetenv('PATH')
		}
	}
	assert fastc_pkgconfig_flags('--cflags "some library"')! == ['-Isome directory', '-DFOO=1']
}
