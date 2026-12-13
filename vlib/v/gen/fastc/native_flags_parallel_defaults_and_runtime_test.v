module fastc

import os
import v.cmdexec
import v.pref

fn test_fastc_native_input_deduplication_preserves_link_order_and_option_operands() {
	inputs := ['helper.c', 'helper.o', 'helper.obj', 'helper.m', 'helper.mm']
	assert fastc_deduplicate_native_files([...inputs, ...inputs]) == inputs
	flags := ['-I', 'helper.c', 'helper.c', '-L', 'helper.o', 'helper.o', '-force_load', 'helper.o',
		'-l', 'helper.c', 'helper.c', 'first.a', 'second.a', 'first.a', '-lcycle', '-lcycle', '-include',
		'helper.c', 'native.lib', 'native.lib']
	assert fastc_deduplicate_native_files(flags) == ['-I', 'helper.c', 'helper.c', '-L', 'helper.o',
		'helper.o', '-force_load', 'helper.o', '-l', 'helper.c', 'first.a', 'second.a', 'first.a',
		'-lcycle', '-lcycle', '-include', 'helper.c', 'native.lib', 'native.lib']
}

fn test_fastc_native_inputs_shared_by_imports_are_emitted_once() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_shared_native_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'shared_native' }")!
	helper := os.join_path(root, 'shared.c')
	os.write_file(helper, 'int shared_value(void) { return 42; }\n')!
	native_helper := os.real_path(helper)
	for name in ['first', 'second'] {
		os.mkdir_all(os.join_path(root, name))!
		os.write_file(os.join_path(root, name, name + '.v'), 'module ${name}\n#flag @VMODROOT/shared.o\nfn C.shared_value() int\npub fn value() int { return C.shared_value() }\n')!
	}
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'import first\nimport second\nfn main() { assert first.value() + second.value() == 84 }\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	generation := generate_files_with_source_paths([main], prefs)!
	// `@VMODROOT/shared.o` keeps its `/` after the root, which uses `\` on Windows.
	assert generation.c_flags.filter(it.replace('\\', '/') == native_helper.replace('\\', '/')).len == 1, generation.c_flags.str()
}

// math links a module-definition file for Windows TinyCC (`#flag windows ... .def`),
// which TinyCC takes as a link input like a library.
fn test_fastc_windows_module_definition_file_is_a_link_input() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_def_input_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'imports.def'), 'LIBRARY ucrtbase.dll\nEXPORTS\nfma\n')!
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, '#flag windows @DIR/imports.def\nfn main() {}\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.ccompiler = 'tinyc'
	prefs.target = pref.target_from('windows', 'amd64')!
	generation := generate_files_with_source_paths([source_file], prefs)!
	assert generation.c_flags.any(os.file_name(it) == 'imports.def'), generation.c_flags.str()
}

fn test_fastc_native_flags_select_existing_paths() {
	root := os.join_path(os.vtmp_dir(), 'fastc native flags ${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	missing := os.join_path(root, 'missing.so')
	first := os.join_path(root, 'first.so')
	second := os.join_path(root, 'second.so')
	os.write_file(first, '') or { panic(err) }
	os.write_file(second, '') or { panic(err) }
	for macro_name in [r'$first_existing', r'$when_first_existing'] {
		args := fastc_c_flag_args("${macro_name}('${missing}', '${first}', '${second}')", root,
			os.join_path(root, 'main.v')) or { panic(err) }
		assert args == [first], args.str()
		prefixed := fastc_c_flag_args("-I${macro_name}('${missing}', '@VEXEROOT')", root,
			os.join_path(root, 'main.v')) or { panic(err) }
		assert prefixed == ['-I${root}'], prefixed.str()
	}
	args := fastc_c_flag_args("-I\$when_first_existing('${missing}') -DIGNORED=1", root,
		os.join_path(root, 'main.v')) or { panic(err) }
	assert args.len == 0
	if _ := fastc_c_flag_args("\$first_existing('${missing}')", root,
		os.join_path(root, 'main.v')) {
		assert false, 'a required missing path was accepted'
	} else {
		assert err.msg().contains('none of the paths'), err.msg()
	}

	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	source_file := os.join_path(root, 'main.v')
	os.write_file(source_file, "#flag \$when_first_existing('${missing}', '${first}')\nfn main() {}") or {
		panic(err)
	}
	generated := generate_files_with_source_paths([source_file], prefs) or { panic(err) }
	assert first in generated.c_flags, generated.c_flags.str()
	os.write_file(source_file, "#flag \$when_first_existing('${missing}')\nfn main() {}") or {
		panic(err)
	}
	skipped := generate_files_with_source_paths([source_file], prefs) or { panic(err) }
	assert skipped.c_flags.len == 0, skipped.c_flags.str()
}

fn test_fastc_linux_atomic_library_directives() {
	root := os.join_path(os.vtmp_dir(), 'fastc_linux_atomic_flags_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'import sync.stdatomic as _\nfn main() {}') or {
		panic(err)
	}
	for arch in ['amd64', 'arm64'] {
		mut prefs := pref.new_preferences()
		prefs.vroot = @VEXEROOT
		prefs.building_v = true
		prefs.ccompiler = 'tinyc'
		prefs.target = pref.target_from('linux', arch) or { panic(err) }
		prefs.user_defines << 'v3_backend'
		generation := generate_files_with_source_paths([root], prefs) or { panic(err) }
		assert generation.source_paths.any(it.replace('\\', '/').ends_with('sync/stdatomic/1.declarations.c.v'))
		assert !generation.c_flags.any(it.contains(r'$when_first_existing'))
		assert generation.c_source().contains('int main(')
	}
}

fn test_fastc_linux_gc_atomic_support_without_sync_import() {
	root := os.join_path(os.vtmp_dir(), 'fastc_linux_gc_atomic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { println(42) }') or { panic(err) }
	for libc in ['musl', 'glibc'] {
		for arch in ['amd64', 'arm64'] {
			mut prefs := pref.new_preferences()
			prefs.vroot = @VEXEROOT
			prefs.backend = 'fastc'
			prefs.building_v = true
			prefs.ccompiler = 'tinyc'
			prefs.target = pref.target_from('linux', arch) or { panic(err) }
			prefs.user_defines = ['v3_backend', 'gcboehm', libc]
			// Exercise both initial resolution and reuse of its source memo.
			for _ in 0 .. 2 {
				generation := generate_files_with_source_paths([root], prefs) or { panic(err) }
				assert generation.source_paths.any(it.ends_with('builtin_d_gcboehm.c.v'))
				has_stdatomic := generation.source_paths.any(it.replace('\\', '/').ends_with('sync/stdatomic/1.declarations.c.v'))
				assert has_stdatomic == !(libc == 'musl' && arch == 'amd64'), '${libc}/${arch}'
				assert !generation.c_flags.any(it.ends_with('atomic.S')), generation.c_flags.str()
				assert generation.c_source().contains('int main(')
			}
		}
	}
}

fn test_fastc_native_helpers_link_before_static_archives() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_native_archive_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	provider := os.join_path(root, 'provider.c')
	object := os.join_path(root, 'provider.o')
	archive := os.join_path(root, 'provider.a')
	os.write_file(provider, 'int library_answer(void) { return 42; }\n') or { panic(err) }
	// Match FastC's object format; the macOS system compiler emits Mach-O.
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	compiled := cmdexec.run(tcc, [
		'-B${os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'lib')}',
		'-c',
		provider,
		'-o',
		object,
	])
	assert compiled.exit_code == 0, compiled.output
	archived := cmdexec.run(tcc, ['-ar', 'rcs', archive, object])
	assert archived.exit_code == 0, archived.output
	os.write_file(os.join_path(root, 'helper.c'),
		'int library_answer(void);\nint native_answer(void) { return library_answer(); }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'main.c.v'), r'module main
#flag @DIR/provider.a
#flag @DIR/helper.c
@[c_extern]
fn C.native_answer() i32
fn main() {
	assert C.native_answer() == 42
	println("archive")
}
') or { panic(err) }
	for jobs in ['1', '2'] {
		program := os.join_path(root, 'program_${jobs}')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-o',
			program, root], '', {
			'VFLAGS':  ''
			'VOSARGS': ''
			'VJOBS':   jobs
		})
		assert build.exit_code == 0, '${jobs} jobs: ${build.output}'
		run := cmdexec.run(program, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'archive', run.output
	}
}

fn test_fastc_prepared_link_recognizes_native_c_sources() {
	$if macos && !tinyc && !fastc_selfhost ?&& !v3_backend ? {
		root := os.join_path(os.vtmp_dir(), 'fastc_link_source_${os.getpid()}')
		os.mkdir_all(root) or { panic(err) }
		defer { os.rmdir_all(root) or {} }
		source := os.join_path(root, 'helper.c')
		os.write_file(source, 'int native_answer(void) { return 42; }\n') or { panic(err) }
		assert fastc_libtcc_is_link_input(source)
		assert !fastc_libtcc_is_link_input(os.join_path(root, 'missing.c'))
		assert !fastc_libtcc_is_link_input(root)
		tcc_lib := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'lib')
		sdk := cmdexec.macos_sdk_root()
		assert sdk != ''
		mut link := fastc_prepare_link(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe'),
			tcc_lib, ['-std=gnu11', '-B${tcc_lib}', '-Werror=implicit-function-declaration'],
			['-L${tcc_lib}', '-L${os.join_path(sdk, 'usr', 'lib')}'])
		defer { fastc_discard_link(mut link) }
		assert fastc_prepared_link_accepts_inputs(&link)
	}
}

fn test_fastc_existing_path_macros_preserve_quoted_commas() {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'fastc_quoted_paths_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'native, helper.a')
	os.write_file(path, '') or { panic(err) }
	selected, enabled := fastc_expand_existing_path_macros('PRE\$first_existing("@DIR/missing", "@DIR/native, helper.a")POST', root, os.join_path(root, 'main.v')) or { panic(err) }
	assert enabled
	// `@DIR/native, helper.a` keeps its `/` after the directory, which uses `\` on Windows.
	expanded := '${root}/native, helper.a'
	assert selected == 'PRE' + os.quoted_path(expanded) + 'POST'
	optional, optional_enabled := fastc_expand_existing_path_macros(r"-L$when_first_existing('@DIR/native, helper.a', '@DIR/missing')", root, os.join_path(root, 'main.v')) or { panic(err) }
	assert optional_enabled
	assert optional == '-L' + os.quoted_path(expanded)
}

fn test_fastc_linux_prealloc_without_spawn_requires_pthread_linking() {
	root := os.join_path(os.vtmp_dir(), 'fastc_linux_tls_link_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { println(42) }') or { panic(err) }
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.backend = 'fastc'
	prefs.building_v = true
	prefs.ccompiler = 'tinyc'
	prefs.target = pref.target_from('linux', 'amd64') or { panic(err) }
	prefs.user_defines = ['v3_backend', 'gc_none', 'prealloc']
	generation := generate_files_with_source_paths([root], prefs) or { panic(err) }
	assert generation.c_source().contains('pthread_key_create')
	assert generation.uses_threads
}

// The gettid helper declares `syscall` itself: a strict feature mode such as
// `-D_POSIX_C_SOURCE=200809L` hides glibc's declaration in <unistd.h>.
fn test_fastc_glibc_gettid_helper_compiles_in_a_strict_feature_mode() {
	$if !(linux && glibc) {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_strict_gettid_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'strict.c')
	os.write_file(source, c_selfhost_preamble_includes + c_selfhost_post_directives +
		'int main(void) { return gettid() == getpid() ? 0 : 1; }\n') or { panic(err) }
	program := os.join_path(root, 'strict')
	tcc_base := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'lib', 'tcc')
	compiled := cmdexec.run(os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe'), [
		'-B${tcc_base}',
		'-D_POSIX_C_SOURCE=200809L',
		'-Werror=implicit-function-declaration',
		'-o',
		program,
		source,
	])
	assert compiled.exit_code == 0, compiled.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_glibc_gettid_declares_syscall_with_strict_feature_flags() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_gettid_declaration_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	// A strict system header can hide syscall; check the actual preamble without its prototype.
	source := '#include <stddef.h>\ntypedef int pid_t;\n#ifndef __linux__\n#define __linux__ 1\n#endif\n#ifndef __GLIBC__\n#define __GLIBC__ 2\n#endif\n#define SYS_gettid 186\n' + c_selfhost_post_directives.all_before('#ifndef memory_order_relaxed')
	path := os.join_path(root, 'gettid.c')
	os.write_file(path, source) or { panic(err) }
	check := cmdexec.run('cc', ['-std=c11', '-D_POSIX_C_SOURCE=200809L',
		'-Werror=implicit-function-declaration', '-fsyntax-only', path])
	assert check.exit_code == 0, check.output
}

fn test_fastc_os_execute_capture_flags_match_target_and_freestanding_mode() ! {
	os_dir := os.join_path(@VEXEROOT, 'vlib', 'os')
	object := os.join_path(os_dir, 'execute_capture_nix.o')
	helper := if os.is_file(object) {
		object
	} else {
		os.join_path(os_dir, 'execute_capture_nix.c')
	}
	for target_os in ['windows', 'linux', 'macos'] {
		for freestanding in [false, true] {
			mut prefs := pref.new_preferences()
			prefs.vroot = @VEXEROOT
			prefs.building_v = true
			prefs.target = pref.target_from(target_os, 'amd64')!
			if freestanding {
				prefs.user_defines << 'freestanding'
			}
			files := pref.get_v_files_from_dir_for_target(os_dir, prefs.user_defines, prefs.target)
				.filter(os.file_name(it).starts_with('execute_capture_'))
			mut sources := []FastcSourceFile{}
			for path in files {
				source := os.read_file(path)!
				sources << FastcSourceFile{
					path:   path
					source: source
					header: fastc_scan_source_header(source, path, prefs)!
				}
			}
			_, _, flags := generate_source_files(sources, map[string]string{}, prefs)!
			expected := if target_os != 'windows' && !freestanding { [helper] } else { []string{} }
			// `@VEXEROOT/vlib/os/...` keeps its `/` after the root, which uses `\` on Windows.
			assert flags.map(it.replace('\\', '/')) == expected.map(it.replace('\\', '/')), '${target_os}, freestanding=${freestanding}: ${flags}'
		}
	}
}

fn test_fastc_cross_target_prod_uses_target_allocator_defines() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_target_prod_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), r'module main
$if prealloc ? { $compile_error("target libc must retain its own allocator") }
$if parallel ? { $compile_error("target libc must retain its own runtime defines") }
$if prod {
	fn production_target() int { return 42 }
} $else {
	$compile_error("cross-target C output must preserve production branches")
}
fn main() { production_target() }
') or { panic(err) }
	c_file := os.join_path(root, 'kernel.c')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-prod', '-nocache', '-os',
		'vinix', '-arch', pref.host_arch(), '-target-libc-headers', '-nofloat', '-gc', 'none',
		'-no-closures', '-d', 'no_backtrace', '-exclude', '@vlib/builtin/backtraces_nix.c.v', '-o',
		c_file, root], os.real_path(os.join_path(@DIR, '../../../..')), {
		'VEXE':    @VEXE
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	c_source := os.read_file(c_file) or { panic(err) }
	assert c_source.contains('main__production_target('), c_source
	assert !c_source.contains('static _Thread_local VMemoryBlock* g_memory_block;'), c_source
}

fn test_fastc_target_output_preserves_kernel_entry_and_native_callback_names() {
	mut prefs := pref.new_preferences()
	prefs.target_libc_headers = true
	prefs.target = pref.target_from('vinix', 'amd64') or { panic(err) }
	prefs.is_prod = true
	c_source := generate(r'module main
fn C.native_hook(value int) int
@[export: "native_callback"]
fn callback(value int) int { return value + 1 }
fn kmain() {
	C.native_hook(callback(41))
}
fn main() { kmain() }
', 'target_callbacks.v', prefs) or { panic(err) }
	assert c_source.contains('void main__kmain(void)'), c_source
	assert c_source.contains('native_callback('), c_source
	assert c_source.contains('extern int native_hook(int);'), c_source
	assert !c_source.contains('setvbuf(stdout'), c_source
	assert !c_source.contains('atexit(v_fastc'), c_source
}

fn test_fastc_staged_target_sources_keep_local_modules_and_filtered_siblings() {
	root := os.join_path(os.vtmp_dir(), 'fastc_staged_target_${os.getpid()}')
	original := os.join_path(root, 'original')
	stage := os.join_path(root, 'stage')
	vroot := os.join_path(root, 'vroot')
	for dir in [original, os.join_path(original, 'time'), os.join_path(original, 'drm'), stage,
		os.join_path(stage, 'time'), os.join_path(vroot, 'vlib', 'builtin'),
		os.join_path(vroot, 'vlib', 'time')] {
		os.mkdir_all(dir) or { panic(err) }
	}
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(stage, 'v.mod'), 'Module { name: "staged" }') or { panic(err) }
	main_source := os.join_path(original, 'main.v')
	time_source := os.join_path(original, 'time', 'timer.v')
	os.write_file(main_source, 'module main\nimport time\nimport drm\nfn main() { time.kernel_timer(); drm.inspect() }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(original, 'excluded.v'), 'module main\nfn excluded() {}\n') or {
		panic(err)
	}
	os.write_file(time_source, 'module time\npub fn kernel_timer() {}\n') or { panic(err) }
	os.write_file(os.join_path(original, 'time', 'excluded.v'), 'module time\npub fn excluded_timer() {}\n') or {
		panic(err)
	}
	drm_source := os.join_path(original, 'drm', 'drm.v')
	os.write_file(drm_source, 'module drm\nimport time\npub fn inspect() { time.kernel_timer() }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(original, 'time', 'timer.h'), 'void kernel_timer(void);\n') or {
		panic(err)
	}
	os.write_file(os.join_path(vroot, 'vlib', 'builtin', 'builtin.v'), 'module builtin\n') or {
		panic(err)
	}
	os.write_file(os.join_path(vroot, 'vlib', 'time', 'time.v'), 'module time\npub fn host_timer() {}\n') or {
		panic(err)
	}
	staged_main := os.join_path(stage, 'main.v')
	staged_time := os.join_path(stage, 'time', 'timer.v')
	os.symlink(main_source, staged_main) or { return }
	os.symlink(time_source, staged_time) or { return }
	mut prefs := pref.new_preferences()
	prefs.vroot = vroot
	prefs.building_v = true
	prefs.target_libc_headers = true
	prefs.target = pref.target_from('vinix', 'amd64') or { panic(err) }
	sources, _ := fastc_resolve_source_files([stage], prefs) or { panic(err) }
	paths := sources.map(it.path)
	assert sources.len == 4, paths.str()
	assert staged_main in paths, paths.str()
	assert staged_time in paths, paths.str()
	assert os.real_path(drm_source) in paths, paths.str()
	assert !paths.any(it.ends_with('excluded.v')), paths.str()
	assert !paths.any(it.ends_with('vlib/time/time.v')), paths.str()
	include := fastc_resolve_c_pseudo_paths('include "timer.h"', vroot, staged_time)
	assert include == 'include "${os.real_path(os.join_path(original, 'time', 'timer.h'))}"', include
	assert fastc_resolve_c_pseudo_paths('include "@DIR/timer.h"', vroot, staged_time) == include
}

fn test_fastc_target_boxing_uses_only_core_headers_and_real_allocator() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_target_boxing_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'stdbool.h'), '#define bool _Bool\n#define true 1\n#define false 0\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'stddef.h'), 'typedef __SIZE_TYPE__ size_t;\n#define NULL ((void*)0)\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'stdint.h'), r'typedef __INT8_TYPE__ int8_t;
typedef __INT16_TYPE__ int16_t;
typedef __INT32_TYPE__ int32_t;
typedef __INT64_TYPE__ int64_t;
typedef __UINT8_TYPE__ uint8_t;
typedef __UINT16_TYPE__ uint16_t;
typedef __UINT32_TYPE__ uint32_t;
typedef __UINT64_TYPE__ uint64_t;
typedef __INTPTR_TYPE__ intptr_t;
typedef __UINTPTR_TYPE__ uintptr_t;
') or { panic(err) }
	os.write_file(os.join_path(root, 'stdio.h'), '') or { panic(err) }
	os.write_file(os.join_path(root, 'stdlib.h'), 'void *malloc(size_t);\nvoid free(void*);\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'string.h'), 'void *memcpy(void*, const void*, size_t);\n') or {
		panic(err)
	}
	source := fastc_target_libc_preamble() + r'
int main(void) {
	int input = 42;
	int *boxed = v_fastc_interface_box(&input, sizeof(input));
	int *owned = v_fastc_heap_copy(&input, sizeof(input));
	input = 0;
	int result = boxed && *boxed == 42 && owned && *owned == 42 ? 0 : 1;
	free(boxed);
	free(owned);
	return result;
}
'
	source_file := os.join_path(root, 'main.c')
	program := os.join_path(root, 'program')
	os.write_file(source_file, source) or { panic(err) }
	build := cmdexec.run('cc', ['-std=gnu11', '-nostdinc', '-I${root}', '-o', program, source_file])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_windows_target_entry_switches_stdio_to_binary_mode() {
	source := 'module main\nfn main() {\n\tprintln(1)\n}\n'
	mut windows_prefs := pref.new_preferences()
	windows_prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	windows_c := generate(source, 'binary_stdio.v', windows_prefs) or { panic(err) }
	// An ordinary Windows program must leave the CRT's text mode before it prints, so
	// `println` writes `\n` like the same program built with cgen, not `\r\n`.
	assert windows_c.contains('#ifdef _WIN32\n#include <io.h>\n#include <fcntl.h>\n#endif'), windows_c
	assert windows_c.contains('int wmain(void) {\n\t_setmode(1, _O_BINARY);\n\t_setmode(2, _O_BINARY);\n\tsetvbuf(stdout, NULL, _IONBF, 0);'), windows_c

	// The synthesized entry of a declaration-only program takes the same path.
	declaration_only_c := generate('module main\npub fn answer() int {\n\treturn 42\n}\n',
		'binary_stdio_decl.v', windows_prefs) or { panic(err) }
	assert declaration_only_c.contains('int wmain(void) {\n\t_setmode(1, _O_BINARY);\n\t_setmode(2, _O_BINARY);\n\tsetvbuf(stdout, NULL, _IONBF, 0);\n\treturn 0;'), declaration_only_c

	mut linux_prefs := pref.new_preferences()
	linux_prefs.target = pref.target_from('linux', 'amd64') or { panic(err) }
	linux_c := generate(source, 'binary_stdio.v', linux_prefs) or { panic(err) }
	assert !linux_c.contains('_setmode('), linux_c

	// Selfhost builds (every program that compiles the real builtin) need the same
	// switch: FastC's startup does not run builtin_init, which does it for cgen.
	mut selfhost_prefs := pref.new_preferences()
	selfhost_prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	selfhost_prefs.building_v = true
	selfhost_c := generate(source, 'binary_stdio.v', selfhost_prefs) or { panic(err) }
	assert selfhost_c.contains('_setmode(1, _O_BINARY);\n\t_setmode(2, _O_BINARY);\n\tsetvbuf(stdout, NULL, _IONBF, 0);'), selfhost_c
}

fn test_generation_defaults_to_all_host_cores_and_honors_overrides() {
	previous_jobs := os.getenv_opt('VJOBS')
	previous_serial := os.getenv_opt('V3_FASTC_NO_PARALLEL')
	defer {
		if value := previous_jobs { os.setenv('VJOBS', value, true) } else { os.unsetenv('VJOBS') }
		if value := previous_serial {
			os.setenv('V3_FASTC_NO_PARALLEL', value, true)
		} else {
			os.unsetenv('V3_FASTC_NO_PARALLEL')
		}
	}
	os.unsetenv('VJOBS')
	os.unsetenv('V3_FASTC_NO_PARALLEL')
	mut prefs := pref.new_preferences()
	cores := fastc_nr_cpus()
	assert fastc_parallel_worker_limit(prefs) == cores
	assert fastc_parallel_job_count(cores + 4, prefs) == cores
	os.setenv('VJOBS', '3', true)
	assert fastc_parallel_worker_limit(prefs) == 3
	prefs.no_parallel = true
	assert fastc_parallel_worker_limit(prefs) == 1
	prefs.no_parallel = false
	os.setenv('V3_FASTC_NO_PARALLEL', '1', true)
	assert fastc_parallel_worker_limit(prefs) == 1
}
