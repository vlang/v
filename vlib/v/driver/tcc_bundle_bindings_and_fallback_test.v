module driver

import os
import time
import v.cmdexec
import v.gen.c as cgen
import v.markused
import v.modulecache
import v.parser
import v.pref
import v.types

// Regression tests for #32583: a copy of the bundled TinyCC named with `-cc` did not get
// the `-B` flags of `thirdparty/tcc`, and its failed link left a 0-byte executable that V
// reported as built.

const tcc_copy_test_root = os.join_path(os.vtmp_dir(), 'v_tcc_bundle_copy_test_${os.getpid()}')

fn testsuite_end() {
	os.rmdir_all(tcc_copy_test_root) or {}
}

fn write_fake_tcc_bundle(name string, with_runtime bool) string {
	root := os.join_path(tcc_copy_test_root, name)
	os.mkdir_all(os.join_path(root, 'lib', 'include')) or { panic(err) }
	tcc := os.join_path(root, 'tcc.exe')
	os.write_file(tcc, '') or { panic(err) }
	if with_runtime {
		os.write_file(os.join_path(root, 'lib', 'libtcc1.a'), '') or { panic(err) }
	}
	return tcc
}

fn test_copied_tcc_bundle_gets_its_own_resource_flags() {
	vroot := os.dir(@VEXE)
	bundled_tcc := os.join_path(vroot, 'thirdparty', 'tcc', 'tcc.exe')
	copy := write_fake_tcc_bundle('copy', true)
	root := os.dir(os.real_path(copy))
	resources := v_tcc_resource_flags_for_compiler(vroot, copy, bundled_tcc, true)
	assert resources.base_arg == '-B${os.join_path(root, 'lib')}'
	assert resources.include_arg == '-I${os.join_path(root, 'lib', 'include')}'
	assert resources.library_arg == '-L${os.join_path(root, 'lib')}'
	// Whether the bundle in the V checkout is usable does not matter for a copy.
	assert v_tcc_resource_flags_for_compiler(vroot, copy, bundled_tcc, false) == resources
}

fn test_tcc_without_bundle_runtime_gets_no_resource_flags() {
	vroot := os.dir(@VEXE)
	bundled_tcc := os.join_path(vroot, 'thirdparty', 'tcc', 'tcc.exe')
	installed := write_fake_tcc_bundle('installed', false)
	assert v_tcc_resource_flags_for_compiler(vroot, installed, bundled_tcc, true) == V3TccResourceFlags{}
	// A bare name is a TinyCC from PATH, with its own configured runtime directory.
	assert v_tcc_resource_flags_for_compiler(vroot, 'tcc', bundled_tcc, false) == V3TccResourceFlags{}
}

fn test_empty_c_compiler_output_is_a_failure() {
	dir := os.join_path(tcc_copy_test_root, 'outputs')
	os.mkdir_all(dir) or { panic(err) }
	out := os.join_path(dir, 'out')
	os.write_file(out, '') or { panic(err) }
	ok := os.Result{
		exit_code: 0
		output:    "tcc: error: file 'libtcc1.a' not found\n"
	}
	failed := v_c_compiler_output_result(ok, out)
	assert failed.exit_code != 0
	assert failed.output.starts_with("tcc: error: file 'libtcc1.a' not found\n")
	assert failed.output.contains('empty output file')
	os.write_file(out, 'binary') or { panic(err) }
	assert v_c_compiler_output_result(ok, out) == ok
	// A failed run keeps its own result.
	os.write_file(out, '') or { panic(err) }
	bad := os.Result{
		exit_code: 2
		output:    'error'
	}
	assert v_c_compiler_output_result(bad, out) == bad
}

fn test_copied_bundled_tcc_builds_a_program_on_macos() {
	$if !macos {
		eprintln('skipping: TinyCC only writes an empty executable on a failed Mach-O link')
		return
	}
	vexe := @VEXE
	bundle := os.join_path(os.dir(vexe), 'thirdparty', 'tcc')
	if !os.is_executable(os.join_path(bundle, 'tcc.exe')) {
		eprintln('skipping: no bundled TinyCC in ${bundle}')
		return
	}
	work := os.join_path(tcc_copy_test_root, 'build')
	os.mkdir_all(work) or { panic(err) }
	source := os.join_path(work, 'hello.v')
	os.write_file(source, "println('hello from a copied tcc')\n") or { panic(err) }

	copy := os.join_path(work, 'tcc_copy')
	// `cp -R` keeps the bundle's symbolic links, some of which point outside of it.
	copied := os.exec(['cp', '-R', bundle, copy])
	assert copied.exit_code == 0, copied.output
	program := os.join_path(work, 'hello')
	build := os.exec([vexe, '-no-retry-compilation', '-nocache', '-cc', os.join_path(copy, 'tcc.exe'),
		'-o', program, source])
	assert build.exit_code == 0, build.output
	assert os.file_size(program) > 0
	run := os.exec([program])
	assert run.exit_code == 0
	assert run.output.trim_space() == 'hello from a copied tcc'

	// Without its runtime TinyCC fails the link, but exits 0 after writing an empty file.
	bare := os.join_path(work, 'tcc_bare')
	os.mkdir_all(bare) or { panic(err) }
	os.cp(os.join_path(bundle, 'tcc.exe'), os.join_path(bare, 'tcc.exe')) or { panic(err) }
	os.chmod(os.join_path(bare, 'tcc.exe'), 0o755) or { panic(err) }
	broken := os.join_path(work, 'broken')
	failed := os.exec([vexe, '-no-retry-compilation', '-nocache', '-cc', os.join_path(bare, 'tcc.exe'),
		'-o', broken, source])
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('libtcc1.a')
	assert failed.output.contains('empty output file')
	assert !os.exists(broken)
}

fn windows_tinyc_gc_flags(bundled bool, thread_local bool, more_defines ...string) []string {
	mut defines := more_defines.clone()
	if bundled {
		defines << 'use_bundled_libgc'
	}
	if !thread_local {
		defines << 'no_gc_thread_local_alloc'
	}
	return boehm_gc_flags('windows', 'tinyc', defines)
}

fn boehm_gc_flags(target_os string, compiler string, defines []string) []string {
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from(target_os, 'amd64') or { panic(err) }
	prefs.ccompiler = compiler
	prefs.user_defines = ['gcboehm']
	prefs.user_defines << defines
	for define in prefs.user_defines {
		prefs.compile_values[define] = 'true'
	}
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin_d_gcboehm.c.v'))
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return cgen.cache_directive_flags(a, @VEXEROOT, prefs.target, prefs.compile_values)
}

fn test_windows_tinyc_builds_the_collector_from_source_by_default() {
	// The prebuilt archive lacks NO_WRAP_MARK_SOME, which only a source build can apply (#31518).
	flags := windows_tinyc_gc_flags(false, true)
	assert !flags.any(it.contains('libgc.a')), flags.str()
	assert flags.any(it.ends_with('gc_tinyc_windows.o')), flags.str()
	assert flags.any(it == '-DNO_WRAP_MARK_SOME=1'), flags.str()
	assert flags == windows_tinyc_gc_flags(true, true)
}

fn test_windows_tinyc_dynamic_boehm_links_the_library_without_a_source_build() {
	flags := windows_tinyc_gc_flags(false, true, 'dynamic_boehm')
	assert flags.any(it == '-lgc'), flags.str()
	assert !flags.any(it.contains('gc_tinyc_windows.o')), flags.str()
}

fn test_linux_tinyc_keeps_the_prebuilt_collector() {
	flags := boehm_gc_flags('linux', 'tinyc', [])
	assert flags.any(it.replace('\\', '/').ends_with('/thirdparty/tcc/lib/libgc.a')), flags.str()
	assert !flags.any(it.replace('\\', '/').ends_with('/thirdparty/libgc/gc.o')), flags.str()
}

// Linux `-sharedlive` builds do not compile the bundled collector, even with
// `use_bundled_libgc` (#36290). Other systems still compile it, and Windows tcc its own.
fn test_linux_sharedlive_does_not_compile_the_bundled_collector() {
	for compiler in ['tinyc', 'gcc'] {
		bundled := boehm_gc_flags('linux', compiler, ['use_bundled_libgc'])
		assert bundled.any(it.replace('\\', '/').ends_with('/thirdparty/libgc/gc.o')), bundled.str()
		live := boehm_gc_flags('linux', compiler, ['sharedlive', 'use_bundled_libgc'])
		assert !live.any(it.replace('\\', '/').ends_with('/thirdparty/libgc/gc.o')), live.str()
	}
	for target_os, compiler in {
		'windows': 'gcc'
		'macos':   'clang'
		'freebsd': 'gcc'
	} {
		live := boehm_gc_flags(target_os, compiler, ['sharedlive', 'use_bundled_libgc'])
		assert live.any(it.replace('\\', '/').ends_with('/thirdparty/libgc/gc.o')), '${target_os}: ${live}'
	}
	windows := windows_tinyc_gc_flags(true, true, 'sharedlive')
	assert windows.any(it.ends_with('gc_tinyc_windows.o')), windows.str()
}

fn windows_target_tinyc() ?string {
	$if windows {
		compiler := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
		if os.is_file(compiler) {
			return compiler
		}
		return none
	} $else {
		return os.find_abs_path_of_executable('x86_64-win32-tcc') or { return none }
	}
}

fn test_windows_tinyc_builds_bundled_collector_with_and_without_thread_local_allocation() ! {
	dir := os.join_path(os.vtmp_dir(), 'gc_windows_tinyc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	for thread_local in [false, true] {
		flags := windows_tinyc_gc_flags(true, thread_local)
		objects := flags.filter(it.ends_with('gc_tinyc_windows.o'))
		// The `#flag @VEXEROOT/vlib/...` path keeps its `/` after a Windows root, like `D:\v/vlib`.
		assert objects.map(os.norm_path(it)) == [
			os.join_path(@VEXEROOT, 'vlib', 'builtin', 'gc_tinyc_windows.o'),
		], flags.str()
		assert !flags.any(it.replace('\\', '/').ends_with('/thirdparty/libgc/gc.o')), flags.str()
		assert !flags.any(it.contains('GC_BUILTIN_ATOMIC')), flags.str()
		assert !flags.any(it.contains('libgc.a')), flags.str()
		// The collector built from source must use the wide Win32 API even
		// with TinyCC, whose `-municode` does not define `UNICODE` (see #32418).
		assert flags.any(it == '-DUNICODE=1'), flags.str()
		assert flags.any(it == '-D_UNICODE=1'), flags.str()
		assert flags.any(it.contains('THREAD_LOCAL_ALLOC')) == thread_local, flags.str()
		compiler := windows_target_tinyc() or { continue }
		// Compile the selected native object's source with the actual builtin flags.
		mut args := []string{}
		for index, flag in flags {
			if flag.starts_with('-D') || flag.starts_with('-I') {
				args << flag
				if flag in ['-D', '-I'] {
					args << flags[index + 1]
				}
			}
		}
		args << ['-c', objects[0].replace('.o', '.c'), '-o', os.join_path(dir, 'gc_${thread_local}.o')]
		compiled := cmdexec.run(compiler, args)
		assert compiled.exit_code == 0, compiled.output
		assert os.file_size(os.join_path(dir, 'gc_${thread_local}.o')) > 0
	}
}

fn test_native_bridge_cached_headers_keep_called_c_bindings() ! {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native_bridge_cached_bindings_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	main := os.join_path(root, 'main.v')
	source := os.join_path(root, 'bridge.c.v')
	header := os.join_path(root, 'bridge.vh')
	native := os.join_path(root, 'native.h')
	os.write_file(native, 'static int native_answer(void) { return 42; }\n')!
	os.write_file(main, 'module main\nimport bridgecase\nfn main() { _ = bridgecase.answer() }\n')!
	os.write_file(source, 'module bridgecase\n#include "${native}"\nfn C.native_answer() i32\nfn C.unavailable_unused() i32\npub fn answer() i32 { return C.native_answer() }\n')!
	consumer := os.join_path(root, 'consumer.c')
	os.write_file(consumer, 'extern int (*v_native_bridge_native_answer)(void);\nint main(void) { return v_native_bridge_native_answer() != 42; }\n')!
	mut state := V3ModuleCacheState{
		manager:          modulecache.Manager{
			dir:     os.join_path(root, 'cache')
			enabled: true
		}
		bundle_valid:     true
		native_bridge:    true
		bridge_functions: {
			'native_answer':      'native_answer'
			'unavailable_unused': 'unavailable_unused'
		}
	}
	for phase in ['cold', 'warm'] {
		needs_source := phase == 'cold'
			|| v_tcc_dylib_needs_native_sources(&state, header, [source], @VEXEROOT)
		input := if needs_source { source } else { header }
		mut p := parser.Parser.new(pref.new_preferences())
		a := p.parse_files([main, input])
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.check_semantics()
		assert tc.errors.len == 0, tc.errors.str()
		if phase == 'cold' {
			os.write_file(header, modulecache.module_header(a, &tc, 'bridgecase', @VEXEROOT,
				map[string]string{}))!
		}
		used := markused.mark_used(a, &tc)
		cache_used := markused.mark_used_for_cache(a, &tc, []string{}, if needs_source {
			{
				'bridgecase': true
			}
		} else {
			map[string]bool{}
		})
		generated := '#include "${native}"\n/* V3CACHE_BODY_BEGIN */\n/* V3CACHE_MODULE main */\n\n/* V3CACHE_BODY_END */\n'
		prepared := prepare_v_module_cache(generated, &cache_used, &used, &tc, '-std=gnu11',
			'', '', '', []string{}, false, '', 'fixture', unsafe { nil }, mut state)!
		owner := os.join_path(root, '${phase}_owner.c')
		os.write_file(owner, prepared.program_prefix_source)!
		output := os.join_path(root, phase)
		built := os.exec([cc, owner, consumer, '-o', output])
		assert built.exit_code == 0, '${phase} (${input}): ${built.output}'
		assert !prepared.program_prefix_source.contains('v_native_bridge_unavailable_unused')
		ran := os.exec([output])
		assert ran.exit_code == 0, '${phase}: ${ran.output}'
	}
}

fn test_native_bridge_source_retention_keeps_standard_headers_cached() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native_bridge_source_retention_${os.getpid()}')
	checkout := os.join_path(root, 'checkout')
	checkout_target := os.join_path(root, 'original', 'checkout')
	library := os.join_path(root, 'original', 'vlib')
	external := os.join_path(root, 'external', 'binding.c.v')
	local_source := os.join_path(checkout, 'local.c.v')
	library_source := os.join_path(library, 'os', 'binding.c.v')
	os.mkdir_all(checkout_target)!
	os.mkdir_all(os.join_path(library, 'os'))!
	os.mkdir_all(os.dir(external))!
	defer { os.rmdir_all(root) or {} }
	os.symlink(checkout_target, checkout)!
	os.symlink(library, os.join_path(checkout, 'vlib'))!
	// Source files must exist so real_path resolves their symlinked parents.
	for source in [external, local_source, library_source] {
		os.write_file(source, 'module binding\n')!
	}
	header := os.join_path(root, 'binding.vh')
	// The native header need not exist: only the generated V interface is read.
	os.write_file(header, 'module binding\n#include "missing.h"\nfn C.answer() i32\n')!
	mut state := V3ModuleCacheState{ native_bridge: true }
	assert v_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
	assert !v_tcc_dylib_needs_native_sources(&state, header, [local_source], checkout)
	assert !v_tcc_dylib_needs_native_sources(&state, header, [library_source], checkout)
	assert !v_tcc_dylib_needs_native_sources(&state, header, [os.join_path(checkout, 'vlib',
		'os', 'binding.c.v')], checkout)
	state.native_bridge = false
	assert !v_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
	state.native_bridge = true
	for text in ['module binding\nfn C.answer() i32\n',
		'module binding\n#include "missing.h"\npub fn answer() i32\n'] {
		os.write_file(header, text)!
		assert !v_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
	}
	for extension in ['m', 'mm'] {
		os.write_file(header, 'module binding\n#include "missing.${extension}"\n')!
		assert v_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
	}
}

fn test_tcc_cached_consumer_keeps_sokol_features_and_omits_native_implementation() {
	for define in ['SOKOL_TRACE_HOOKS', 'SOKOL_TRACE_HOOKS=1', 'SOKOL_NO_DEPRECATED', 'SOKOL_DLL',
		'SOKOL_GFX_API_DECL=extern', 'SOKOL_ASSERT(c)=assert(c)', 'SOKOL_GLCORE_FEATURE=1'] {
		for flags in [['-D${define}'], ['-D', define]] {
			assert tcc_cached_main_flags(flags) == flags, flags.str()
		}
	}
	for define in ['SOKOL_IMPL', 'SOKOL_GFX_IMPL=1', 'SOKOL_APP_IMPL', 'SOKOL_GL_IMPL', 'SOKOL_GLCORE',
		'SOKOL_GLCORE33', 'SOKOL_GLES2', 'SOKOL_GLES3', 'SOKOL_D3D11', 'SOKOL_METAL', 'SOKOL_WGPU',
		'SOKOL_VULKAN', 'SOKOL_DUMMY_BACKEND', 'SOKOL_NOAPI'] {
		for flags in [['-D${define}'], ['-D', define]] {
			assert tcc_cached_main_flags(flags).len == 0, flags.str()
		}
	}
	assert tcc_cached_main_flags(['-USOKOL_TRACE_HOOKS', '-U', 'SOKOL_METAL']) == [
		'-USOKOL_TRACE_HOOKS',
		'-U',
		'SOKOL_METAL',
	]
}

fn test_tcc_cached_consumer_can_install_the_real_sokol_trace_helper() ! {
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'cc' }) or { return }
	root := os.join_path(os.vtmp_dir(), 'tcc_sokol_trace_flags_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	implementation := os.join_path(root, 'implementation.c')
	consumer := os.join_path(root, 'consumer.c')
	os.write_file(implementation, '#include "sokol_gfx.h"\n')!
	os.write_file(consumer, '#if defined(SOKOL_IMPL) || defined(SOKOL_DUMMY_BACKEND)\n#error native implementation flags escaped to the consumer\n#endif\n#include "sokol_gfx.h"\n#include "trace_helpers.h"\nint main(void) {\n    sg_desc desc = {0};\n    sg_setup(&desc);\n    if (!v_multiwindow_trace_install()) return 11;\n    sg_commit();\n    if (!strstr(v_multiwindow_trace_snapshot(), "commit")) return 12;\n    v_multiwindow_trace_uninstall();\n    sg_shutdown();\n    return 0;\n}\n')!
	includes := ['-I', os.join_path(@VEXEROOT, 'thirdparty', 'sokol'), '-I',
		os.join_path(@VEXEROOT, 'vlib', 'gg', 'testdata', 'multiwindow_sokol_trace')]
	mut builds := []thread os.Result{}
	mut consumers := [][]string{}
	mut executables := []string{}
	for i, defines in [
		['-DSOKOL_IMPL', '-DSOKOL_DUMMY_BACKEND', '-DSOKOL_TRACE_HOOKS'],
		['-D', 'SOKOL_IMPL', '-D', 'SOKOL_DUMMY_BACKEND', '-D', 'SOKOL_TRACE_HOOKS'],
	] {
		object := os.join_path(root, 'implementation_${i}.o')
		executable := os.join_path(root, 'consumer_${i}' + $if windows { '.exe' } $else { '' })
		mut flags := includes.clone()
		flags << defines
		mut native_args := ['-std=c11', '-Werror']
		native_args << flags
		native_args << ['-c', implementation, '-o', object]
		builds << spawn cmdexec.run(cc, native_args)
		mut consumer_args := ['-std=c11', '-Werror']
		consumer_args << tcc_cached_main_flags(flags)
		consumer_args << [consumer, object, '-o', executable]
		consumers << consumer_args
		executables << executable
	}
	for native in builds.wait() {
		assert native.exit_code == 0, native.output
	}
	mut links := []thread os.Result{}
	for args in consumers {
		links << spawn cmdexec.run(cc, args)
	}
	for i, compiled in links.wait() {
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run(executables[i], [])
		assert run.exit_code == 0, 'trace helper exited ${run.exit_code}: ${run.output}'
	}
}

fn test_native_bridge_preserves_headers_without_opening_or_expanding_them() {
	source := '#include "does-not-exist.h"\n#include <project/header.h>\n#import "also-not-present.h"\n#include "/native/implementation.m"\nint value;\n'
	// The driver lists the native sources by their real paths, which name a drive on Windows.
	result := v_tcc_dylib_declarations(source, [os.real_path('/native/implementation.m')])
	assert result == '#define V3CACHE_NATIVE_INTERFACE 1\n#include "does-not-exist.h"\n#include <project/header.h>\n#import "also-not-present.h"\nint value;\n'
}

fn test_native_bridge_owner_retains_native_types_without_reading_headers() {
	bindings := v_tcc_dylib_function_bindings({
		'bridge_value': true
	})
	assert bindings.owner == '__typeof__(&bridge_value) v_native_bridge_bridge_value = &bridge_value;\n'
	assert v_tcc_dylib_native_flags(['-D__TINYC__', '-D', '__TINYC__=1', '-DKEEP=1']) == ['-DKEEP=1']
}

fn test_native_bridge_keeps_fallback_for_mixed_native_language_contexts() ! {
	$if !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native mixed contexts ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'first.m'), 'static int first(void) { return 1; }\n')!
	os.write_file(os.join_path(root, 'second.mm'), 'extern "C" int second(void) { return 2; }\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include "@DIR/first.m"\n#include "@DIR/second.mm"\nfn main() {}\n')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(source)
	closure := v_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
	assert closure.unassignable == 'mixed Objective-C and Objective-C++ bridge contexts'
}

fn test_native_bridge_dependency_manifest_tracks_project_headers() ! {
	$if !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native bridge manifest ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compiler := os.join_path(root, 'manifest compiler.sh')
	os.write_file(compiler, '#!/bin/sh\nfor arg do\ncase "$arg" in -E|-dD|-dI) exit 93;; esac\ndone\nexec ${os.quoted_path(cc)} "$@"\n')!
	os.chmod(compiler, 0o755)!

	header := os.join_path(root, 'inner.h')
	os.write_file(header, '#define BRIDGE_VALUE 42\n')!
	os.write_file(os.join_path(root, 'callback.h'), 'typedef void (*BridgeCallback)(void *, int);\n')!
	binding := os.join_path(root, 'binding.h')
	os.write_file(binding, '#pragma once\n#import <CoreText/CoreText.h>\n#import "callback.h"\ntypedef struct { int value; } BridgeValue;\nstatic int bridge_header(BridgeValue value, BridgeCallback callback) { return value.value; }\nstatic CFIndex private_count(CFArrayRef value) { return CFArrayGetCount(value); }\n')!
	native := os.join_path(root, 'native.m')
	os.write_file(native, '#include "inner.h"\n#include "inner.h"\n#include "binding.h"\nenum NativeAnswer { NATIVE_ANSWER = 42 };\nstatic int bridge_value(void) { return BRIDGE_VALUE; }\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include "@DIR/native.m"\n@[export: "external_callback"]\nfn exported_callback() int { return 42 }\nfn C.external_callback() int\nfn C.bridge_value() int\nfn C.bridge_header(value voidptr) int\nfn main() { assert C.NATIVE_ANSWER == 42 }\n')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(source)
	resource := os.join_path(root, 'data.txt')
	os.write_file(resource, 'abcdef')!
	native_inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'assets': [header, resource]
		}
		native_paths:  {
			header: true
		}
	}
	closure := v_tcc_dylib_native_closure(a, prefs, [], compiler, &native_inputs)
	assert closure.unassignable == ''
	assert 'bridge_value' in closure.functions
	assert 'bridge_header' in closure.functions
	assert 'private_count' !in closure.functions
	assert 'external_callback' !in closure.functions
	assert closure.inputs['assets'] == [resource]
	assert closure.native_sources == [os.real_path(native)]
	assert os.real_path(native) in closure.inputs['__v_c_flags__']
	assert os.real_path(header) in closure.inputs['__v_c_flags__']
	os.rm(header)!
	missing := v_tcc_dylib_native_closure(a, prefs, [], compiler, &native_inputs)
	assert missing.unassignable != ''
}

fn test_native_bridge_framework_headers_use_ordinary_include_paths() ! {
	// The TinyCC bridge serves macOS hosts: it matches the `/` separated paths of
	// framework bundles, and links their headers with symlinks.
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native framework headers ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'Example.framework', 'Versions', 'A', 'Headers')
	os.mkdir_all(headers)!
	path := os.join_path(headers, 'Example.h')
	os.write_file(path, 'typedef int Example;\n')!
	flags := v_tcc_dylib_sdk_flags(root, [path])
	assert '-D__MACH__=1' in flags
	assert '-D__has_extension(x)=0' in flags
	include_dir := flags.last().trim_string_left('-I')
	assert os.read_file(os.join_path(include_dir, 'Example', 'Example.h'))! == 'typedef int Example;\n'
}

fn test_native_bridge_links_only_program_frameworks() ! {
	// The TinyCC bridge serves macOS hosts: it matches the `/` separated paths of
	// framework bundles.
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native program frameworks ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	directory := os.join_path(root, 'System', 'Library', 'Frameworks', 'Example.framework')
	os.mkdir_all(directory)!
	library := os.join_path(directory, 'Example.tbd')
	os.write_file(library, 'stub')!
	flags := v_tcc_dylib_program_link_flags(['-framework', 'Example', '-framework', 'Cocoa', '-lobjc'], [os.join_path(directory, 'Headers', 'Example.h')], root)
	assert flags == [library, '-lobjc']
}

fn test_native_bridge_keeps_basic_objc_runtime_types() {
	text := tcc_cached_main_source('#include <objc/objc.h>\n#include <Foundation/Foundation.h>\n', '')
	assert text.contains('#include <objc/objc.h>')
	assert !text.contains('Foundation/Foundation.h')
}

fn test_native_bridge_program_frameworks_follow_nested_compiler_dependencies() ! {
	$if !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native program manifest ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'outer.h'), '#include <CoreFoundation/CoreFoundation.h>\n')!
	source := os.join_path(root, 'main.c')
	os.write_file(source, '#include "outer.h"\n')!
	deps := v_tcc_dylib_program_dependencies(cc, [], source, '-std=gnu11')!
	cf := deps.filter(it.contains('/CoreFoundation.framework/'))
	assert cf.len > 0
	sdk := cf[0].all_before('/System/Library/Frameworks/')
	flags := v_tcc_dylib_program_link_flags(['-framework', 'CoreFoundation', '-framework', 'Cocoa'], deps, sdk)
	assert flags.any(it.ends_with('/CoreFoundation.framework/CoreFoundation.tbd')), flags.str()
	assert !flags.any(it.contains('/Cocoa.framework/')), flags.str()
}

fn test_native_bridge_keeps_symlinked_vlib_bindings_in_the_consumer() ! {
	$if windows {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native_bridge_vlib_link_${os.getpid()}')
	checkout := os.join_path(root, 'checkout')
	library := os.join_path(root, 'original', 'vlib')
	os.mkdir_all(checkout)!
	os.mkdir_all(os.join_path(library, 'os'))!
	os.mkdir_all(os.join_path(root, 'external'))!
	defer { os.rmdir_all(root) or {} }
	os.symlink(library, os.join_path(checkout, 'vlib'))!
	standard := os.join_path(library, 'os', 'binding.c.v')
	os.write_file(standard, 'module os\n#include <sys/select.h>\nfn C.FD_ZERO(set voidptr)\n')!
	external := os.join_path(root, 'external', 'binding.c.v')
	os.write_file(os.join_path(root, 'external', 'native.h'), 'static int external_answer(void) { return 42; }\n')!
	os.write_file(external, 'module external\n#include "@DIR/native.h"\nfn C.external_answer() int\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = checkout
	prefs.target = pref.host_target()
	mut p := parser.Parser.new(prefs)
	a := p.parse_files([standard, external])
	closure := v_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
	assert closure.unassignable == '', closure.unassignable
	assert 'FD_ZERO' !in closure.functions
	assert 'external_answer' in closure.functions
}

fn test_native_bridge_uses_c_abi_names_for_aliased_bindings() ! {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native_bridge_c_alias_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	native := os.join_path(root, 'native.h')
	os.write_file(native, 'static int native_answer(int value) { return value + 1; }\n')!
	main := os.join_path(root, 'main.v')
	source := os.join_path(root, 'bridge.c.v')
	os.write_file(main, 'module main\nimport bridgecase\nfn main() { _ = bridgecase.answer() }\n')!
	os.write_file(source, 'module bridgecase\n#include "${native}"\n@[c: \'native_answer\']\nfn C.answer_alias(value i32) i32\n@[c: "native_answer"]\nfn C.second_alias(value i32) i32\n@[c: \'unavailable_unused\']\nfn C.unused_alias() i32\n@[export: "external_callback"]\nfn exported_callback() i32 { return 42 }\n@[c: \'external_callback\']\nfn C.callback_alias() i32\npub fn answer() i32 { return C.answer_alias(40) + C.second_alias(0) }\n')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	prefs.vroot = @VEXEROOT
	mut p := parser.Parser.new(prefs)
	a := p.parse_files([main, source])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	closure := v_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
	assert closure.unassignable == '', closure.unassignable
	assert 'answer_alias' in closure.functions
	assert 'second_alias' in closure.functions
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	used := markused.mark_used(a, &tc)
	cache_used := markused.mark_used_for_cache(a, &tc, []string{}, {
		'bridgecase': true
	})
	mut state := V3ModuleCacheState{
		manager:          modulecache.Manager{
			dir:     os.join_path(root, 'cache')
			enabled: true
		}
		bundle_valid:     true
		native_bridge:    true
		bridge_functions: closure.functions
	}
	generated := '#include "${native}"\n/* V3CACHE_BODY_BEGIN */\n/* V3CACHE_MODULE main */\n\n/* V3CACHE_BODY_END */\n'
	prepared := prepare_v_module_cache(generated, &cache_used, &used, &tc, '-std=gnu11',
		'', '', '', []string{}, false, '', 'fixture', unsafe { nil }, mut state)!
	owner := os.join_path(root, 'owner.c')
	consumer := os.join_path(root, 'consumer.c')
	os.write_file(owner, prepared.program_prefix_source)!
	os.write_file(consumer, 'extern int (*v_native_bridge_native_answer)(int);\nint main(void) { return v_native_bridge_native_answer(41) != 42; }\n')!
	output := os.join_path(root, 'answer')
	built := os.exec([cc, owner, consumer, '-o', output])
	assert built.exit_code == 0, built.output
	ran := os.exec([output])
	assert ran.exit_code == 0, ran.output
	assert prepared.program_prefix_source.count('v_native_bridge_native_answer') == 1
	assert !prepared.program_prefix_source.contains('v_native_bridge_answer_alias')
	assert !prepared.program_prefix_source.contains('v_native_bridge_second_alias')
	assert !prepared.program_prefix_source.contains('unavailable_unused')
	assert 'callback_alias' !in closure.functions
}

fn test_preflight_defers_source_backed_objects_without_dropping_operands() {
	dir := os.join_path(os.vtmp_dir(), 'v_tcc_preflight_pending_object_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	pending := os.join_path(dir, 'pending.o')
	existing := os.join_path(dir, 'existing.o')
	missing := os.join_path(dir, 'missing.o')
	os.write_file(os.join_path(dir, 'pending.c'), 'int answer(void) { return 42; }\n')!
	os.write_file(existing, '')!
	flags := ['-L', pending, pending, existing, missing, '-lm']
	assert v_tcc_preflight_link_flags(flags) == ['-L', pending, existing, missing, '-lm']
	assert v_implicit_tcc_flags_incompatibility([pending], 'macos', @VEXEROOT) != none
}

fn test_implicit_tcc_accepts_only_missing_shipped_c_objects() ! {
	root := os.join_path(os.vtmp_dir(), 'v_tcc_shipped_source_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'builtin'))!
	defer { os.rmdir_all(root) or {} }
	object := os.join_path(root, 'vlib', 'builtin', 'helper.o')
	os.write_file(object.replace('.o', '.c'), 'int helper(void) { return 42; }\n')!
	assert v_implicit_tcc_flags_incompatibility([object], 'macos', root) == none
	assert v_implicit_tcc_flags_incompatibility([object], 'macos', @VEXEROOT) != none
	// An existing object can have a foreign format even beside a shipped source.
	os.write_file(object, '')!
	assert v_implicit_tcc_flags_incompatibility([object], 'macos', root) != none
}

fn test_dependency_probe_does_not_reject_program_supplied_symbols() {
	assert v_tcc_dependency_probe_is_incompatible("tcc: error: library 'pq' not found")
	assert v_tcc_dependency_probe_is_incompatible('tcc: error: unrecognized file type')
	assert !v_tcc_dependency_probe_is_incompatible("tcc: error: undefined symbol 'program_callback'")
	assert !v_tcc_dependency_probe_is_incompatible("tcc: error: unresolved reference to 'program_callback'")
}

fn test_preflight_defers_source_flags_guarded_by_type_conditions() {
	dir := os.join_path(os.vtmp_dir(), 'v_tcc_preflight_deferred_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, '\$if int is string {\n #flag -lV3DeferredMustNotBeProbed\n}\n#flag -lV3KnownDependency\nfn main() {}\n')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	prefs.ccompiler = 'tinyc'
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(source)
	assert p.diagnostics.len == 0
	all_flags := cgen.cache_directive_flags(a, prefs.vroot, prefs.target, prefs.compile_values)
	assert '-lV3DeferredMustNotBeProbed' in all_flags
	early_flags := cgen.preflight_directive_flags(a, prefs.vroot, prefs.target,
		prefs.compile_values)
	assert early_flags == ['-lV3KnownDependency']
}

fn test_implicit_tcc_fallback_warning_cites_the_error_line_of_the_failure() {
	warning := v_implicit_tcc_fallback_warning('gcc', "\n  tcc: error: unresolved reference to 'GetThreadId'\ntcc: error: second\n")
	assert warning == "warning: implicit tcc could not be used for this build (tcc: error: unresolved reference to 'GetThreadId'), regenerating it with gcc"
	assert v_implicit_tcc_fallback_warning('cc', ' \n\t\n') == 'warning: implicit tcc was not attempted for this build, regenerating it with cc'
	// tcc names the including file first when the error is in a header.
	assert v_implicit_tcc_fallback_warning('gcc', 'In file included from src.c:3:\n/usr/include/x.h:7: error: bad\n') == 'warning: implicit tcc could not be used for this build (/usr/include/x.h:7: error: bad), regenerating it with gcc'
	assert v_implicit_tcc_fallback_warning('gcc', 'tcc exited with code 1') == 'warning: implicit tcc could not be used for this build (tcc exited with code 1), regenerating it with gcc'
}

// The selection and the gates that run the selected TCC share one answer for
// `-cg`: Windows keeps its bundled TCC, every other host wants the platform
// compiler's debug information.
fn test_tcc_builds_c_debug_only_on_windows() {
	assert v_tcc_builds_c_debug(false, 'linux', 'linux')
	assert v_tcc_builds_c_debug(false, 'windows', 'windows')
	assert v_tcc_builds_c_debug(true, 'windows', 'windows')
	assert !v_tcc_builds_c_debug(true, 'linux', 'linux')
	assert !v_tcc_builds_c_debug(true, 'macos', 'macos')
	assert !v_tcc_builds_c_debug(true, 'windows', 'linux')
	assert !v_tcc_builds_c_debug(true, 'linux', 'windows')
}

// A program that the bundled tcc cannot link must still build through the
// platform C compiler, and the switch must be reported without -v: it is
// often several times slower, and a silent one hid such a tcc failure behind
// a 10x slower Windows self-build.
fn test_failed_implicit_tcc_build_reports_the_fallback() {
	$if !windows {
		return
	}
	vexe := @VEXE
	vroot := os.dir(vexe)
	kernel32_def := os.join_path(vroot, 'thirdparty', 'tcc', 'lib', 'kernel32.def')
	if !os.is_file(kernel32_def) {
		eprintln('skipping: ${vexe} has no bundled tcc')
		return
	}
	// The program relies on tcc's kernel32 import list lacking GetThreadId.
	if os.read_lines(kernel32_def)!.any(it.trim_space() == 'GetThreadId') {
		eprintln('skipping: the bundled tcc can link GetThreadId now')
		return
	}
	os.find_abs_path_of_executable('gcc') or {
		eprintln('skipping: no gcc to fall back to')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_implicit_tcc_fallback_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'thread_id.v')
	os.write_file(source, 'fn C.GetThreadId(voidptr) u32\nfn C.GetCurrentThread() voidptr\n\nfn main() {\n\tprintln(C.GetThreadId(C.GetCurrentThread()) != 0)\n}\n')!
	exe := os.join_path(dir, 'thread_id.exe')
	// CI sets VFLAGS to `-cc gcc`, `-cc msvc` or `-cc tcc`, which would bypass
	// the implicit tcc build under test.
	old_vflags := os.getenv_opt('VFLAGS')
	old_vosargs := os.getenv_opt('VOSARGS')
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		}
		if value := old_vosargs {
			os.setenv('VOSARGS', value, true)
		}
	}
	build := cmdexec.run(vexe, ['-nocache', '-o', exe, source])
	assert build.exit_code == 0, build.output
	assert build.output.contains('warning: implicit tcc could not be used for this build ('), build.output
	assert build.output.contains('GetThreadId'), build.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'true'
	// -silent builds keep their output clean.
	quiet := cmdexec.run(vexe, ['-silent', '-nocache', '-o', exe, source])
	assert quiet.exit_code == 0, quiet.output
	assert !quiet.output.contains('implicit tcc could not be used'), quiet.output
}

// A deterministic implicit-tcc failure, independent of any specific missing
// symbol in the bundled tcc: unlike the GetThreadId-based test above, a
// toolchain update can never make this one skip, so it stays as coverage of
// the driver's own call site (and the -silent guard on it) on every platform.
fn test_forced_implicit_tcc_failure_reports_the_fallback() {
	vexe := @VEXE
	vroot := os.dir(vexe)
	bundled_tcc := os.join_path(vroot, 'thirdparty', 'tcc', 'tcc.exe')
	mut has_tcc := os.is_file(bundled_tcc)
	if !has_tcc {
		if _ := os.find_abs_path_of_executable('tcc') {
			has_tcc = true
		}
	}
	if !has_tcc {
		eprintln('skipping: no bundled or system tcc available for implicit tcc selection')
		return
	}
	fallback := v_platform_c_compiler_command(os.user_os())
	os.find_abs_path_of_executable(fallback) or {
		eprintln('skipping: no ${fallback} to fall back to')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_forced_implicit_tcc_failure_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'hello.v')
	os.write_file(source, "fn main() {\n\t\$if tinyc { println('wrong compiler branch') } \$else { println('ok') }\n}\n")!
	exe := os.join_path(dir, 'hello.exe')
	// The driver checks for presence, so an empty value would still inject a failure.
	old_failure := os.getenv_opt('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE')
	os.unsetenv('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE')
	defer {
		if value := old_failure {
			os.setenv('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE', value, true)
		}
	}
	compiler_env := {
		'VFLAGS':  ''
		'VOSARGS': ''
	}
	mut implicit_env := compiler_env.clone()
	implicit_env['V3_TEST_FORCE_IMPLICIT_TCC_FAILURE'] = 'tcc: error: injected for test coverage'
	mut build_flags := ['-nocache']
	job := os.getenv('GITHUB_JOB')
	$if linux && glibc ? {
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			build_flags << '-glibc'
		}
	}
	target_args := ['-o', exe, source]
	mut implicit_flags := build_flags.clone()
	$if linux {
		if job == 'sanitize-address-clang-without-gc' {
			// The fallback probes exercise compiler selection without a collector.
			implicit_flags << ['-gc', 'none']
		}
	}
	quiet_exe := os.join_path(dir, 'quiet.exe')
	// An explicit request bypasses preflight; disabling retries reports TCC's failure.
	// Use a real missing library because object-based builds bypass the injected seam.
	explicit_source := os.join_path(dir, 'explicit.v')
	explicit_exe := os.join_path(dir, 'explicit.exe')
	os.write_file(explicit_source, "#flag -lV3ExplicitTccMissingLibrary\nfn main() { println('ok') }\n")!
	explicit_tcc := if os.is_file(bundled_tcc) {
		bundled_tcc
	} else {
		os.find_abs_path_of_executable('tcc')!
	}

	explicit_job := spawn cmdexec.run_in_merged_with_env(vexe, ['-no-retry-compilation', '-gc',
		'none', '-cc', explicit_tcc, ...build_flags, '-o', explicit_exe, explicit_source], '', compiler_env)
	quiet_job := spawn cmdexec.run_in_merged_with_env(vexe, ['-silent', ...implicit_flags, '-o',
		quiet_exe, source], '', implicit_env)
	build := cmdexec.run_in_merged_with_env(vexe, ['-v', ...implicit_flags, ...target_args], '', implicit_env)
	quiet := quiet_job.wait()
	explicit := explicit_job.wait()
	assert build.exit_code == 0, build.output
	assert build.output.contains('warning: implicit tcc could not be used for this build (tcc: error: injected for test coverage)'), build.output
	assert build.output.count('=== V compiler benchmark ===') == 1, build.output
	assert build.output.count('parse .v ') == 1, build.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
	// -silent builds keep their output clean even for an injected failure.
	assert quiet.exit_code == 0, quiet.output
	assert !quiet.output.contains('implicit tcc could not be used'), quiet.output
	assert explicit.exit_code != 0, explicit.output
	assert explicit.output.contains('V3ExplicitTccMissingLibrary'), explicit.output
	assert !explicit.output.contains('implicit tcc could not be used'), explicit.output
	assert !explicit.output.contains('regenerating it with'), explicit.output
}

// TCC has no `-framework`/`-F` support, but links a framework's `.tbd` stub or
// binary when it is given as a file.
fn test_tcc_macos_framework_flags_are_replaced_by_link_files() {
	dir := os.join_path(os.vtmp_dir(), 'v_tcc_macos_frameworks_${os.getpid()}')
	sdk := os.join_path(dir, 'MacOSX.sdk')
	sdk_frameworks := os.join_path(sdk, 'System', 'Library', 'Frameworks')
	custom_frameworks := os.join_path(dir, 'custom')
	os.mkdir_all(os.join_path(sdk_frameworks, 'Foundation.framework'))!
	os.mkdir_all(os.join_path(custom_frameworks, 'Custom.framework'))!
	defer {
		os.rmdir_all(dir) or {}
	}
	foundation := os.join_path(sdk_frameworks, 'Foundation.framework', 'Foundation.tbd')
	custom := os.join_path(custom_frameworks, 'Custom.framework', 'Custom')
	os.write_file(foundation, '')!
	os.write_file(custom, '')!
	flags := ['-o', 'out', 'src.c', '-F', custom_frameworks, '-framework', 'Foundation',
		'-F${custom_frameworks}', '-framework', 'Custom', '-framework', 'V3NoSuchFramework',
		'-weak_framework', 'Foundation', '-lobjc']
	assert v_tcc_macos_framework_flags(flags, 'macos', sdk) == ['-o', 'out', 'src.c', foundation,
		custom, '-framework', 'V3NoSuchFramework', '-weak_framework', 'Foundation', '-lobjc']
	assert v_tcc_macos_framework_flags(flags, 'linux', sdk) == flags
}

fn test_macos_bridge_precedes_explicit_runtime_headers() ! {
	dir := os.join_path(os.vtmp_dir(), 'v_macos_bridge_order_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'objc_class.c.v')
	output := os.join_path(dir, 'objc_class.c')
	os.write_file(source, "import macos\n#include <objc/runtime.h>\nfn C.class_getName(voidptr) &char\nfn main() {\n\tprintln(unsafe { cstring_to_vstring(C.class_getName(macos.get_class('NSString'))) })\n}\n")!
	build := cmdexec.run(@VEXE, ['-nocache', '-os', 'macos', '-cc', 'tcc', '-o', output, source])
	assert build.exit_code == 0, build.output
	generated := os.read_file(output)!.replace('\\', '/')
	bridge := generated.index('vlib/macos/objc_bridge.h"') or {
		return error('missing Objective-C bridge include')
	}
	runtime := generated.index('#include <objc/runtime.h>') or {
		return error('missing explicit runtime include')
	}
	assert bridge < runtime
}

// The macos module's Objective-C bridge must not stop the bundled tcc from
// building programs that include the SDK runtime headers themselves.
fn test_implicit_tcc_builds_programs_using_the_macos_module() {
	$if !macos {
		return
	}
	vexe := @VEXE
	bundled_tcc := os.join_path(os.dir(vexe), 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(bundled_tcc) {
		eprintln('skipping: ${vexe} has no bundled tcc')
		return
	}
	sdk := macos_sdk_root()
	if sdk == '' || !os.is_file(os.join_path(sdk, 'System', 'Library', 'Frameworks',
		'Foundation.framework', 'Foundation.tbd')) {
		eprintln('skipping: no macOS SDK with a Foundation.tbd stub')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'v_implicit_tcc_macos_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'objc_class.v')
	os.write_file(source, "import macos\n\n#include <objc/runtime.h>\n\nfn C.class_getName(voidptr) &char\n\nfn main() {\n\tprintln(unsafe { cstring_to_vstring(C.class_getName(macos.get_class('NSString'))) })\n}\n")!
	exe := os.join_path(dir, 'objc_class')
	old_vflags := os.getenv_opt('VFLAGS')
	old_vosargs := os.getenv_opt('VOSARGS')
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		}
		if value := old_vosargs {
			os.setenv('VOSARGS', value, true)
		}
	}
	build := cmdexec.run(vexe, ['-nocache', '-o', exe, source])
	assert build.exit_code == 0, build.output
	assert !build.output.contains('implicit tcc could not be used'), build.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'NSString'
}

fn test_tcc_failure_recognizes_the_bundled_executable_name() {
	assert v_is_tcc_compilation_failure('/tools/tcc.exe', 'file.c:2: error: expression expected before @')
	assert v_is_tcc_compilation_failure('/tools/tinyc.exe', 'file.c:2: error: unsupported syntax')
	assert !v_is_tcc_compilation_failure('/tools/clang', 'file.c:2: error: unsupported syntax')
}

fn literal_output_gc_test_root() !string {
	root := os.join_path(os.vtmp_dir(), 'v literal output gc ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	return root
}

// remove_literal_output_gc_test_root removes a test root. On Windows an executable that
// has just run can stay locked for a moment (virus scanning), so retry briefly first.
fn remove_literal_output_gc_test_root(root string) {
	mut attempts := 0
	for {
		os.rmdir_all(root) or {
			$if windows {
				attempts++
				if attempts < 50 {
					time.sleep(100 * time.millisecond)
					continue
				}
			}
			panic(err)
		}
		break
	}
}

fn test_minimal_literal_output_supports_boehm_and_no_gc_runtime() {
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	source := os.join_path(root, 'literal_output.v')
	os.write_file(source, "fn main() { print('\\n') }\n")!
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('macos', 'arm64')!
	for mode in ['', 'boehm', 'boehm_full', 'boehm_incr', 'boehm_full_opt', 'boehm_incr_opt',
		'boehm_leak', 'vgc', 'none'] {
		mut defines := []string{}
		mut values := map[string]string{}
		apply_v_gc_mode(mode, false, mut defines, mut values)!
		prefs.user_defines = defines
		prefs.compile_values = values
		assert input_uses_minimal_literal_output_builtin(source, prefs, false, false) == (mode != 'vgc'), mode
	}
	// Cross/self builds can request a collector while effectively disabling it.
	mut defines := []string{}
	mut values := map[string]string{}
	apply_v_gc_mode('boehm_full_opt', true, mut defines, mut values)!
	prefs.user_defines = defines
	prefs.compile_values = values
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
}

fn test_minimal_literal_output_builtin_keeps_allocation_and_collector_support_files() {
	for name in ['builtin_d_gcboehm.c.v', 'builtin_d_gcboehm_d_musl.c.v', 'gc_startup_d_gcboehm.c.v',
		'gc_startup_d_v3_backend.v', 'array_d_gcboehm_opt.v', 'map_d_gcboehm_opt.v',
		'builtin_notd_gcboehm.c.v', 'array_notd_gcboehm_opt.v', 'map_notd_gcboehm_opt.v',
		'allocation.c.v', 'arena_budget_notd_no_builtin_arena.c.v', 'arena_notd_no_builtin_arena.c.v',
		'builtin_nix.c.v', 'segfault_handler_nix.c.v'] {
		assert is_minimal_literal_output_builtin_file(os.join_path('builtin', name)), name
	}
	for name in ['float.c.v', 'vgc_d_vgc.c.v', 'gc_startup_d_vgc.c.v'] {
		assert !is_minimal_literal_output_builtin_file(os.join_path('builtin', name)), name
	}
}

fn test_minimal_literal_output_builtin_rejects_portable_snapshots() {
	root := literal_output_gc_test_root()!
	defer { remove_literal_output_gc_test_root(root) }
	source := os.join_path(root, 'literal_output.v')
	os.write_file(source, "fn main() { println('hello') }\n")!
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('macos', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.output_cross_c = true
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.output_cross_c = false
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
}

fn test_minimal_literal_output_gc_keeps_existing_eligibility_gates() {
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	source := os.join_path(root, 'literal_output.v')
	os.write_file(source, "fn main() { print('hello') }\n")!
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('macos', 'arm64')!
	prefs.user_defines = ['gcboehm', 'gcboehm_opt']
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	assert !input_uses_minimal_literal_output_builtin(source, prefs, true, false)
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, true)
	prefs.target = pref.target_from('linux', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	for target in ['freebsd', 'openbsd', 'netbsd', 'dragonfly', 'solaris', 'haiku', 'qnx', 'serenity',
		'termux', 'wasm32_emscripten'] {
		prefs.target = pref.target_from(target, if target == 'wasm32_emscripten' {
			'wasm32'
		} else {
			'arm64'
		})!
		assert input_uses_minimal_literal_output_builtin(source, prefs, false, false), target
	}
	prefs.target = pref.target_from('windows', 'amd64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { println('привет') }\n")!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { print('hello') }\n")!
	prefs.target = pref.target_from('vinix', 'amd64')!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.target = pref.target_from('android', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.target = pref.target_from('ios', 'arm64')!
	assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { println('100%') }\n")!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	os.write_file(source, "fn main() { print('hello') }\n")!
	prefs.target = pref.target_from('macos', 'arm64')!
	prefs.backend = 'arm64'
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	prefs.backend = 'c'
	os.write_file(source, 'fn main() { println(3) }\n')!
	assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
}

fn test_minimal_literal_output_native_eligibility() {
	root := literal_output_gc_test_root()!
	defer { remove_literal_output_gc_test_root(root) }
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { println('hello') }\n")!
	mut prefs := pref.new_preferences()
	for backend in ['arm64', 'amd64'] {
		prefs.backend = backend
		for target in ['macos', 'linux'] {
			prefs.target = pref.target_from(target, backend)!
			assert input_uses_minimal_literal_output_builtin(source, prefs, false, false)
		}
		prefs.target = pref.target_from('macos', backend)!
		for define in ['gcboehm', 'vgc', 'freestanding', 'noprintln', 'noeprintln',
			'builtin_print_use_fprintf', 'race', 'trace_calls', 'track_heap'] {
			prefs.user_defines = [define]
			assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false), define
		}
		prefs.user_defines = []
		prefs.is_shared = true
		assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
		prefs.is_shared = false
		prefs.hot_fn = 'main'
		assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
		prefs.hot_fn = ''
		prefs.target = pref.target_from('ios', 'arm64')!
		assert !input_uses_minimal_literal_output_builtin(source, prefs, false, false)
	}
}

fn test_literal_output_keeps_linux_backtrace_array_iteration_runtime() {
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	keys := ['VFLAGS', 'VOSARGS']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) {
			old_values[key] = value
		}
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	vexe := @VEXE
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { message := 'Hello, World!'; println(message) }\n")!
	flags := ['-no-retry-compilation', '-nocache', '-show-timings']
	for arch in ['amd64', 'arm64'] {
		variants := [false, true]
		mut builds := []thread os.Result{}
		for force_bounds in variants {
			c_path := os.join_path(root, 'hello_${arch}_${force_bounds}.c')
			mut c_args := flags.clone()
			if force_bounds {
				c_args << '-force-bounds-checking'
			}
			c_args << ['-os', 'linux', '-arch', arch, '-d', 'glibc', '-o', c_path, source]
			builds << spawn cmdexec.run_with_timeout(vexe, c_args, 120_000)
		}
		for i, generated in builds.wait() {
			force_bounds := variants[i]
			c_path := os.join_path(root, 'hello_${arch}_${force_bounds}.c')
			assert generated.exit_code == 0, generated.output
			output := os.read_file(c_path)!
			assert output.contains('Array_string__join('), c_path
			if force_bounds {
				assert output.contains('array_get(a, '), c_path
			} else {
				assert output.contains('string val = (*((string*)((a).data) + ('), c_path
			}
			assert output.count('array__get(array ') >= 2, c_path
		}
	}
	bin_path := os.join_path(root, 'hello' + $if windows { '.exe' } $else { '' })
	mut compile_args := flags.clone()
	compile_args << ['-o', bin_path, source]
	compiled := cmdexec.run_with_timeout(vexe, compile_args, 120_000)
	assert compiled.exit_code == 0, compiled.output
	assert !compiled.output.contains('retrying with'), compiled.output
	run := cmdexec.run_with_timeout(bin_path, [], 15_000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'Hello, World!', run.output
}

fn test_macos_literal_output_with_gc_has_no_compiler_diagnostics() {
	$if !macos {
		return
	}
	root := literal_output_gc_test_root()!
	defer {
		remove_literal_output_gc_test_root(root)
	}
	// Keep the subprocess independent of the test runner's flags.
	keys := ['VFLAGS', 'VOSARGS', 'VTMP']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) {
			old_values[key] = value
		}
	}
	defer {
		for key in keys {
			if value := old_values[key] {
				os.setenv(key, value, true)
			} else {
				os.unsetenv(key)
			}
		}
	}
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	// Keep the generated source in the test's own directory for inspection.
	os.setenv('VTMP', root, true)
	vexe := @VEXE
	for mode in ['', 'boehm_full', 'boehm_incr', 'boehm_full_opt', 'boehm_incr_opt', 'boehm_leak',
		'none'] {
		mut compiler_args := ['-no-retry-compilation', '-nocache', '-cc', 'clang']
		if mode.len > 0 {
			compiler_args << ['-gc', mode]
		}
		mut commands := [][]string{}
		for index, snippet in [r"print('\n')", r"print('\r\n')"] {
			name := 'literal_${mode}_${index}'
			source := os.join_path(root, '${name}.v')
			os.write_file(source, 'fn main() { ${snippet} }\n')!
			mut args := compiler_args.clone()
			if index == 0 {
				args << ['-keepc', '-o', os.join_path(root, name)]
			}
			args << ['run', source]
			commands << args
		}
		// Allocating programs still need the selected collector's startup and
		// allocation support, even though literal output does not.
		runtime_source := os.join_path(root, 'runtime_${mode}.v')
		os.write_file(runtime_source, 'fn main() {
	mut values := []string{}
	values << "runtime"
	println(values[0])
}
')!
		runtime_c := os.join_path(root, 'runtime_${mode}.c')
		runtime_args := [...compiler_args, '-o', runtime_c, runtime_source]
		mut runs := []thread os.Result{}
		for args in commands {
			runs << spawn cmdexec.run_with_timeout(vexe, args, 120_000)
		}
		generated := cmdexec.run_with_timeout(vexe, runtime_args, 120_000)
		for index, result in runs.wait() {
			name := 'literal_${mode}_${index}'
			assert result.exit_code == 0, result.output
			expected := if index == 0 { [u8(10)] } else { [u8(13), 10] }
			// cmdexec captures both streams without trimming newline bytes.
			assert result.output.bytes() == expected, result.output
			if index == 0 {
				kept := os.ls(root)!.filter(it.starts_with('${name}.') && it.ends_with('.tmp.c'))
				assert kept.len == 1, 'expected retained C for ${name}, got ${kept}'
				output := os.read_file(os.join_path(root, kept[0]))!
				assert !output.contains('v_gc_init();'), mode
				assert !output.contains('v_gc_malloc'), mode
				assert !output.contains('v_gc_register_displacement'), mode
				assert !output.contains('gc_runtime_init();'), mode
			}
		}
		assert generated.exit_code == 0, generated.output
		output := os.read_file(runtime_c)!
		if mode == 'none' {
			assert !output.contains('v_gc_init();'), mode
		} else {
			assert output.contains('v_gc_init();'), mode
			assert output.contains('v_gc_malloc'), mode
			assert output.contains('v_gc_register_displacement'), mode
			assert output.contains('gc_runtime_init();'), mode
		}
	}
}

struct TccMacosLibgcTestSource {
	lib_dir string
	target  string
	source  string
}

struct TccMacosLibgcTestFixture {
	root      string
	data_base string
	libgc     TccMacosLibgcTestSource
}

struct TccMacosLibgcTestContentStore {
	resolved_source string
	expected        TccMacosLibgcFileHash
	store_root      string
	content_dir     string
	final_dylib     string
}

fn tcc_macos_libgc_test_tokens(vroot string) (string, string) {
	lib_dir := os.join_path(vroot, 'thirdparty', 'tcc', 'lib')
	return os.join_path(lib_dir, tcc_macos_libgc_name), '-Wl,-rpath,${lib_dir}'
}

fn expect_tcc_macos_libgc_plan_error(vroot string, linker_flags []string, pre_args []string, expected_fragment string) {
	plan_tcc_macos_libgc_store(vroot, linker_flags, pre_args) or {
		assert err.msg().contains(expected_fragment), err.msg()
		return
	}
	assert false, 'expected macOS bundled libgc planning to fail'
}

fn create_tcc_macos_libgc_test_source(root string, name string, content string) !TccMacosLibgcTestSource {
	lib_dir := os.join_path(root, '${name} V root, with space', 'thirdparty', 'tcc', 'lib')
	os.mkdir_all(lib_dir, mode: 0o700)!
	target := os.join_path(lib_dir, 'libgc.1.dylib')
	source := os.join_path(lib_dir, tcc_macos_libgc_name)
	os.write_file(target, content)!
	os.chmod(target, 0o700)!
	os.symlink(os.file_name(target), source)!
	return TccMacosLibgcTestSource{
		lib_dir: lib_dir
		target:  target
		source:  source
	}
}

fn create_tcc_macos_libgc_test_fixture(name string, content string) !TccMacosLibgcTestFixture {
	requested_root := os.join_path(os.vtmp_dir(), 'v_builder_tcc_macos_libgc_${os.getpid()}_${name}')
	os.rmdir_all(requested_root) or {}
	os.mkdir_all(requested_root, mode: 0o700)!
	// HOME fallback validation resolves its parent before reporting child paths.
	root := os.real_path(requested_root)
	data_base := os.join_path(root, 'persistent data root')
	os.mkdir(data_base, mode: 0o700)!
	libgc := create_tcc_macos_libgc_test_source(root, 'primary', content)!
	return TccMacosLibgcTestFixture{
		root:      root
		data_base: data_base
		libgc:     libgc
	}
}

fn expect_tcc_macos_libgc_materialize_error(source string, data_base string, expected_fragment string) {
	materialize_tcc_macos_libgc_at(source, data_base) or {
		assert err.msg().contains(expected_fragment), err.msg()
		return
	}
	assert false, 'expected macOS bundled libgc materialization to fail'
}

fn expect_tcc_macos_libgc_data_base_error(xdg_data_home string, home string, rejected string, expected_reason string) {
	resolve_tcc_macos_libgc_data_base(xdg_data_home, home) or {
		message := err.msg()
		assert message.contains(rejected), message
		assert message.contains(expected_reason), message
		assert message.contains(tcc_macos_libgc_data_root_remediation), message
		return
	}
	assert false, 'expected macOS bundled libgc data root validation to fail'
}

fn assert_tcc_macos_libgc_private_test_directory(path string) ! {
	stat := os.lstat(path)!
	assert stat.get_filetype() == .directory
	assert stat.uid == u32(os.geteuid())
	assert stat.mode & 0o7777 == 0o700
}

fn create_tcc_macos_libgc_test_home(root string, name string) !string {
	home := os.join_path(root, name)
	os.mkdir(home, mode: 0o700)!
	return home
}

fn expect_tcc_macos_libgc_home_fallback_error(home string, rejected string, expected_reason string, absent_path string) {
	expect_tcc_macos_libgc_data_base_error('', home, rejected, expected_reason)
	assert !os.exists(absent_path)
}

fn restore_tcc_macos_libgc_test_environment(name string, old_value ?string) {
	if value := old_value {
		os.setenv(name, value, true)
	} else {
		os.unsetenv(name)
	}
}

fn resolve_tcc_macos_libgc_home_fallback_concurrently(home string, start chan bool) !string {
	_ := <-start
	return resolve_tcc_macos_libgc_data_base('', home)
}

fn prepare_tcc_macos_libgc_test_content_store(fixture TccMacosLibgcTestFixture) !TccMacosLibgcTestContentStore {
	resolved_source := resolve_tcc_macos_libgc_source(fixture.libgc.source)!
	expected := hash_tcc_macos_libgc_regular_file(resolved_source)!
	store_root := os.join_path(fixture.data_base, tcc_macos_libgc_store_name)
	ensure_tcc_macos_libgc_private_directory(store_root)!
	content_dir := os.join_path(store_root, expected.sum)
	ensure_tcc_macos_libgc_private_directory(content_dir)!
	return TccMacosLibgcTestContentStore{
		resolved_source: resolved_source
		expected:        expected
		store_root:      store_root
		content_dir:     content_dir
		final_dylib:     os.join_path(content_dir, tcc_macos_libgc_name)
	}
}

fn test_tcc_macos_libgc_planner_ignores_absence() {
	vroot := '/Applications/V, active domain'
	linker_flags := ['-lm', '"/opt/vendor/libother.dylib"']
	pre_args := ['-Wl,-rpath,"/opt/vendor/lib"', '-DAPP_FLAG=1']
	plan := plan_tcc_macos_libgc_store(vroot, linker_flags, pre_args)!
	assert !plan.required
	assert linker_flags == ['-lm', '"/opt/vendor/libother.dylib"']
	assert pre_args == ['-Wl,-rpath,"/opt/vendor/lib"', '-DAPP_FLAG=1']
}

fn test_tcc_macos_libgc_planner_keeps_exact_pair_without_comma() {
	vroot := '/Applications/V stable'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	plan := plan_tcc_macos_libgc_store(vroot, [dylib], [rpath])!
	assert !plan.required
}

fn test_tcc_macos_libgc_planner_noops_before_rejecting_out_of_scope_flags_without_comma() {
	vroot := '/Applications/V stable'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	linker_flags := [dylib, dylib, '"${dylib}"', '"/other/thirdparty/tcc/lib/libgc.dylib"']
	pre_args := [rpath, rpath, rpath + '-near-match']
	plan := plan_tcc_macos_libgc_store(vroot, linker_flags, pre_args)!
	assert !plan.required
	assert linker_flags == [dylib, dylib, '"${dylib}"', '"/other/thirdparty/tcc/lib/libgc.dylib"']
	assert pre_args == [rpath, rpath, rpath + '-near-match']
}

fn test_tcc_macos_libgc_planner_uses_physical_vroot_for_comma_activation() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(),
		'v_builder_tcc_macos_libgc_${os.getpid()}_physical_activation')
	os.rmdir_all(root) or {}
	os.mkdir_all(root, mode: 0o700)!
	defer {
		os.rmdir_all(root) or {}
	}
	physical_without_comma := os.join_path(root, 'physical vroot')
	os.mkdir(physical_without_comma, mode: 0o700)!
	lexical_with_comma := os.join_path(root, 'lexical,vroot')
	os.symlink(physical_without_comma, lexical_with_comma)!
	no_op_dylib, no_op_rpath := tcc_macos_libgc_test_tokens(lexical_with_comma)
	no_op_plan := plan_tcc_macos_libgc_store(lexical_with_comma, [no_op_dylib, no_op_dylib,
		'"${no_op_dylib}"'], [no_op_rpath, no_op_rpath + '-near-match'])!
	assert !no_op_plan.required
	physical_with_comma := os.join_path(root, 'physical,vroot')
	os.mkdir(physical_with_comma, mode: 0o700)!
	lexical_without_comma := os.join_path(root, 'lexical-vroot')
	os.symlink(physical_with_comma, lexical_without_comma)!
	active_dylib, active_rpath := tcc_macos_libgc_test_tokens(lexical_without_comma)
	active_plan := plan_tcc_macos_libgc_store(lexical_without_comma, [active_dylib], [
		active_rpath,
	])!
	assert active_plan.required
}

fn test_tcc_macos_libgc_planner_requires_one_complete_pair() {
	vroot := '/Applications/V, nightly'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	expect_tcc_macos_libgc_plan_error(vroot, [dylib], [], 'expected one exact')
	expect_tcc_macos_libgc_plan_error(vroot, [], [rpath], 'expected one exact')
	expect_tcc_macos_libgc_plan_error(vroot, [dylib, dylib], [rpath], 'found 2/1')
	expect_tcc_macos_libgc_plan_error(vroot, [dylib], [rpath, rpath], 'found 1/2')
	expect_tcc_macos_libgc_plan_error(vroot, [dylib, rpath], [dylib], 'found 2/1')
	expect_tcc_macos_libgc_plan_error(vroot, [dylib, rpath], [rpath], 'found 1/2')
}

fn test_tcc_macos_libgc_planner_rejects_near_matches() {
	vroot := '/Applications/V, nightly'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	unquoted_dylib := '"${dylib}"'
	expect_tcc_macos_libgc_plan_error(vroot, [unquoted_dylib], [], 'near-match')
	expect_tcc_macos_libgc_plan_error(vroot, [dylib + '.backup'], [rpath], 'near-match')
	expect_tcc_macos_libgc_plan_error(vroot, [dylib], [rpath + '-other'], 'near-match')
	expect_tcc_macos_libgc_plan_error(vroot, [], ['  ${rpath}  '], 'near-match')
	expect_tcc_macos_libgc_plan_error(vroot, [], [
		rpath.replace('-Wl,-rpath,', '-Wl,--rpath='),
	], 'near-match')
	expect_tcc_macos_libgc_plan_error(vroot, [dylib, '"/other/thirdparty/tcc/lib/libgc.dylib"'], [
		rpath,
	], 'near-match')
}

fn test_tcc_macos_libgc_rewrite_preserves_third_party_rpaths_byte_for_byte() {
	vroot := '/Applications/V checkout, nightly build'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	linker_flags := ['-lm', dylib, '"/opt/vendor/libother.dylib"']
	pre_args := [
		'-Wl,-rpath,"/opt/vendor/lib"',
		rpath,
		'-Wl,-rpath,"@loader_path/../Frameworks"',
	]
	plan := plan_tcc_macos_libgc_store(vroot, linker_flags, pre_args)!
	assert plan.required
	hash := 'a'.repeat(64)
	stored_dylib := '/Users/test/Library/Application Support/v-tcc-libgc-v1/${hash}/libgc.dylib'
	rewritten_linker_flags, rewritten_pre_args := rewrite_tcc_macos_libgc_flags(plan, linker_flags,
		pre_args, stored_dylib)!
	assert rewritten_linker_flags == [
		'-lm',
		stored_dylib,
		'"/opt/vendor/libother.dylib"',
	]
	assert rewritten_pre_args == [
		'-Wl,-rpath,"/opt/vendor/lib"',
		'-Wl,-rpath,${os.dir(stored_dylib)}',
		'-Wl,-rpath,"@loader_path/../Frameworks"',
	]
	assert linker_flags == ['-lm', dylib, '"/opt/vendor/libother.dylib"']
	assert pre_args[0] == '-Wl,-rpath,"/opt/vendor/lib"'
	assert pre_args[2] == '-Wl,-rpath,"@loader_path/../Frameworks"'
}

fn test_tcc_macos_libgc_rewrite_is_transactional_on_error() {
	vroot := '/Applications/V checkout, nightly build'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	plan := plan_tcc_macos_libgc_store(vroot, [dylib], [rpath])!
	linker_flags := ['"tampered-after-plan.dylib"']
	pre_args := [rpath]
	original_linker_flags := linker_flags.clone()
	original_pre_args := pre_args.clone()
	rewrite_tcc_macos_libgc_flags(plan, linker_flags, pre_args,
		'/Users/test/data/store/hash/libgc.dylib') or {
		assert err.msg().contains('changed after planning'), err.msg()
		assert linker_flags == original_linker_flags
		assert pre_args == original_pre_args
		return
	}
	assert false, 'expected a stale macOS bundled libgc plan to fail'
}

fn test_tcc_macos_libgc_materialize_and_rewrite_keeps_inputs_on_materialization_error() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('transactional_materialize',
		'transactional-materialize-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	vroot := os.dir(os.dir(os.dir(fixture.libgc.lib_dir)))
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	linker_flags := ['-lm', dylib, '-lthird_party']
	pre_args := ['-DTRANSACTIONAL_SENTINEL=1', rpath]
	original_linker_flags := linker_flags.clone()
	original_pre_args := pre_args.clone()
	plan := plan_tcc_macos_libgc_store(vroot, linker_flags, pre_args)!
	assert plan.required
	comma_base := os.join_path(fixture.root, 'transactional,persistent-data')
	os.mkdir(comma_base, mode: 0o700)!
	materialize_and_rewrite_tcc_macos_libgc_flags_at(plan, linker_flags, pre_args, comma_base) or {
		assert err.msg().contains(comma_base), err.msg()
		assert linker_flags == original_linker_flags
		assert pre_args == original_pre_args
		assert !os.exists(os.join_path(comma_base, tcc_macos_libgc_store_name))
		return
	}
	assert false, 'expected materialization failure to leave compiler arguments unchanged'
}

fn test_tcc_macos_libgc_rewrite_supports_ordered_pkgconfig_layout() {
	vroot := '/Applications/V checkout, ordered pkgconfig'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	linker_flags := [
		'-Wl,-rpath,"/opt/vendor/lib"',
		dylib,
		'-lthird_party',
		rpath,
	]
	pre_args := ['-DORDERED_PKGCONFIG_SENTINEL=1']
	plan := plan_tcc_macos_libgc_store(vroot, linker_flags, pre_args)!
	assert plan.required
	hash := 'c'.repeat(64)
	stored_dylib := '/Users/test/data/v-tcc-libgc-v1/${hash}/libgc.dylib'
	rewritten_linker_flags, rewritten_pre_args := rewrite_tcc_macos_libgc_flags(plan, linker_flags,
		pre_args, stored_dylib)!
	assert rewritten_linker_flags == [
		'-Wl,-rpath,"/opt/vendor/lib"',
		stored_dylib,
		'-lthird_party',
		'-Wl,-rpath,${os.dir(stored_dylib)}',
	]
	assert rewritten_pre_args == pre_args
	assert linker_flags[0] == '-Wl,-rpath,"/opt/vendor/lib"'
	assert linker_flags[2] == '-lthird_party'
}

fn test_tcc_macos_libgc_planner_is_architecture_neutral() {
	vroot := '/Applications/V arm64, nightly'
	dylib, rpath := tcc_macos_libgc_test_tokens(vroot)
	linker_flags := ['-arch', 'arm64', dylib]
	pre_args := ['-DARM64_SENTINEL=1', rpath]
	plan := plan_tcc_macos_libgc_store(vroot, linker_flags, pre_args)!
	assert plan.required
	hash := 'b'.repeat(64)
	stored_dylib := '/Users/test/data/v-tcc-libgc-v1/${hash}/libgc.dylib'
	rewritten_linker_flags, rewritten_pre_args := rewrite_tcc_macos_libgc_flags(plan, linker_flags,
		pre_args, stored_dylib)!
	assert rewritten_linker_flags[..2] == ['-arch', 'arm64']
	assert rewritten_pre_args[0] == '-DARM64_SENTINEL=1'
}

fn test_tcc_macos_libgc_data_base_resolver_is_fallible_and_absolute() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('data_base', 'resolver-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	assert resolve_tcc_macos_libgc_data_base(fixture.data_base, '')! == os.real_path(fixture.data_base)
	expect_tcc_macos_libgc_data_base_error('relative/data', '', 'relative/data', 'relative')
	expect_tcc_macos_libgc_data_base_error('', '', 'XDG_DATA_HOME="" and HOME=""',
		'no persistent data root')
}

fn test_tcc_macos_libgc_data_base_resolver_creates_and_materializes_home_fallback() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('home_fallback', 'home-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	home := create_tcc_macos_libgc_test_home(fixture.root, 'home')!
	fallback := os.join_path(home, '.local', 'share')
	assert !os.exists(os.join_path(home, '.local'))
	old_xdg_data_home := os.getenv_opt('XDG_DATA_HOME')
	old_home := os.getenv_opt('HOME')
	defer {
		restore_tcc_macos_libgc_test_environment('XDG_DATA_HOME', old_xdg_data_home)
		restore_tcc_macos_libgc_test_environment('HOME', old_home)
	}
	os.setenv('XDG_DATA_HOME', '', true)
	os.setenv('HOME', home, true)
	stored := materialize_tcc_macos_libgc(fixture.libgc.source)!
	resolved := os.real_path(fallback)
	assert os.dir(os.dir(os.dir(stored))) == resolved
	assert_tcc_macos_libgc_private_test_directory(os.join_path(home, '.local'))!
	assert_tcc_macos_libgc_private_test_directory(fallback)!
	assert stored.starts_with(os.join_path(resolved, tcc_macos_libgc_store_name) + os.path_separator)
	assert os.read_file(stored)! == os.read_file(fixture.libgc.target)!
}

fn test_tcc_macos_libgc_data_base_home_fallback_creation_is_idempotent_under_concurrency() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('home_fallback_concurrent',
		'home-concurrent-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	home := create_tcc_macos_libgc_test_home(fixture.root, 'home')!
	worker_count := 8
	start := chan bool{cap: worker_count}
	mut workers := []thread !string{cap: worker_count}
	for _ in 0 .. worker_count {
		workers << spawn resolve_tcc_macos_libgc_home_fallback_concurrently(home, start)
	}
	for _ in 0 .. worker_count {
		start <- true
	}
	fallback := os.join_path(home, '.local', 'share')
	for worker in workers {
		assert worker.wait()! == os.real_path(fallback)
	}
	assert_tcc_macos_libgc_private_test_directory(os.join_path(home, '.local'))!
	assert_tcc_macos_libgc_private_test_directory(fallback)!
}

fn test_tcc_macos_libgc_data_base_home_fallback_preserves_private_symlink() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('home_fallback_symlink', 'home-symlink-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	home := create_tcc_macos_libgc_test_home(fixture.root, 'home')!
	local_target := os.join_path(fixture.root, 'private local data')
	os.mkdir(local_target, mode: 0o700)!
	os.symlink(local_target, os.join_path(home, '.local'))!
	fallback_target := os.join_path(local_target, 'share')
	assert resolve_tcc_macos_libgc_data_base('', home)! == os.real_path(fallback_target)
	assert os.is_link(os.join_path(home, '.local'))
	assert_tcc_macos_libgc_private_test_directory(fallback_target)!
}

fn test_tcc_macos_libgc_data_base_home_fallback_rejects_unsafe_traversal() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('home_fallback_unsafe', 'unsafe-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	unsafe_home := create_tcc_macos_libgc_test_home(fixture.root, 'unsafe home')!
	os.chmod(unsafe_home, 0o770)!
	expect_tcc_macos_libgc_home_fallback_error(unsafe_home, unsafe_home, 'unsafe permissions', os.join_path(unsafe_home,
		'.local'))

	file_home := create_tcc_macos_libgc_test_home(fixture.root, 'file home')!
	file_local := os.join_path(file_home, '.local')
	os.write_file(file_local, 'not-a-directory')!
	expect_tcc_macos_libgc_home_fallback_error(file_home, file_local, 'not a directory', os.join_path(file_local,
		'share'))

	writable_home := create_tcc_macos_libgc_test_home(fixture.root, 'writable local home')!
	writable_local := os.join_path(writable_home, '.local')
	os.mkdir(writable_local, mode: 0o700)!
	os.chmod(writable_local, 0o770)!
	expect_tcc_macos_libgc_home_fallback_error(writable_home, writable_local, 'unsafe permissions', os.join_path(writable_local,
		'share'))

	unsafe_share_home := create_tcc_macos_libgc_test_home(fixture.root, 'unsafe share home')!
	unsafe_share_local := os.join_path(unsafe_share_home, '.local')
	unsafe_share := os.join_path(unsafe_share_local, 'share')
	os.mkdir(unsafe_share_local, mode: 0o700)!
	os.mkdir(unsafe_share, mode: 0o700)!
	os.chmod(unsafe_share, 0o770)!
	expect_tcc_macos_libgc_home_fallback_error(unsafe_share_home, unsafe_share,
		'unsafe permissions', os.join_path(unsafe_share, tcc_macos_libgc_store_name))

	unsafe_target_home := create_tcc_macos_libgc_test_home(fixture.root, 'unsafe target home')!
	unsafe_target := os.join_path(fixture.root, 'unsafe local target')
	os.mkdir(unsafe_target, mode: 0o700)!
	os.chmod(unsafe_target, 0o770)!
	os.symlink(unsafe_target, os.join_path(unsafe_target_home, '.local'))!
	expect_tcc_macos_libgc_home_fallback_error(unsafe_target_home, unsafe_target,
		'unsafe permissions', os.join_path(unsafe_target, 'share'))

	comma_target_home := create_tcc_macos_libgc_test_home(fixture.root, 'comma target home')!
	comma_target := os.join_path(fixture.root, 'private,local target')
	os.mkdir(comma_target, mode: 0o700)!
	os.symlink(comma_target, os.join_path(comma_target_home, '.local'))!
	expect_tcc_macos_libgc_home_fallback_error(comma_target_home, comma_target, 'comma-free', os.join_path(comma_target,
		'share'))
}

fn test_tcc_macos_libgc_data_base_resolver_rejects_absence() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('missing_data_base', 'missing-base-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	missing_base := os.join_path(fixture.root, 'missing persistent data root')
	expect_tcc_macos_libgc_data_base_error(missing_base, '', missing_base, 'does not exist')
	assert !os.exists(missing_base)
}

fn test_tcc_macos_libgc_data_base_accepts_owned_0755() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('base_0755', 'base-0755-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	os.chmod(fixture.data_base, 0o755)!
	assert resolve_tcc_macos_libgc_data_base(fixture.data_base, '')! == os.real_path(fixture.data_base)
}

fn test_tcc_macos_libgc_data_base_rejects_unsafe_modes() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('base_modes', 'base-mode-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	os.chmod(fixture.data_base, 0o775)!
	expect_tcc_macos_libgc_data_base_error(fixture.data_base, '', fixture.data_base,
		'unsafe permissions')
	os.chmod(fixture.data_base, 0o1755)!
	expect_tcc_macos_libgc_data_base_error(fixture.data_base, '', fixture.data_base,
		'unsafe permissions')
}

fn test_tcc_macos_libgc_data_base_rejects_non_directory() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('base_type', 'base-type-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	file_base := os.join_path(fixture.root, 'data-root-file')
	os.write_file(file_base, 'not-a-directory')!
	expect_tcc_macos_libgc_data_base_error(file_base, '', file_base, 'not a directory')
}

fn test_tcc_macos_libgc_data_base_owner_validation_is_actionable() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('base_owner', 'base-owner-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	stat := os.lstat(fixture.data_base)!
	validate_tcc_macos_libgc_data_base_stat(stat, fixture.data_base, os.geteuid() + 1) or {
		assert err.msg().contains(fixture.data_base), err.msg()
		assert err.msg().contains('not owned'), err.msg()
		assert err.msg().contains(tcc_macos_libgc_data_root_remediation), err.msg()
		return
	}
	assert false, 'expected a data root owned by another uid to fail validation'
}

fn test_tcc_macos_libgc_store_rejects_comma_data_root() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('comma_root', 'comma-root-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	comma_base := os.join_path(fixture.root, 'persistent,data')
	os.mkdir(comma_base, mode: 0o700)!
	materialize_tcc_macos_libgc_at(fixture.libgc.source, comma_base) or {
		message := err.msg()
		assert message.contains(comma_base), message
		assert message.contains(tcc_macos_libgc_data_root_remediation), message
		assert message.contains('comma-free'), message
		assert !os.exists(os.join_path(comma_base, tcc_macos_libgc_store_name))
		return
	}
	assert false, 'expected a comma data root to fail'
}

fn test_tcc_macos_libgc_store_rejects_empty_source_without_creating_store() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('empty_source', '')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'outside the accepted range')
	assert !os.exists(os.join_path(fixture.data_base, tcc_macos_libgc_store_name))
}

fn test_tcc_macos_libgc_store_rejects_oversized_sparse_source_without_creating_store() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('oversized_source', 'seed')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	os.truncate(fixture.libgc.target, tcc_macos_libgc_max_size + 1)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'outside the accepted range')
	assert !os.exists(os.join_path(fixture.data_base, tcc_macos_libgc_store_name))
}

fn test_tcc_macos_libgc_store_materializes_byte_identical_regular_object() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('healthy', 'healthy-content-123456')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	source_before := os.read_bytes(fixture.libgc.target)!
	stored := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	assert os.read_bytes(stored)! == source_before
	assert os.read_bytes(fixture.libgc.target)! == source_before
	stat := os.lstat(stored)!
	assert stat.get_filetype() == .regular
	assert stat.get_mode().bitmask() == 0o700
	assert stat.uid == u32(os.geteuid())
	assert os.file_name(os.dir(stored)).len == 64
	assert os.ls(os.dir(stored))! == [tcc_macos_libgc_name]
}

fn test_tcc_macos_libgc_store_reuses_same_content_key() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('same_key', 'same-content-key')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	second_source := create_tcc_macos_libgc_test_source(fixture.root, 'secondary',
		'same-content-key')!
	os.utime(fixture.libgc.target, i64(1_900_000_000), i64(1_900_000_000))!
	os.utime(second_source.target, i64(2_000_000_000), i64(2_000_000_000))!
	assert os.file_last_mod_unix(fixture.libgc.target) != os.file_last_mod_unix(second_source.target)
	first := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	second := materialize_tcc_macos_libgc_at(second_source.source, fixture.data_base)!
	assert first == second
}

fn test_tcc_macos_libgc_store_keys_bytes_not_mtime() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('mtime_key', 'content-alpha')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	second_source := create_tcc_macos_libgc_test_source(fixture.root, 'secondary', 'content-bravo')!
	mtime := i64(2_000_000_000)
	os.utime(fixture.libgc.target, mtime, mtime)!
	os.utime(second_source.target, mtime, mtime)!
	first := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	second := materialize_tcc_macos_libgc_at(second_source.source, fixture.data_base)!
	assert os.file_last_mod_unix(fixture.libgc.target) == os.file_last_mod_unix(second_source.target)
	assert first != second
}

fn test_tcc_macos_libgc_store_refuses_truncated_final_without_repair() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('truncated', 'complete-content-for-truncation')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	stored := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	os.write_file(stored, 'x')!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'content hash validation')
	assert os.read_file(stored)! == 'x'
}

fn test_tcc_macos_libgc_store_refuses_wrong_hash_without_repair() ! {
	$if windows {
		return
	}
	content := 'equal-length-original-content'
	fixture := create_tcc_macos_libgc_test_fixture('wrong_hash', content)!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	stored := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	original_mtime := os.file_last_mod_unix(stored)
	wrong := 'x'.repeat(content.len)
	os.write_file(stored, wrong)!
	os.utime(stored, original_mtime, original_mtime)!
	assert os.file_last_mod_unix(stored) == original_mtime
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'content hash validation')
	assert os.read_file(stored)! == wrong
}

fn test_tcc_macos_libgc_store_refuses_symlink_final() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('symlink_final', 'symlink-final-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	stored := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	os.rm(stored)!
	os.symlink(fixture.libgc.target, stored)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'not a regular file')
	assert os.lstat(stored)!.get_filetype() == .symbolic_link
}

fn test_tcc_macos_libgc_store_refuses_wrong_final_mode() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('wrong_mode', 'wrong-mode-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	stored := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	os.chmod(stored, 0o755)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base, 'mode 0700')
	assert os.lstat(stored)!.get_mode().bitmask() == 0o755
}

fn test_tcc_macos_libgc_store_object_owner_validation_fails_closed() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('wrong_owner', 'wrong-owner-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	stored := materialize_tcc_macos_libgc_at(fixture.libgc.source, fixture.data_base)!
	stat := os.lstat(stored)!
	validate_tcc_macos_libgc_store_object_stat(stat, os.geteuid() + 1) or {
		assert err.msg().contains('not owned'), err.msg()
		return
	}
	assert false, 'expected a store object owned by another uid to fail validation'
}

fn test_tcc_macos_libgc_store_refuses_hostile_leaf() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('hostile_leaf', 'hostile-leaf-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	outside := os.join_path(fixture.root, 'outside store')
	os.mkdir(outside, mode: 0o700)!
	store_root := os.join_path(fixture.data_base, tcc_macos_libgc_store_name)
	os.symlink(outside, store_root)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'not a directory')
	assert os.lstat(store_root)!.get_filetype() == .symbolic_link
}

fn test_tcc_macos_libgc_store_refuses_leaf_with_wrong_mode() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('leaf_mode', 'leaf-mode-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store_root := os.join_path(fixture.data_base, tcc_macos_libgc_store_name)
	os.mkdir(store_root, mode: 0o700)!
	os.chmod(store_root, 0o755)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base, 'mode 0700')
}

fn test_tcc_macos_libgc_store_leaf_owner_validation_fails_closed() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('leaf_owner', 'leaf-owner-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store_root := os.join_path(fixture.data_base, tcc_macos_libgc_store_name)
	os.mkdir(store_root, mode: 0o700)!
	stat := os.lstat(store_root)!
	validate_tcc_macos_libgc_private_directory_stat(stat, os.geteuid() + 1) or {
		assert err.msg().contains('not owned'), err.msg()
		return
	}
	assert false, 'expected a store leaf owned by another uid to fail validation'
}

fn test_tcc_macos_libgc_store_refuses_content_directory_symlink() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('content_symlink', 'content-symlink-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	resolved_source := resolve_tcc_macos_libgc_source(fixture.libgc.source)!
	expected := hash_tcc_macos_libgc_regular_file(resolved_source)!
	store_root := os.join_path(fixture.data_base, tcc_macos_libgc_store_name)
	os.mkdir(store_root, mode: 0o700)!
	outside := os.join_path(fixture.root, 'outside content directory')
	os.mkdir(outside, mode: 0o700)!
	content_dir := os.join_path(store_root, expected.sum)
	os.symlink(outside, content_dir)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'not a directory')
	assert os.lstat(content_dir)!.get_filetype() == .symbolic_link
	assert os.ls(outside)! == []
}

fn test_tcc_macos_libgc_store_refuses_content_directory_regular_file() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('content_file', 'content-file-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	resolved_source := resolve_tcc_macos_libgc_source(fixture.libgc.source)!
	expected := hash_tcc_macos_libgc_regular_file(resolved_source)!
	store_root := os.join_path(fixture.data_base, tcc_macos_libgc_store_name)
	os.mkdir(store_root, mode: 0o700)!
	content_dir := os.join_path(store_root, expected.sum)
	os.write_file(content_dir, 'hostile-content-directory-file')!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'not a directory')
	assert os.read_file(content_dir)! == 'hostile-content-directory-file'
}

fn test_tcc_macos_libgc_store_refuses_content_directory_with_wrong_mode() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('content_mode', 'content-mode-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	resolved_source := resolve_tcc_macos_libgc_source(fixture.libgc.source)!
	expected := hash_tcc_macos_libgc_regular_file(resolved_source)!
	store_root := os.join_path(fixture.data_base, tcc_macos_libgc_store_name)
	os.mkdir(store_root, mode: 0o700)!
	content_dir := os.join_path(store_root, expected.sum)
	os.mkdir(content_dir, mode: 0o700)!
	os.chmod(content_dir, 0o755)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base, 'mode 0700')
	assert os.lstat(content_dir)!.get_mode().bitmask() == 0o755
}

fn test_tcc_macos_libgc_source_symlink_must_remain_internal() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('external_source', 'internal-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	external_target := os.join_path(fixture.root, 'external-libgc.dylib')
	os.write_file(external_target, 'external-content')!
	os.chmod(external_target, 0o700)!
	os.rm(fixture.libgc.source)!
	os.symlink(external_target, fixture.libgc.source)!
	expect_tcc_macos_libgc_materialize_error(fixture.libgc.source, fixture.data_base,
		'resolves outside')
}

fn test_tcc_macos_libgc_source_accepts_official_internal_symlink() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('internal_source', 'internal-source-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	assert os.lstat(fixture.libgc.source)!.get_filetype() == .symbolic_link
	assert resolve_tcc_macos_libgc_source(fixture.libgc.source)! == os.real_path(fixture.libgc.target)
}

fn test_tcc_macos_libgc_source_parent_symlink_must_remain_inside_canonical_vroot() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_builder_tcc_macos_libgc_${os.getpid()}_external_parent')
	os.rmdir_all(root) or {}
	os.mkdir_all(root, mode: 0o700)!
	defer {
		os.rmdir_all(root) or {}
	}
	data_base := os.join_path(root, 'persistent data root')
	os.mkdir(data_base, mode: 0o700)!
	lexical_vroot := os.join_path(root, 'symlinked V root, with comma')
	lexical_tcc_dir := os.join_path(lexical_vroot, 'thirdparty', 'tcc')
	os.mkdir_all(lexical_tcc_dir, mode: 0o700)!
	external_lib_dir := os.join_path(root, 'external parent', 'lib')
	os.mkdir_all(external_lib_dir, mode: 0o700)!
	external_source := os.join_path(external_lib_dir, tcc_macos_libgc_name)
	os.write_file(external_source, 'external-parent-content')!
	os.chmod(external_source, 0o700)!
	lexical_lib_dir := os.join_path(lexical_tcc_dir, 'lib')
	os.symlink(external_lib_dir, lexical_lib_dir)!
	lexical_source := os.join_path(lexical_lib_dir, tcc_macos_libgc_name)
	dylib, rpath := tcc_macos_libgc_test_tokens(lexical_vroot)
	linker_flags := [dylib]
	pre_args := [rpath]
	plan := plan_tcc_macos_libgc_store(lexical_vroot, linker_flags, pre_args)!
	assert plan.required
	assert plan.source_dylib == lexical_source
	materialize_and_rewrite_tcc_macos_libgc_flags_at(plan, linker_flags, pre_args, data_base) or {
		assert err.msg().contains('directory resolves outside the canonical VROOT'), err.msg()
		assert os.lstat(lexical_lib_dir)!.get_filetype() == .symbolic_link
		assert os.read_file(external_source)! == 'external-parent-content'
		assert !os.exists(os.join_path(data_base, tcc_macos_libgc_store_name))
		return
	}
	assert false, 'expected an external source parent symlink to fail materialization'
}

fn test_tcc_macos_libgc_copy_skips_hostile_temp_name_collisions_and_cleans_its_object() ! {
	$if windows {
		return
	}
	fixture :=
		create_tcc_macos_libgc_test_fixture('temp_collisions', 'temporary-collision-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store := prepare_tcc_macos_libgc_test_content_store(fixture)!
	file_collision := tcc_macos_libgc_temp_directory_path(store.content_dir, 0)
	os.write_file(file_collision, 'preserve-file-collision')!
	symlink_collision := tcc_macos_libgc_temp_directory_path(store.content_dir, 1)
	symlink_target := os.join_path(fixture.root, 'preserve symlink target')
	os.write_file(symlink_target, 'preserve-symlink-target')!
	os.symlink(symlink_target, symlink_collision)!
	temporary := copy_tcc_macos_libgc_to_exclusive_temp(store.resolved_source, store.content_dir,
		store.expected)!
	assert temporary.directory != file_collision
	assert temporary.directory != symlink_collision
	cleanup_tcc_macos_libgc_temporary(temporary)!
	assert !os.exists(temporary.path)
	assert !os.exists(temporary.directory)
	assert os.read_file(file_collision)! == 'preserve-file-collision'
	assert os.lstat(symlink_collision)!.get_filetype() == .symbolic_link
	actual_symlink_target := os.readlink(symlink_collision)!
	assert actual_symlink_target == symlink_target
}

fn test_tcc_macos_libgc_copy_error_removes_its_temporary_directory() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('copy_error_cleanup',
		'copy-error-cleanup-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store := prepare_tcc_macos_libgc_test_content_store(fixture)!
	short_expected := TccMacosLibgcFileHash{
		sum:  store.expected.sum
		size: store.expected.size - 1
	}
	copy_tcc_macos_libgc_to_exclusive_temp(store.resolved_source, store.content_dir, short_expected) or {
		assert err.msg().contains('grew beyond the accepted copy size'), err.msg()
		assert os.ls(store.content_dir)! == []
		return
	}
	assert false, 'expected bounded streaming copy failure to clean its temporary directory'
}

fn test_tcc_macos_libgc_post_close_hash_error_removes_its_temporary_directory() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('post_close_cleanup',
		'post-close-cleanup-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store := prepare_tcc_macos_libgc_test_content_store(fixture)!
	wrong_expected := TccMacosLibgcFileHash{
		sum:  '0'.repeat(64)
		size: store.expected.size
	}
	copy_tcc_macos_libgc_to_exclusive_temp(store.resolved_source, store.content_dir, wrong_expected) or {
		assert err.msg().contains('post-close validation'), err.msg()
		assert os.ls(store.content_dir)! == []
		return
	}
	assert false, 'expected post-close hash failure to clean its temporary directory'
}

fn test_tcc_macos_libgc_cleanup_propagates_rmdir_failure_after_removing_exact_file() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('cleanup_error', 'cleanup-error-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store := prepare_tcc_macos_libgc_test_content_store(fixture)!
	temporary := copy_tcc_macos_libgc_to_exclusive_temp(store.resolved_source, store.content_dir,
		store.expected)!
	unexpected := os.join_path(temporary.directory, 'unexpected-object')
	os.write_file(unexpected, 'preserve-unexpected-object')!
	cleanup_tcc_macos_libgc_temporary(temporary) or {
		assert err.msg().contains('cannot remove macOS bundled libgc temporary directory'), err.msg()
		assert !os.exists(temporary.path)
		assert os.exists(temporary.directory)
		assert os.read_file(unexpected)! == 'preserve-unexpected-object'
		return
	}
	assert false, 'expected exact cleanup to propagate a non-empty directory failure'
}

fn test_tcc_macos_libgc_publication_propagates_cleanup_failure_without_removing_unknown_file() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('publication_cleanup_error',
		'publication-cleanup-error-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store := prepare_tcc_macos_libgc_test_content_store(fixture)!
	temporary := copy_tcc_macos_libgc_to_exclusive_temp(store.resolved_source, store.content_dir,
		store.expected)!
	unknown := os.join_path(temporary.directory, 'unknown-sentinel')
	os.write_file(unknown, 'preserve-unknown-sentinel')!
	publish_tcc_macos_libgc_temporary(temporary, store.final_dylib, store.expected) or {
		assert err.msg().contains('final object is valid, but temporary cleanup failed'), err.msg()
		validate_tcc_macos_libgc_store_object(store.final_dylib, store.expected)!
		assert !os.exists(temporary.path)
		assert os.exists(temporary.directory)
		assert os.read_file(unknown)! == 'preserve-unknown-sentinel'
		return
	}
	assert false, 'expected publication to propagate exact cleanup failure'
}

fn publish_tcc_macos_libgc_concurrently(temporary TccMacosLibgcTemporaryObject, final_dylib string, expected TccMacosLibgcFileHash, start chan bool) !TccMacosLibgcPublicationResult {
	_ := <-start
	return publish_tcc_macos_libgc_temporary(temporary, final_dylib, expected)
}

fn test_tcc_macos_libgc_store_publication_has_one_causal_winner_and_no_temporary() ! {
	$if windows {
		return
	}
	fixture := create_tcc_macos_libgc_test_fixture('concurrent', 'concurrent-content')!
	defer {
		os.rmdir_all(fixture.root) or {}
	}
	store := prepare_tcc_macos_libgc_test_content_store(fixture)!
	worker_count := 8
	mut temporaries := []TccMacosLibgcTemporaryObject{cap: worker_count}
	for _ in 0 .. worker_count {
		temporary := copy_tcc_macos_libgc_to_exclusive_temp(store.resolved_source,
			store.content_dir, store.expected)!
		assert os.exists(temporary.directory)
		assert os.exists(temporary.path)
		temporaries << temporary
	}
	assert !os.exists(store.final_dylib)
	start := chan bool{cap: worker_count}
	mut workers := []thread !TccMacosLibgcPublicationResult{cap: worker_count}
	for temporary in temporaries {
		workers << spawn publish_tcc_macos_libgc_concurrently(temporary, store.final_dylib,
			store.expected, start)
	}
	for _ in 0 .. worker_count {
		start <- true
	}
	mut results := []TccMacosLibgcPublicationResult{cap: worker_count}
	for worker in workers {
		results << worker.wait()!
	}
	mut winners := 0
	for result in results {
		assert result.final_dylib == store.final_dylib
		if result.won {
			winners++
		}
	}
	assert winners == 1
	assert results.len - winners == worker_count - 1
	validate_tcc_macos_libgc_store_object(store.final_dylib, store.expected)!
	mut entries := os.ls(store.content_dir)!
	entries.sort()
	assert entries == [tcc_macos_libgc_name]
	for temporary in temporaries {
		assert !os.exists(temporary.path)
		assert !os.exists(temporary.directory)
	}
}
