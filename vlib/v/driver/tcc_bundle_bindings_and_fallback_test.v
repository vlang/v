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
	resources := v3_tcc_resource_flags_for_compiler(vroot, copy, bundled_tcc, true)
	assert resources.base_arg == '-B${os.join_path(root, 'lib')}'
	assert resources.include_arg == '-I${os.join_path(root, 'lib', 'include')}'
	assert resources.library_arg == '-L${os.join_path(root, 'lib')}'
	// Whether the bundle in the V checkout is usable does not matter for a copy.
	assert v3_tcc_resource_flags_for_compiler(vroot, copy, bundled_tcc, false) == resources
}

fn test_tcc_without_bundle_runtime_gets_no_resource_flags() {
	vroot := os.dir(@VEXE)
	bundled_tcc := os.join_path(vroot, 'thirdparty', 'tcc', 'tcc.exe')
	installed := write_fake_tcc_bundle('installed', false)
	assert v3_tcc_resource_flags_for_compiler(vroot, installed, bundled_tcc, true) == V3TccResourceFlags{}
	// A bare name is a TinyCC from PATH, with its own configured runtime directory.
	assert v3_tcc_resource_flags_for_compiler(vroot, 'tcc', bundled_tcc, false) == V3TccResourceFlags{}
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
	failed := v3_c_compiler_output_result(ok, out)
	assert failed.exit_code != 0
	assert failed.output.starts_with("tcc: error: file 'libtcc1.a' not found\n")
	assert failed.output.contains('empty output file')
	os.write_file(out, 'binary') or { panic(err) }
	assert v3_c_compiler_output_result(ok, out) == ok
	// A failed run keeps its own result.
	os.write_file(out, '') or { panic(err) }
	bad := os.Result{
		exit_code: 2
		output:    'error'
	}
	assert v3_c_compiler_output_result(bad, out) == bad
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

fn windows_tinyc_gc_flags(bundled bool, thread_local bool) []string {
	mut prefs := pref.new_preferences()
	prefs.target = pref.target_from('windows', 'amd64') or { panic(err) }
	prefs.ccompiler = 'tinyc'
	prefs.user_defines = ['gcboehm']
	if bundled {
		prefs.user_defines << 'use_bundled_libgc'
	}
	if !thread_local {
		prefs.user_defines << 'no_gc_thread_local_alloc'
	}
	for define in prefs.user_defines {
		prefs.compile_values[define] = 'true'
	}
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin_d_gcboehm.c.v'))
	assert p.diagnostics.len == 0, p.diagnostics.str()
	return cgen.cache_directive_flags(a, @VEXEROOT, prefs.target, prefs.compile_values)
}

fn test_windows_tinyc_collector_source_flags_preserve_the_prebuilt_default() {
	flags := windows_tinyc_gc_flags(false, true)
	assert flags.any(it.replace('\\', '/').ends_with('/thirdparty/tcc/lib/libgc.a')), flags.str()
	assert !flags.any(it.contains('gc_tinyc_windows.o')), flags.str()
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
	os.write_file(consumer, 'extern int (*v3_native_bridge_native_answer)(void);\nint main(void) { return v3_native_bridge_native_answer() != 42; }\n')!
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
			|| v3_tcc_dylib_needs_native_sources(&state, header, [source], @VEXEROOT)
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
		prepared := prepare_v3_module_cache(generated, &cache_used, &used, &tc, '-std=gnu11',
			'', '', '', []string{}, false, '', 'fixture', unsafe { nil }, mut state)!
		owner := os.join_path(root, '${phase}_owner.c')
		os.write_file(owner, prepared.program_prefix_source)!
		output := os.join_path(root, phase)
		built := os.exec([cc, owner, consumer, '-o', output])
		assert built.exit_code == 0, '${phase} (${input}): ${built.output}'
		assert !prepared.program_prefix_source.contains('v3_native_bridge_unavailable_unused')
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
	assert v3_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
	assert !v3_tcc_dylib_needs_native_sources(&state, header, [local_source], checkout)
	assert !v3_tcc_dylib_needs_native_sources(&state, header, [library_source], checkout)
	assert !v3_tcc_dylib_needs_native_sources(&state, header, [os.join_path(checkout, 'vlib',
		'os', 'binding.c.v')], checkout)
	state.native_bridge = false
	assert !v3_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
	state.native_bridge = true
	for text in ['module binding\nfn C.answer() i32\n',
		'module binding\n#include "missing.h"\npub fn answer() i32\n'] {
		os.write_file(header, text)!
		assert !v3_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
	}
	for extension in ['m', 'mm'] {
		os.write_file(header, 'module binding\n#include "missing.${extension}"\n')!
		assert v3_tcc_dylib_needs_native_sources(&state, header, [external], checkout)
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
	object := os.join_path(root, 'implementation.o')
	executable := os.join_path(root, 'consumer' + $if windows { '.exe' } $else { '' })
	os.write_file(implementation, '#include "sokol_gfx.h"\n')!
	os.write_file(consumer, '#if defined(SOKOL_IMPL) || defined(SOKOL_DUMMY_BACKEND)\n#error native implementation flags escaped to the consumer\n#endif\n#include "sokol_gfx.h"\n#include "trace_helpers.h"\nint main(void) {\n    sg_desc desc = {0};\n    sg_setup(&desc);\n    if (!v_multiwindow_trace_install()) return 11;\n    sg_commit();\n    if (!strstr(v_multiwindow_trace_snapshot(), "commit")) return 12;\n    v_multiwindow_trace_uninstall();\n    sg_shutdown();\n    return 0;\n}\n')!
	includes := ['-I', os.join_path(@VEXEROOT, 'thirdparty', 'sokol'), '-I',
		os.join_path(@VEXEROOT, 'vlib', 'gg', 'testdata', 'multiwindow_sokol_trace')]
	for defines in [['-DSOKOL_IMPL', '-DSOKOL_DUMMY_BACKEND', '-DSOKOL_TRACE_HOOKS'],
		['-D', 'SOKOL_IMPL', '-D', 'SOKOL_DUMMY_BACKEND', '-D', 'SOKOL_TRACE_HOOKS']] {
		mut flags := includes.clone()
		flags << defines
		mut native_args := ['-std=c11', '-Werror']
		native_args << flags
		native_args << ['-c', implementation, '-o', object]
		native := cmdexec.run(cc, native_args)
		assert native.exit_code == 0, native.output
		mut consumer_args := ['-std=c11', '-Werror']
		consumer_args << tcc_cached_main_flags(flags)
		consumer_args << [consumer, object, '-o', executable]
		compiled := cmdexec.run(cc, consumer_args)
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run(executable, [])
		assert run.exit_code == 0, 'trace helper exited ${run.exit_code}: ${run.output}'
	}
}

fn test_native_bridge_preserves_headers_without_opening_or_expanding_them() {
	source := '#include "does-not-exist.h"\n#include <project/header.h>\n#import "also-not-present.h"\n#include "/native/implementation.m"\nint value;\n'
	// The driver lists the native sources by their real paths, which name a drive on Windows.
	result := v3_tcc_dylib_declarations(source, [os.real_path('/native/implementation.m')])
	assert result == '#define V3CACHE_NATIVE_INTERFACE 1\n#include "does-not-exist.h"\n#include <project/header.h>\n#import "also-not-present.h"\nint value;\n'
}

fn test_native_bridge_owner_retains_native_types_without_reading_headers() {
	bindings := v3_tcc_dylib_function_bindings({
		'bridge_value': true
	})
	assert bindings.owner == '__typeof__(&bridge_value) v3_native_bridge_bridge_value = &bridge_value;\n'
	assert v3_tcc_dylib_native_flags(['-D__TINYC__', '-D', '__TINYC__=1', '-DKEEP=1']) == ['-DKEEP=1']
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
	closure := v3_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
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
	closure := v3_tcc_dylib_native_closure(a, prefs, [], compiler, &native_inputs)
	assert closure.unassignable == ''
	assert 'bridge_value' in closure.functions
	assert 'bridge_header' in closure.functions
	assert 'private_count' !in closure.functions
	assert 'external_callback' !in closure.functions
	assert closure.inputs['assets'] == [resource]
	assert closure.native_sources == [os.real_path(native)]
	assert os.real_path(native) in closure.inputs['__v3_c_flags__']
	assert os.real_path(header) in closure.inputs['__v3_c_flags__']
	os.rm(header)!
	missing := v3_tcc_dylib_native_closure(a, prefs, [], compiler, &native_inputs)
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
	flags := v3_tcc_dylib_sdk_flags(root, [path])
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
	flags := v3_tcc_dylib_program_link_flags(['-framework', 'Example', '-framework', 'Cocoa', '-lobjc'], [os.join_path(directory, 'Headers', 'Example.h')], root)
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
	deps := v3_tcc_dylib_program_dependencies(cc, [], source, '-std=gnu11')!
	cf := deps.filter(it.contains('/CoreFoundation.framework/'))
	assert cf.len > 0
	sdk := cf[0].all_before('/System/Library/Frameworks/')
	flags := v3_tcc_dylib_program_link_flags(['-framework', 'CoreFoundation', '-framework', 'Cocoa'], deps, sdk)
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
	closure := v3_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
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
	closure := v3_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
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
	prepared := prepare_v3_module_cache(generated, &cache_used, &used, &tc, '-std=gnu11',
		'', '', '', []string{}, false, '', 'fixture', unsafe { nil }, mut state)!
	owner := os.join_path(root, 'owner.c')
	consumer := os.join_path(root, 'consumer.c')
	os.write_file(owner, prepared.program_prefix_source)!
	os.write_file(consumer, 'extern int (*v3_native_bridge_native_answer)(int);\nint main(void) { return v3_native_bridge_native_answer(41) != 42; }\n')!
	output := os.join_path(root, 'answer')
	built := os.exec([cc, owner, consumer, '-o', output])
	assert built.exit_code == 0, built.output
	ran := os.exec([output])
	assert ran.exit_code == 0, ran.output
	assert prepared.program_prefix_source.count('v3_native_bridge_native_answer') == 1
	assert !prepared.program_prefix_source.contains('v3_native_bridge_answer_alias')
	assert !prepared.program_prefix_source.contains('v3_native_bridge_second_alias')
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
	assert v3_tcc_preflight_link_flags(flags) == ['-L', pending, existing, missing, '-lm']
	assert v3_implicit_tcc_flags_incompatibility([pending], 'macos', @VEXEROOT) != none
}

fn test_implicit_tcc_accepts_only_missing_shipped_c_objects() ! {
	root := os.join_path(os.vtmp_dir(), 'v_tcc_shipped_source_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'builtin'))!
	defer { os.rmdir_all(root) or {} }
	object := os.join_path(root, 'vlib', 'builtin', 'helper.o')
	os.write_file(object.replace('.o', '.c'), 'int helper(void) { return 42; }\n')!
	assert v3_implicit_tcc_flags_incompatibility([object], 'macos', root) == none
	assert v3_implicit_tcc_flags_incompatibility([object], 'macos', @VEXEROOT) != none
	// An existing object can have a foreign format even beside a shipped source.
	os.write_file(object, '')!
	assert v3_implicit_tcc_flags_incompatibility([object], 'macos', root) != none
}

fn test_dependency_probe_does_not_reject_program_supplied_symbols() {
	assert v3_tcc_dependency_probe_is_incompatible("tcc: error: library 'pq' not found")
	assert v3_tcc_dependency_probe_is_incompatible('tcc: error: unrecognized file type')
	assert !v3_tcc_dependency_probe_is_incompatible("tcc: error: undefined symbol 'program_callback'")
	assert !v3_tcc_dependency_probe_is_incompatible("tcc: error: unresolved reference to 'program_callback'")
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
	warning := v3_implicit_tcc_fallback_warning('gcc', "\n  tcc: error: unresolved reference to 'GetThreadId'\ntcc: error: second\n")
	assert warning == "warning: implicit tcc could not be used for this build (tcc: error: unresolved reference to 'GetThreadId'), regenerating it with gcc"
	assert v3_implicit_tcc_fallback_warning('cc', ' \n\t\n') == 'warning: implicit tcc was not attempted for this build, regenerating it with cc'
	// tcc names the including file first when the error is in a header.
	assert v3_implicit_tcc_fallback_warning('gcc', 'In file included from src.c:3:\n/usr/include/x.h:7: error: bad\n') == 'warning: implicit tcc could not be used for this build (/usr/include/x.h:7: error: bad), regenerating it with gcc'
	assert v3_implicit_tcc_fallback_warning('gcc', 'tcc exited with code 1') == 'warning: implicit tcc could not be used for this build (tcc exited with code 1), regenerating it with gcc'
}

// The selection and the gates that run the selected TCC share one answer for
// `-cg`: Windows keeps its bundled TCC, every other host wants the platform
// compiler's debug information.
fn test_tcc_builds_c_debug_only_on_windows() {
	assert v3_tcc_builds_c_debug(false, 'linux', 'linux')
	assert v3_tcc_builds_c_debug(false, 'windows', 'windows')
	assert v3_tcc_builds_c_debug(true, 'windows', 'windows')
	assert !v3_tcc_builds_c_debug(true, 'linux', 'linux')
	assert !v3_tcc_builds_c_debug(true, 'macos', 'macos')
	assert !v3_tcc_builds_c_debug(true, 'windows', 'linux')
	assert !v3_tcc_builds_c_debug(true, 'linux', 'windows')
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
	fallback := v3_platform_c_compiler_command(os.user_os())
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
	old_vflags := os.getenv_opt('VFLAGS')
	old_vosargs := os.getenv_opt('VOSARGS')
	old_forced_failure := os.getenv_opt('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE')
	os.unsetenv('VFLAGS')
	os.unsetenv('VOSARGS')
	os.setenv('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE', 'tcc: error: injected for test coverage',
		true)
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		}
		if value := old_vosargs {
			os.setenv('VOSARGS', value, true)
		}
		if value := old_forced_failure {
			os.setenv('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE', value, true)
		} else {
			os.unsetenv('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE')
		}
	}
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
	build := cmdexec.run(vexe, ['-v', ...implicit_flags, ...target_args])
	assert build.exit_code == 0, build.output
	assert build.output.contains('warning: implicit tcc could not be used for this build (tcc: error: injected for test coverage)'), build.output
	assert build.output.count('=== V compiler benchmark ===') == 1, build.output
	assert build.output.count('parse .v ') == 1, build.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
	// -silent builds keep their output clean even for an injected failure.
	quiet := cmdexec.run(vexe, ['-silent', ...implicit_flags, ...target_args])
	assert quiet.exit_code == 0, quiet.output
	assert !quiet.output.contains('implicit tcc could not be used'), quiet.output
	// An explicit request bypasses preflight; disabling retries reports TCC's failure.
	// Use a real missing library because object-based builds bypass the injected seam.
	os.unsetenv('V3_TEST_FORCE_IMPLICIT_TCC_FAILURE')
	os.write_file(source, "#flag -lV3ExplicitTccMissingLibrary\nfn main() { println('ok') }\n")!
	explicit_tcc := if os.is_file(bundled_tcc) {
		bundled_tcc
	} else {
		os.find_abs_path_of_executable('tcc')!
	}
	explicit := cmdexec.run(vexe, ['-no-retry-compilation', '-gc', 'none', '-cc', explicit_tcc,
		...build_flags, ...target_args])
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
	assert v3_tcc_macos_framework_flags(flags, 'macos', sdk) == ['-o', 'out', 'src.c', foundation,
		custom, '-framework', 'V3NoSuchFramework', '-weak_framework', 'Foundation', '-lobjc']
	assert v3_tcc_macos_framework_flags(flags, 'linux', sdk) == flags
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
	assert v3_is_tcc_compilation_failure('/tools/tcc.exe', 'file.c:2: error: expression expected before @')
	assert v3_is_tcc_compilation_failure('/tools/tinyc.exe', 'file.c:2: error: unsupported syntax')
	assert !v3_is_tcc_compilation_failure('/tools/clang', 'file.c:2: error: unsupported syntax')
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
		apply_v3_gc_mode(mode, false, mut defines, mut values)!
		prefs.user_defines = defines
		prefs.compile_values = values
		assert input_uses_minimal_literal_output_builtin(source, prefs, false, false) == (mode != 'vgc'), mode
	}
	// Cross/self builds can request a collector while effectively disabling it.
	mut defines := []string{}
	mut values := map[string]string{}
	apply_v3_gc_mode('boehm_full_opt', true, mut defines, mut values)!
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
		c_path := os.join_path(root, 'hello_${arch}.c')
		mut c_args := flags.clone()
		c_args << ['-os', 'linux', '-arch', arch, '-d', 'glibc', '-o', c_path, source]
		generated := cmdexec.run_with_timeout(vexe, c_args, 120_000)
		assert generated.exit_code == 0, generated.output
		output := os.read_file(c_path)!
		assert output.contains('Array_string__join('), c_path
		assert output.contains('array_get(a, '), c_path
		assert output.count('array__get(array ') >= 2, c_path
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
		for index, snippet in [r"print('\n')", r"print('\r\n')"] {
			name := 'literal_${mode}_${index}'
			source := os.join_path(root, '${name}.v')
			os.write_file(source, 'fn main() { ${snippet} }\n')!
			mut args := compiler_args.clone()
			if index == 0 {
				args << ['-keepc', '-o', os.join_path(root, name)]
			}
			args << ['run', source]
			result := cmdexec.run_with_timeout(vexe, args, 120_000)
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
		generated := cmdexec.run_with_timeout(vexe, runtime_args, 120_000)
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
