module driver

import os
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
