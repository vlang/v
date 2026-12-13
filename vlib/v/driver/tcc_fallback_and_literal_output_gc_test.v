module driver

import os
import time
import v.cmdexec
import v.gen.c as cgen
import v.parser
import v.pref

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
