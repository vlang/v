import os
import strings
import time
import v.compiler_tests.module_cache_fixture { begin_module_cache_tests, changed_module_cache_objects, compile_module_cache_project, compile_module_cache_project_with_flags, create_module_cache_shipped_project, end_module_cache_tests, module_cache_artifact, module_cache_compiler, module_cache_object_hashes, module_cache_v_string_text, run_module_cache_binary, write_module_cache_file }

fn testsuite_begin() {
	begin_module_cache_tests()
}

fn testsuite_end() {
	end_module_cache_tests()
}

fn module_cache_configuration_dirs(cache_dir string) []string {
	mut dirs := []string{}
	for entry in os.ls(cache_dir) or { return dirs } {
		if !entry.starts_with('v3_module_cache_') {
			continue
		}
		root := os.join_path(cache_dir, entry)
		for config in os.ls(root) or { continue } {
			if config.len == 0 || config.len > 16 || config.trim('0123456789abcdef') != '' {
				continue
			}
			path := os.join_path(root, config)
			if os.is_dir(path) {
				dirs << path
			}
		}
	}
	dirs.sort()
	return dirs
}

fn test_cold_module_cache_prints_reuse_hint_only_once() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_cold_hint_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'cached/cached.v', 'module cached

pub fn value() int {
	return 42
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import cached

fn main() {
	println(cached.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	hint := 'will not be recompiled on the next run unless they change'
	cold_stdout := os.join_path(root, 'cold.stdout')
	cold_stderr := os.join_path(root, 'cold.stderr')
	cold_output := os.join_path(root, 'cold')
	cold :=
		cache_capture_files([v3_bin, '-cc', 'cc', '-show-timings', '-enable-globals', '-o',
			cold_output, main_file], cold_stdout, cold_stderr, {
			'V3CACHE': cache_dir
		})
	assert cold.exit_code == 0, cold.output
	cold_stdout_text := os.read_file(cold_stdout) or { panic(err) }
	cold_stderr_text := os.read_file(cold_stderr) or { panic(err) }
	assert cold_stdout_text.contains('Hint: cached '), cold_stdout_text
	assert cold_stdout_text.contains(hint), cold_stdout_text
	assert !cold_stderr_text.contains(hint), cold_stderr_text

	warm_stdout := os.join_path(root, 'warm.stdout')
	warm_output := os.join_path(root, 'warm')
	warm :=
		cache_capture_files([v3_bin, '-cc', 'cc', '-show-timings', '-enable-globals', '-o',
			warm_output, main_file], warm_stdout, '', {
			'V3CACHE': cache_dir
		})
	assert warm.exit_code == 0, warm.output
	warm_stdout_text := os.read_file(warm_stdout) or { panic(err) }
	assert !warm_stdout_text.contains(hint), warm_stdout_text
}

fn test_native_source_fallback_keeps_foreign_declaration() {
	// The `.m` source makes the program Objective-C, which the Windows C compilers
	// (MinGW GCC, MSVC) do not compile.
	$if windows {
		return
	}
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_native_fallback_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'native/native.v', 'module native

#include "@DIR/native.m"

fn C.native_value(&int) int

pub fn value() int {
	n := 90
	return C.native_value(&n)
}
')
	write_module_cache_file(root, 'native/native.m', 'int native_value(const int* value) {
	return *value;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import native

fn main() {
	println(native.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '90'
	assert module_cache_artifact(cache_dir, 'native_', '.o').len == 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '90'
}

fn test_cached_unused_function_handles_plain_multi_discard_assignment() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_multi_discard_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'cached/cached.v', 'module cached

fn unused(key string, value string) {
	_, _ = key, value
}

pub fn value() int {
	return 42
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import cached

fn main() {
	println(cached.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	assert module_cache_artifact(cache_dir, 'cached_', '.o').len > 0

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_module_cache_string_symbol_rewrite_preserves_literal_bytes() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_string_literal_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', "module main

fn main() {
	println('_str_0')
}
")
	cache_dir := os.join_path(root, 'cache')
	output := os.join_path(root, 'out')
	compile_module_cache_project(v3_bin, cache_dir, main_file, output)
	assert run_module_cache_binary(output) == '_str_0'
}

fn test_opaque_headers_bypass_object_cache_when_c_flags_change() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_c_flags_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#insert "@DIR/flag_value.h"

fn C.cached_flag_value() int

pub fn value() int {
	return C.cached_flag_value()
}
')
	write_module_cache_file(root, 'wrapper/flag_value.h', 'static inline int cached_flag_value(void) {
#ifdef V3_CACHE_FLAG_PROBE
	return 2;
#else
	return 1;
#endif
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1'
	first_wrapper_stamps :=
		os.walk_ext(cache_dir, '.o.stamp').filter(os.file_name(it).starts_with('wrapper_'))
	// Unknown header ownership bypasses object reuse; changing flags must
	// still change the executable produced by the native compiler.
	assert first_wrapper_stamps.len == 0

	write_module_cache_file(root, 'main.v', 'module main

#flag -DV3_CACHE_FLAG_PROBE

import wrapper

fn main() {
	println(wrapper.value())
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '2'
	second_wrapper_stamps :=
		os.walk_ext(cache_dir, '.o.stamp').filter(os.file_name(it).starts_with('wrapper_'))
	assert second_wrapper_stamps.len == 0
}

fn test_pkgconfig_output_changes_with_opaque_native_headers() {
	$if windows {
		return
	}
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_pkgconfig_cache_${os.getpid()}')
	old_path := os.getenv('PATH')
	old_flags := os.getenv_opt('V3_TEST_PKGCONFIG_FLAGS')
	defer {
		os.setenv('PATH', old_path, true)
		if value := old_flags {
			os.setenv('V3_TEST_PKGCONFIG_FLAGS', value, true)
		} else {
			os.unsetenv('V3_TEST_PKGCONFIG_FLAGS')
		}
		os.rmdir_all(os.dir(root)) or {}
	}
	pkgconfig := os.join_path(root, 'pkg-config')
	write_module_cache_file(root, 'pkg-config', '#!/bin/sh
printf "%s\\n" "\$V3_TEST_PKGCONFIG_FLAGS"
')
	os.chmod(pkgconfig, 0o700) or { panic(err) }
	os.setenv('PATH', '${root}${os.path_delimiter}${old_path}', true)
	write_module_cache_file(root, 'value.h', '#ifndef V3_PKG_VALUE
#error V3_PKG_VALUE is required
#endif
static inline int v3_pkg_value(void) { return V3_PKG_VALUE; }
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#pkgconfig v3-cache-test
#insert "@DIR/value.h"

fn C.v3_pkg_value() int

fn main() {
	println(C.v3_pkg_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	os.setenv('V3_TEST_PKGCONFIG_FLAGS', '-DV3_PKG_VALUE=41', true)
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'
	warm_output := os.join_path(root, 'warm')
	warm :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', warm_output, main_file])
	assert warm.exit_code == 0, warm.output
	// Header contents remain C compiler inputs on every build.
	assert !warm.output.contains('cgen (cached)'), warm.output
	assert run_module_cache_binary(warm_output) == '41'

	os.setenv('V3_TEST_PKGCONFIG_FLAGS', '-DV3_PKG_VALUE=42', true)
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '42'
}

fn test_module_cache_salt_tracks_default_cc_wrapper_version() {
	$if windows {
		return
	}
	v3_bin := module_cache_compiler()
	real_cc := os.find_abs_path_of_executable('cc') or { panic('default cc not found') }
	root := os.join_path(os.temp_dir(), 'v3_default_cc_wrapper_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	old_path := os.getenv('PATH')
	defer {
		os.setenv('PATH', old_path, true)
		os.rmdir_all(root) or {}
	}
	version_state := os.join_path(root, 'cc-version')
	write_module_cache_file(root, 'cc-version', 'wrapper toolchain one\n')
	cc_wrapper := os.join_path(root, 'cc')
	write_module_cache_file(root, 'cc', '#!/bin/sh
if [ "\$1" = "--version" ]; then
	cat ${os.quoted_path(version_state)}
	exit 0
fi
exec ${os.quoted_path(real_cc)} "\$@"
')
	os.chmod(cc_wrapper, 0o700) or { panic(err) }
	os.setenv('PATH', '${root}${os.path_delimiter}${old_path}', true)
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn main() {
	println(42)
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project_with_flags(v3_bin, cache_dir, main_file, first_output, [
		'-cc',
		'cc',
	])
	assert run_module_cache_binary(first_output) == '42'
	first_configs := module_cache_configuration_dirs(cache_dir)
	assert first_configs.len == 1, first_configs.str()

	write_module_cache_file(root, 'cc-version', 'wrapper toolchain two\n')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project_with_flags(v3_bin, cache_dir, main_file, second_output, [
		'-cc',
		'cc',
	])
	assert run_module_cache_binary(second_output) == '42'
	second_configs := module_cache_configuration_dirs(cache_dir)
	assert second_configs.len == first_configs.len + 1, second_configs.str()
	assert second_configs.any(it !in first_configs), second_configs.str()
}

fn test_module_cache_restart_preserves_compiler_stderr() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_restart_stdio_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

pub fn value() int {
	return 41
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)

	write_module_cache_file(root, 'main.v', 'module main

import wrapper

#flag -DV3_CACHE_RESTART_STDIO_PROBE

fn C.v3_missing_restart_stdio_symbol() int

fn main() {
	println(wrapper.value() + C.v3_missing_restart_stdio_symbol())
}
')
	second_output := os.join_path(root, 'second')
	stdout_file := os.join_path(root, 'stdout.txt')
	stderr_file := os.join_path(root, 'stderr.txt')
	// Exercise the current driver's stderr without the launcher's compatibility retry.
	result :=
		cache_capture_files([v3_bin, '-cc', 'cc', '-show-timings', '-enable-globals', '-o',
			second_output, main_file], stdout_file, stderr_file, {
			'V3CACHE': cache_dir
		})
	assert result.exit_code != 0
	stdout := os.read_file(stdout_file) or { panic(err) }
	stderr := os.read_file(stderr_file) or { panic(err) }
	// The C binding has a prototype, so the build fails when it links.
	assert stderr.contains('C compilation failed:'), 'stdout:\n${stdout}\nstderr:\n${stderr}'
	assert stderr.contains('v3_missing_restart_stdio_symbol'), stderr
	assert !stdout.contains('C compilation failed:'), 'stdout:\n${stdout}\nstderr:\n${stderr}'
}

fn test_module_cache_restart_propagates_run_exit_code() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_restart_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

pub fn value() int {
	return 41
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)

	// Adding a C flag changes the cached compile signature and restarts V3 after parsing.
	write_module_cache_file(root, 'main.v', "module main

#flag -DV3_CACHE_RESTART_PROBE

import os
import wrapper

fn main() {
	mut marker := os.open_append(os.args[1]) or { panic(err) }
	marker.writeln('run') or { panic(err) }
	marker.close()
	println(wrapper.value())
	exit(23)
}
")
	side_effect_file := os.join_path(root, 'side_effects')
	mut environment := os.environ()
	environment['V3CACHE'] = cache_dir
	mut process := os.new_process(v3_bin)
	process.set_args(['-silent', '-no-memory-limit', 'run', main_file, side_effect_file])
	process.set_environment(environment)
	process.set_redirect_stdio()
	process.run()
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	exit_code := process.code
	process.close()
	assert exit_code == 23, output
	assert output == '41\n', output
	assert os.read_lines(side_effect_file)! == ['run']
}

fn test_forced_include_flags_bypass_object_cache() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_forced_include_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#flag -L@DIR -include @DIR/probe.h

fn C.cached_forced_include_value() int

pub fn value() int {
	return C.cached_forced_include_value()
}
')
	write_module_cache_file(root, 'wrapper/probe.h', 'static inline int cached_forced_include_value(void) {
	return 55;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '55'
	first_hashes := module_cache_object_hashes(cache_dir)
	assert first_hashes.len == 0, first_hashes.str()

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '55'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0

	write_module_cache_file(root, 'wrapper/probe.h', 'static inline int cached_forced_include_value(void) {
	return 66;
}
')
	third_output := os.join_path(root, 'third')
	compile_module_cache_project(v3_bin, cache_dir, main_file, third_output)
	assert run_module_cache_binary(third_output) == '66'
	changed := changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir))
	assert changed.len == 0, changed.str()
}

fn test_opaque_header_preserves_c_preprocessor_state() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_preprocessor_state_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#define V3_CACHE_USE_FEATURE 1
#if defined(V3_CACHE_USE_FEATURE)
#endif
#if defined(V3_CACHE_USE_FEATURE)
#pragma GCC diagnostic push
#insert "@DIR/api.h"
#pragma GCC diagnostic pop
#endif

fn C.cached_preprocessor_value() int

pub fn value() int {
	return C.cached_preprocessor_value()
}
')
	write_module_cache_file(root, 'wrapper/api.h', '#ifndef V3_CACHE_USE_FEATURE
#error "V3_CACHE_USE_FEATURE must be defined before api.h"
#endif

static inline int cached_preprocessor_value(void) {
	return 73;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '73'
	// Preprocessor state is preserved in the C unit; no V cache interface is
	// published for an opaque implementation header.
	assert module_cache_artifact(cache_dir, 'wrapper_', '.vh') == ''

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '73'
}

fn test_cached_native_inactive_definition_uses_include_site_macros() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_native_inactive_definition_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	library_dir := os.join_path(root, 'wrapper')
	write_module_cache_file(root, 'wrapper/library.c', 'int cached_conditional_api(void) {
	return 42;
}
')
	library_object := os.join_path(library_dir, 'library.o')
	library := os.join_path(library_dir, 'libconditionalapi.a')
	cc_result := os.exec(['cc', '-c', '-o', '${library_object}',
		os.join_path(library_dir, 'library.c')])
	assert cc_result.exit_code == 0, cc_result.output
	ar_result := os.exec(['ar', 'rcs', '${library}', '${library_object}'])
	assert ar_result.exit_code == 0, ar_result.output
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#flag -DUSE_BUNDLED=0
#flag -L@DIR
#flag -lconditionalapi
#include "@DIR/a_root.c"

fn C.cached_conditional_api() int

pub fn value() int {
	return C.cached_conditional_api()
}
')
	write_module_cache_file(root, 'wrapper/a_root.c', '#include "z_api.h"
#undef USE_BUNDLED
#define USE_BUNDLED 1
')
	write_module_cache_file(root, 'wrapper/z_api.h', '#if USE_BUNDLED
static int cached_conditional_api(void) {
	return 100;
}
#else
int cached_conditional_api(void);
#endif
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_opaque_headers_honor_strict_c_warnings() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_strict_c_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	library_dir := os.join_path(root, 'wrapper')
	write_module_cache_file(root, 'wrapper/strict_helper.c', 'int cached_strict_implicit_helper(void) {
	return 91;
}
')
	library_object := os.join_path(library_dir, 'strict_helper.o')
	library := os.join_path(library_dir, 'libstrictcache.a')
	cc_result := os.exec(['cc', '-c', '-o', '${library_object}',
		os.join_path(library_dir, 'strict_helper.c')])
	assert cc_result.exit_code == 0, cc_result.output
	ar_result := os.exec(['ar', 'rcs', '${library}', '${library_object}'])
	assert ar_result.exit_code == 0, ar_result.output
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#flag -L@DIR
#flag -lstrictcache
#insert "@DIR/strict_probe.h"

fn C.cached_strict_call() int

pub fn value() int {
	return C.cached_strict_call()
}
')
	write_module_cache_file(root, 'wrapper/strict_probe.h', 'int cached_strict_implicit_helper(void);

static inline int cached_strict_call(void) {
	return cached_strict_implicit_helper();
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '91'
	first_wrapper_stamps :=
		os.walk_ext(cache_dir, '.o.stamp').filter(os.file_name(it).starts_with('wrapper_'))
	assert first_wrapper_stamps.len == 0

	strict_output := os.join_path(root, 'strict')
	strict_result :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-strict', '-o', strict_output, main_file])
	assert strict_result.exit_code == 0, strict_result.output
	assert run_module_cache_binary(strict_output) == '91'
	strict_wrapper_stamps :=
		os.walk_ext(cache_dir, '.o.stamp').filter(os.file_name(it).starts_with('wrapper_'))
	assert strict_wrapper_stamps.len == 0, strict_wrapper_stamps.str()

	write_module_cache_file(root, 'wrapper/strict_probe.h', 'static inline int cached_strict_call(void) {
	return cached_strict_implicit_helper();
}
')
	warning_cache_dir := os.join_path(root, 'warning_cache')
	warning_output := os.join_path(root, 'warning_nonstrict')
	warning_result :=
		os.exec(['env', 'V3CACHE=' + '${warning_cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', warning_output, main_file])

	no_cache_output := os.join_path(root, 'strict_nocache')
	no_cache_result :=
		os.exec([v3_bin, '-cc', 'cc', '-show-timings', '-enable-globals', '-strict', '-nocache',
			'-o', no_cache_output, main_file])
	assert no_cache_result.exit_code != 0, no_cache_result.output
	assert no_cache_result.output.contains('cached_strict_implicit_helper'), no_cache_result.output
	if warning_result.exit_code == 0 {
		assert run_module_cache_binary(warning_output) == '91'
		warning_strict_output := os.join_path(root, 'warning_strict')
		warning_strict_result :=
			os.exec(['env', 'V3CACHE=' + '${warning_cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
				'-enable-globals', '-strict', '-o', warning_strict_output, main_file])
		assert warning_strict_result.exit_code != 0, warning_strict_result.output
		assert warning_strict_result.output.contains('cached_strict_implicit_helper'), warning_strict_result.output
	} else {
		assert warning_result.output.contains('cached_strict_implicit_helper'), warning_result.output
	}
}

fn test_opaque_headers_and_resources_rebuild_when_inputs_change() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_external_inputs_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#insert "@DIR/value.h"

fn C.cached_external_value() int

pub fn value() int {
	return C.cached_external_value()
}
')
	write_module_cache_file(root, 'wrapper/value.h', '#include "nested_value.h"

static inline int cached_external_value(void) {
	return CACHED_EXTERNAL_VALUE;
}
')
	write_module_cache_file(root, 'wrapper/nested_value.h', '#define CACHED_EXTERNAL_VALUE 1
')
	write_module_cache_file(root, 'assets/assets.v', 'module assets

pub fn size() int {
	return $embed_file("payload.bin").len
}
')
	write_module_cache_file(root, 'assets/payload.bin', 'abc')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import assets
import wrapper

fn main() {
	println(wrapper.value())
	println(assets.size())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1\n3'
	first_hashes := module_cache_object_hashes(cache_dir)

	write_module_cache_file(root, 'wrapper/nested_value.h', '#define CACHED_EXTERNAL_VALUE 2
')
	write_module_cache_file(root, 'assets/payload.bin', 'abcdef')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '2\n6'
	changed := changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir))
	assert first_hashes.len == 0, first_hashes.str()
	assert changed.len == 0, changed.str()
}

fn test_cached_main_object_rebuilds_when_imported_preserved_header_changes() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cached_main_imported_header_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	padding := 'x'.repeat(262_200)
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

#flag -I @DIR
#include <api.h>

pub fn marker() {}
')
	write_module_cache_file(root, 'wrapper/api.h', '#ifndef V3_IMPORTED_MAIN_API_H
#define V3_IMPORTED_MAIN_API_H
static inline int v3_imported_main_header_value(void) {
	return 41;
}
/* ${padding} */
#endif
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn C.v3_imported_main_header_value() int

fn main() {
	wrapper.marker()
	println(C.v3_imported_main_header_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'

	write_module_cache_file(root, 'wrapper/api.h', '#ifndef V3_IMPORTED_MAIN_API_H
#define V3_IMPORTED_MAIN_API_H
static inline int v3_imported_main_header_value(void) {
	return 42;
}
/* ${padding} */
#endif
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_whole_program_cgen_invalidates_when_main_external_input_changes() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_main_external_input_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'payload.txt', 'abc')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn main() {
	println($embed_file("payload.txt").len)
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '3'

	write_module_cache_file(root, 'payload.txt', 'abcdef')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '6'
}

fn test_whole_program_cgen_invalidates_when_implicit_main_external_input_changes() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(),
		'v3_module_cache_implicit_main_external_input_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'payload.txt', 'abc')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'println($embed_file("payload.txt").len)\n')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '3'

	warm_output := os.join_path(root, 'warm')
	warm :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', warm_output, main_file])
	assert warm.exit_code == 0, warm.output
	assert warm.output.contains('cgen (cached)'), warm.output
	assert run_module_cache_binary(warm_output) == '3'

	write_module_cache_file(root, 'payload.txt', 'abcdef')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '6'
}

fn test_whole_program_cgen_invalidates_when_forced_include_changes() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_forced_include_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	header := os.join_path(root, 'forced.h')
	write_module_cache_file(root, 'forced.h', 'static inline int v3_forced_value(void) {
	return 1;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

fn C.v3_forced_value() int

fn main() {
	println(C.v3_forced_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	c_flags := '-include ${header}'
	first_output := os.join_path(root, 'first')
	first :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-cflags', c_flags, '-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert run_module_cache_binary(first_output) == '1'

	write_module_cache_file(root, 'forced.h', 'static inline int v3_forced_value(void) {
	return 2;
}
')
	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-cflags', c_flags, '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '2'
}

fn test_whole_program_cgen_invalidates_when_include_resolution_changes() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cgen_include_resolution_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'fallback')) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'fallback/value.h', 'static inline int v3_include_value(void) {
	return 1;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#flag -I @DIR/first
#flag -I @DIR/fallback
#include <value.h>

fn C.v3_include_value() int

fn main() {
	println(C.v3_include_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first-output')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1'

	warm_output := os.join_path(root, 'warm-output')
	warm :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', warm_output, main_file])
	assert warm.exit_code == 0, warm.output
	// Opaque native inputs are resolved afresh by the C compiler.
	assert !warm.output.contains('cgen (cached)'), warm.output
	assert run_module_cache_binary(warm_output) == '1'

	write_module_cache_file(root, 'first/value.h', 'static inline int v3_include_value(void) {
	return 2;
}
')
	second_output := os.join_path(root, 'second-output')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '2'
}

fn test_whole_program_cgen_invalidates_when_symlinked_include_dir_changes() {
	$if windows {
		return
	}
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_cgen_symlinked_include_resolution_${os.getpid()}')
	first_target := os.join_path(root, 'first_target')
	second_target := os.join_path(root, 'second_target')
	for dir in [first_target, second_target, os.join_path(root, 'fallback')] {
		os.mkdir_all(dir) or { panic(err) }
	}
	include_link := os.join_path(root, 'first')
	os.symlink(first_target, include_link) or { panic(err) }
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'fallback/value.h', 'static inline int v3_include_value(void) {
	return 1;
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

#flag -I @DIR/first
#flag -I @DIR/fallback
#include <value.h>

fn C.v3_include_value() int

fn main() {
	println(C.v3_include_value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first-output')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '1'

	warm_output := os.join_path(root, 'warm-output')
	warm :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', warm_output, main_file])
	assert warm.exit_code == 0, warm.output
	// Opaque native inputs are resolved afresh by the C compiler.
	assert !warm.output.contains('cgen (cached)'), warm.output
	assert run_module_cache_binary(warm_output) == '1'

	write_module_cache_file(root, 'second_target/value.h', 'static inline int v3_include_value(void) {
	return 2;
}
')
	os.rm(include_link) or { panic(err) }
	os.symlink(second_target, include_link) or { panic(err) }
	second_output := os.join_path(root, 'second-output')
	second :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert !second.output.contains('cgen (cached)'), second.output
	assert run_module_cache_binary(second_output) == '2'
}

fn test_module_cache_rebuilds_modules_when_comptime_env_changes() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_comptime_env_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'wrapper/wrapper.v', "module wrapper

pub fn value() string {
	return \$env('V3_MODULE_CACHE_ENV_PROBE')
}
")
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import wrapper

fn main() {
	println(wrapper.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	first :=
		os.exec(['env', 'V3_MODULE_CACHE_ENV_PROBE=first', 'V3CACHE=' + '${cache_dir}', v3_bin,
			'-o', first_output, main_file])
	assert first.exit_code == 0, first.output
	assert run_module_cache_binary(first_output) == 'first'

	second_output := os.join_path(root, 'second')
	second :=
		os.exec(['env', 'V3_MODULE_CACHE_ENV_PROBE=second', 'V3CACHE=' + '${cache_dir}', v3_bin,
			'-o', second_output, main_file])
	assert second.exit_code == 0, second.output
	assert run_module_cache_binary(second_output) == 'second'
}

fn test_opaque_header_dependents_rebuild_when_external_inputs_change() {
	v3_bin := module_cache_compiler()
	root := create_module_cache_shipped_project('v3_module_cache_dependency_inputs_${os.getpid()}')
	defer {
		os.rmdir_all(os.dir(root)) or {}
	}
	write_module_cache_file(root, 'foo/foo.v', 'module foo

#insert "@DIR/api.h"

fn C.cached_transitive_value() int

pub fn touch() {}
')
	write_module_cache_file(root, 'foo/api.h', 'static inline int cached_transitive_value(void) {
	return 41;
}
')
	write_module_cache_file(root, 'bar/bar.v', 'module bar

import foo

pub fn value() int {
	foo.touch()
	return C.cached_transitive_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import bar

fn main() {
	println(bar.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'
	first_hashes := module_cache_object_hashes(cache_dir)

	write_module_cache_file(root, 'foo/api.h', 'static inline int cached_transitive_value(void) {
	return 42;
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	changed := changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir))
	assert first_hashes.len == 0, first_hashes.str()
	assert changed.len == 0, changed.str()
}

fn test_cached_object_rebuilds_when_import_resolves_to_new_header() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_import_shadow_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'foo/foo.v', 'module foo

pub struct Item {
pub:
	value i64
}

pub fn marker() int {
	return 1
}
')
	project := os.join_path(root, 'project')
	write_module_cache_file(project, 'v.mod', "Module { name: 'import_shadow' }\n")
	write_module_cache_file(project, 'bar/bar.v', 'module bar

import foo

pub fn item_size() int {
	return int(sizeof(foo.Item))
}

pub fn marker() int {
	return foo.marker()
}
')
	main_file := os.join_path(project, 'main.v')
	write_module_cache_file(project, 'main.v', 'module main

import bar

fn main() {
	println(bar.item_size())
	println(bar.marker())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '8\n1'
	first_hashes := module_cache_object_hashes(cache_dir)

	write_module_cache_file(project, 'foo/foo.v', 'module foo

pub struct Item {
pub:
	left i64
	right i64
}

pub fn marker() int {
	return 2
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '16\n2'
	changed := changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir))
	assert changed.any(it.starts_with('bar_')), changed.str()
}

fn test_cached_objects_precede_static_libraries_on_link_command() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_link_order_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	library_dir := os.join_path(root, 'archiveuser')
	write_module_cache_file(root, 'archiveuser/cache_order.c', 'int cache_order_value(void) {
	return 77;
}
')
	library_object := os.join_path(library_dir, 'cache_order.o')
	library := os.join_path(library_dir, 'libcacheorder.a')
	cc_result := os.exec(['cc', '-c', '-o', '${library_object}',
		os.join_path(library_dir, 'cache_order.c')])
	assert cc_result.exit_code == 0, cc_result.output
	ar_result := os.exec(['ar', 'rcs', '${library}', '${library_object}'])
	assert ar_result.exit_code == 0, ar_result.output
	write_module_cache_file(root, 'archiveuser/archiveuser.v', 'module archiveuser

#flag -L@DIR
#flag -lcacheorder

fn C.cache_order_value() int

pub fn value() int {
	return C.cache_order_value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import archiveuser

fn main() {
	println(archiveuser.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '77'

	second_output := os.join_path(root, 'second')
	result :=
		os.exec(['env', 'V3CACHE=' + '${cache_dir}', v3_bin, '-showcc', '-cc', 'cc', '-show-timings',
			'-enable-globals', '-o', second_output, main_file])
	assert result.exit_code == 0, result.output
	assert run_module_cache_binary(second_output) == '77'
	link_lines := result.output.split_into_lines().filter(it.contains('> cc '))
	assert link_lines.len > 0, result.output
	link_line := link_lines.last()
	object_pos := link_line.index(cache_dir) or { -1 }
	library_pos := link_line.index('-lcacheorder') or { -1 }
	assert object_pos >= 0, link_line
	assert library_pos >= 0, link_line
	assert object_pos < library_pos, link_line
}

fn test_cached_header_imports_use_original_source_context() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_import_context_${os.getpid()}')
	cache_dir := os.join_path(os.temp_dir(), 'v3_module_cache_import_context_store_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.rmdir_all(cache_dir) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
		os.rmdir_all(cache_dir) or {}
	}
	write_module_cache_file(root, 'app/v.mod', "Module { name: 'cache_import_context' }\n")
	write_module_cache_file(root, 'app/main.v', 'module main

import outer

fn main() {
	println(outer.value())
}
')
	write_module_cache_file(root, 'outer/outer.v', 'module outer

import sibling

pub fn value() int {
	return sibling.value() + 1
}
')
	write_module_cache_file(root, 'sibling/sibling.v', 'module sibling

pub fn value() int {
	return 41
}
')
	main_file := os.join_path(root, 'app/main.v')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	outer_header := module_cache_artifact(cache_dir, 'outer_', '.vh')
	assert outer_header.len > 0
	assert (os.read_file(outer_header) or { panic(err) }).contains('import sibling')

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_program_generic_specializations_stay_out_of_builtin_object() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_program_generics_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

struct First {
	id int
	name string
}

fn render[T](value T) string {
	return "\${value}"
}

fn main() {
	value := First{
		id: 7
		name: "v"
	}
	mut rows := []string{}
	$for field in First.fields {
		rows << render(value.$(field.name))
	}
	println(rows.join("|"))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '7|v'
	first_hashes := module_cache_object_hashes(cache_dir)
	builtin_names := first_hashes.keys().filter(it.starts_with('builtin_'))
	assert builtin_names.len == 1
	builtin_name := builtin_names[0]
	builtin_hash := first_hashes[builtin_name]

	write_module_cache_file(root, 'main.v', 'module main

struct Second {
	count int
	label string
}

fn combine[A, B](a A, b B) string {
	_ = a
	return "\${b}"
}

fn main() {
	value := Second{
		count: 2
		label: "x"
	}
	mut rows := []string{}
	$for field in Second.fields {
		rows << combine(value.$(field.name), field.name)
	}
	println(rows.join("|"))
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == 'count|label'
	second_hashes := module_cache_object_hashes(cache_dir)
	assert second_hashes[builtin_name] == builtin_hash
}

fn test_dotted_user_module_stays_out_of_builtin_bundle() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_dotted_hash_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module { name: 'dotted_hash_cache' }\n")
	write_module_cache_file(root, 'foo/hash/hash.v', 'module hash

fn internal_value() int {
	return 40
}

pub fn value() int {
	return internal_value() + 1
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import foo.hash

fn main() {
	println(hash.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41'
	first_hashes := module_cache_object_hashes(cache_dir)
	user_objects := first_hashes.keys().filter(it.starts_with('foo_hash_'))
	assert user_objects.len == 1, first_hashes.keys().str()
	builtin_objects := first_hashes.keys().filter(it.starts_with('builtin_'))
	assert builtin_objects.len == 1
	builtin_name := builtin_objects[0]

	write_module_cache_file(root, 'foo/hash/hash.v', 'module hash

fn internal_value() int {
	return 41
}

pub fn value() int {
	return internal_value() + 1
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
	second_hashes := module_cache_object_hashes(cache_dir)
	assert second_hashes[builtin_name] == first_hashes[builtin_name]
	changed := changed_module_cache_objects(first_hashes, second_hashes)
	assert changed.any(it.starts_with('foo_hash_')), changed.str()
	assert !changed.any(it.starts_with('builtin_')), changed.str()
}

fn test_top_level_user_module_stays_out_of_builtin_bundle() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_top_level_hash_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	first_project := os.join_path(root, 'first_project')
	write_module_cache_file(first_project, 'v.mod', "Module { name: 'first_project' }\n")
	write_module_cache_file(first_project, 'hash/hash.v', 'module hash

pub fn value() int {
	return 41
}
')
	first_main := os.join_path(first_project, 'main.v')
	write_module_cache_file(first_project, 'main.v', 'module main

import hash

fn main() {
	println(hash.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, first_main, first_output)
	assert run_module_cache_binary(first_output) == '41'
	first_hashes := module_cache_object_hashes(cache_dir)
	user_objects := first_hashes.keys().filter(it.starts_with('hash_'))
	assert user_objects.len == 1, first_hashes.keys().str()
	builtin_objects := first_hashes.keys().filter(it.starts_with('builtin_'))
	assert builtin_objects.len == 1

	second_project := os.join_path(root, 'second_project')
	write_module_cache_file(second_project, 'v.mod', "Module { name: 'second_project' }\n")
	second_main := os.join_path(second_project, 'main.v')
	write_module_cache_file(second_project, 'main.v', 'module main

fn main() {
	println(42)
}
')
	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, second_main, second_output)
	assert run_module_cache_binary(second_output) == '42'
	second_hashes := module_cache_object_hashes(cache_dir)
	assert second_hashes.keys().filter(it.starts_with('builtin_')).len == 1, second_hashes.keys().str()
}

fn test_cached_headers_keep_full_module_identity() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_full_identity_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'v.mod', "Module { name: 'full_identity' }\n")
	write_module_cache_file(root, 'bar/bar.v', 'module bar

pub fn unused() int {
	return 0
}
')
	write_module_cache_file(root, 'foo/bar/bar.v', 'module bar

pub struct FooValue {
pub:
	n int
}

pub fn make() FooValue {
	return FooValue{
		n: 41
	}
}
')
	write_module_cache_file(root, 'baz/bar/bar.v', "module bar

pub struct BazValue {
pub:
	text string
}

pub fn make() BazValue {
	return BazValue{
		text: 'ok'
	}
}
")
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import foo.bar as foo_bar
import baz.bar as baz_bar

fn main() {
	println(foo_bar.make().n)
	println(baz_bar.make().text)
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '41\nok'
	foo_header_path := module_cache_artifact(cache_dir, 'foo_bar_', '.vh')
	baz_header_path := module_cache_artifact(cache_dir, 'baz_bar_', '.vh')
	assert foo_header_path.len > 0
	assert baz_header_path.len > 0
	foo_header := os.read_file(foo_header_path) or { panic(err) }
	baz_header := os.read_file(baz_header_path) or { panic(err) }
	assert foo_header.contains('struct FooValue'), foo_header
	assert !foo_header.contains('struct BazValue'), foo_header
	assert baz_header.contains('struct BazValue'), baz_header
	assert !baz_header.contains('struct FooValue'), baz_header
	first_hashes := module_cache_object_hashes(cache_dir)

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '41\nok'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_cached_module_body_recreates_generic_receiver_specializations() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_receiver_chain_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'genericbox/genericbox.v', 'module genericbox

pub struct Box[T] {
pub:
	value T
}

pub fn (box Box[T]) get() T {
	return box.value
}
')
	write_module_cache_file(root, 'wrapper/wrapper.v', 'module wrapper

import genericbox

pub fn value() int {
	return genericbox.Box[int]{
		value: 45
	}.get()
}
')
	write_module_cache_file(root, 'outer/outer.v', 'module outer

import wrapper

pub fn value() int {
	return wrapper.value()
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import outer

fn main() {
	println(outer.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '45'
	wrapper_header_path := module_cache_artifact(cache_dir, 'wrapper_', '.vh')
	assert wrapper_header_path.len > 0
	wrapper_header := os.read_file(wrapper_header_path) or { panic(err) }
	assert wrapper_header.contains('pub fn value() int {'), wrapper_header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '45'
}

fn test_cached_module_body_recreates_generic_operator_specializations() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_operator_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'numbers/numbers.v', 'module numbers

pub struct Number[T] {
pub:
	value T
}

pub fn (left Number[T]) + (right Number[T]) Number[T] {
	return Number[T]{
		value: left.value + right.value
	}
}

pub fn answer() int {
	return (Number[int]{41} + Number[int]{1}).value
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import numbers

fn main() {
	println(numbers.answer())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '42'
	header_path := module_cache_artifact(cache_dir, 'numbers_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains('pub fn answer() int {'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '42'
}

fn test_cached_module_body_recreates_captured_callback_symbols() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_captured_callback_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	write_module_cache_file(root, 'callbacks/callbacks.v', 'module callbacks

pub fn value(input int) int {
	offset := 3
	add := fn [offset] (value int) int {
		return offset + value
	}
	return add(input)
}
')
	write_module_cache_file(root, 'outer/outer.v', 'module outer

import callbacks

pub fn value() int {
	return callbacks.value(43)
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import outer

fn main() {
	println(outer.value())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '46'
	callback_header_path := module_cache_artifact(cache_dir, 'callbacks_', '.vh')
	assert callback_header_path.len > 0
	callback_header := os.read_file(callback_header_path) or { panic(err) }
	assert callback_header.contains('pub fn value(input int) int {'), callback_header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '46'
}

fn test_cached_generic_body_resolves_relative_embed_file() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_embed_file_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	payload_path := os.join_path(root, 'assets/payload.txt')
	write_module_cache_file(root, 'assets/payload.txt', 'cached payload')
	write_module_cache_file(root, 'assets/assets.v', 'module assets

pub fn payload_len[T]() int {
	_ = sizeof(T)
	marker := r"trailing\\"
	_ = marker
	return $embed_file("payload.txt").len
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import assets

fn main() {
	println(assets.payload_len[int]())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '14'
	header_path := module_cache_artifact(cache_dir, 'assets_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains(module_cache_v_string_text(os.real_path(payload_path))), header
	assert !header.contains('$embed_file("payload.txt")'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '14'
}

fn test_cached_generic_body_resolves_escaped_relative_embed_file() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_escaped_embed_file_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	payload_path := os.join_path(root, "assets/it's.txt")
	write_module_cache_file(root, "assets/it's.txt", 'cached payload')
	embed_expr := r"$embed_file('it\'s.txt')"
	write_module_cache_file(root, 'assets/assets.v', 'module assets

pub fn payload_len[T]() int {
	_ = sizeof(T)
	return ${embed_expr}.len
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import assets

fn main() {
	println(assets.payload_len[int]())
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	assert run_module_cache_binary(first_output) == '14'
	first_hashes := module_cache_object_hashes(cache_dir)
	header_path := module_cache_artifact(cache_dir, 'assets_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	escaped_payload_path := module_cache_v_string_text(os.real_path(payload_path))
	assert header.contains(escaped_payload_path), header
	assert !header.contains(embed_expr), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == '14'
	assert changed_module_cache_objects(first_hashes, module_cache_object_hashes(cache_dir)).len == 0
}

fn test_cached_generic_body_preserves_source_location_pseudo_variables() {
	v3_bin := module_cache_compiler()
	root := os.join_path(os.temp_dir(), 'v3_module_cache_generic_source_location_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source_file := os.join_path(root, 'origin/origin.v')
	write_module_cache_file(root, 'origin/origin.v', 'module origin

pub fn source_location[T]() []string {
	_ = sizeof(T)
	return [@FILE, @DIR, @LINE, @FILE_LINE]
}
')
	main_file := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'main.v', 'module main

import origin

fn main() {
	println(origin.source_location[int]().join("\\n"))
}
')
	cache_dir := os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	compile_module_cache_project(v3_bin, cache_dir, main_file, first_output)
	first_run := run_module_cache_binary(first_output)
	assert first_run.contains(os.real_path(source_file)), first_run
	header_path := module_cache_artifact(cache_dir, 'origin_', '.vh')
	assert header_path.len > 0
	header := os.read_file(header_path) or { panic(err) }
	assert header.contains(module_cache_v_string_text(os.real_path(source_file))), header
	assert !header.contains('@FILE'), header
	assert !header.contains('@DIR'), header
	assert !header.contains('@LINE'), header

	second_output := os.join_path(root, 'second')
	compile_module_cache_project(v3_bin, cache_dir, main_file, second_output)
	assert run_module_cache_binary(second_output) == first_run
}

// Drain both pipes while the child runs, so a full stderr pipe cannot block stdout.
fn cache_capture_files(arguments []string, stdout_file string, stderr_file string, variables map[string]string) os.Result {
	mut process := os.new_process(arguments[0])
	process.set_args(arguments[1..])
	if variables.len > 0 {
		mut environment := os.environ()
		for key, value in variables { environment[key] = value }
		process.set_environment(environment)
	}
	process.set_redirect_stdio()
	process.set_stdin_path(if os.user_os() == 'windows' { 'NUL' } else { '/dev/null' })
	process.run()
	mut stdout := strings.new_builder(1024)
	mut stderr := strings.new_builder(1024)
	for process.is_alive() {
		out := process.stdout_read()
		err := process.stderr_read()
		stdout.write_string(out)
		stderr.write_string(err)
		if out.len == 0 && err.len == 0 { time.sleep(time.millisecond) }
	}
	stdout.write_string(process.stdout_slurp())
	stderr.write_string(process.stderr_slurp())
	process.wait()
	stdout_text := stdout.str()
	stderr_text := stderr.str()
	os.write_file(stdout_file, stdout_text) or { panic(err) }
	if stderr_file != '' { os.write_file(stderr_file, stderr_text) or { panic(err) } }
	result := os.Result{
		exit_code: process.code
		output:    if stderr_file == '' {
			stderr_text
		} else {
			process.err
		}
	}
	process.close()
	return result
}
