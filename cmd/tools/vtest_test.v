import os
import encoding.txtar
import v.cmdexec

const vexe = @VEXE
const vroot = os.dir(vexe)
const tpath = os.join_path(os.abs_path(os.vtmp_dir()), 'vtest_folder')
const tpath_passing = os.join_path(tpath, 'passing')
const tpath_impure = os.join_path(tpath, 'impure')
const tpath_js_runtime_error = os.join_path(tpath, 'js_runtime_error')
const tpath_partial = os.join_path(tpath, 'partial')
const tpath_strict_v3 = os.join_path(tpath, 'strict_v3')
const mytest_exe = os.join_path(tpath, 'mytest.exe')

fn testsuite_end() {
	os.rmdir_all(tpath) or {}
}

fn vflags_target_musl(vflags string) bool {
	return vflags.fields().any(it == '-musl' || it.ends_with('musl-gcc'))
}

fn testsuite_begin() {
	// Keep explicit libc/compiler selection for musl test lanes. Clearing it
	// makes child tool builds silently switch back to the host's default TCC
	// and glibc, so the lane no longer tests the ABI it requested.
	if !vflags_target_musl(os.getenv('VFLAGS')) {
		os.setenv('VFLAGS', '', true)
	}
	os.setenv('VCOLORS', 'never', true)
	os.setenv('VJOBS', '2', true)
	os.setenv('VTEST_HIDE_OK', '0', true)
	// The outer test selector has already selected the cases in this executable.
	// The outer CI test runner may fail fast, but these nested fixture tests
	// must enumerate both passing and deliberately failing files.
	os.unsetenv('VTEST_FAIL_FAST')
	os.unsetenv('VTEST_ONLY_FN')
	// The fixtures check full-run summaries; a CI job's fail-fast setting would stop
	// the nested runs at their first failing file.
	os.unsetenv('VTEST_FAIL_FAST')
	os.chdir(vroot)!
	os.rmdir_all(tpath) or {}
	os.mkdir_all(tpath)!

	txtar.parse('Some known test files to make sure `v test` and `v -stats test` work:
-- passing/1_test.v --
fn test_abc() { assert true; assert true; assert true }
fn test_def() { assert 2 * 2 == 4 }
-- passing/2_test.v --
fn test_xyz() { assert 1 == 2 - 1 }
fn test_abc() { assert 10 == 2 * 5 }
-- impure/warning_test.v --
fn test_warning() {
	C.printf(c"")
}
-- js_runtime_error/runtime_error_test.js.v --
fn test_runtime_error() {
	JS.eval("(()=>{ throw new TypeError(`boom`) })()".str)
}
-- partial/passing_test.v --
fn test_xyz() { assert 3 == 10 - 7 }
fn test_def() { assert 10 == 100 / 10 }
-- partial/failing_test.v --
fn test_xyz() { assert 5 == 7, "oh no" }
-- strict_v3/environment_test.v --
import os
fn test_compiler_flags_do_not_leak() { assert os.getenv("VFLAGS") == "" }
-- strict_v3/backend_test.js.v --
fn test_js_backend_only() { assert true }
-- prefix_flags/passing/bug_test.v --
__global g_counter = 0
fn test_global() {
	g_counter++
	assert g_counter == 1
	\$if vtest_prefix_flag ? {
		assert true
	} \$else {
		assert false, "missing -d vtest_prefix_flag"
	}
}
-- prefix_flags/failing/bug_test.v --
__global g_counter = 0
fn test_global() {
	g_counter++
	assert g_counter == 2
}
').unpack_to(tpath)!
	assert os.exists(os.join_path(tpath, 'passing/1_test.v'))
	assert os.exists(os.join_path(tpath, 'passing/2_test.v'))
	assert os.exists(os.join_path(tpath, 'impure/warning_test.v'))
	assert os.exists(os.join_path(tpath, 'js_runtime_error/runtime_error_test.js.v'))
	assert os.exists(os.join_path(tpath, 'partial/passing_test.v'))
	assert os.exists(os.join_path(tpath, 'partial/failing_test.v'))
	assert os.exists(os.join_path(tpath, 'strict_v3/environment_test.v'))
	assert os.exists(os.join_path(tpath, 'strict_v3/backend_test.js.v'))
}

fn vtest_fixture_executable() string {
	if !os.is_file(mytest_exe) {
		source := os.join_path(vroot, 'cmd', 'tools', 'vtest.v')
		os.exec_or_exit([vexe, '-nocache', '-o', mytest_exe, source])
	}
	return mytest_exe
}

fn test_vflags_target_musl_detection() {
	assert vflags_target_musl('-cc musl-gcc -gc none')
	assert vflags_target_musl('-cc=/opt/cross/bin/x86_64-linux-musl-gcc')
	assert vflags_target_musl('-cc clang -musl')
	assert !vflags_target_musl('')
	assert !vflags_target_musl('-cc gcc -gc none')
}

fn test_vtest_executable_compiles() {
	tool := vtest_fixture_executable()
	assert os.is_file(tool), 'executable file: `${tool}` should exist'
}

fn test_vtest_compiles_with_warnings_and_notices_as_errors() {
	out := os.join_path(tpath, 'vtest_w.exe')
	source := os.join_path(vroot, 'cmd', 'tools', 'vtest.v')
	res := os.exec([vexe, '-W', '-N', '-o', out, source])
	assert res.exit_code == 0, res.output
	assert os.is_file(out), res.output
}

fn test_vtest_accepts_windows_path_separators() {
	$if windows {
		windows_path := tpath_passing.replace('/', '\\')
		res := os.exec([vtest_fixture_executable(), 'test', windows_path])
		assert res.exit_code == 0, res.output
		assert res.output.contains('2 passed, 2 total'), res.output
	}
}

fn test_strict_v_flags_apply_only_to_top_level_test_compilation() {
	$if !bsd && !linux {
		// The embedded V3 compiler is currently available only on macOS, Linux, and BSD.
		return
	}
	tool := vtest_fixture_executable()
	old_vflags := os.getenv_opt('VFLAGS')
	os.setenv('VFLAGS', '-gc none -cc clang', true)
	res := os.exec([tool, 'test', tpath_strict_v3])
	if value := old_vflags {
		os.setenv('VFLAGS', value, true)
	} else {
		os.unsetenv('VFLAGS')
	}
	assert res.exit_code == 0, res.output
	assert res.output.contains('1 passed, 1 skipped, 2 total'), res.output
}

// VFLAGS itself is not leaked into test processes, but the flags the session
// compiles with are exported as VTEST_VFLAGS, so a test that drives `@VEXE`
// itself can pass the host C compiler choice explicitly. See #31589.
fn test_vtest_vflags_exported_for_nested_builds() {
	mut cc_name := ''
	// The clang shipped with Windows targets the MSVC ABI, which V rejects for MinGW builds.
	candidates := $if windows { ['gcc', 'tcc'] } $else { ['clang', 'gcc', 'cc'] }
	for cand in candidates {
		if _ := os.find_abs_path_of_executable(cand) {
			cc_name = cand
			break
		}
	}
	if cc_name == '' {
		return
	}
	dir := os.join_path(tpath, 'vtest_vflags')
	os.mkdir_all(dir) or { panic(err) }
	probe := [
		'import os',
		'',
		'fn test_nested_build_uses_the_session_c_compiler() {',
		"\texpected := os.getenv('PROBE_CC')",
		"\tassert expected != ''",
		"\tassert os.getenv('VFLAGS') == '', 'VFLAGS leaked into the test process'",
		"\texports := os.split_args(os.getenv('VTEST_VFLAGS'))!",
		"\tassert exports.contains('-cc'), 'VTEST_VFLAGS: [\${os.getenv('VTEST_VFLAGS')}]'",
		"\tsrc := os.join_path(os.vtmp_dir(), 'vtest_vflags_probe_\${os.getpid()}.v')",
		"\tos.write_file(src, 'fn main() {\\n\\tprintln(1)\\n}\\n')!",
		'\tdefer {',
		'\t\tos.rm(src) or {}',
		"\t\tos.rm(src + '.exe') or {}",
		'\t}',
		'\tmut args := [@VEXE]',
		'\targs << exports',
		"\targs << ['-showcc', '-o', src + '.exe', src]",
		'\tres := os.exec(args)',
		'\tassert res.exit_code == 0, res.output',
		"\tcc_line := res.output.split_into_lines().filter(it.contains(' > '))",
		'\tassert cc_line.len > 0, res.output',
		"\tassert cc_line[0].contains(expected), 'nested build ran: \${cc_line[0]}'",
		'}',
		'',
	].join('\n')
	os.write_file(os.join_path(dir, 'probe_test.v'), probe) or { panic(err) }
	tool := vtest_fixture_executable()
	old_vflags := os.getenv_opt('VFLAGS')
	old_probe_cc := os.getenv_opt('PROBE_CC')
	os.setenv('VFLAGS', '-cc ${cc_name}', true)
	os.setenv('PROBE_CC', cc_name, true)
	res := os.exec([tool, 'test', dir])
	if value := old_vflags {
		os.setenv('VFLAGS', value, true)
	} else {
		os.unsetenv('VFLAGS')
	}
	if value := old_probe_cc {
		os.setenv('PROBE_CC', value, true)
	} else {
		os.unsetenv('PROBE_CC')
	}
	assert res.exit_code == 0, res.output
	assert res.output.contains('1 passed, 1 total'), res.output
}

fn test_overlapping_arguments_run_each_file_once() {
	// A folder and one of its files (or a nested folder) name the same tests twice.
	file := os.join_path(tpath_passing, os.ls(tpath_passing)!.filter(it.ends_with('_test.v'))[0])
	res := os.exec([vtest_fixture_executable(), 'test', tpath_passing, file])
	assert res.exit_code == 0, res.output
	assert res.output.contains('2 passed, 2 total'), res.output
	assert !res.output.contains('multiple input paths'), res.output
}

fn test_with_several_test_files() {
	old_no_batch := os.getenv_opt('VTEST_NO_BATCH')
	defer {
		if value := old_no_batch {
			os.setenv('VTEST_NO_BATCH', value, true)
		} else {
			os.unsetenv('VTEST_NO_BATCH')
		}
	}
	os.unsetenv('VTEST_NO_BATCH')
	res := os.exec_or_exit([vtest_fixture_executable(), 'test', tpath_passing])
	assert !res.output.contains('1 assert'), res.output
	assert !res.output.contains('3 asserts'), res.output
	assert res.output.contains('2 passed, 2 total'), res.output
	assert res.output.count('OK') == 2, res.output
	// Both files of the module are compiled into one test binary, so one job runs them.
	assert res.output.contains('on 1 job.'), res.output
	// Without batching, each file is a unit of its own and VJOBS=2 runs them in parallel.
	os.setenv('VTEST_NO_BATCH', '1', true)
	unbatched := os.exec([vtest_fixture_executable(), 'test', tpath_passing])
	assert unbatched.exit_code == 0, unbatched.output
	assert unbatched.output.contains('2 passed, 2 total'), unbatched.output
	assert unbatched.output.count('OK') == 2, unbatched.output
	assert unbatched.output.contains('on 2 parallel jobs'), unbatched.output
}

fn test_batch_limits_for_internal_tests_and_main_programs() ! {
	root := os.join_path(tpath, 'module_batches')
	for folder, count in {
		'left':    33
		'program': 33
		'right':   2
	} {
		module_name := if folder == 'program' { 'main' } else { 'counter' }
		dir := os.join_path(root, folder, module_name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, '${module_name}.v'), 'module ${module_name}\nfn value() int { return ${count} }\n')!
		for i in 0 .. count {
			comment := if i == 0 { ' // share the module with the other files' } else { '' }
			os.write_file(os.join_path(dir, 'case_${i}_test.v'), 'module ${module_name}${comment}\nfn test_case_${i}() { assert value() == ${count} }\n')!
		}
	}
	tool := vtest_fixture_executable()
	mut environment := {
		'VTEST_BATCH_SIZE':        ''
		'VTEST_MODULE_BATCH_SIZE': ''
		'VTEST_NO_BATCH':          '0'
		'VTEST_ONLY':              ''
		'VTEST_SHOW_CMD':          '1'
		'VJOBS':                   '1'
	}
	list := os.join_path(root, 'units.txt')
	environment['VTEST_LIST_UNITS'] = list
	defaults := cmdexec.run_in_merged_with_env(tool, ['test', root], '', environment)
	assert defaults.exit_code == 0, defaults.output
	assert os.read_file(list)!.replace('\r\n', '\n').trim_space().split('\n\n').map(it.split_into_lines().len) == [
		32,
		1,
		16,
		16,
		1,
		2,
	]

	environment['VTEST_MODULE_BATCH_SIZE'] = '33'
	limited := cmdexec.run_in_merged_with_env(tool, ['test', root], '', environment)
	assert limited.exit_code == 0, limited.output
	assert os.read_file(list)!.replace('\r\n', '\n').trim_space().split('\n\n').map(it.split_into_lines().len) == [
		33,
		16,
		16,
		1,
		2,
	]

	environment.delete('VTEST_LIST_UNITS')
	environment['VTEST_MODULE_BATCH_SIZE'] = ''
	environment['VTEST_BATCH_SIZE'] = '33'
	environment['VTEST_SHOW_LONGEST_BY_TOTALTIME'] = '5'
	result := cmdexec.run_in_merged_with_env(tool, ['test', root], '', environment)
	assert result.exit_code == 0, result.output
	assert result.output.contains('68 passed, 68 total'), result.output
	runs := result.output.split_into_lines().filter(it.starts_with('> execute cmd:')
		&& it.contains('test_batch'))
	assert runs.len == 3, result.output
	assert !result.output.contains('failed; running them one by one'), result.output
	// The list of slow units charges a batch to its first file, and says so.
	assert result.output.count(' (a batch of 33 files)') == 2, result.output
	assert result.output.count(' (a batch of 2 files)') == 1, result.output

	environment['VTEST_LIST_UNITS'] = list
	environment['VTEST_NO_BATCH'] = '1'
	unbatched := cmdexec.run_in_merged_with_env(tool, ['test', root], '', environment)
	assert unbatched.exit_code == 0, unbatched.output
	assert os.read_file(list)!.replace('\r\n', '\n').trim_space().split('\n\n').len == 68
}

fn test_batch_uses_explicit_memory_limit_from_file_flags() ! {
	root := os.join_path(tpath, 'batch_limits')
	os.mkdir_all(root)!
	for name in ['a', 'b'] {
		os.write_file(os.join_path(root, '${name}_test.v'), '// vtest vflags: --memory-limit 1024\nfn test_${name}() { assert true }\n')!
	}
	result := cmdexec.run_in_merged_with_env(vtest_fixture_executable(), [
		'-no-parallel',
		'test',
		root,
	], '', {
		'VTEST_BATCH_MEMORY_LIMIT': '1'
		'VTEST_BATCH_SIZE':         '16'
		'VTEST_NO_BATCH':           '0'
		'VTEST_ONLY':               ''
		'VTEST_SHOW_CMD':           '1'
		'VJOBS':                    '1'
	})
	assert result.exit_code == 0, result.output
	assert result.output.contains('2 passed, 2 total'), result.output
	assert result.output.contains('test_batch'), result.output
	assert !result.output.contains('the batch of 2 test files failed'), result.output
}

fn test_with_stats_and_several_test_files() {
	// There should be more OKs here, since the output will have the inner OKs for each individual test fn:
	res :=
		os.exec_or_exit([vtest_fixture_executable(), '-stats', 'test', tpath_passing])
	assert res.output.contains('1 assert'), res.output
	assert res.output.contains('3 asserts'), res.output
	assert res.output.contains('2 passed, 2 total'), res.output
	assert res.output.count('OK') == 6, res.output
	run_1 := '1_test.v\n     OK'
	run_2 := '2_test.v\n     OK'
	summary_1 := 'Summary for running V tests in "1_test.v"'
	summary_2 := 'Summary for running V tests in "2_test.v"'
	run_1_idx := res.output.index(run_1) or { -1 }
	run_2_idx := res.output.index(run_2) or { -1 }
	summary_1_idx := res.output.index(summary_1) or { -1 }
	summary_2_idx := res.output.index(summary_2) or { -1 }
	assert run_1_idx != -1, res.output
	assert run_2_idx != -1, res.output
	assert summary_1_idx != -1, res.output
	assert summary_2_idx != -1, res.output
	assert run_1_idx < summary_1_idx, res.output
	assert run_2_idx < summary_2_idx, res.output
	assert summary_1_idx < run_2_idx || summary_2_idx < run_1_idx, res.output
}

fn test_partial_failure() {
	res := os.exec([vtest_fixture_executable(), 'test', tpath_partial])
	assert res.exit_code == 1
	assert res.output.contains('assert 5 == 7'), res.output
	assert res.output.contains(' 1 failed, 1 passed, 2 total'), res.output
	assert res.output.contains('To reproduce just failure'), res.output
}

fn test_failed_list_names_only_the_failing_files() {
	list := os.join_path(tpath, 'failed_list.txt')
	os.rm(list) or {}
	os.setenv('VTEST_FAILED_LIST', list, true)
	res := os.exec([vtest_fixture_executable(), 'test', tpath_partial])
	os.unsetenv('VTEST_FAILED_LIST')
	assert res.exit_code == 1, res.output
	assert os.read_file(list)!.split_into_lines() == [
		os.real_path(os.join_path(tpath_partial, 'failing_test.v')),
	]
}

fn test_run_only_reports_filtered_failures() {
	failing_test_path := os.join_path(tpath_partial, 'failing_test.v')
	res :=
		os.exec([vtest_fixture_executable(), 'test', '-run-only', 'test_xyz', failing_test_path])
	assert res.exit_code == 1
	assert res.output.contains('assert 5 == 7'), res.output
	assert res.output.contains(' 1 failed, 1 total'), res.output
}

fn test_wimpure_v_warnings_are_shown_for_test_files() {
	res :=
		os.exec_or_exit([vtest_fixture_executable(), '-Wimpure-v', 'test', tpath_impure])
	assert res.output.contains('warning_test.v'), res.output
	assert res.output.contains('warning: C code will not be allowed in pure .v files'), res.output
}

fn test_js_tests_are_skipped() {
	tool := vtest_fixture_executable()
	keys := ['VFLAGS', 'VOSARGS', 'VTEST_HIDE_SKIP']
	mut old_values := map[string]string{}
	for key in keys {
		if value := os.getenv_opt(key) {
			old_values[key] = value
		}
		os.unsetenv(key)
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
	os.setenv('VTEST_HIDE_SKIP', '0', true)
	js_test := os.join_path(tpath_js_runtime_error, 'runtime_error_test.js.v')
	for options in ['', '-stats'] {
		for target in [js_test, tpath_js_runtime_error] {
			res := os.exec([tool, ...(os.split_args(options) or { panic(err) }), 'test', '${target}'])
			assert res.exit_code == 0, res.output
			assert res.output.contains('1 skipped, 1 total'), res.output
			assert res.output.contains('SKIP'), res.output
			assert !res.output.contains('TypeError: boom'), res.output
			assert !res.output.contains('compilation failed'), res.output
		}
	}
	// An explicit JS backend runs them. Where Node.js is missing, they fail too.
	for options in ['-b js', '-stats -b js'] {
		res := os.exec([tool, ...(os.split_args(options) or { panic(err) }), 'test', js_test])
		assert res.exit_code != 0, res.output
		assert !res.output.contains('SKIP'), res.output
	}
	// Recursive discovery must still run native tests alongside disabled JS tests.
	mixed := os.join_path(tpath, 'mixed_js_skip')
	os.mkdir_all(mixed)!
	os.write_file(os.join_path(mixed, 'native_test.v'), 'fn test_native() { assert true }\n')!
	os.write_file(os.join_path(mixed, 'invalid_test.js.v'), 'deliberately invalid V source\n')!
	res := os.exec([tool, 'test', '${mixed}'])
	assert res.exit_code == 0, res.output
	assert res.output.contains('1 passed, 1 skipped, 2 total'), res.output
}

fn test_with_stats_and_partial_failure() {
	res := os.exec([vtest_fixture_executable(), '-stats', 'test', tpath_partial])
	assert res.exit_code == 1, res.output
	assert res.output.contains('assert 5 == 7'), res.output
	assert res.output.contains(' 1 failed, 1 passed, 2 total'), res.output
	assert res.output.contains('To reproduce just failure'), res.output
}

// Each distinct flag set builds a separate vtest tool for just a few invocations.
fn run_test_launcher(args []string) os.Result {
	return os.exec([vexe, '-no-prod-options', ...args])
}

fn test_launcher_forwards_compiler_options_to_test_files() {
	passing_dir := os.join_path(tpath, 'prefix_flags', 'passing')
	// Exercise the compiler launcher, not the already-built vtest executable.
	for target in [os.join_path(passing_dir, 'bug_test.v'), passing_dir] {
		res := run_test_launcher(['-enable-globals', '-d', 'vtest_prefix_flag', 'test', '-run-only',
			'test_global', '${target}'])
		assert res.exit_code == 0, res.output
		assert res.output.contains('1 passed, 1 total'), res.output
	}
}

fn test_launcher_keeps_compiler_options_in_failure_reproduction() {
	path := os.join_path(tpath, 'prefix_flags', 'failing', 'bug_test.v')
	res := run_test_launcher(['-enable-globals', '-d', 'vtest_prefix_flag', 'test', '-run-only',
		'test_global', path])
	assert res.exit_code == 1, res.output
	assert res.output.contains('assert g_counter == 2'), res.output
	assert !res.output.contains('use `v -enable-globals'), res.output
	hints := res.output.split_into_lines().filter(it.contains('To reproduce just failure'))
	assert hints.len == 1, res.output
	assert hints[0].contains('-enable-globals'), hints[0]
	assert hints[0].contains('-d vtest_prefix_flag'), hints[0]
}

fn test_standalone_strict_vflags_preserves_repeated_option_values() {
	$if !macos && !linux && !bsd {
		return
	}
	tool := vtest_fixture_executable()
	old_vflags := os.getenv_opt('VFLAGS')
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		} else {
			os.unsetenv('VFLAGS')
		}
	}
	path := os.join_path(tpath, 'vflags_pairs_test.v')
	os.write_file(path, '
fn test_both_defines() {
	\$if vtest_environment_define ? {} \$else { assert false, "missing environment define" }
	\$if vtest_command_define ? {} \$else { assert false, "missing command define" }
}
')!
	os.setenv('VFLAGS', '-gc none -cc clang -d vtest_environment_define', true)
	result := os.exec([tool, '-d', 'vtest_command_define', 'test', path])
	assert result.exit_code == 0, result.output
	assert result.output.contains('1 passed, 1 total'), result.output
}

fn test_launcher_strict_vflags_preserves_quoted_cflags_once() {
	$if !macos && !linux && !bsd {
		return
	}
	old_vflags := os.getenv_opt('VFLAGS')
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		} else {
			os.unsetenv('VFLAGS')
		}
	}
	include_dir := os.join_path(tpath, 'include directory with spaces')
	os.mkdir_all(include_dir)!
	os.write_file(os.join_path(include_dir, 'vtest_flags_probe.h'),
		'static int vtest_flags_probe(void) { return 27; }\n')!
	path := os.join_path(tpath, 'vflags_quoted_failure_test.c.v')
	os.write_file(path, '
#include "vtest_flags_probe.h"
fn C.vtest_flags_probe() int
fn test_compilation_completed() {
	assert C.vtest_flags_probe() == 27
	assert false, "VTEST_QUOTED_FLAGS_EXECUTED"
}
')!
	cflags := '-I"${include_dir}"'
	os.setenv('VFLAGS', '-gc none -cc clang -g -cflags ${os.quoted_path(cflags)}', true)
	for stats in [false, true] {
		args := if stats { ['-stats', 'test', path] } else { ['test', path] }
		result := run_test_launcher(args)
		assert result.exit_code == 1, result.output
		assert result.output.contains('VTEST_QUOTED_FLAGS_EXECUTED'), result.output
		assert !result.output.contains('compilation failed'), result.output
		hints := result.output.split_into_lines().filter(it.contains('To reproduce just failure'))
		assert hints.len == 1, result.output
		forwarded := os.split_args(hints[0].all_after('run:').trim_space())!
		assert forwarded.filter(it == '-g').len == 1, hints[0]
		assert forwarded.filter(it == '-cflags').len == 1, hints[0]
		position := forwarded.index('-cflags')
		assert position >= 0 && position + 1 < forwarded.len, hints[0]
		assert forwarded[position + 1] == cflags, hints[0]
	}
}

// A `-gc none` session with ASan/LSan flags must instrument the test target, not the test
// runner: the runner's own allocations are never freed and would fail LeakSanitizer.
fn asan_leak_sanitizer_works() bool {
	$if !linux {
		return false
	}
	cc := os.find_abs_path_of_executable(@CCOMPILER) or {
		os.find_abs_path_of_executable('gcc') or { return false }
	}
	dir := os.join_path(tpath, 'asan_probe')
	os.mkdir_all(dir) or { return false }
	source := os.join_path(dir, 'probe.c')
	exe := os.join_path(dir, 'probe')
	os.write_file(source, 'int main(void) { return 0; }\n') or { return false }
	compiled := os.exec([cc, '-fsanitize=address,leak', '-o', exe, source])
	if compiled.exit_code != 0 {
		return false
	}
	mut environment := os.environ()
	environment['ASAN_OPTIONS'] = 'detect_leaks=1'
	ran := cmdexec.run_in_merged_with_env(exe, []string{}, dir, environment)
	return ran.exit_code == 0
}

fn test_gc_none_session_with_asan_flags_does_not_instrument_the_test_runner() {
	if !asan_leak_sanitizer_works() {
		return
	}
	path := os.join_path(tpath, 'asan_leak_test.v')
	os.write_file(path, 'module main

fn test_empty() {
	assert 1 + 1 == 2
}
')!
	mut environment := os.environ()
	environment['ASAN_OPTIONS'] = 'detect_leaks=1'
	result := cmdexec.run_in_merged_with_env(vexe, ['-no-prod-options', '-g', '-cc', @CCOMPILER,
		'-gc', 'none', '-cflags', '-O0 -fno-omit-frame-pointer -fsanitize=address,leak', 'test',
		path], vroot, environment)
	assert result.exit_code == 0, result.output
	assert result.output.contains('1 passed, 1 total'), result.output
}

// The first run of the batch does not finish. Its files then run one by one, and pass.
fn test_batch_over_the_run_timeout_is_killed_and_its_files_run_one_by_one() {
	$if windows {
		return
	}
	root := os.join_path(tpath, 'run_timeout')
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'a_test.v'), "
import os
import time

fn test_a() {
	marker := os.getenv('VTEST_STUCK_ONCE')
	if os.exists(marker) {
		return
	}
	os.write_file(marker, '')!
	println('waiting for something')
	time.sleep(10 * time.minute)
}
")!
	os.write_file(os.join_path(root, 'b_test.v'), 'fn test_b() {
	assert true
}
')!
	// VTEST_TIMEOUT takes precedence over VTEST_RUN_TIMEOUT, and CI jobs export it,
	// so set both. The timer starts after the batch has compiled.
	timeout := '4'
	environment := {
		'VTEST_TIMEOUT':     timeout
		'VTEST_RUN_TIMEOUT': timeout
		'VTEST_STUCK_ONCE':  os.join_path(root, 'marker')
		'VTEST_NO_BATCH':    '0'
		'VTEST_BATCH_SIZE':  '16'
	}
	mut old := map[string]?string{}
	for name, value in environment {
		old[name] = os.getenv_opt(name)
		os.setenv(name, value, true)
	}
	defer {
		for name, _ in environment {
			if value := old[name] {
				os.setenv(name, value, true)
			} else {
				os.unsetenv(name)
			}
		}
	}
	result := os.exec([vtest_fixture_executable(), 'test', root])
	assert result.exit_code == 0, result.output
	assert result.output.contains('2 passed, 2 total'), result.output
	lines := result.output.split_into_lines()
	named := lines.filter(it.contains('the batch of 2 test files failed'))
	assert named.len == 1, result.output
	assert named[0].contains('a_test.v') && named[0].contains('b_test.v'), result.output
	assert result.output.contains('did not finish within ${timeout} seconds'), result.output
	assert result.output.contains('waiting for something'), result.output
}
