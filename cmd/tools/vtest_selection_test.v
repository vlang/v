import os
import testing
import v.cmdexec
import v.pref

const selection_root = os.join_path(os.vtmp_dir(), 'vtest.selection.${os.getpid()}')
const selection_tool = os.join_path(selection_root, 'vtest.exe')
const selection_original_cwd = os.getwd()
const selection_failure_marker = 'VTEST_EXPLICIT_SELECTION_EXECUTED'

fn write_selection_fixture(path string, content string) {
	full_path := os.join_path(selection_root, path)
	os.mkdir_all(os.dir(full_path)) or { panic(err) }
	os.write_file(full_path, content) or { panic(err) }
}

fn testsuite_begin() {
	os.rmdir_all(selection_root) or {}
	os.mkdir_all(selection_root)!
	// Isolate discovery from the outer runner's filters, without discarding the
	// C compiler or libc requested by VFLAGS in the CI lane.
	for name in ['VTEST_ONLY', 'VTEST_ONLY_FN', 'VTEST_RUNNER', 'VTEST_RESUME_DIR', 'VTEST_LIST_UNITS',
		'VTEST_FAILED_LIST', 'VTEST_KEEP_SESSION', 'VTEST_FAIL_FAST'] {
		os.unsetenv(name)
	}
	os.setenv('VEXE', @VEXE, true)
	os.setenv('VJOBS', '1', true)
	os.setenv('VCOLORS', 'never', true)
	os.setenv('VTEST_HIDE_OK', '0', true)
	os.setenv('VTEST_HIDE_SKIP', '0', true)
	// The runner counts compilation attempts, so use one to disable retries.
	os.setenv('VTEST_MAX_COMPILATION_RETRIES', '1', true)
	build := cmdexec.run_with_timeout(@VEXE, ['-nocache', '-gc', 'none', '-o', selection_tool,
		os.join_path(@VMODROOT, 'cmd', 'tools', 'vtest.v')], 180_000)
	assert build.exit_code == 0, build.output
	assert os.is_file(selection_tool)

	passing := "import os\nfn test_selected() { os.write_file(@FILE + '.executed', 'passed')!; assert true }\n"
	failing := "fn test_selected() { println('${selection_failure_marker}'); assert false, 'explicit test must run' }\n"
	for path in ['explicit/multiwindow_pass_test.v', 'explicit/multiwindow/pass_test.v',
		'explicit/multiwindow_pass_test.c.v', 'ordinary/pass_test.v', 'discovery/pass_test.v',
		'non_ci/multiwindow/pass_test.v'] {
		write_selection_fixture(path, passing)
	}
	for path in ['explicit/multiwindow_fail_test.v', 'explicit/multiwindow/fail_test.v',
		'discovery/multiwindow_fail_test.v', 'discovery/multiwindow/fail_test.v'] {
		write_selection_fixture(path, failing)
	}
	host_arch := pref.host_arch()
	other_arch := if host_arch == 'amd64' { 'arm64' } else { 'amd64' }
	write_selection_fixture('directory space.with.dots/host_test.${host_arch}.v', passing)
	write_selection_fixture('incompatible/arch_test.${other_arch}.v', failing)
	write_selection_fixture('target_arch/invalid_test.${other_arch}.v',
		'fn test_target_selected() { assert VTEST_TARGET_ARCH_DISCOVERY_MARKER }\n')
	write_selection_fixture('incompatible/backend_test.wasm.v', failing)
	other_os := selection_other_os()
	write_selection_fixture('incompatible/os_${other_os}_test.v', failing)
	write_selection_fixture('incompatible/os_${other_os}_test.c.v', failing)
	write_selection_fixture('constraints/multiwindow_test.v',
		'// vtest build: selection_missing_define?\n' + failing)
	os.setenv('GITHUB_ACTIONS', 'true', true)
	os.chdir(selection_root)!
	os.write_file(os.join_path(selection_root, '.gitignore'), '*.exe\n*.executed\n')!
	os.exec_opt(['git', 'init', '-q'])!
	os.exec_opt(['git', 'add', '.'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', 'commit',
		'-q', '-m', 'fixtures'])!
}

fn selection_other_os() string {
	return if os.user_os() == 'windows' { 'linux' } else { 'windows' }
}

fn testsuite_end() {
	os.chdir(selection_original_cwd) or { panic(err) }
	os.rmdir_all(selection_root) or {}
}

fn run_selection(args []string) os.Result {
	for marker in os.walk_ext(selection_root, '.executed') {
		os.rm(marker) or { panic(err) }
	}
	mut all_args := ['-gc', 'none']
	all_args << args
	return cmdexec.run_with_timeout(selection_tool, all_args, 60_000)
}

fn assert_selection_summary(result os.Result, exit_code int, expected string) {
	assert result.exit_code == exit_code, result.output
	summaries := result.output.split_into_lines().map(it.trim_space()).filter(it.starts_with('Summary for all V _test.v files:'))
	assert summaries.len == 1, result.output
	assert summaries[0].starts_with('Summary for all V _test.v files: ${expected}.'), result.output
	// A successful compiler exit alone must not count as execution. Every passing
	// fixture writes its own marker from inside test_selected.
	mut expected_passes := 0
	for part in expected.split(', ') {
		if part.ends_with(' passed') {
			expected_passes = part.all_before(' ').int()
		}
	}
	markers := os.walk_ext(selection_root, '.executed')
	assert markers.len == expected_passes, '${result.output}\nExecuted fixtures: ${markers}'
}

fn test_explicit_multiwindow_files_are_not_quarantined_on_ci() {
	for path in ['explicit/multiwindow_pass_test.v', 'explicit/multiwindow/pass_test.v',
		'explicit/multiwindow_pass_test.c.v'] {
		result := run_selection(['test', path])
		assert_selection_summary(result, 0, '1 passed, 1 total')
	}
}

fn test_explicit_multiwindow_failures_are_not_reported_as_skips() {
	for path in ['explicit/multiwindow_fail_test.v', 'explicit/multiwindow/fail_test.v'] {
		for filtered in [false, true] {
			mut args := ['test']
			if filtered {
				args << ['-run-only', 'test_selected']
			}
			args << path
			result := run_selection(args)
			assert_selection_summary(result, 1, '1 failed, 1 total')
			assert result.output.split_into_lines().any(it.trim_space() == selection_failure_marker), result.output
		}
	}
}

fn test_multiwindow_define_does_not_skip_unrelated_tests() {
	for path in ['ordinary/pass_test.v', 'ordinary'] {
		result := run_selection(['-d', 'gg_multiwindow', 'test', path])
		assert_selection_summary(result, 0, '1 passed, 1 total')
	}
	old_vflags := os.getenv_opt('VFLAGS')
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		} else {
			os.unsetenv('VFLAGS')
		}
	}
	os.setenv('VFLAGS', os.getenv('VFLAGS') + ' -d gg_multiwindow', true)
	for path in ['ordinary', 'explicit/multiwindow_pass_test.v'] {
		result := run_selection(['test', path])
		assert_selection_summary(result, 0, '1 passed, 1 total')
	}
}

fn test_recursive_ci_discovery_keeps_the_multiwindow_quarantine() {
	result := run_selection(['test', 'discovery'])
	assert_selection_summary(result, 0, '1 passed, 2 skipped, 3 total')
	assert !result.output.split_into_lines().any(it.trim_space() == selection_failure_marker), result.output
}

fn test_explicit_and_discovered_paths_keep_independent_selection() {
	result := run_selection(['test', 'discovery', 'explicit/multiwindow_pass_test.v'])
	assert_selection_summary(result, 0, '2 passed, 2 skipped, 4 total')
}

fn test_non_ci_directory_discovery_is_unchanged() {
	os.setenv('GITHUB_ACTIONS', 'false', true)
	defer {
		os.setenv('GITHUB_ACTIONS', 'true', true)
	}
	result := run_selection(['test', 'non_ci'])
	assert_selection_summary(result, 0, '1 passed, 1 total')
}

fn test_architecture_suffix_ignores_dots_in_the_parent_path() {
	host_arch := pref.host_arch()
	for path in ['directory space.with.dots/host_test.${host_arch}.v',
		'./directory space.with.dots/host_test.${host_arch}.v',
		os.join_path(selection_root, 'directory space.with.dots', 'host_test.${host_arch}.v'),
		'./directory space.with.dots'] {
		result := run_selection(['test', path])
		assert_selection_summary(result, 0, '1 passed, 1 total')
	}
}

fn test_architecture_suffix_is_discovered_from_the_current_directory() {
	os.chdir(os.join_path(selection_root, 'directory space.with.dots'))!
	defer {
		os.chdir(selection_root) or { panic(err) }
	}
	result := run_selection(['test', '.'])
	assert_selection_summary(result, 0, '1 passed, 1 total')
}

fn test_explicit_incompatible_architecture_and_backend_still_skip() {
	other_arch := if pref.host_arch() == 'amd64' { 'arm64' } else { 'amd64' }
	for path in ['incompatible/arch_test.${other_arch}.v', 'incompatible/backend_test.wasm.v'] {
		result := run_selection(['test', os.join_path(selection_root, path)])
		assert_selection_summary(result, 0, '1 skipped, 1 total')
	}
}

fn test_explicit_other_os_suffix_skips_v_and_c_v_files() {
	other_os := selection_other_os()
	for path in ['incompatible/os_${other_os}_test.v', 'incompatible/os_${other_os}_test.c.v'] {
		result := run_selection(['test', os.join_path(selection_root, path)])
		assert_selection_summary(result, 0, '1 skipped, 1 total')
		assert !result.output.split_into_lines().any(it.trim_space() == selection_failure_marker), result.output
	}
}

fn test_explicit_multiwindow_build_constraints_still_apply() {
	result := run_selection(['test', 'constraints/multiwindow_test.v'])
	assert_selection_summary(result, 0, '1 skipped, 1 total')
	assert !result.output.split_into_lines().any(it.trim_space() == selection_failure_marker), result.output
}

fn test_architecture_suffix_uses_the_requested_target() {
	other_arch := if pref.host_arch() == 'amd64' { 'arm64' } else { 'amd64' }
	// A checker error proves that discovery selected the file without requiring
	// an installed cross compiler or an emulator for the requested architecture.
	for prefix in [['-arch', other_arch], ['-arch', pref.host_arch(), '-arch', other_arch],
		['-cflags', '-arch', '-cflags', pref.host_arch(), '-arch', other_arch]] {
		for path in ['target_arch/invalid_test.${other_arch}.v', 'target_arch'] {
			mut args := prefix.clone()
			args << ['test', path]
			result := run_selection(args)
			assert_selection_summary(result, 1, '1 failed, 1 total')
			assert result.output.contains('VTEST_TARGET_ARCH_DISCOVERY_MARKER'), result.output
		}
	}
}

fn test_architecture_suffix_uses_the_vflags_target() {
	other_arch := if pref.host_arch() == 'amd64' { 'arm64' } else { 'amd64' }
	old_vflags := os.getenv_opt('VFLAGS')
	defer {
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		} else {
			os.unsetenv('VFLAGS')
		}
	}
	os.setenv('VFLAGS', '-arch ${other_arch}', true)
	result := run_selection(['test', 'target_arch/invalid_test.${other_arch}.v'])
	assert_selection_summary(result, 1, '1 failed, 1 total')
	assert result.output.contains('VTEST_TARGET_ARCH_DISCOVERY_MARKER'), result.output
	// Explicit arguments override the environment just as compilation does.
	incompatible := run_selection(['-arch', pref.host_arch(), 'test',
		'target_arch/invalid_test.${other_arch}.v'])
	assert_selection_summary(incompatible, 0, '1 skipped, 1 total')
}

fn test_changed_runs_only_affected_tests() {
	os.chdir(selection_root)!
	content := "import os\nfn test_selected() { os.write_file(@FILE + '.executed', 'passed')!; assert true }\n"
	write_selection_fixture('changed/one_test.v', content)
	write_selection_fixture('changed/two_test.v', content)
	os.exec_opt(['git', 'add', 'changed'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', 'commit',
		'-q', '-m', 'changed fixtures'])!
	os.write_file(os.join_path(selection_root, 'changed', 'one_test.v'), content + '// modified\n')!
	result := run_selection(['test', '--changed', 'changed'])
	assert_selection_summary(result, 0, '1 passed, 1 total')
}

// `--changed-path` selects affected tests without needing a Git checkout.
fn test_changed_path_selects_without_git() {
	root := os.join_path(os.vtmp_dir(), 'vtest.changed_path.${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'lib'))!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'v.mod'), "name: 'explicit'\nversion: '0.1.0'\n")!
	lib := os.join_path(root, 'lib', 'lib.v')
	os.write_file(lib, 'module lib\n\npub fn value() int { return 1 }\n')!
	passing := "import os\nimport lib\nfn test_selected() { assert lib.value() == 1; os.write_file(@FILE + '.executed', 'passed')! }\n"
	other := "import os\nfn test_other() { os.write_file(@FILE + '.executed', 'passed')! }\n"
	os.write_file(os.join_path(root, 'a_test.v'), passing)!
	os.write_file(os.join_path(root, 'b_test.v'), other)!
	result := run_selection(['test', '--changed-path', lib, root])
	assert result.exit_code == 0, result.output
	assert result.output.contains('1 passed, 1 total'), result.output
	assert os.is_file(os.join_path(root, 'a_test.v.executed')), result.output
	assert !os.is_file(os.join_path(root, 'b_test.v.executed')), result.output
}

// `--dry-run` lists the selected tests without compiling or executing them.
fn test_dry_run_lists_selection_without_running() {
	os.chdir(selection_root)!
	result := run_selection(['test', '--dry-run', 'explicit/multiwindow_fail_test.v'])
	assert result.exit_code == 0, result.output
	assert result.output.replace('\\', '/').contains('explicit/multiwindow_fail_test.v'), result.output
	assert !result.output.contains(selection_failure_marker), result.output
	assert os.walk_ext(selection_root, '.executed').len == 0, result.output
}

// run_dry_selection runs `v test --dry-run` and returns the lines of its stdout, and its stderr.
fn run_dry_selection(args []string) ([]string, string) {
	mut all_args := ['-gc', 'none', 'test', '--dry-run']
	all_args << args
	mut process := os.new_process(selection_tool)
	defer { process.close() }
	process.set_args(all_args)
	process.set_redirect_stdio()
	process.run()
	process.wait()
	stdout := process.stdout_slurp()
	stderr := process.stderr_slurp()
	assert process.code == 0, '${stdout}\n${stderr}'
	return stdout.replace('\\', '/').split_into_lines(), stderr
}

// A file that a real run reports as skipped is not in the list.
fn test_dry_run_skips_incompatible_files() {
	os.chdir(selection_root)!
	paths, _ := run_dry_selection(['incompatible', 'constraints/multiwindow_test.v', 'ordinary'])
	assert paths == ['ordinary/pass_test.v']
	skipped := run_selection(['test', 'incompatible', 'constraints/multiwindow_test.v'])
	assert_selection_summary(skipped, 0, '5 skipped, 5 total')
}

fn test_dry_run_leaves_out_tests_that_a_resume_skips() {
	os.chdir(selection_root)!
	resume_dir := os.join_path(selection_root, 'progress')
	os.setenv('VTEST_RESUME_DIR', resume_dir, true)
	defer { os.unsetenv('VTEST_RESUME_DIR') }
	args := ['explicit/multiwindow_fail_test.v', 'ordinary/pass_test.v']
	all, _ := run_dry_selection(args)
	assert all == args
	assert !os.exists(resume_dir)
	mut real_args := ['test']
	real_args << args
	assert_selection_summary(run_selection(real_args), 1, '1 failed, 1 passed, 2 total')
	pending, _ := run_dry_selection(args)
	assert pending == ['explicit/multiwindow_fail_test.v']
}

// A dry run neither removes verdicts nor touches the list of failed files, and only the
// selected paths are on its stdout.
fn test_dry_run_with_cache_changes_nothing() {
	os.chdir(selection_root)!
	cache_dir := os.join_path(selection_root, 'dry verdicts')
	failed_list := os.join_path(selection_root, 'failed.txt')
	cached := run_selection(['test', '--cache=${cache_dir}', 'ordinary/pass_test.v'])
	assert_selection_summary(cached, 0, '1 passed, 1 total')
	verdicts := os.walk_ext(cache_dir, '.verdict')
	assert verdicts.len == 1
	os.write_file(failed_list, 'earlier_test.v\n')!
	os.setenv('VTEST_FAILED_LIST', failed_list, true)
	defer { os.unsetenv('VTEST_FAILED_LIST') }

	refreshed, _ := run_dry_selection(['--cache=${cache_dir}', '--cache-refresh', 'ordinary/pass_test.v'])
	assert refreshed == ['ordinary/pass_test.v']
	assert os.walk_ext(cache_dir, '.verdict') == verdicts

	hit, notes := run_dry_selection(['--cache=${cache_dir}', 'ordinary/pass_test.v'])
	assert hit == []
	assert notes.contains('cache: 1 test file(s) passed from cache'), notes
	assert os.read_file(failed_list)! == 'earlier_test.v\n'
}

fn test_dry_run_prints_only_paths_to_stdout() {
	os.chdir(selection_root)!
	os.setenv('VTEST_KEEP_SESSION', '1', true)
	defer { os.unsetenv('VTEST_KEEP_SESSION') }
	paths, notes := run_dry_selection(['-v', '-run-only', 'test_selected', 'ordinary'])
	assert paths == ['ordinary/pass_test.v']
	assert notes.contains('> compiling path: '), notes
	assert notes.contains('> vtmp_dir: '), notes
}

fn test_changed_path_requires_a_value() {
	os.chdir(selection_root)!
	for args in [['--changed-path='], ['--changed-path', ''], ['--changed-path', '--dry-run'],
		['--changed-path', '-v'], ['ordinary', '--changed-path']] {
		mut all_args := ['test']
		all_args << args
		if args[0] != 'ordinary' {
			all_args << 'ordinary'
		}
		result := run_selection(all_args)
		assert result.exit_code == 2, '${args}: ${result.output}'
		assert result.output.contains('`--changed-path` requires a value'), result.output
		assert os.walk_ext(selection_root, '.executed').len == 0, result.output
	}
	// The `=` form can name a file that looks like an option.
	paths, _ := run_dry_selection(['--changed-path=-x/deleted.v', 'ordinary'])
	assert paths == []
}

fn test_changed_path_explains_paths_without_v_sources() {
	os.chdir(selection_root)!
	write_selection_fixture('assets/page.html', '<p></p>\n')
	from_dir, dir_notes := run_dry_selection(['--changed-path', 'assets', 'ordinary'])
	assert from_dir == []
	assert dir_notes.contains('the directory `assets` has no V source files'), dir_notes
	assert !dir_notes.contains('No files changed'), dir_notes
	from_file, file_notes := run_dry_selection(['--changed-path', 'assets/page.html', 'ordinary'])
	assert from_file == []
	assert file_notes.contains('`assets/page.html` is not a V source file'), file_notes
}

// The compiler prints resolved paths, so both the changed paths and the tests can be named
// through a link, also when the changed file is deleted.
fn test_changed_path_follows_symlinks() {
	$if windows {
		return
	}
	os.chdir(selection_root)!
	write_selection_fixture('linked/project/v.mod', "Module { name: 'linked' }\n")
	write_selection_fixture('linked/project/lib/lib.v',
		'module lib\n\npub fn value() int { return 1 }\n')
	write_selection_fixture('linked/project/a_test.v',
		'import lib\n\nfn test_lib() { assert lib.value() == 1 }\n')
	write_selection_fixture('linked/project/b_test.v', 'fn test_other() { assert true }\n')
	os.symlink('project', 'linked/link')!
	for folder in ['linked/project', 'linked/link'] {
		for changed in ['linked/project', 'linked/link'] {
			for name in ['lib/lib.v', 'lib', 'lib/deleted.v'] {
				for path in ['${changed}/${name}', os.join_path(selection_root, changed, name)] {
					paths, notes := run_dry_selection(['--changed-path', path, folder])
					assert paths == ['${folder}/a_test.v'], '${path}: ${notes}'
				}
			}
			own, notes := run_dry_selection(['--changed-path', '${changed}/b_test.v', folder])
			assert own == ['${folder}/b_test.v'], notes
		}
	}
}

const cone_batch_stub_source = 'module main\nimport os\nfn main() {\n' +
	'\targs := os.args[1..]\n' +
	'\tif args.len > 0 && args[0] == "-print-v-files-manifest" {\n' +
	'\t\tmut f := os.open_file(os.getenv("VTEST_CONE_LOG"), "a")!\n' +
	'\t\tf.write_string("manifest\\n")!\n' +
	'\t\tf.close()\n' +
	'\t} else if args.len > 0 && args[0] == "-print-v-files" {\n' +
	'\t\tmut f := os.open_file(os.getenv("VTEST_CONE_LOG"), "a")!\n' +
	'\t\tf.write_string("exact\\n")!\n' +
	'\t\tf.close()\n' +
	'\t}\n' +
	'\treal := os.getenv("VTEST_REAL_VEXE")\n' +
	'\tmut cmd := [real]\n' +
	'\tcmd << args\n' +
	'\tres := os.exec(cmd)\n' +
	'\tif res.output != "" { print(res.output) }\n' +
	'\texit(res.exit_code)\n}\n'

// start_cone_log makes the runner use a compiler that notes each question for cones.
fn start_cone_log() ! {
	stub := os.join_path(selection_root, 'cone_batch_stub.exe')
	if !os.is_file(stub) {
		stub_src := os.join_path(selection_root, 'cone_batch_stub.v')
		os.write_file(stub_src, cone_batch_stub_source)!
		build := cmdexec.run_with_timeout(@VEXE, ['-cc', 'tcc', '-o', stub, stub_src], 180_000)
		assert build.exit_code == 0, build.output
		write_selection_fixture('cmd/tools/testing/output_normal.v', 'module testing\n')
	}
	os.setenv('VEXE', stub, true)
	os.setenv('VTEST_CONE_LOG', os.join_path(selection_root, 'cone_batch_calls.log'), true)
	os.setenv('VTEST_REAL_VEXE', @VEXE, true)
}

fn stop_cone_log() {
	os.setenv('VEXE', @VEXE, true)
	os.unsetenv('VTEST_CONE_LOG')
	os.unsetenv('VTEST_REAL_VEXE')
}

// take_cone_calls returns the questions for cones since the last call, and forgets them.
fn take_cone_calls() []string {
	log := os.join_path(selection_root, 'cone_batch_calls.log')
	calls := os.read_file(log) or { return [] }
	os.rm(log) or { panic(err) }
	return calls.split_into_lines().filter(it != '')
}

// `--fast-cones` asks for all cones in one compiler invocation.
fn test_fast_cones_uses_one_manifest_call() {
	os.chdir(selection_root)!
	write_selection_fixture('fastcone/lib/lib.v', 'module lib\n\npub fn value() int { return 1 }\n')
	write_selection_fixture('fastcone/a_test.v',
		'import lib\n\nfn test_a() { assert lib.value() == 1 }\n')
	write_selection_fixture('fastcone/b_test.v', 'fn test_b() { assert true }\n')
	// The batch has no cone for this one, which must cost one exact call and no more.
	write_selection_fixture('fastcone/c_test.v',
		'\$if !always_absent ? {\n} \$else {\n\timport no_such_module\n}\n\nfn test_c() { assert true }\n')
	start_cone_log()!
	defer { stop_cone_log() }
	cache_dir := os.join_path(selection_root, 'fastcone verdicts')
	result := run_selection(['test', '--fast-cones', '--cache=${cache_dir}', 'fastcone'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('3 passed, 3 total'), result.output
	calls := take_cone_calls()
	assert calls == ['manifest', 'exact'], calls.str()
}

// The batch serves `--changed-path` with and without links in the paths, like the exact cones.
fn test_fast_cones_serve_changed_path() {
	os.chdir(selection_root)!
	write_cone_project('conepath/project')
	mut names := ['conepath/project']
	$if !windows {
		os.symlink('project', 'conepath/link')!
		names << 'conepath/link'
	}
	start_cone_log()!
	defer { stop_cone_log() }
	for folder in names {
		for changed in names {
			for name, test in {
				'deep/deep.v':    'indirect_test.v'
				'deep':           'indirect_test.v'
				'deep/deleted.v': 'indirect_test.v'
				'own/own.v':      'own/own_test.v'
				'alone_test.v':   'alone_test.v'
			} {
				args := ['--changed-path', '${changed}/${name}', folder]
				exact, exact_notes := run_dry_selection(args)
				assert exact == ['${folder}/${test}'], '${args}: ${exact_notes}'
				assert 'manifest' !in take_cone_calls()
				batch, notes := run_dry_selection(['--fast-cones', ...args])
				assert batch == exact, '${args}: ${notes}'
				calls := take_cone_calls()
				assert calls == ['manifest'], '${args}: ${calls}'
			}
		}
	}
	// Without a changed file there is no cone to ask for.
	write_selection_fixture('conepath/assets/page.html', '<p></p>\n')
	paths, _ := run_dry_selection(['--fast-cones', '--changed-path', 'conepath/assets', names[0]])
	assert paths == []
	assert take_cone_calls() == []
}

// The notes about a batch without answers go to stderr, and nothing stays behind.
fn test_fast_cones_dry_run_prints_only_paths_and_changes_nothing() {
	os.chdir(selection_root)!
	write_cone_project('conedry')
	cache_dir := os.join_path(selection_root, 'dry cone verdicts')
	args := ['--fast-cones', '--cache=${cache_dir}', '--changed-path', 'conedry/deep/deep.v', 'conedry']
	old_vtmp := os.getenv('VTMP')
	old_vflags := os.getenv_opt('VFLAGS')
	vtmp := os.join_path(selection_root, 'dry vtmp')
	os.mkdir_all(vtmp)!
	os.setenv('VTMP', vtmp, true)
	defer {
		os.setenv('VTMP', old_vtmp, true)
		if old_vtmp == '' {
			os.unsetenv('VTMP')
		}
		if value := old_vflags {
			os.setenv('VFLAGS', value, true)
		} else {
			os.unsetenv('VFLAGS')
		}
	}
	paths, notes := run_dry_selection(args)
	assert paths == ['conedry/indirect_test.v']
	assert !notes.contains('--fast-cones:'), notes
	// The batch refuses call tracing, so every cone is an exact one.
	os.setenv('VFLAGS', '${old_vflags or { '' }} -trace-calls'.trim_space(), true)
	refused, reason := run_dry_selection(args)
	assert refused == paths
	assert reason.contains('--fast-cones:'), reason
	assert reason.contains('falling back to exact cones'), reason
	assert !os.exists(cache_dir)
	left := os.walk_ext(vtmp, '.txt').filter(os.file_name(it).starts_with('vtest_cones'))
	assert left == []
}

// write_cone_project writes three tests: one that reaches `deep` through another module, one
// inside a module, and one that depends on neither.
fn write_cone_project(dir string) {
	marked := "{ os.write_file(@FILE + '.executed', 'passed')!; assert value() == 1 }\n"
	write_selection_fixture('${dir}/v.mod', "Module {\n\tname: 'cones'\n}\n")
	write_selection_fixture('${dir}/deep/deep.v',
		'module deep\n\npub fn value() int { return 1 }\n')
	write_selection_fixture('${dir}/near/near.v',
		'module near\n\nimport deep\n\npub fn value() int { return deep.value() }\n')
	write_selection_fixture('${dir}/own/own.v', 'module own\n\nfn value() int { return 1 }\n')
	write_selection_fixture('${dir}/indirect_test.v',
		'import os\nimport near\n\nfn value() int { return near.value() }\n\nfn test_indirect() ' + marked)
	write_selection_fixture('${dir}/own/own_test.v',
		'module own\n\nimport os\n\nfn test_inside() ' + marked)
	write_selection_fixture('${dir}/alone_test.v',
		'import os\n\nfn value() int { return 1 }\n\nfn test_alone() ' + marked)
}

// A pass must not be reused, and a test not be left out, when a file changed that the test
// only reaches through another module, or that is a part of its own module.
fn test_fast_cones_rerun_tests_after_a_dependency_changed() {
	os.chdir(selection_root)!
	write_cone_project('conecache')
	cache_dir := os.join_path(selection_root, 'cone verdicts')
	args := ['test', '--fast-cones', '--cache=${cache_dir}', 'conecache']
	assert_selection_summary(run_selection(args), 0, '3 passed, 3 total')
	again := run_selection(args)
	assert again.exit_code == 0, again.output
	assert again.output.contains('cache: 3 test file(s) passed from cache'), again.output
	for changed in [
		['deep/deep.v', 'pub fn value() int { return 2 }', 'indirect_test.v'],
		['own/own.v', 'fn value() int { return 2 }', 'own_test.v'],
	] {
		path := os.join_path(selection_root, 'conecache', changed[0])
		original := os.read_file(path)!
		os.write_file(path, original.all_before('\n') + '\n\n' + changed[1] + '\n')!
		result := run_selection(args)
		os.write_file(path, original)!
		assert result.exit_code == 1, '${changed[0]}: ${result.output}'
		assert result.output.contains(changed[2]), result.output
		assert result.output.contains('cache: 2 test file(s) passed from cache'), result.output
		assert result.output.contains('1 failed, 1 total'), result.output
	}
}

fn test_fast_cones_select_tests_of_a_changed_dependency() {
	os.chdir(selection_root)!
	write_cone_project('conechanged')
	os.exec_opt(['git', 'add', '.'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', 'commit',
		'-q', '-m', 'cone fixtures'])!
	args := ['test', '--fast-cones', '--changed', 'conechanged']
	for changed in [['deep/deep.v', 'indirect_test.v'], ['own/own.v', 'own/own_test.v']] {
		path := os.join_path(selection_root, 'conechanged', changed[0])
		original := os.read_file(path)!
		os.write_file(path, original + '\n// changed\n')!
		result := run_selection(args)
		os.write_file(path, original)!
		assert_selection_summary(result, 0, '1 passed, 1 total')
		assert os.is_file(os.join_path(selection_root, 'conechanged', changed[1] + '.executed')), result.output
	}
}

fn test_cache_skips_a_passing_test_on_the_second_run() {
	os.chdir(selection_root)!
	cache_dir := os.join_path(selection_root, 'verdict cache')
	first := run_selection(['test', '--cache=${cache_dir}', 'ordinary/pass_test.v'])
	assert_selection_summary(first, 0, '1 passed, 1 total')
	second := run_selection(['test', '--cache=${cache_dir}', 'ordinary/pass_test.v'])
	assert second.exit_code == 0, second.output
	assert second.output.contains('cache: 1 test file(s) passed from cache'), second.output
}

fn test_cache_only_records_selected_passing_files() {
	os.chdir(selection_root)!
	cache_dir := os.join_path(selection_root, 'filtered verdicts')
	args := ['test', '--cache=${cache_dir}', 'ordinary/pass_test.v', 'explicit/multiwindow_fail_test.v']
	os.setenv('VTEST_ONLY', 'ordinary', true)
	first := run_selection(args)
	os.unsetenv('VTEST_ONLY')
	assert_selection_summary(first, 0, '1 passed, 1 total')
	second := run_selection(args)
	assert second.exit_code == 1, second.output
	assert second.output.contains(selection_failure_marker), second.output
}

fn test_cache_does_not_record_constraint_skips() {
	os.chdir(selection_root)!
	cache_dir := os.join_path(selection_root, 'skipped verdicts')
	os.mkdir_all(cache_dir)!
	result := run_selection(['test', '--cache=${cache_dir}', 'constraints/multiwindow_test.v'])
	assert_selection_summary(result, 0, '1 skipped, 1 total')
	assert os.walk_ext(cache_dir, '.verdict').len == 0
}

// A pass is reused only under the same execution mode, however that mode is spelled.
// Dry runs show what the cache would skip without building the test again.
fn test_cache_is_not_shared_between_execution_modes() {
	os.chdir(selection_root)!
	names := ['VTEST_TIMEOUT', 'VTEST_RUN_TIMEOUT', 'VTEST_RETRY_TIMEOUT', 'VTEST_NO_BATCH',
		'VTEST_BATCH_SIZE', 'VTEST_MODULE_BATCH_SIZE', 'VTEST_NOCACHE', 'VTEST_NO_SHARED_V3',
		'VTEST_FAIL_FAST']
	mut saved := map[string]string{}
	for name in names {
		if value := os.getenv_opt(name) {
			saved[name] = value
		}
		os.unsetenv(name)
	}
	defer {
		for name in names {
			if name in saved {
				os.setenv(name, saved[name], true)
			} else {
				os.unsetenv(name)
			}
		}
	}
	test_file := 'ordinary/pass_test.v'
	cache_arg := '--cache=' + os.join_path(selection_root, 'mode verdicts')
	first := run_selection(['test', cache_arg, test_file])
	assert_selection_summary(first, 0, '1 passed, 1 total')
	default_timeout := testing.default_test_timeout_s.str()
	for reused, modes in {
		'yes': [
			[''],
			['', '-timeout', default_timeout],
			['VTEST_TIMEOUT=${default_timeout}'],
			['VTEST_RUN_TIMEOUT=${default_timeout}'],
			['VTEST_TIMEOUT=1', '-timeout', default_timeout],
			['VTEST_NO_BATCH=0'],
			['VTEST_FAIL_FAST=1'],
		]
		'no':  [
			['', '-timeout', '1'],
			['VTEST_TIMEOUT=1'],
			['VTEST_RUN_TIMEOUT=1'],
			['', '-retry-timeouts'],
			['VTEST_RETRY_TIMEOUT=1'],
			['VTEST_NO_BATCH=1'],
		]
	} {
		for mode in modes {
			name, value := mode[0].split_once('=') or { '', '' }
			if name != '' {
				os.setenv(name, value, true)
			}
			mut args := mode[1..].clone()
			args << [cache_arg, test_file]
			paths, notes := run_dry_selection(args)
			if name != '' {
				os.unsetenv(name)
			}
			expected := if reused == 'yes' { []string{} } else { [test_file] }
			assert paths == expected, '${mode}: ${notes}'
		}
	}
}

const cone_stub_source = 'module main\nimport os\nfn main() {\n' +
	'\targs := os.args[1..]\n' +
	'\tif args.len > 0 && args[0] == "-print-v-files" {\n' +
	'\t\tlog := os.getenv("VTEST_CONE_LOG")\n' +
	'\t\tif log != "" {\n' +
	'\t\t\tmut f := os.open_file(log, "a")!\n' +
	'\t\t\tf.write_string(args.last() + "\\n")!\n' +
	'\t\t\tf.close()\n' +
	'\t\t}\n' +
	'\t}\n' +
	'\treal := os.getenv("VTEST_REAL_VEXE")\n' +
	'\tmut cmd := [real]\n' +
	'\tcmd << args\n' +
	'\tres := os.exec(cmd)\n' +
	'\tif res.output != "" { print(res.output) }\n' +
	'\texit(res.exit_code)\n}\n'

// `--changed --cache` must compute each test file's dependency cone only once.
fn test_changed_and_cache_compute_each_cone_once() {
	os.chdir(selection_root)!
	os.exec_opt(['git', 'config', 'core.autocrlf', 'false'])!
	ext := $if windows { '.exe' } $else { '' }
	stub := os.join_path(selection_root, 'cone_stub' + ext)
	stub_src := os.join_path(selection_root, 'cone_stub.v')
	os.write_file(stub_src, cone_stub_source)!
	build := cmdexec.run_with_timeout(@VEXE, ['-cc', 'tcc', '-o', stub, stub_src], 180_000)
	assert build.exit_code == 0, build.output
	runner_file := os.join_path(selection_root, 'cmd/tools/testing/output_normal.v')
	os.mkdir_all(os.dir(runner_file))!
	os.write_file(runner_file, 'module testing\n')!
	write_selection_fixture('cone/lib/lib.v', 'module lib\n\npub fn value() int { return 1 }\n')
	write_selection_fixture('cone/a_test.v',
		'import lib\n\nfn test_a() { assert lib.value() >= 1 }\n')
	write_selection_fixture('cone/b_test.v',
		'import lib\n\nfn test_b() { assert lib.value() >= 1 }\n')
	os.exec_opt(['git', 'add', 'cone'])!
	os.exec_opt(['git', '-c', 'user.email=test@example.com', '-c', 'user.name=test', 'commit',
		'-q', '-m', 'cone fixtures'])!
	write_selection_fixture('cone/lib/lib.v', 'module lib\n\npub fn value() int { return 2 }\n')
	log := os.join_path(selection_root, 'cone_calls.log')
	os.rm(log) or {}
	saved_vexe := os.getenv('VEXE')
	saved_log := os.getenv_opt('VTEST_CONE_LOG') or { '' }
	saved_real := os.getenv_opt('VTEST_REAL_VEXE') or { '' }
	defer {
		os.setenv('VEXE', saved_vexe, true)
		os.setenv('VTEST_CONE_LOG', saved_log, true)
		os.setenv('VTEST_REAL_VEXE', saved_real, true)
	}
	os.setenv('VEXE', stub, true)
	os.setenv('VTEST_CONE_LOG', log, true)
	os.setenv('VTEST_REAL_VEXE', @VEXE, true)
	cache_dir := os.join_path(selection_root, 'cone verdicts')
	result := run_selection(['test', '--changed', '--cache=${cache_dir}', 'cone'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('2 passed, 2 total'), result.output
	calls := os.read_file(log) or { panic(err) }.split_into_lines().filter(it != '')
	assert calls.len == 2, 'expected one -print-v-files call per test file, got: ${calls}'
}
