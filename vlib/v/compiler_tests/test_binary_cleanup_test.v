import arrays.parallel
import os
import time
import v.cmdexec
import v.tempname

fn binary_cleanup_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'test binary cleanup ${name} ${os.getpid()}')
	os.mkdir_all(root)!
	return root
}

fn binary_cleanup_source(body string) string {
	return 'import os
fn test_cleanup() {
	os.write_file("binary_path", os.executable())!
	assert os.is_file(os.executable())
	${body}
}
'
}

fn binary_cleanup_flags() []string {
	cc := $if windows { 'gcc' } $else { 'cc' }
	return ['-no-retry-compilation', '-memory-limit', '10G', '-cc', cc]
}

// Only -stats changes how v test runs the fixture. Keep the other flags on the
// fixture so these tests reuse the regular and -stats builds of the test runner.
fn binary_cleanup_fixture(source string, debug bool) string {
	mut flags := binary_cleanup_flags()
	if debug {
		flags << '-g'
	}
	return '// vtest vflags: ${flags.join(' ')}\n${source}'
}

fn binary_cleanup_compile(root string, args []string) os.Result {
	mut flags := if 'test' in args { []string{} } else { binary_cleanup_flags() }
	flags << args
	return cmdexec.run_in_merged_with_env(@VEXE, flags, root, {
		'VTMP': root
	})
}

struct BinaryCleanupJob {
	dir  string
	args []string
}

// Each compiler needs its own working directory, VTMP, and binary_path marker.
fn binary_cleanup_sample(root string, body string) !string {
	dir := os.join_path(root, tempname.unique_token())
	os.mkdir(dir)!
	os.write_file(os.join_path(dir, 'sample_test.v'), binary_cleanup_source(body))!
	return dir
}

fn binary_cleanup_batch(jobs []BinaryCleanupJob) []os.Result {
	return parallel.amap(jobs, fn (job BinaryCleanupJob) os.Result {
		return binary_cleanup_compile(job.dir, job.args)
	}, workers: 4)
}

fn test_implicit_test_binaries_are_removed_after_success_and_failure() {
	root := binary_cleanup_root('exit')!
	defer {
		os.rmdir_all(root) or {}
	}
	bodies := ['assert true', 'assert false', 'panic("cleanup panic")', 'exit(23)']
	mut jobs := []BinaryCleanupJob{}
	for body in bodies {
		dir := binary_cleanup_sample(root, body)!
		jobs << BinaryCleanupJob{dir, ['sample_test.v']}
	}
	for i, result in binary_cleanup_batch(jobs) {
		body := bodies[i]
		dir := jobs[i].dir
		source := os.join_path(dir, 'sample_test.v')
		marker := os.join_path(dir, 'binary_path')
		if body == 'assert true' {
			assert result.exit_code == 0, result.output
		} else if body == 'exit(23)' {
			assert result.exit_code == 23, result.output
		} else {
			assert result.exit_code != 0, result.output
		}
		binary := os.read_file(marker)!.trim_space()
		assert !os.exists(binary), 'test binary remains after ${body}: ${binary}'
		assert !os.exists(binary + '.dSYM')
		assert os.read_file(source)! == binary_cleanup_source(body)
		os.rm(marker)!
	}
}

fn test_implicit_test_binary_cleanup_with_run_stats_keepc_and_debug() {
	root := binary_cleanup_root('flags')!
	defer {
		os.rmdir_all(root) or {}
	}
	variants := [['-stats'], ['-keepc'], ['-g'], ['run'], ['-keepc', 'run'], ['crun']]
	mut jobs := []BinaryCleanupJob{}
	for flags in variants {
		dir := binary_cleanup_sample(root, 'assert false')!
		// A previous implicit test executable is still a compiler-owned artifact.
		os.write_file(os.join_path(dir, 'sample_test' + $if windows { '.exe' } $else { '' }),
			'old test artifact')!
		jobs << BinaryCleanupJob{dir, [...flags, 'sample_test.v']}
	}
	for i, result in binary_cleanup_batch(jobs) {
		flags := variants[i]
		dir := jobs[i].dir
		marker := os.join_path(dir, 'binary_path')
		assert result.exit_code != 0, result.output
		binary := os.read_file(marker)!.trim_space()
		assert !os.exists(binary), 'test binary remains with ${flags}: ${binary}'
		assert !os.exists(binary + '.dSYM')
		if '-keepc' in flags {
			assert os.ls(dir)!.any(it.ends_with('.tmp.c'))
		}
		os.rm(marker)!
	}
}

fn binary_cleanup_output(dir string) string {
	return os.join_path(dir, 'chosen output' + $if windows { '.exe' } $else { '' })
}

fn binary_cleanup_explicit_jobs(root string, body string, variants [][]string, skip_running bool) ![]BinaryCleanupJob {
	mut jobs := []BinaryCleanupJob{}
	for flags in variants {
		dir := binary_cleanup_sample(root, body)!
		mut args := []string{}
		if skip_running {
			args << '-skip-running'
		}
		args << ['-o', binary_cleanup_output(dir), ...flags, os.join_path(dir, 'sample_test.v')]
		jobs << BinaryCleanupJob{dir, args}
	}
	return jobs
}

fn test_compile_only_test_outputs_are_preserved() {
	root := binary_cleanup_root('explicit')!
	old_show_asserts := os.getenv_opt('VTEST_SHOW_ASSERTS')
	defer {
		if value := old_show_asserts {
			os.setenv('VTEST_SHOW_ASSERTS', value, true)
		} else {
			os.unsetenv('VTEST_SHOW_ASSERTS')
		}
		os.rmdir_all(root) or {}
	}
	variants := [[]string{}, ['-stats'], ['-stats', 'run'], ['-stats', 'crun']]
	for show_asserts in [false, true] {
		if show_asserts {
			os.setenv('VTEST_SHOW_ASSERTS', '1', true)
		} else {
			os.unsetenv('VTEST_SHOW_ASSERTS')
		}
		jobs := binary_cleanup_explicit_jobs(root, 'assert true', variants, true)!
		for i, build in binary_cleanup_batch(jobs) {
			flags := variants[i]
			dir := jobs[i].dir
			binary := binary_cleanup_output(dir)
			marker := os.join_path(dir, 'binary_path')
			assert build.exit_code == 0, build.output
			assert !os.exists(marker), 'compile-only test ran with ${flags}, show_asserts=${show_asserts}'
			assert os.is_file(binary)
			run := cmdexec.run_in(binary, [], dir)
			assert run.exit_code == 0, run.output
			assert os.read_file(marker)!.trim_space() == os.real_path(binary)
			os.rm(marker)!
		}
	}
}

fn test_directory_test_command_removes_implicit_binary() {
	root := binary_cleanup_root('directory')!
	defer {
		os.rmdir_all(root) or {}
	}
	fixture := binary_cleanup_fixture(binary_cleanup_source('assert true'), false)
	os.write_file(os.join_path(root, 'sample_test.v'), fixture)!
	result := binary_cleanup_compile(root, ['test', root])
	assert result.exit_code == 0, result.output
	binary := os.read_file(os.join_path(root, 'binary_path'))!.trim_space()
	assert !os.exists(binary), 'directory test binary remains: ${binary}'
}

fn test_executed_explicit_test_outputs_are_removed() {
	root := binary_cleanup_root('explicit run')!
	defer {
		os.rmdir_all(root) or {}
	}
	variants := [['-stats'], ['run'], ['-keepc', 'run'], ['crun']]
	for body in ['assert true', 'assert false'] {
		jobs := binary_cleanup_explicit_jobs(root, body, variants, false)!
		for i, result in binary_cleanup_batch(jobs) {
			dir := jobs[i].dir
			binary := binary_cleanup_output(dir)
			marker := os.join_path(dir, 'binary_path')
			assert (result.exit_code == 0) == (body == 'assert true'), result.output
			assert os.read_file(marker)!.trim_space() == os.join_path(os.real_path(dir),
				os.file_name(binary))
			assert !os.exists(binary), 'explicit test binary remains with ${variants[i]}: ${binary}'
			assert !os.exists(binary + '.dSYM')
			os.rm(marker)!
		}
	}
}

fn test_kept_test_sessions_remove_binaries_after_success_and_failure() {
	root := binary_cleanup_root('kept session')!
	old_keep_session := os.getenv_opt('VTEST_KEEP_SESSION')
	os.setenv('VTEST_KEEP_SESSION', '1', true)
	defer {
		if value := old_keep_session {
			os.setenv('VTEST_KEEP_SESSION', value, true)
		} else {
			os.unsetenv('VTEST_KEEP_SESSION')
		}
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'sample_test.v')
	marker := os.join_path(root, 'binary_path')
	for stats in [false, true] {
		args := if stats { ['-stats', 'test', source] } else { ['test', source] }
		for body in ['assert true', 'assert false', 'panic("cleanup panic")', 'exit(23)'] {
			os.write_file(source, binary_cleanup_fixture(binary_cleanup_source(body), stats))!
			result := binary_cleanup_compile(root, args)
			assert (result.exit_code == 0) == (body == 'assert true'), result.output
			binary := os.read_file(marker)!.trim_space()
			assert !os.exists(binary), 'kept session retains test binary: ${binary}'
			assert !os.exists(binary + '.dSYM')
			assert os.is_dir(os.dir(binary)), 'session artifacts should remain'
			os.rm(marker)!
		}
	}
}

// leaving_source is a test that leaves a copy of its own executable, and a text file, in VTMP.
fn leaving_source(body string) string {
	return 'import os
import time
fn test_leaving() {
	_ := time.now()
	os.write_file("session_path", os.vtmp_dir())!
	dir := os.join_path(os.vtmp_dir(), "left")
	os.mkdir_all(dir)!
	os.cp(os.executable(), os.join_path(dir, "program"))!
	os.write_file(os.join_path(dir, "notes.txt"), "notes")!
	os.write_file("ready", "")!
	${body}
}
'
}

fn test_programs_that_tests_compile_into_vtmp_are_removed() {
	root := binary_cleanup_root('left programs')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'leaving_test.v')
	for args in [['leaving_test.v'], ['run', 'leaving_test.v'], ['-stats', 'leaving_test.v'],
		['test', 'leaving_test.v']] {
		for body in ['assert true', 'assert false', 'exit(23)'] {
			os.write_file(source, binary_cleanup_fixture(leaving_source(body), false))!
			result := binary_cleanup_compile(root, args)
			assert (result.exit_code == 0) == (body == 'assert true'), result.output
			session := os.read_file(os.join_path(root, 'session_path'))!
			assert os.file_name(session).starts_with('tsession_'), session
			assert !os.exists(os.join_path(session, 'left', 'program')), '${args} ${body}'
			keeps_notes := args[0] == 'test' && body != 'assert true'
			assert os.exists(os.join_path(session, 'left', 'notes.txt')) == keeps_notes, '${args} ${body}'
			os.rmdir_all(session) or {}
		}
	}
}

fn test_interrupted_test_runs_remove_their_sessions() {
	$if windows {
		return
	}
	root := binary_cleanup_root('interrupted')!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'leaving_test.v'), leaving_source('time.sleep(60 * time.second)'))!
	for i, args in [['leaving_test.v'], ['test', 'leaving_test.v'], ['test', 'leaving_test.v']] {
		uncached_tool := i == 2
		os.rm(os.join_path(root, 'ready')) or {}
		mut process := os.new_process(@VEXE)
		process.set_args(args)
		process.set_work_folder(root)
		mut environment := os.environ()
		environment['VTMP'] = root
		if uncached_tool {
			environment['VTOOLS_NO_CACHE'] = '1'
		}
		process.set_environment(environment)
		process.use_pgroup = true
		process.run()
		ready_wait := time.new_stopwatch()
		for ready_wait.elapsed() < 60 * time.second {
			if os.exists(os.join_path(root, 'ready')) {
				break
			}
			time.sleep(time.millisecond)
		}
		assert os.exists(os.join_path(root, 'ready'))
		session := os.read_file(os.join_path(root, 'session_path'))!
		process.signal_term()
		process.wait()
		assert process.code != 0
		process.close()
		assert !os.exists(session), '${args} (uncached: ${uncached_tool}): ${session}'
		assert os.ls(root)!.all(!it.starts_with('.v-toolcache-stage-'))
	}
}
