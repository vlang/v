import os
import time
import v.cmdexec

const vexe = @VEXE
const timeout_root = os.join_path(os.vtmp_dir(), 'vtest_timeout_${os.getpid()}')

// The program the test starts that outlives it: `/bin/sleep 600`, and on Windows `PING.EXE -n 600
// 127.0.0.1`, which waits as long.
const child_program = $if windows { r'C:\Windows\System32\PING.EXE' } $else { '/bin/sleep' }
const child_args = $if windows { "['-n', '600', '127.0.0.1']" } $else { "['600']" }

// The test program: counts its runs in `runs.txt`, starts a child that outlives it, writes the
// child's pid to `child.pid`, and then hangs.
fn hanging_test_source() string {
	return "import os
import time

fn test_hangs_with_a_child_process() {
	mut runs := os.open_append(os.join_path(os.dir(@FILE), 'runs.txt'))!
	runs.write_string('x')!
	runs.close()
	mut child := os.new_process(r'${child_program}')
	child.set_args(${child_args})
	child.run()
	os.write_file(os.join_path(os.dir(@FILE), 'child.pid'), child.pid.str())!
	time.sleep(600 * time.second)
}
"
}

// A test that would pass if it were left alone for forty seconds: with a limit shorter than that
// it is a timeout, however often it is run again.
// The non-Windows stats test includes compilation in its timeout. Keep the fixture
// free of imports and mark each run so a slow compile cannot count as a timed-out test.
const slow_test_source = "fn test_passes_after_forty_seconds() {
	eprintln('starting long sleep')
	C.sleep(40)
}
"

fn testsuite_begin() {
	// Keep other suites' vtest builds out of our timed runs.
	os.setenv('VTOOLS_CACHE_DIR', os.join_path(timeout_root, 'tools'), true)
}

fn testsuite_end() {
	os.rmdir_all(timeout_root) or {}
}

fn new_hanging_test(name string) string {
	dir := os.join_path(timeout_root, name)
	os.mkdir_all(dir) or { panic(err) }
	file := os.join_path(dir, 'hang_test.v')
	os.write_file(file, hanging_test_source()) or { panic(err) }
	return file
}

// process_is_alive is false for a process that is gone, and (not on Windows) for one that is dead
// and waits to be reaped by its new parent (state Z), which a killed process tree leaves until
// init collects it. On Windows `tasklist` lists the process by pid or says that there is none.
fn process_is_alive(pid int) bool {
	$if windows {
		result := os.exec(['tasklist', '/fi', 'PID eq ${pid}', '/fo', 'csv', '/nh'])
		return result.output.contains('"${pid}"')
	} $else {
		result := os.exec(['ps', '-o', 'stat=', '-p', pid.str()])
		state := result.output.trim_space()
		return result.exit_code == 0 && state != '' && !state.starts_with('Z')
	}
}

fn run_v_test(args []string, env_timeout string) os.Result {
	return cmdexec.run_in_merged_with_env(vexe, ['-no-prod-options', '-silent', 'test', ...args], '', {
		'VCOLORS':             'never'
		'VJOBS':               '1'
		'VTEST_ONLY_FN':       ''
		'VTEST_TIMEOUT':       env_timeout
		'VTEST_RETRY_TIMEOUT': ''
	})
}

fn test_a_hanging_test_fails_by_name_within_the_limit() {
	file := new_hanging_test('limit_option')
	// A cold build of the test runner counts against the elapsed time too.
	sw := time.new_stopwatch()
	result := run_v_test(['-timeout', '3', file], '')
	elapsed := sw.elapsed()
	assert result.exit_code == 1, result.output
	assert result.output.contains('FAIL'), result.output
	assert result.output.contains('hang_test.v'), result.output
	assert result.output.contains('timed out after 3 s'), result.output
	// The compile takes a few seconds; the hang itself would take ten minutes.
	assert elapsed < 120 * time.second, '${elapsed}'
	// The run was not repeated: a test that printed nothing used to be retried.
	runs := os.read_file(os.join_path(os.dir(file), 'runs.txt'))!
	assert runs == 'x', 'the test ran ${runs.len} times'
	assert !result.output.contains('retrying'), result.output
	// Nothing of the process tree is left behind.
	child_pid := os.read_file(os.join_path(os.dir(file), 'child.pid'))!.int()
	assert child_pid > 0
	assert !process_is_alive(child_pid), 'the child ${child_pid} of the test is still running'
}

fn test_a_timeout_is_retried_only_when_asked_for() {
	// Overlap the two waits. Only the first runner gets its limit from the environment.
	env_file := new_hanging_test('limit_env')
	retry_file := new_hanging_test('retry_timeouts')
	env_worker := spawn run_v_test([env_file], '2')
	retry_worker := spawn run_v_test(['-timeout', '2', '-retry-timeouts', retry_file], '')
	env_result := env_worker.wait()
	retry_result := retry_worker.wait()

	assert env_result.exit_code == 1, env_result.output
	assert env_result.output.contains('timed out after 2 s'), env_result.output
	env_runs := os.read_file(os.join_path(os.dir(env_file), 'runs.txt'))!
	assert env_runs == 'x', env_result.output

	assert retry_result.exit_code == 1, retry_result.output
	assert retry_result.output.contains('timed out after 2 s'), retry_result.output
	runs := os.read_file(os.join_path(os.dir(retry_file), 'runs.txt'))!
	assert runs.len > 1, 'with -retry-timeouts the test ran ${runs.len} time'
}

// With `-stats` the test is compiled and run by one command, and its retries are that command
// again. They are under the limit as the first run is: a retry left to finish reported a test
// that timed out as passed (exit code 0). Both ways of asking for the retry are held to it.
fn test_a_stats_retry_is_under_the_limit_too() {
	$if windows {
		return
	}
	// Overlap the timeout waits, keeping the two retry settings local to each child.
	limit := '5'
	routes := ['flags', 'environment']
	mut files := []string{}
	for route in routes {
		dir := os.join_path(timeout_root, 'stats_retry_${route}')
		os.mkdir_all(dir)!
		file := os.join_path(dir, 'slow_test.v')
		os.write_file(file, slow_test_source)!
		files << file
	}
	sw := time.new_stopwatch()
	mut workers := []thread os.Result{}
	for i, route in routes {
		mut args := ['-no-prod-options', '-stats', '-silent', 'test']
		if route == 'flags' {
			args << ['-timeout', limit, '-retry-timeouts']
		}
		args << files[i]
		env := {
			'VCOLORS':             'never'
			'VJOBS':               '1'
			'VTEST_ONLY_FN':       ''
			'VTEST_TIMEOUT':       if route == 'environment' { limit } else { '' }
			'VTEST_RETRY_TIMEOUT': if route == 'environment' { '1' } else { '' }
		}
		workers << spawn cmdexec.run_in_merged_with_env(vexe, args, '', env)
	}
	for i, result in workers.wait() {
		route := routes[i]
		seconds := sw.elapsed().seconds()
		assert result.exit_code == 1, '${route}, after ${seconds:.0f} s:\n${result.output}'
		assert result.output.contains('timed out after ${limit} s'), '${route}:\n${result.output}'
		assert result.output.count('starting long sleep') == 2, '${route}:\n${result.output}'
	}
}

// A test with a module cache of its own is told where it is through the environment of its
// commands (`V3CACHE`, in the folder its executable is built in). The run under a limit is one
// of those commands, with `-stats` and without.
const own_cache_test_source = "import os

fn test_the_cache_is_this_tests_own() {
	cache := os.getenv('V3CACHE')
	assert os.file_name(cache) == 'v3cache', cache
	assert os.real_path(os.dir(cache)) == os.dir(os.executable()), cache + ' / ' + os.executable()
}
"

fn test_a_limited_run_gets_the_per_test_environment() {
	$if windows {
		return
	}
	modes := ['', '-stats']
	mut files := []string{}
	for mode in modes {
		dir := os.join_path(timeout_root, 'own_env${mode}')
		os.mkdir_all(dir)!
		file := os.join_path(dir, 'own_cache_test.v')
		os.write_file(file, own_cache_test_source)!
		files << file
	}
	mut workers := []thread os.Result{}
	for i, mode in modes {
		mut args := ['-no-prod-options']
		if mode != '' {
			args << mode
		}
		args << ['-silent', 'test', '-timeout', '120', files[i]]
		workers << spawn cmdexec.run_in_merged_with_env(vexe, args, '', {
			'VCOLORS':       'never'
			'VJOBS':         '1'
			'VTEST_ONLY_FN': ''
			'VTEST_TIMEOUT': ''
		})
	}
	for i, result in workers.wait() {
		assert result.exit_code == 0, 'mode `${modes[i]}`:\n${result.output}'
	}
}

// A test that may be retried twice: it fails an assertion, then hangs, then would pass. Each run
// appends its number to `runs.txt`.
const fail_hang_pass_test_source = "// vtest retry: 2
import os
import time

fn test_fails_then_hangs_then_passes() {
	file := os.join_path(os.dir(@FILE), 'runs.txt')
	attempt := (os.read_file(file) or { '' }).len
	mut runs := os.open_append(file)!
	runs.write_string(attempt.str())!
	runs.close()
	if attempt == 0 {
		assert false, 'an ordinary failure'
	}
	if attempt == 1 {
		time.sleep(120 * time.second)
	}
}
"

struct RetryCase {
	mode   string
	opt_in bool
	file   string
	limit  string
}

// A timeout is a timeout on whichever run it happens: when a retry of an ordinary failure runs
// past the limit, the test fails by name there, and the retries left do not get to turn it into
// a pass. With `-retry-timeouts` they do.
fn test_a_retry_that_times_out_is_not_retried_either() {
	mut cases := []RetryCase{}
	for mode in ['', '-stats'] {
		// With `-stats` the limit covers compilation too.
		limit := if mode == '' { '3' } else { '15' }
		for opt_in in [false, true] {
			dir := os.join_path(timeout_root, 'fail_hang_pass${mode}_${opt_in}')
			os.mkdir_all(dir)!
			file := os.join_path(dir, 'fail_hang_pass_test.v')
			os.write_file(file, fail_hang_pass_test_source)!
			cases << RetryCase{mode, opt_in, file, limit}
		}
	}
	// Each mode and retry policy has its own attempt log, so their waits can overlap.
	mut workers := []thread os.Result{}
	for c in cases {
		mut args := ['-no-prod-options']
		if c.mode != '' {
			args << c.mode
		}
		args << ['-silent', 'test', '-timeout', c.limit]
		if c.opt_in {
			args << '-retry-timeouts'
		}
		args << c.file
		workers << spawn cmdexec.run_in_merged_with_env(vexe, args, '', {
			'VCOLORS':             'never'
			'VJOBS':               '1'
			'VTEST_ONLY_FN':       ''
			'VTEST_TIMEOUT':       ''
			'VTEST_RETRY_TIMEOUT': ''
		})
	}
	for i, result in workers.wait() {
		c := cases[i]
		runs := os.read_file(os.join_path(os.dir(c.file), 'runs.txt'))!
		what := 'mode `${c.mode}`, -retry-timeouts ${c.opt_in}, runs `${runs}`:\n${result.output}'
		if c.opt_in {
			assert result.exit_code == 0, what
			assert runs == '012', what
		} else {
			assert result.exit_code == 1, what
			assert result.output.contains('timed out after ${c.limit} s'), what
			assert runs == '01', what
			assert !result.output.contains('retrying 2/2'), what
		}
	}
}
