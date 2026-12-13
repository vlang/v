module cmdexec

import os

fn test_run_in_merged_with_env_gives_the_child_the_variables_on_top_of_its_own() {
	$if windows {
		return
	}
	shell := os.find_abs_path_of_executable('sh') or { return }
	os.setenv('V_CMDEXEC_ENV_TEST_KEPT', 'kept', true)
	os.setenv('V_CMDEXEC_ENV_TEST_REPLACED', 'old', true)
	defer {
		os.unsetenv('V_CMDEXEC_ENV_TEST_KEPT')
		os.unsetenv('V_CMDEXEC_ENV_TEST_REPLACED')
	}
	result := run_in_merged_with_env(shell, ['-c',
		'echo "$V_CMDEXEC_ENV_TEST_KEPT $V_CMDEXEC_ENV_TEST_REPLACED $V_CMDEXEC_ENV_TEST_ADDED"; echo err >&2'],
		'', {
			'V_CMDEXEC_ENV_TEST_REPLACED': 'new'
			'V_CMDEXEC_ENV_TEST_ADDED':    'added'
		})
	assert result.exit_code == 0, result.output
	assert result.output.contains('kept new added'), result.output
	assert result.output.contains('err'), result.output
	// The environment of this process is what it was.
	assert os.getenv('V_CMDEXEC_ENV_TEST_REPLACED') == 'old'
	assert os.getenv_opt('V_CMDEXEC_ENV_TEST_ADDED') == none
	// A program that is not there is reported like one of the other helpers.
	missing := run_in_merged_with_env('/nonexistent/v-cmdexec-env-test', []string{}, '',
		{
			'LC_ALL': 'C'
		})
	assert missing.exit_code != 0
}

fn test_run_merged_timed_with_env_gives_the_child_the_variables_and_keeps_the_limit() {
	$if windows {
		return
	}
	shell := os.find_abs_path_of_executable('sh') or { return }
	os.setenv('V_CMDEXEC_ENV_TEST_KEPT', 'kept', true)
	defer {
		os.unsetenv('V_CMDEXEC_ENV_TEST_KEPT')
	}
	env := {
		'V_CMDEXEC_ENV_TEST_ADDED': 'added'
	}
	result, timed_out := run_merged_timed_with_env(shell, ['-c',
		'echo "$V_CMDEXEC_ENV_TEST_KEPT $V_CMDEXEC_ENV_TEST_ADDED"'], 10_000, env, false)
	assert !timed_out
	assert result.exit_code == 0, result.output
	assert result.output.contains('kept added'), result.output
	// With the variables given, a run past the limit is still killed and reported as such.
	slow, slow_timed_out := run_merged_timed_with_env(shell, ['-c',
		'echo "$V_CMDEXEC_ENV_TEST_ADDED"; sleep 30'], 500, env, false)
	assert slow_timed_out
	assert slow.exit_code != 0
	assert slow.output.contains('added'), slow.output
	assert os.getenv_opt('V_CMDEXEC_ENV_TEST_ADDED') == none
}

fn test_run_missing_executable_returns_a_failure_result() {
	name := 'v_cmdexec_missing_${os.getpid()}_does_not_exist'
	result := run(name, [])
	assert result.exit_code != 0
	assert result.output.contains('failed to find executable'), result.output
	assert result.output.contains(name), result.output
}

// A missing absolute path must not reach os.Process either: on Windows a failed
// CreateProcessW aborts the whole compiler, without naming the program.
fn test_a_missing_absolute_command_fails_instead_of_aborting() {
	missing := os.join_path(os.vtmp_dir(), 'v_cmdexec_missing_${os.getpid()}')
	res := run(missing, [])
	assert res.exit_code != 0
	assert res.output.contains(missing), res.output
}

fn test_a_present_command_still_runs() {
	$if windows {
		// Use an absolute path. COMSPEC is the documented way to locate the shell.
		mut shell := os.getenv('COMSPEC')
		if shell == '' {
			shell = os.find_abs_path_of_executable('cmd') or { '' }
		}
		assert shell != '', 'neither COMSPEC nor `cmd` on PATH'
		res := run_in(shell, ['/c', 'echo', 'hello'], '')
		assert res.exit_code == 0, res.output
		assert res.output.contains('hello'), res.output
	} $else {
		res := run_in('/bin/echo', ['hello'], '')
		assert res.exit_code == 0, res.output
		assert res.output.contains('hello'), res.output
	}
}

// A relative program that carries a separator is resolved against the *caller's*
// folder, not the work folder: os.Process abs_path()s the filename before the
// child switches folders. A preflight check that probed `work_folder/./wrapper`
// instead would report a wrapper that runs fine as missing.
fn test_a_relative_command_resolves_against_the_callers_folder() {
	$if windows {
		return
	}
	tmp := os.join_path(os.vtmp_dir(), 'v_cmdexec_rel_${os.getpid()}')
	os.mkdir_all(tmp) or { panic(err) }
	defer {
		os.rmdir_all(tmp) or {}
	}
	work := os.join_path(tmp, 'work')
	os.mkdir_all(work) or { panic(err) }
	script := os.join_path(tmp, 'wrapper')
	os.write_file(script, '#!/bin/sh\necho wrapped\n') or { panic(err) }
	os.chmod(script, 0o755) or { panic(err) }
	previous := os.getwd()
	os.chdir(tmp) or { panic(err) }
	defer {
		os.chdir(previous) or {}
	}
	res := run_in('./wrapper', [], work)
	assert res.exit_code == 0, res.output
	assert res.output.contains('wrapped'), res.output
}

// A file that exists but carries no execute bit is not "missing". The launch has
// to reach execve() so the caller sees the real permission error, rather than a
// message claiming an existing compiler is not there.
fn test_a_non_executable_file_is_not_reported_as_missing() {
	$if windows {
		return
	}
	tmp := os.join_path(os.vtmp_dir(), 'v_cmdexec_noexec_${os.getpid()}')
	os.mkdir_all(tmp) or { panic(err) }
	defer {
		os.rmdir_all(tmp) or {}
	}
	present := os.join_path(tmp, 'wrapper')
	os.write_file(present, '#!/bin/sh\necho nope\n') or { panic(err) }
	os.chmod(present, 0o644) or { panic(err) }
	res := run(present, [])
	assert res.exit_code != 0
	assert !res.output.contains('failed to find executable'), res.output
}

// ExpandEnvironmentStringsW substitutes `%NAME%` and leaves anything it cannot
// resolve verbatim. The preflight has to match that, because os.Process hands
// CreateProcessW an absolute filename *unexpanded* as lpApplicationName: an
// unexpanded `C:\%TOOLS%\cc.exe` would abort the compiler, and a bare
// `%COMSPEC%` would be reported missing instead of launching a shell.
fn test_windows_env_var_expansion_matches_the_api() {
	os.setenv('V_CMDEXEC_TEST_VAR', 'expanded', true)
	defer {
		os.unsetenv('V_CMDEXEC_TEST_VAR')
	}
	assert expand_windows_env_vars('plain') == 'plain'
	assert expand_windows_env_vars('%V_CMDEXEC_TEST_VAR%') == 'expanded'
	assert expand_windows_env_vars('a%V_CMDEXEC_TEST_VAR%b') == 'aexpandedb'
	assert expand_windows_env_vars(r'C:\tools\%V_CMDEXEC_TEST_VAR%\cc.exe') == r'C:\tools\expanded\cc.exe'
	// An unset name, an empty name and a dangling `%` are all kept as written.
	assert expand_windows_env_vars('%V_CMDEXEC_NOT_SET_VAR%') == '%V_CMDEXEC_NOT_SET_VAR%'
	assert expand_windows_env_vars('%%') == '%%'
	assert expand_windows_env_vars('50%') == '50%'
}
