import os
import time
import v.cmdexec

fn test_retry_requires_a_positive_attempt_limit() {
	for args in [['-r', '0'], ['--retries', '-1']] {
		res := os.exec([@VEXE, '-no-prod-options', 'retry', ...args, '--', @VEXE, 'version'])
		assert res.exit_code != 0, res.output
		assert res.output.contains('--retries must be at least 1'), res.output
	}
}

fn testsuite_begin() {
	if os.args.len == 3 && os.args[1] == 'retry-timeout-probe' {
		os.write_file(os.args[2], 'started') or { panic(err) }
		time.sleep(3 * time.second)
		os.write_file(os.args[2], 'finished') or { panic(err) }
		exit(0)
	}
}

fn test_retry_stops_the_running_command_on_timeout() ! {
	root := os.join_path(os.vtmp_dir(), 'retry_timeout_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	stdin_path := os.join_path(root, 'stdin')
	os.write_file(stdin_path, '')!
	path := os.join_path(root, 'probe')
	probe := [os.executable(), 'retry-timeout-probe', path]
	mut commands := [['--', ...probe]]
	$if !windows {
		// Keep the shell alive while it waits for the probe.
		commands << [probe.map(os.quoted_path(it)).join(' ') + ' && echo done']
	}
	for command in commands {
		os.write_file(path, '')!
		res, timed_out := cmdexec.run_merged_timed_with_stdin(@VEXE, [
			'-no-prod-options',
			'retry',
			'-t',
			'2',
			...command,
		], 60000, stdin_path)
		assert !timed_out, res.output
		assert res.exit_code == 1, res.output
		assert res.output.contains('exceeded maximum timeout'), res.output
		time.sleep(2 * time.second)
		assert os.read_file(path)! == 'started'
	}
}
