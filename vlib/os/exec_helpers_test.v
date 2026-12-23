import os
import time

const exec_helpers_dir = os.join_path(os.vtmp_dir(), 'exec helpers ${os.getpid()}')
const exec_helpers_exe = os.join_path(exec_helpers_dir, $if windows { 'args.exe' } $else { 'args' })
const exec_helpers_probe = '--vtest-exec-helpers'
const close_output_delay = 300 * time.millisecond

fn run_exec_helpers_probe(args []string) {
	match args[0] {
		'stream-output' {
			unbuffer_stdout()
			delay := 10 * time.millisecond
			// Exercise a wait for the first byte and a wait for the rest of a line.
			time.sleep(delay)
			println('first')
			print('sec')
			time.sleep(delay)
			println('ond')
			println('')
			print('last')
			exit(23)
		}
		'fail' {
			exit(23)
		}
		'close-output', 'close-output-hold' {
			println('before')
			flush_stdout()
			os.fd_close(1)
			os.fd_close(2)
			// The output has ended for the caller, and this process still runs.
			if args[0] == 'close-output' {
				closed := time.new_stopwatch()
				time.sleep(close_output_delay)
				// Give the caller its own code back only if this process did outlive its output for
				// the delay. A tick of the system's timer is allowed.
				outlived := closed.elapsed() >= close_output_delay - 50 * time.millisecond
				exit(if outlived { args[1].int() } else { 1 })
			}
			// The caller decides when this process ends, and with which code.
			exit(os.get_line().int())
		}
		else {
			for arg in args {
				println(arg)
			}
		}
	}
}

fn testsuite_begin() {
	if os.args.len >= 3 && os.args[1] == exec_helpers_probe {
		run_exec_helpers_probe(os.args[2..])
		exit(0)
	}
	os.rmdir_all(exec_helpers_dir) or {}
	os.mkdir_all(exec_helpers_dir)!
	os.cp(os.executable(), exec_helpers_exe)!
}

fn testsuite_end() {
	os.rmdir_all(exec_helpers_dir) or {}
}

fn test_exec_helpers_preserve_arguments_and_exit_codes() {
	marker := os.join_path(exec_helpers_dir, 'injected')
	args := [exec_helpers_exe, exec_helpers_probe, '', 'two words', "'quotes'", '"double quotes"',
		'trailing\\', '; touch ${marker}', '$(touch ${marker})', '`touch ${marker}`', '& echo injected',
		'| echo injected', '> ${marker}', '%PATH%']
	expected := args[2..].join('\n') + '\n'
	for result in [os.exec(args), os.exec_opt(args)!, os.exec_or_panic(args), os.exec_or_exit(args)] {
		assert result.exit_code == 0, result.output
		assert result.output.replace('\r\n', '\n') == expected, result.output
	}
	mut stream := os.start_new_command_args(args)!
	for argument in args[2..] {
		assert stream.read_line().trim_right('\r') == argument
	}
	assert stream.read_line() == ''
	assert stream.eof
	stream.close()!
	assert stream.exit_code == 0
	assert !os.exists(marker)
	failing_command := [exec_helpers_exe, exec_helpers_probe, 'fail']
	assert os.system_args(failing_command) == 23
	assert os.exec(failing_command).exit_code == 23
	os.exec_opt(failing_command) or {
		assert err.msg() == ''
		return
	}
	assert false
}

// chosen_exit_code returns a code that the helper cannot know unless it is told.
fn chosen_exit_code() int {
	return 10 + os.getpid() % 90
}

// The end of the output is not the end of the process: `os.exec` has to wait for its exit code.
// The child lives `close_output_delay` after its output ends, and that is this test's margin: an
// `os.exec` whose wait gives up after longer than that, or a parent held up for longer between
// the end of the output and its wait, passes. The next test checks that the output ends first.
fn test_exec_waits_for_a_process_that_closed_its_output() {
	code := chosen_exit_code()
	result := os.exec([exec_helpers_exe, exec_helpers_probe, 'close-output', code.str()])
	assert result.exit_code == code, result.output
	assert result.output.replace('\r\n', '\n') == 'before\n', result.output
}

fn slurp_exec_helpers_output(mut p os.Process, ch chan string) {
	output := p.stdout_slurp()
	ch <- output + p.stderr_slurp()
}

// The child closes its output and then reads its exit code from its input, so it cannot exit before
// the caller has read its output to the end. If it did not close both streams, the read would
// end only at its exit, and the limit below fails the test instead of letting it hang.
fn test_close_output_helper_ends_its_output_before_it_exits() {
	mut p := os.new_process(exec_helpers_exe)
	p.set_args([exec_helpers_probe, 'close-output-hold'])
	p.set_redirect_stdio()
	p.run()
	ch := chan string{cap: 1}
	spawn slurp_exec_helpers_output(mut p, ch)
	mut output := ''
	mut ended := false
	select {
		got := <-ch {
			output = got
			ended = true
		}
		10 * time.second {
		}
	}
	alive := p.is_alive()
	expected_code := chosen_exit_code()
	p.stdin_write('${expected_code}\n')
	p.wait()
	if !ended {
		// The reader ends at the child's exit; let it finish before the pipes are closed.
		_ := <-ch
	}
	code := p.code
	p.close()
	assert ended, 'the output did not end while the child was waiting for its input'
	assert alive
	assert output.replace('\r\n', '\n') == 'before\n', output
	assert code == expected_code
}

fn test_exec_helpers_reject_empty_arguments() {
	assert os.exec([]string{}).exit_code == -1
	assert os.system_args([]string{}) == -1
	assert os.system_args(['v_exec_helpers_missing_${os.getpid()}']) == -1
	os.exec_opt([]string{}) or {
		assert err.msg() == 'exec requires at least one argument'
		return
	}
	assert false
}

fn test_start_new_command_args_streams_literal_arguments() {
	mut command := os.start_new_command_args([@VEXE, 'version'])!
	line := command.read_line()
	assert line.starts_with('V '), line
	for !command.eof {
		command.read_line()
	}
	command.close()!
	assert command.exit_code == 0
	os.start_new_command_args([]string{}) or {
		assert err.msg() == 'start_new_command_args requires at least one argument'
		return
	}
	assert false
}

fn test_start_new_command_args_waits_for_delayed_output() {
	mut command := os.start_new_command_args([exec_helpers_exe, exec_helpers_probe, 'stream-output'])!
	assert command.read_line().trim_right('\r') == 'first'
	assert !command.eof
	assert command.read_line().trim_right('\r') == 'second'
	assert !command.eof
	assert command.read_line().trim_right('\r') == ''
	assert !command.eof
	assert command.read_line() == 'last'
	assert command.eof
	assert command.read_line() == ''
	command.close()!
	assert command.exit_code == 23
}

fn test_exec_process_and_v_run_preserve_literal_arguments() {
	root := os.join_path(os.vtmp_dir(), 'literal process arguments ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'argv.v')
	binary := os.join_path(root, $if windows { 'argv.exe' } $else { 'argv' })
	os.write_file(source, 'import os\nfn main() {\n\tfor arg in os.args[1..] {\n\t\tprintln("\${arg.len}:\${arg}")\n\t}\n}\n')!

	env_name := 'V_LITERAL_PROCESS_ARGUMENT_${os.getpid()}'
	env_value := r'expanded C:\path\'
	os.setenv(env_name, env_value, true)
	defer { os.unsetenv(env_name) }
	mut arguments := ['', 'one argument', '$literal', 'quote " and punctuation ;', '%PATH%',
		'%${env_name}%', r'C:\trailing\', r'C:\two trailing\\', r'\\server\share\', '& | < > ; !',
		'tab\targument', 'héllo 世界']
	for count in 0 .. 6 {
		arguments << 'before' + '\\'.repeat(count) + '"after'
		arguments << 'trailing' + '\\'.repeat(count)
	}
	mut expected := ''
	for argument in arguments {
		expected += '${argument.len}:${argument}\n'
	}
	// Keep the binary produced by v run for the two direct execution checks.
	mut run_argv := [@VEXE, '-o', binary, 'run', source]
	run_argv << arguments
	run_result := os.exec(run_argv)
	assert run_result.exit_code == 0, run_result.output
	assert run_result.output.replace('\r\n', '\n') == expected, run_result.output

	mut argv := [binary]
	argv << arguments
	result := os.exec(argv)
	assert result.exit_code == 0, result.output
	assert result.output.replace('\r\n', '\n') == expected, result.output

	mut process := os.new_process(binary)
	process.set_args(arguments)
	process.set_redirect_stdio()
	process.wait()
	output := process.stdout_slurp()
	errors := process.stderr_slurp()
	code := process.code
	process.close()
	assert code == 0, '${output}\n${errors}'
	assert output.replace('\r\n', '\n') == expected, output

	$if windows {
		// Command strings still delegate expansion to the shell.
		shell := os.execute('echo %${env_name}%')
		assert shell.exit_code == 0, shell.output
		assert shell.output.trim_right('\r\n') == env_value, shell.output
	}
}
