module cmdexec

import os
import time

const stdin_eof_probe = 'v-cmdexec-stdin-eof-probe'

// Bound unbounded entry points too, without relying on the collector under test.
fn stdin_eof_watchdog() {
	time.sleep(10 * time.second)
	stdin_eof_watchdog_exit(91)
}

fn stdin_eof_entries() []string {
	return ['run', 'run_in', 'merged', 'bounded', 'zero', 'negative']
}

fn stdin_eof_caller_chunk(entry string) string {
	return 'input reserved for the caller after ${entry}\n'
}

fn stdin_eof_run_entry(entry string, code int, work_folder string) os.Result {
	args := [stdin_eof_probe, 'read', code.str(), work_folder]
	return match entry {
		'run' { run(os.executable(), args) }
		'run_in' { run_in(os.executable(), args, work_folder) }
		'merged' { run_in_merged(os.executable(), args, work_folder) }
		'bounded' { run_with_timeout(os.executable(), args, 5_000) }
		'zero' { run_with_timeout(os.executable(), args, no_timeout) }
		'negative' { run_with_timeout(os.executable(), args, -1) }
		else { panic('unknown stdin probe entry: ${entry}') }
	}
}

fn stdin_eof_result_matches(result os.Result, code int, entry string) bool {
	output := result.output.replace('\r\n', '\n')
	lines := output.split_into_lines()
	if result.exit_code != code || lines.len != 2 || 'stdin-eof-stdout' !in lines
		|| 'stdin-eof-stderr' !in lines {
		return false
	}
	return entry != 'merged' || output == 'stdin-eof-stdout\nstdin-eof-stderr\n'
}

fn testsuite_begin() {
	if os.args.len < 2 || os.args[1] != stdin_eof_probe {
		return
	}
	if os.args.len != 5 {
		exit(2)
	}
	spawn stdin_eof_watchdog()
	mode := os.args[2]
	code := os.args[3].int()
	work_folder := os.args[4]
	if mode == 'read' {
		if os.real_path(os.getwd()) != os.real_path(work_folder) {
			exit(92)
		}
		// A closed/invalid descriptor is not EOF: require an actual zero-byte
		// read, repeatedly, instead of accepting a read error or empty string.
		for _ in 0 .. 3 {
			text, count := os.fd_read(0, 1)
			if count != 0 || text != '' {
				exit(93)
			}
		}
		println('stdin-eof-stdout')
		flush_stdout()
		eprintln('stdin-eof-stderr')
		flush_stderr()
		exit(code)
	}
	if mode == 'caller' {
		caller_folder := os.getwd()
		for entry in stdin_eof_entries() {
			entry_folder := if entry in ['run_in', 'merged'] { work_folder } else { caller_folder }
			result := stdin_eof_run_entry(entry, code, entry_folder)
			if !stdin_eof_result_matches(result, code, entry) {
				eprintln('${entry} failed the stdin probe with exit code ${result.exit_code}\n${result.output}')
				exit(94)
			}
			// A distinct chunk checks the caller's input position after each entry point.
			expected := stdin_eof_caller_chunk(entry)
			input, count := os.fd_read(0, expected.len)
			if count != expected.len || input != expected {
				eprintln('${entry} changed the caller input')
				exit(95)
			}
		}
		_, count := os.fd_read(0, 1)
		if count != 0 {
			exit(95)
		}
		println('stdin-caller-preserved')
		exit(0)
	}
	exit(2)
}

fn test_capture_only_commands_receive_eof_and_preserve_output_and_exit_status() {
	root := os.join_path(os.vtmp_dir(), 'cmdexec stdin ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	for entry in stdin_eof_entries() {
		work_folder := if entry in ['run_in', 'merged'] { root } else { os.getwd() }
		for code in [0, 37] {
			result := stdin_eof_run_entry(entry, code, work_folder)
			assert stdin_eof_result_matches(result, code, entry), '${entry}, expected ${code}; got ${result.exit_code}: ${result.output}'
		}
	}
}

fn test_capture_only_commands_leave_the_callers_stdin_untouched() {
	root := os.join_path(os.vtmp_dir(), 'cmdexec caller stdin ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	input_path := os.join_path(root, 'caller input.txt')
	os.write_file(input_path, stdin_eof_entries().map(stdin_eof_caller_chunk(it)).join(''))!
	mut caller := os.new_process(os.executable())
	caller.set_args([stdin_eof_probe, 'caller', '37', root])
	caller.set_stdin_path(input_path)
	caller.set_redirect_stdio_merged()
	caller.run()
	// The probe's watchdog bounds this tiny merged stream independently
	// of cmdexec, including when an unbounded child is blocked on stdin.
	output := caller.stdout_slurp()
	caller.wait()
	code := caller.code
	caller.close()
	assert code == 0, 'stdin probe exited with ${code}\n${output}'
	assert output.trim_space() == 'stdin-caller-preserved', output
}
