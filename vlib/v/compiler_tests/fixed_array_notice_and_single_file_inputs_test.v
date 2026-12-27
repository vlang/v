module main

import arrays.parallel
import os
import v.cmdexec
import time
import v.tempname

fn test_fixed_array_mutable_value_copies_are_independent_without_alias_notices() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fixed_array_copy_notice_codegen_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'main.v'), 'module main
type Samples = [4]u16
fn from_parameter(inverse [4]u16) {
	mut expected := inverse
	expected[0] = 9
	assert expected[0] == 9
	assert inverse[0] == 1
}
fn branches(flag bool, initial [4]u16) {
	mut first := if flag { initial } else { initial }
	mut second := match flag { true { initial } else { initial } }
	first[0] = 10
	second[0] = 11
	assert first[0] == 10
	assert second[0] == 11
	assert initial[0] == 1
}
fn main() {
	initial := [u16(1), 2, 3, 4]!
	mut actual := initial
	actual[0] = 12
	assert initial[0] == 1
	assert actual[0] == 12
	aliased := Samples(initial)
	mut alias_copy := aliased
	alias_copy[0] = 13
	assert aliased[0] == 1
	assert alias_copy[0] == 13
	nested := [2][2]u16{}
	mut nested_copy := nested
	nested_copy[0][0] = 14
	assert nested[0][0] == 0
	assert nested_copy[0][0] == 14
	from_parameter(initial)
	branches(true, initial)
	branches(false, initial)
	println("OK")
}
') or { panic(err) }
	backends := ['c', 'fastc']
	programs := backends.map(os.join_path(root, 'program_' + it))
	mut builds := []thread os.Result{}
	for i, backend in backends {
		builds << spawn cmdexec.run(@VEXE, ['-b', backend, '-gc', 'none', '-nocache', '-o',
			programs[i], root])
	}
	for i, compile in builds.wait() {
		backend := backends[i]
		assert compile.exit_code == 0, '${backend}: ${compile.output}'
		assert !compile.output.contains('left-side of assignment expects a mutable reference'), '${backend}: ${compile.output}'
		run := cmdexec.run(programs[i], [])
		assert run.exit_code == 0, '${backend}: ${run.output}'
		assert run.output.trim_space() == 'OK', '${backend}: ${run.output}'
	}
}

fn test_inline_code_separate_and_equals_arguments() {
	forms := [['-e', 'println(1)'], ['-e=println(1)']]
	results := parallel.amap(forms, fn (eval_args []string) os.Result {
		return os.exec([@VEXE, '-no-retry-compilation', '-nocache', ...eval_args])
	}, workers: 2)
	for result in results {
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '1'
	}
}

fn test_inline_code_forwards_arguments_and_exit_status() {
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-e',
		'import os; println(os.args[1..]); exit(7)', '--custom', 'with spaces'])
	assert result.exit_code == 7, result.output
	assert result.output.trim_space() == "['--custom', 'with spaces']"
}

fn test_inline_code_reports_missing_source() {
	result := os.exec([@VEXE, '-no-retry-compilation', '-e'])
	assert result.exit_code != 0
	assert result.output.contains('option `-e` requires a value')
}

fn test_http_shortcut_accepts_the_option() {
	// Syntax checking validates the shortcut without leaving a server running.
	result := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-check-syntax', '-http', 'doc',
		'version', '--help', '-e', '-old-compiler'])
	assert result.exit_code == 0, result.output
	assert !result.output.contains('unknown option')
}

fn test_inline_code_forwards_recognized_commands_and_flags() {
	argument_sets := [['version', '--version'], ['doc'], ['--help', '-h'],
		['-http', '-e', '-e=println(2)'], ['-old-compiler', '-vls-mode', '-autofree', '-ownership',
			'-race', '-json-errors', 'with spaces']]
	for eval_args in [['-e', 'import os; println(os.args[1..])'],
		['-e=import os; println(os.args[1..])']] {
		results := parallel.amap(argument_sets, fn [eval_args] (program_args []string) os.Result {
			return os.exec([@VEXE, '-no-retry-compilation', '-nocache', ...eval_args, ...program_args])
		}, workers: 3)
		for i, program_args in argument_sets {
			result := results[i]
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == program_args.str(), result.output
		}
	}
}

fn assert_inline_interrupt_cleanup(eval_args []string, ready_message string, signal string, case_id int) {
	root := os.join_path(os.vtmp_dir(), '.v3_inline_interrupt_${os.getpid()}_${case_id}')
	os.mkdir(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	mut args := ['-no-retry-compilation', '-nocache']
	args << eval_args
	mut process := os.new_process(@VEXE)
	process.use_pgroup = true
	process.set_work_folder(root)
	process.set_args(args)
	process.set_redirect_stdio()
	// A test runner started as a background job of a non-interactive shell ignores
	// SIGINT and SIGQUIT, and the wrapper keeps an inherited ignore for the program
	// it runs, as nohup expects, so the signal below would never stop that program.
	// While both are caught here, the exec of the wrapper resets them to the default.
	previous_int_handler := os.signal_opt(.int, fn (_ os.Signal) {}) or { panic(err) }
	previous_quit_handler := os.signal_opt(.quit, fn (_ os.Signal) {}) or { panic(err) }
	process.run()
	os.signal_opt(.int, previous_int_handler) or { panic(err) }
	os.signal_opt(.quit, previous_quit_handler) or { panic(err) }
	mut output := ''
	mut started := false
	startup_wait := time.new_stopwatch()
	for startup_wait.elapsed() < 180 * time.second {
		output += process.stdout_read() + process.stderr_read()
		if output.contains(ready_message) {
			started = true
			break
		}
		if !process.is_alive() {
			break
		}
		time.sleep(time.millisecond)
	}
	if !started {
		if process.is_alive() {
			process.signal_pgkill()
		}
		process.wait()
		output += process.stdout_slurp() + process.stderr_slurp()
		process.close()
		assert false, 'inline program did not start: ${output}'
	}
	prefix := '.v3_inline_${process.pid}_'
	before := os.ls(root) or { panic(err) }
	interrupt := os.exec(['/bin/kill', '-${signal}', '--', '-${process.pid}'])
	exit_wait := time.new_stopwatch()
	for exit_wait.elapsed() < 10 * time.second {
		output += process.stdout_read() + process.stderr_read()
		if !process.is_alive() {
			break
		}
		time.sleep(time.millisecond)
	}
	timed_out := process.is_alive()
	if timed_out {
		process.signal_pgkill()
	}
	process.wait()
	output += process.stdout_slurp() + process.stderr_slurp()
	exit_code := process.code
	process.close()
	assert interrupt.exit_code == 0, interrupt.output
	assert !timed_out, 'inline wrapper did not exit after ${signal}: ${output}'
	assert exit_code != 0, output
	assert before.any(it.starts_with(prefix) && it.ends_with('.vsh')), before.str()
	assert before.any(it.starts_with(prefix) && !it.ends_with('.vsh')), before.str()
	after := os.ls(root) or { panic(err) }
	assert !after.any(it.starts_with(prefix)), after.str()
}

fn test_inline_code_interrupts_remove_temporary_source_and_program() {
	$if !windows {
		source := "import time; println('inline ready'); flush_stdout(); for { time.sleep(time.second) }"
		mut case_id := 0
		for signal in ['INT', 'QUIT'] {
			assert_inline_interrupt_cleanup(['-e', source], 'inline ready', signal, case_id)
			case_id++
			assert_inline_interrupt_cleanup(['-e=${source}'], 'inline ready', signal, case_id)
			case_id++
			// An ephemeral port avoids conflicts with an existing file server.
			assert_inline_interrupt_cleanup(['-d', 'http_on=localhost:0', '-http'],
				'Listening on http://', signal, case_id)
			case_id++
		}
	}
}

// An explicit `module main` test is compiled with the `main` sources beside it, and a file
// without a module declaration is in `main` too. This used to exclude the module-less sibling;
// 946a1aad85 includes it, as V1 did (a module test compiles every .v file of its directory).
fn test_explicit_main_test_includes_moduleless_sibling() {
	root := os.join_path(os.vtmp_dir(), 'v_single_file_test_input_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	test_file := os.join_path(root, 'selected_test.v')
	os.write_file(test_file, 'module main

fn test_selected_value() {
	assert helper_value() == 42
	assert bench_value() == 7
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'helper.v'), 'module main

fn helper_value() int {
	return 42
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'bench.v'), 'fn bench_value() int {
	return 7
}
') or {
		panic(err)
	}

	// The outer runner's filters select this test, while the child must run its fixture.
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-stats', test_file], '', {
		'VTEST_ONLY':    ''
		'VTEST_ONLY_FN': ''
	})
	assert result.exit_code == 0, result.output
	assert result.output.contains('1 passed'), result.output
}
