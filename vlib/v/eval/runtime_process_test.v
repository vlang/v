module eval

import os
import v.flat

const process_test_dir = os.join_path(os.vtmp_dir(), 'eval_process_${os.getpid()}')
const process_test_program = os.join_path(process_test_dir, 'child' + $if windows { '.exe' } $else { '' })

fn testsuite_begin() {
	os.mkdir_all(process_test_dir) or { panic(err) }
	source := os.join_path(process_test_dir, 'child.v')
	os.write_file(source, 'import os
import time
fn main() {
	mode := os.args[1]
	if mode == "report" {
		println(os.args[2..].join("|"))
		println(os.getenv("V_EVAL_CHILD_VALUE"))
		println(os.getwd())
		eprintln("diagnostic")
		exit(7)
	}
	if mode == "input" {
		println(os.get_line())
		eprintln("merged")
		return
	}
	if mode == "wait" { time.sleep(10 * time.second) }
}
') or { panic(err) }
	result := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', '-o',
		process_test_program, source])
	assert result.exit_code == 0, result.output
}

fn testsuite_end() {
	os.rmdir_all(process_test_dir) or {}
}

fn test_eval_process_captures_literal_arguments_environment_and_exit_status() {
	mut e := create()
	e.set_script_args(['probe', process_test_program, process_test_dir])
	e.run_text('import os
fn main() {
	mut child := os.new_process(os.args[1])
	alias := child
	child.set_args(["report", "space value", "$literal;value"])
	child.set_environment({"V_EVAL_CHILD_VALUE": "kept"})
	child.set_work_folder(os.args[2])
	child.set_redirect_stdio()
	child.run()
	assert child.pid > 0
	stdout := child.stdout_slurp()
	stderr := child.stderr_slurp()
	child.wait()
	assert child.code == 7
	assert alias.code == 7
	assert int(child.status) == 3
	assert !child.is_alive()
	assert stdout == "space value|$literal;value\\nkept\\n" + os.real_path(os.args[2]) + "\\n"
	assert stderr == "diagnostic\\n"
	child.close()
	assert int(alias.status) == 5
	child.close()
}
') or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.runtime_os_processes.len == 0
}

fn test_eval_process_merged_output_and_input_file() {
	path := os.join_path(process_test_dir, 'input.txt')
	os.write_file(path, 'from input\n') or { panic(err) }
	mut e := create()
	e.set_script_args(['probe', process_test_program, path])
	e.run_text('import os
fn main() {
	mut child := os.new_process(os.args[1])
	child.set_args(["input"])
	child.set_stdin_path(os.args[2])
	child.set_redirect_stdio_merged()
	child.run()
	output := child.stdout_slurp()
	child.wait()
	assert child.code == 0
	assert output == "from input\\nmerged\\n"
	child.close()
}
') or { panic(err.msg() + '\n' + e.stdout()) }
}

fn test_eval_process_cleanup_reaps_abandoned_children() {
	mut e := create()
	created := e.maybe_call_runtime_process_builtin('new_process', [Value(process_test_program)]) or { panic(err) }
	reference := created.value as ReferenceValue
	mut value := (e.reference_read(reference) or { panic(err) }) as StructValue
	args := Value(ArrayValue{ elem_type_name: flat.source_type_string, values: [Value('wait')] })
	e.maybe_call_runtime_process_method(value, 'set_args', [args]) or { panic(err) }
	value = (e.reference_read(reference) or { panic(err) }) as StructValue
	e.maybe_call_runtime_process_method(value, 'run', []) or { panic(err) }
	stored := e.runtime_os_processes[1] or { panic('missing process') }
	mut native := stored.process
	assert native.pid > 0
	assert native.is_alive()
	e.close_runtime_os_processes()
	assert e.runtime_os_processes.len == 0
	assert native.status == .closed
	assert !native.is_alive()
	value = (e.reference_read(reference) or { panic(err) }) as StructValue
	assert e.value_as_int(value.fields['status'] or { void_value() }) or { -1 } == 5
}

fn test_eval_os_exec_reads_shared_argument_storage() {
	mut e := create()
	e.set_script_args(['probe', process_test_program])
	e.run_text('import os
fn main() {
	mut command := [os.args[1]]
	command << "report"
	command << "exact argument"
	result := os.exec(command)
	assert result.exit_code == 7
	assert result.output.contains("exact argument\\n")
}
') or { panic(err.msg() + '\n' + e.stdout()) }
}

fn test_eval_process_native_polling_drains_both_pipes_without_reaping() {
	$if windows {
		return
	}
	mut e := create()
	e.set_script_args(['probe', process_test_program])
	e.run_text('import os
import time
fn C.v_cmdexec_poll_revents(fd int, events i16) i16
fn C.v_cmdexec_child_has_exited(pid i32) i32
fn main() {
	mut child := os.new_process(os.args[1])
	child.use_pgroup = true
	child.set_args(["report", "polled"])
	child.set_redirect_stdio()
	child.run()
	mut output := ""
	mut errors := ""
	mut output_done := false
	mut errors_done := false
	deadline := time.new_stopwatch()
	for deadline.elapsed().seconds() < 5 {
		if !output_done && C.v_cmdexec_poll_revents(child.stdio_fd[1], i16(1)) != 0 {
			chunk, count := os.fd_read(child.stdio_fd[1], 4096)
			output += chunk
			output_done = count <= 0
		}
		if !errors_done && C.v_cmdexec_poll_revents(child.stdio_fd[2], i16(1)) != 0 {
			chunk, count := os.fd_read(child.stdio_fd[2], 4096)
			errors += chunk
			errors_done = count <= 0
		}
		if output_done && errors_done && C.v_cmdexec_child_has_exited(i32(child.pid)) == 1 { break }
		time.sleep(time.millisecond)
	}
	assert output_done && errors_done
	assert output.starts_with("polled\\n")
	assert errors == "diagnostic\\n"
	assert int(child.status) == 1
	child.wait()
	assert child.code == 7
	child.close()
}
') or { panic(err.msg() + '\n' + e.stdout()) }
}

fn test_eval_process_polling_rejects_unowned_descriptors() {
	mut e := create()
	mut rejected := false
	e.maybe_call_runtime_process_builtin('fd_read', [Value(i64(987654321)), Value(i64(1))]) or {
		assert err.msg().contains('not opened by this evaluator')
		rejected = true
	}
	assert rejected
	e.comptime_mode = true
	e.maybe_call_runtime_process_builtin('new_process', [Value(process_test_program)]) or {
		assert err.msg().contains('not available at compile time')
		return
	}
	assert false
}
