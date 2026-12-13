module eval

import os
import v.flat

struct RuntimeOSProcess {
	process   &os.Process
	reference ReferenceValue
}

struct RuntimeOSProcessMethod {
	found  bool
	result MethodCallResult
}

// Native process identities never come from interpreted pid or descriptor fields.
// The managed reference exposes the same metadata and mutable launch options.
fn (mut e Eval) runtime_os_new_process(filename string) Value {
	e.runtime_os_next_process++
	id := e.runtime_os_next_process
	process := os.new_process(filename)
	reference := ReferenceValue{
		type_name: flat.source_type_id('&os.Process')
		cell:      &ReferenceCell{ value: runtime_os_process_value(id, process) }
	}
	e.runtime_os_processes[id] = RuntimeOSProcess{ process: process, reference: reference }
	return Value(reference)
}

fn runtime_os_process_value(id int, process &os.Process) StructValue {
	return StructValue{
		type_name: flat.source_type_id('os.Process')
		fields:    {
			'__eval_process_id': Value(i64(id))
			'filename':          Value(process.filename)
			'pid':               Value(i64(process.pid))
			'code':              Value(i64(process.code))
			'status':            Value(EnumValue{ type_name: flat.source_type_id('os.ProcessState'), value: i64(process.status) })
			'err':               Value(process.err)
			'args':              runtime_os_strings(process.args)
			'work_folder':       Value(process.work_folder)
			'env_is_custom':     Value(process.env_is_custom)
			'env':               runtime_os_strings(process.env)
			'use_stdio_ctl':     Value(process.use_stdio_ctl)
			'stdin_path':        Value(process.stdin_path)
			'has_stdin_path':    Value(process.has_stdin_path)
			'use_pgroup':        Value(process.use_pgroup)
			'pgroup_fallback':   Value(process.pgroup_fallback)
			'stdio_fd':          Value(ArrayValue{
				elem_type_name: flat.source_type_int
				is_fixed:       true
				values:         [Value(i64(process.stdio_fd[0])), Value(i64(process.stdio_fd[1])),
					Value(i64(process.stdio_fd[2]))]
			})
			'wdata':             runtime_os_process_wdata(id, process)
			'create_no_window':  Value(process.create_no_window)
		}
	}
}

fn runtime_os_process_wdata(id int, process &os.Process) Value {
	$if windows {
		if !isnil(process.wdata) && process.status != .closed {
			return Value(ReferenceValue{
				type_name: flat.source_type_voidptr
				cell:      &ReferenceCell{
					value: StructValue{
						type_name: flat.source_type_id('os.WProcess')
						fields:    {
							'child_stdin_write': runtime_os_process_pipe_handle(id, 0)
							'child_stdout_read': runtime_os_process_pipe_handle(id, 1)
							'child_stderr_read': runtime_os_process_pipe_handle(id, 2)
						}
					}
				}
			})
		}
	}
	return Value(ReferenceValue{ type_name: flat.source_type_voidptr })
}

fn runtime_os_process_pipe_handle(id int, kind int) Value {
	return Value(ReferenceValue{
		type_name: flat.source_type_id('&u32')
		cell:      &ReferenceCell{
			value: StructValue{
				type_name: flat.source_type_id('v.eval.ProcessPipe')
				fields:    {
					'__eval_process_id': Value(i64(id))
					'__eval_pipe_kind':  Value(i64(kind))
				}
			}
		}
	})
}

fn (mut e Eval) runtime_os_sync_process(id int, stored RuntimeOSProcess) !StructValue {
	value := runtime_os_process_value(id, stored.process)
	e.reference_write(stored.reference, value)!
	return value
}

fn (e &Eval) runtime_os_string_array(value Value) ![]string {
	if value !is ArrayValue { return error('v.eval: expected a string array') }
	mut strings := []string{cap: value.array_len()}
	for item in e.array_values(value)! {
		if item !is string { return error('v.eval: expected a string array') }
		strings << item
	}
	return strings
}

fn (e &Eval) runtime_os_process_options(value StructValue, mut process os.Process) ! {
	if process.status != .not_started { return }
	if field := value.fields['filename'] { process.filename = e.value_string(field) }
	if field := value.fields['args'] { process.args = e.runtime_os_string_array(field)! }
	if field := value.fields['work_folder'] { process.work_folder = e.value_string(field) }
	if field := value.fields['env_is_custom'] { process.env_is_custom = e.value_as_bool(field)! }
	if field := value.fields['env'] { process.env = e.runtime_os_string_array(field)! }
	if field := value.fields['use_stdio_ctl'] { process.use_stdio_ctl = e.value_as_bool(field)! }
	if field := value.fields['stdin_path'] { process.stdin_path = e.value_string(field) }
	if field := value.fields['has_stdin_path'] { process.has_stdin_path = e.value_as_bool(field)! }
	if field := value.fields['use_pgroup'] { process.use_pgroup = e.value_as_bool(field)! }
	if field := value.fields['create_no_window'] {
		process.create_no_window = e.value_as_bool(field)!
	}
}

fn (mut e Eval) maybe_call_runtime_process_builtin(fn_name string, args []Value) !MaybeValue {
	if fn_name !in ['new_process', 'system_args', 'fd_read', 'fd_is_pending'] {
		return MaybeValue{}
	}
	if e.comptime_mode {
		return error('vmeta: host operation `os.${fn_name}` is not available at compile time')
	}
	if fn_name == 'new_process' {
		return runtime_os_value(e.runtime_os_new_process(e.expect_string_arg(args, 0)!))
	}
	if fn_name == 'system_args' {
		if args.len != 1 { return error('v.eval: os.system_args expects an argument array') }
		return runtime_os_value(Value(i64(os.system_args(e.runtime_os_string_array(args[0])!))))
	}
	if args.len == 0 { return error('v.eval: os.${fn_name} expects a file descriptor') }
	fd := int(e.value_as_int(args[0])!)
	if fd != -1 && !e.runtime_os_owns_fd(fd) {
		return error('v.eval: file descriptor is not opened by this evaluator')
	}
	if fn_name == 'fd_is_pending' {
		return runtime_os_value(Value(fd != -1 && os.fd_is_pending(fd)))
	}
	if args.len != 2 { return error('v.eval: os.fd_read expects a file descriptor and byte count') }
	count := e.value_as_int(args[1])!
	if count < 0 || count > 64 * 1024 * 1024 {
		return error('v.eval: os.fd_read byte count is out of range')
	}
	text, read_count := os.fd_read(fd, int(count))
	return runtime_os_value(Value(TupleValue{ values: [Value(text), Value(i64(read_count))] }))
}

fn (e &Eval) runtime_os_owns_fd(fd int) bool {
	if fd < 0 { return false }
	for _, file in e.runtime_os_files {
		if file.is_opened && file.fd == fd { return true }
	}
	for _, stored in e.runtime_os_processes {
		if stored.process.status == .closed { continue }
		if fd in stored.process.stdio_fd { return true }
	}
	return false
}

fn (e &Eval) runtime_os_owns_pid(pid int) bool {
	if pid <= 0 { return false }
	for _, stored in e.runtime_os_processes {
		if stored.process.pid == pid && stored.process.status in [.running, .stopped, .aborted] {
			return true
		}
	}
	return false
}

fn (mut e Eval) maybe_call_runtime_process_method(receiver StructValue, method_name string, args []Value) !RuntimeOSProcessMethod {
	if receiver.type_name != flat.source_type_id('os.Process') { return RuntimeOSProcessMethod{} }
	if method_name !in ['set_args', 'set_work_folder', 'set_environment', 'set_stdin_path',
		'set_redirect_stdio', 'set_redirect_stdio_merged', 'run', 'run_stopped', 'wait', 'is_alive',
		'close', 'free', 'stdin_write', 'stdout_slurp', 'stderr_slurp', 'stdout_read', 'stderr_read',
		'pipe_read', 'is_pending', 'signal_kill', 'signal_term', 'signal_pgkill', 'signal_stop',
		'signal_continue'] {
		return RuntimeOSProcessMethod{}
	}
	if e.comptime_mode {
		return error('vmeta: host operation `os.Process.${method_name}` is not available at compile time')
	}
	id := int(e.value_as_int(receiver.fields['__eval_process_id'] or { Value(i64(0)) })!)
	stored := e.runtime_os_processes[id] or { return error('v.eval: process is not owned by this evaluator') }
	mut process := stored.process
	e.runtime_os_process_options(receiver, mut process)!
	if method_name in ['stdin_write', 'stdout_slurp', 'stderr_slurp', 'stdout_read', 'stderr_read',
		'pipe_read', 'is_pending'] {
		if !process.use_stdio_ctl || process.status in [.not_started, .closed] {
			return error('v.eval: os.Process.${method_name} requires a started process with redirected streams')
		}
	}
	mut result := void_value()
	match method_name {
		'set_args' {
			if args.len != 1 { return error('v.eval: os.Process.set_args expects a string array') }
			process.set_args(e.runtime_os_string_array(args[0])!)
		}
		'set_work_folder' { process.set_work_folder(e.expect_string_arg(args, 0)!) }
		'set_stdin_path' { process.set_stdin_path(e.expect_string_arg(args, 0)!) }
		'set_environment' {
			if args.len != 1 || args[0] !is MapValue {
				return error('v.eval: os.Process.set_environment expects a string map')
			}
			environment := args[0] as MapValue
			mut values := map[string]string{}
			for entry in environment.map_entries() {
				values[e.value_string(entry.key)] = e.value_string(entry.value)
			}
			process.set_environment(values)
		}
		'set_redirect_stdio' { process.set_redirect_stdio() }
		'set_redirect_stdio_merged' { process.set_redirect_stdio_merged() }
		'run' { process.run() }
		'run_stopped' {
			$if windows {
				return error('v.eval: os.Process.run_stopped is unavailable on Windows')
			} $else {
				mut failure := MaybeValue{}
				process.run_stopped() or { failure = signed_parser_error(err, false) }
				result = if failure.found {
					failure.value
				} else {
					runtime_os_success(void_value()).value
				}
			}
		}
		'wait' { process.wait() }
		'is_alive' { result = Value(process.is_alive()) }
		'close', 'free' { process.close() }
		'stdin_write' { process.stdin_write(e.expect_string_arg(args, 0)!) }
		'stdout_slurp' { result = Value(process.stdout_slurp()) }
		'stderr_slurp' { result = Value(process.stderr_slurp()) }
		'stdout_read' { result = Value(process.stdout_read()) }
		'stderr_read' { result = Value(process.stderr_read()) }
		'pipe_read', 'is_pending' {
			if args.len != 1 {
				return error('v.eval: os.Process.${method_name} expects a pipe kind')
			}
			kind := e.value_as_int(args[0])!
			if kind < 0 || kind > 2 { return error('v.eval: invalid process pipe kind') }
			pipe_kind := unsafe { os.ChildProcessPipeKind(kind) }
			if method_name == 'is_pending' {
				result = Value(process.is_pending(pipe_kind))
			} else {
				if text := process.pipe_read(pipe_kind) {
					result = e.adapt_value_to_type_name(Value(text), flat.source_type_id('?string'))
				}
			}
		}
		'signal_kill' { process.signal_kill() }
		'signal_term' { process.signal_term() }
		'signal_pgkill' {
			if process.use_pgroup { process.signal_pgkill() }
		}
		'signal_stop' { process.signal_stop() }
		'signal_continue' { process.signal_continue() }
		else {}
	}
	updated := e.runtime_os_sync_process(id, stored)!
	return RuntimeOSProcessMethod{
		found:  true
		result: MethodCallResult{ value: result, receiver: updated, receiver_changed: true }
	}
}

// Finish only children created by this evaluator. Killing before waiting keeps
// failure/exit cleanup from blocking on an abandoned process or a full pipe.
fn (mut e Eval) close_runtime_os_processes() {
	for id, stored in e.runtime_os_processes {
		mut process := stored.process
		if process.status in [.running, .stopped] {
			if process.use_pgroup { process.signal_pgkill() }
			process.signal_kill()
		}
		if process.status in [.running, .stopped, .aborted] { process.wait() }
		process.close()
		e.runtime_os_sync_process(id, stored) or {}
	}
	e.runtime_os_processes.clear()
}
