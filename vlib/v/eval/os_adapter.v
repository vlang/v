module eval

import os
import v.flat

const eval_type_os_stat = flat.source_type_id('os.Stat')
const eval_type_option = flat.source_type_id('Option')

fn (mut e Eval) maybe_call_os_shell_adapter(fn_name string, args []Value) !MaybeValue {
	match fn_name {
		// Process, environment, and working directory
		'getwd' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.getwd()))
		}
		'chdir' {
			expect_os_argc(fn_name, args, 1, 1)!
			dir := expect_os_string(fn_name, args, 0)!
			os.chdir(dir) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'executable' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.executable()))
		}
		'getppid' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(i64(os.getppid())))
		}
		'home_dir' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.home_dir()))
		}
		'vtmp_dir' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.vtmp_dir()))
		}
		'getenv_opt' {
			expect_os_argc(fn_name, args, 1, 1)!
			key := expect_os_string(fn_name, args, 0)!
			if val := os.getenv_opt(key) {
				return found_val(eval_some_option(Value(val)))
			}
			return found_val(eval_none_option())
		}
		'setenv' {
			expect_os_argc(fn_name, args, 3, 3)!
			key := expect_os_string(fn_name, args, 0)!
			val := expect_os_string(fn_name, args, 1)!
			overwrite := expect_os_bool(fn_name, args, 2)!
			return found_val(Value(i64(os.setenv(key, val, overwrite))))
		}
		'unsetenv' {
			expect_os_argc(fn_name, args, 1, 1)!
			key := expect_os_string(fn_name, args, 0)!
			return found_val(Value(i64(os.unsetenv(key))))
		}
		'environ' {
			expect_os_argc(fn_name, args, 0, 0)!
			env := os.environ()
			mut entries := []MapEntry{cap: env.len}
			for k, v in env {
				entries << MapEntry{
					key:   Value(k)
					value: Value(v)
				}
			}
			return found_val(MapValue{
				key_type_name:   flat.source_type_string
				value_type_name: flat.source_type_string
				default_value:   &Value('')
				entries:         entries
			})
		}
		'flush' {
			expect_os_argc(fn_name, args, 0, 0)!
			os.flush()
			return found_val(void_value())
		}
		// Standard input helpers
		'get_line' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.get_line()))
		}
		'get_raw_line' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.get_raw_line()))
		}
		'get_lines' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(eval_string_array(os.get_lines()))
		}
		'get_lines_joined' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.get_lines_joined()))
		}
		'get_raw_lines_joined' {
			expect_os_argc(fn_name, args, 0, 0)!
			return found_val(Value(os.get_raw_lines_joined()))
		}
		'input' {
			expect_os_argc(fn_name, args, 1, 1)!
			prompt := expect_os_string(fn_name, args, 0)!
			if e.capture_output {
				if prompt.len > 0 {
					e.write_stdout(prompt)
				}
				raw := os.get_raw_line()
				if raw.len == 0 {
					return found_val(Value('<EOF>'))
				}
				return found_val(Value(raw.trim_right('\r\n')))
			}
			return found_val(Value(os.input(prompt)))
		}
		// Filesystem predicates and metadata
		'is_file' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.is_file(expect_os_string(fn_name, args, 0)!)))
		}
		'is_link' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.is_link(expect_os_string(fn_name, args, 0)!)))
		}
		'is_readable' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.is_readable(expect_os_string(fn_name, args, 0)!)))
		}
		'is_writable' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.is_writable(expect_os_string(fn_name, args, 0)!)))
		}
		'is_executable' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.is_executable(expect_os_string(fn_name, args, 0)!)))
		}
		'is_abs_path' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.is_abs_path(expect_os_string(fn_name, args, 0)!)))
		}
		'file_size' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(i64(os.file_size(expect_os_string(fn_name, args, 0)!))))
		}
		'file_last_mod_unix' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.file_last_mod_unix(expect_os_string(fn_name, args, 0)!)))
		}
		'stat' {
			expect_os_argc(fn_name, args, 1, 1)!
			st := os.stat(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(os_stat_value(st)))
		}
		'lstat' {
			expect_os_argc(fn_name, args, 1, 1)!
			st := os.lstat(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(os_stat_value(st)))
		}
		// Filesystem read, write, and mutation
		'read_file' {
			expect_os_argc(fn_name, args, 1, 1)!
			content := os.read_file(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(Value(content)))
		}
		'read_lines' {
			expect_os_argc(fn_name, args, 1, 1)!
			lines := os.read_lines(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(eval_string_array(lines)))
		}
		'read_bytes' {
			expect_os_argc(fn_name, args, 1, 1)!
			data := os.read_bytes(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			mut vals := []Value{cap: data.len}
			for b in data {
				vals << Value(i64(b))
			}
			return found_val(eval_ok_result(ArrayValue{
				elem_type_name: flat.source_type_u8
				values:         vals
			}))
		}
		'write_file' {
			expect_os_argc(fn_name, args, 2, 2)!
			path := expect_os_string(fn_name, args, 0)!
			text := expect_os_string(fn_name, args, 1)!
			os.write_file(path, text) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'write_lines' {
			expect_os_argc(fn_name, args, 2, 2)!
			path := expect_os_string(fn_name, args, 0)!
			lines := expect_os_string_array(fn_name, args, 1)!
			os.write_lines(path, lines) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'mv' {
			expect_os_argc(fn_name, args, 2, 3)!
			src := expect_os_string(fn_name, args, 0)!
			dst := expect_os_string(fn_name, args, 1)!
			mut overwrite := true
			sv := expect_os_opt_params(fn_name, args, 2, 'overwrite')!
			if ow := sv.fields['overwrite'] {
				overwrite = expect_os_param_bool(fn_name, 'overwrite', ow)!
			}
			os.mv(src, dst, overwrite: overwrite) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'cp' {
			expect_os_argc(fn_name, args, 2, 3)!
			src := expect_os_string(fn_name, args, 0)!
			dst := expect_os_string(fn_name, args, 1)!
			mut fail_if_exists := false
			sv := expect_os_opt_params(fn_name, args, 2, 'fail_if_exists')!
			if fe := sv.fields['fail_if_exists'] {
				fail_if_exists = expect_os_param_bool(fn_name, 'fail_if_exists', fe)!
			}
			os.cp(src, dst, fail_if_exists: fail_if_exists) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(void_value()))
		}
		'cp_all' {
			expect_os_argc(fn_name, args, 3, 3)!
			src := expect_os_string(fn_name, args, 0)!
			dst := expect_os_string(fn_name, args, 1)!
			overwrite := expect_os_bool(fn_name, args, 2)!
			os.cp_all(src, dst, overwrite) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'rm' {
			expect_os_argc(fn_name, args, 1, 1)!
			os.rm(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(void_value()))
		}
		'rmdir' {
			expect_os_argc(fn_name, args, 1, 1)!
			os.rmdir(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(void_value()))
		}
		'rmdir_all' {
			expect_os_argc(fn_name, args, 1, 1)!
			os.rmdir_all(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(void_value()))
		}
		'mkdir' {
			expect_os_argc(fn_name, args, 1, 2)!
			path := expect_os_string(fn_name, args, 0)!
			mut mode := u32(0o777)
			sv := expect_os_opt_params(fn_name, args, 1, 'mode')!
			if mv := sv.fields['mode'] {
				mode = u32(expect_os_param_int(fn_name, 'mode', mv)!)
			}
			os.mkdir(path, mode: mode) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'mkdir_all' {
			expect_os_argc(fn_name, args, 1, 2)!
			path := expect_os_string(fn_name, args, 0)!
			mut mode := u32(0o777)
			sv := expect_os_opt_params(fn_name, args, 1, 'mode')!
			if mv := sv.fields['mode'] {
				mode = u32(expect_os_param_int(fn_name, 'mode', mv)!)
			}
			os.mkdir_all(path, mode: mode) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'ls' {
			expect_os_argc(fn_name, args, 1, 1)!
			entries := os.ls(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(eval_string_array(entries)))
		}
		'walk_ext' {
			expect_os_argc(fn_name, args, 2, 3)!
			path := expect_os_string(fn_name, args, 0)!
			ext := expect_os_string(fn_name, args, 1)!
			mut hidden := false
			sv := expect_os_opt_params(fn_name, args, 2, 'hidden')!
			if hv := sv.fields['hidden'] {
				hidden = expect_os_param_bool(fn_name, 'hidden', hv)!
			}
			return found_val(eval_string_array(os.walk_ext(path, ext, hidden: hidden)))
		}
		'walk' {
			expect_os_argc(fn_name, args, 2, 2)!
			path := expect_os_string(fn_name, args, 0)!
			cb := args[1]
			if cb !is FnValue {
				return error('v.eval: os.walk callback must be a function')
			}
			if path == '' || !os.is_dir(path) {
				return found_val(void_value())
			}
			mut cur_cb := cb as FnValue
			mut remaining := []string{cap: 64}
			$if windows {
				cleaned := path.replace('/', '\\').trim_right('\\')
				if cleaned == '' {
					return found_val(void_value())
				}
				remaining << cleaned
			} $else {
				remaining << path.trim_right(os.path_separator)
			}
			for remaining.len > 0 {
				cpath := remaining.pop()
				if os.is_link(cpath) || !os.is_dir(cpath) {
					res := e.call_fn_value(cur_cb, [Value(cpath)])!
					if res.fn_value_changed {
						cur_cb = res.fn_value
					}
					continue
				}
				files := os.ls(cpath) or { continue }
				for idx := files.len - 1; idx >= 0; idx-- {
					remaining << cpath + os.path_separator + files[idx]
				}
			}
			return found_val(void_value())
		}
		'glob' {
			mut patterns := []string{cap: args.len}
			for i in 0 .. args.len {
				patterns << expect_os_string(fn_name, args, i)!
			}
			matched := os.glob(...patterns) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(eval_string_array(matched)))
		}
		'chmod' {
			expect_os_argc(fn_name, args, 2, 2)!
			path := expect_os_string(fn_name, args, 0)!
			mode := int(expect_os_int(fn_name, args, 1)!)
			os.chmod(path, mode) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'symlink' {
			expect_os_argc(fn_name, args, 2, 2)!
			origin := expect_os_string(fn_name, args, 0)!
			symlink_path := expect_os_string(fn_name, args, 1)!
			os.symlink(origin, symlink_path) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(void_value()))
		}
		'readlink' {
			expect_os_argc(fn_name, args, 1, 1)!
			target := os.readlink(expect_os_string(fn_name, args, 0)!) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(Value(target)))
		}
		// Path manipulation
		'real_path' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.real_path(expect_os_string(fn_name, args, 0)!)))
		}
		'abs_path' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.abs_path(expect_os_string(fn_name, args, 0)!)))
		}
		'base' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.base(expect_os_string(fn_name, args, 0)!)))
		}
		'file_name' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.file_name(expect_os_string(fn_name, args, 0)!)))
		}
		'file_ext' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.file_ext(expect_os_string(fn_name, args, 0)!)))
		}
		'norm_path' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.norm_path(expect_os_string(fn_name, args, 0)!)))
		}
		'expand_tilde_to_home' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.expand_tilde_to_home(expect_os_string(fn_name, args, 0)!)))
		}
		// Direct process execution and executable lookup
		'exec_opt' {
			expect_os_argc(fn_name, args, 1, 1)!
			cmd_args := expect_os_string_array(fn_name, args, 0)!
			res := os.exec_opt(cmd_args) or { return found_val(eval_err_result(err)) }
			return found_val(eval_ok_result(os_result_value(res)))
		}
		'exec_or_exit' {
			expect_os_argc(fn_name, args, 1, 1)!
			cmd_args := expect_os_string_array(fn_name, args, 0)!
			res := os.exec(cmd_args)
			if res.exit_code != 0 {
				e.write_stderr('failed    cmd: ${cmd_args}\nfailed   code: ${res.exit_code}\n${res.output}\n')
				return IError(ExitSignalError{
					code: 1
				})
			}
			return found_val(os_result_value(res))
		}
		'exec_or_panic' {
			expect_os_argc(fn_name, args, 1, 1)!
			cmd_args := expect_os_string_array(fn_name, args, 0)!
			res := os.exec(cmd_args)
			if res.exit_code != 0 {
				e.write_stderr('failed    cmd: ${cmd_args}\nfailed   code: ${res.exit_code}\n')
				return script_panic(res.output)
			}
			return found_val(os_result_value(res))
		}
		'execute', 'execute_opt', 'execute_or_exit', 'execute_or_panic' {
			expect_os_argc(fn_name, args, 1, 1)!
			cmd := expect_os_string(fn_name, args, 0)!
			res := $if windows {
				// These legacy APIs must use the same command validation as compiled scripts.
				os.execute(cmd)
			} $else {
				os.exec(shell_command_argv(cmd))
			}
			return e.execute_shell_result(fn_name, cmd, res)
		}
		'raw_execute' {
			expect_os_argc(fn_name, args, 1, 1)!
			cmd := expect_os_string(fn_name, args, 0)!
			return found_val(os_result_value(os.exec(shell_command_argv(cmd))))
		}
		'find_abs_path_of_executable' {
			expect_os_argc(fn_name, args, 1, 1)!
			name := expect_os_string(fn_name, args, 0)!
			found := os.find_abs_path_of_executable(name) or {
				return found_val(eval_err_result(err))
			}
			return found_val(eval_ok_result(Value(found)))
		}
		'exists_in_system_path' {
			expect_os_argc(fn_name, args, 1, 1)!
			return found_val(Value(os.exists_in_system_path(expect_os_string(fn_name, args, 0)!)))
		}
		else {
			return MaybeValue{}
		}
	}
}

fn eval_os_const(field string) ?Value {
	match field {
		'path_separator' { return Value(os.path_separator) }
		'path_delimiter' { return Value(os.path_delimiter) }
		else { return none }
	}
}

fn eval_ierror_str(value StructValue) string {
	msg_val := value.fields['msg'] or { Value('') }
	msg := if msg_val is string { msg_val } else { '' }
	code_val := value.fields['code'] or { Value(i64(0)) }
	code := if code_val is i64 { code_val } else { i64(0) }
	if code > 0 {
		return '${msg}; code: ${code}'
	}
	return msg
}

fn eval_error_value(msg string, code int) Value {
	return StructValue{
		type_name: eval_type_ierror
		fields:    {
			'msg':  Value(msg)
			'code': Value(i64(code))
		}
	}
}

fn eval_ok_result(val Value) Value {
	return StructValue{
		type_name: eval_type_result
		fields:    {
			'is_error': Value(false)
			'err':      Value('')
			'data':     val
		}
	}
}

fn eval_err_result(err IError) Value {
	return StructValue{
		type_name: eval_type_result
		fields:    {
			'is_error': Value(true)
			'err':      eval_error_value(err.msg(), err.code())
			'data':     void_value()
		}
	}
}

fn eval_some_option(val Value) Value {
	return StructValue{
		type_name: eval_type_option
		fields:    {
			'state': Value(i64(0))
			'data':  val
		}
	}
}

fn eval_none_option() Value {
	return StructValue{
		type_name: eval_type_option
		fields:    {
			'state': Value(i64(2))
			'data':  void_value()
		}
	}
}

fn os_stat_value(st os.Stat) Value {
	return StructValue{
		type_name: eval_type_os_stat
		fields:    {
			'dev':   Value(i64(st.dev))
			'inode': Value(i64(st.inode))
			'mode':  Value(i64(st.mode))
			'nlink': Value(i64(st.nlink))
			'uid':   Value(i64(st.uid))
			'gid':   Value(i64(st.gid))
			'rdev':  Value(i64(st.rdev))
			'size':  Value(i64(st.size))
			'atime': Value(st.atime)
			'mtime': Value(st.mtime)
			'ctime': Value(st.ctime)
		}
	}
}

fn eval_string_array(items []string) Value {
	mut vals := []Value{cap: items.len}
	for item in items {
		vals << Value(item)
	}
	return ArrayValue{
		elem_type_name: flat.source_type_string
		values:         vals
	}
}

fn expect_os_argc(fn_name string, args []Value, min int, max int) ! {
	if args.len < min || args.len > max {
		if min == max {
			return error('v.eval: os.${fn_name} expects ${min} argument(s), got ${args.len}')
		}
		return error('v.eval: os.${fn_name} expects ${min}..${max} arguments, got ${args.len}')
	}
}

fn expect_os_string(fn_name string, args []Value, idx int) !string {
	if idx >= args.len || args[idx] !is string {
		return error('v.eval: os.${fn_name} expects string argument at index ${idx}')
	}
	return args[idx] as string
}

fn expect_os_bool(fn_name string, args []Value, idx int) !bool {
	if idx >= args.len || args[idx] !is bool {
		return error('v.eval: os.${fn_name} expects bool argument at index ${idx}')
	}
	return args[idx] as bool
}

fn expect_os_int(fn_name string, args []Value, idx int) !i64 {
	if idx >= args.len || args[idx] !is i64 {
		return error('v.eval: os.${fn_name} expects integer argument at index ${idx}')
	}
	return args[idx] as i64
}

fn expect_os_string_array(fn_name string, args []Value, idx int) ![]string {
	if idx >= args.len || args[idx] !is ArrayValue {
		return error('v.eval: os.${fn_name} expects []string argument at index ${idx}')
	}
	arr := args[idx] as ArrayValue
	mut out := []string{cap: arr.values.len}
	for v in arr.values {
		if v !is string {
			return error('v.eval: os.${fn_name} expects []string elements at index ${idx}')
		}
		out << v as string
	}
	return out
}

fn expect_os_opt_params(fn_name string, args []Value, idx int, allowed_field string) !StructValue {
	if args.len <= idx {
		return StructValue{}
	}
	if args[idx] !is StructValue {
		return error('v.eval: os.${fn_name} expects params struct at index ${idx}')
	}
	sv := args[idx] as StructValue
	for k, _ in sv.fields {
		if k != allowed_field {
			return error('v.eval: os.${fn_name} unknown param `${k}`')
		}
	}
	return sv
}

fn expect_os_param_bool(fn_name string, field string, val Value) !bool {
	if val !is bool {
		return error('v.eval: os.${fn_name} param `${field}` expects bool')
	}
	return val as bool
}

fn expect_os_param_int(fn_name string, field string, val Value) !i64 {
	if val !is i64 {
		return error('v.eval: os.${fn_name} param `${field}` expects integer')
	}
	return val as i64
}

// Keep exit and panic inside the interpreter, even when the native shell
// runner rejects a command before launching a process.
fn (mut e Eval) execute_shell_result(name string, cmd string, res os.Result) !MaybeValue {
	if name == 'execute_opt' {
		if res.exit_code != 0 {
			return found_val(eval_err_result(error(res.output)))
		}
		return found_val(eval_ok_result(os_result_value(res)))
	}
	if name == 'execute' || res.exit_code == 0 {
		return found_val(os_result_value(res))
	}
	e.write_stderr('failed    cmd: ${cmd}\nfailed   code: ${res.exit_code}\n')
	if name == 'execute_or_exit' {
		e.write_stderr('${res.output}\n')
		return IError(ExitSignalError{ code: 1 })
	}
	return script_panic(res.output)
}

fn shell_command_argv(cmd string) []string {
	$if windows {
		return ['cmd.exe', '/d', '/s', '/c', cmd]
	} $else {
		return ['sh', '-c', cmd]
	}
}

fn found_val(val Value) MaybeValue {
	return MaybeValue{
		found: true
		value: val
	}
}
