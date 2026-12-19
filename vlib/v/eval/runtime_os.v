module eval

import os
import v.flat

// Host operations used while loading source files and writing compiler output.
// Keep their Option/Result payloads in the same form as interpreted V calls.
fn (mut e Eval) maybe_call_runtime_os_builtin(fn_name string, args []Value) !MaybeValue {
	if e.comptime_mode {
		return error('vmeta: host operation `os.${fn_name}` is not available at compile time')
	}
	match fn_name {
		'real_path' { return runtime_os_value(Value(os.real_path(e.expect_string_arg(args, 0)!))) }
		'abs_path' { return runtime_os_value(Value(os.abs_path(e.expect_string_arg(args, 0)!))) }
		'norm_path' { return runtime_os_value(Value(os.norm_path(e.expect_string_arg(args, 0)!))) }
		'base' { return runtime_os_value(Value(os.base(e.expect_string_arg(args, 0)!))) }
		'file_name' { return runtime_os_value(Value(os.file_name(e.expect_string_arg(args, 0)!))) }
		'file_ext' { return runtime_os_value(Value(os.file_ext(e.expect_string_arg(args, 0)!))) }
		'parent_dir' {
			return runtime_os_value(Value(os.parent_dir(e.expect_string_arg(args, 0)!)))
		}
		'is_abs_path' {
			return runtime_os_value(Value(os.is_abs_path(e.expect_string_arg(args, 0)!)))
		}
		'is_file' { return runtime_os_value(Value(os.is_file(e.expect_string_arg(args, 0)!))) }
		'is_executable' {
			return runtime_os_value(Value(os.is_executable(e.expect_string_arg(args, 0)!)))
		}
		'is_link' { return runtime_os_value(Value(os.is_link(e.expect_string_arg(args, 0)!))) }
		'getwd' { return runtime_os_value(Value(os.getwd())) }
		'executable' { return runtime_os_value(Value(os.executable())) }
		'home_dir' { return runtime_os_value(Value(os.home_dir())) }
		'cache_dir' { return runtime_os_value(Value(os.cache_dir())) }
		'vtmp_dir' { return runtime_os_value(Value(os.vtmp_dir())) }
		'vmodules_dir' { return runtime_os_value(Value(os.vmodules_dir())) }
		'vmodules_paths' { return runtime_os_value(runtime_os_strings(os.vmodules_paths())) }
		'getuid' { return runtime_os_value(Value(i64(os.getuid()))) }
		'geteuid' { return runtime_os_value(Value(i64(os.geteuid()))) }
		'page_size' { return runtime_os_value(Value(i64(os.page_size()))) }
		'config_dir' {
			value := os.config_dir() or { return signed_parser_error(err, false) }
			return runtime_os_success(Value(value))
		}
		'hostname' {
			value := os.hostname() or { return signed_parser_error(err, false) }
			return runtime_os_success(Value(value))
		}
		'find_abs_path_of_executable' {
			value := os.find_abs_path_of_executable(e.expect_string_arg(args, 0)!) or {
				return signed_parser_error(err, false)
			}
			return runtime_os_success(Value(value))
		}
		'open', 'create', 'open_append', 'open_file' {
			path := e.expect_string_arg(args, 0)!
			file := match fn_name {
				'open' { os.open(path) or { return signed_parser_error(err, false) } }
				'create' { os.create(path) or { return signed_parser_error(err, false) } }
				'open_append' { os.open_append(path) or { return signed_parser_error(err, false) } }
				else {
					mode := e.expect_string_arg(args, 1)!
					mut options := []int{}
					for arg in args[2..] { options << int(e.value_as_int(arg)!) }
					os.open_file(path, mode, ...options) or {
						return signed_parser_error(err, false)
					}
				}
			}
			return runtime_os_success(e.runtime_os_file(file))
		}
		'getenv_opt' {
			value := os.getenv_opt(e.expect_string_arg(args, 0)!) or {
				return runtime_os_value(void_value())
			}
			return runtime_os_value(e.adapt_value_to_type_name(Value(value), flat.source_type_id('?string')))
		}
		'environ' {
			mut entries := []MapEntry{}
			for key, value in os.environ() {
				entries << MapEntry{ key: Value(key), value: Value(value) }
			}
			return runtime_os_value(Value(MapValue{
				key_type_name:   flat.source_type_string
				value_type_name: flat.source_type_string
				default_value:   new_value_reference(Value(''))
				entries:         entries
			}))
		}
		'setenv' {
			if args.len != 3 { return error('v.eval: os.setenv expects three arguments') }
			return runtime_os_value(Value(i64(os.setenv(e.expect_string_arg(args, 0)!,
				e.expect_string_arg(args, 1)!, e.value_as_bool(args[2])!))))
		}
		'unsetenv' {
			return runtime_os_value(Value(i64(os.unsetenv(e.expect_string_arg(args, 0)!))))
		}
		'read_file' {
			value := os.read_file(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(Value(value))
		}
		'read_bytes' {
			value := os.read_bytes(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(Value(ArrayValue{
				elem_type_name: flat.source_type_u8
				values:         value.map(e.adapt_value_to_type_name(Value(i64(it)), flat.source_type_u8))
			}))
		}
		'read_lines' {
			value := os.read_lines(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(runtime_os_strings(value))
		}
		'ls' {
			value := os.ls(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(runtime_os_strings(value))
		}
		'stat', 'lstat' {
			path := e.expect_string_arg(args, 0)!
			value := if fn_name == 'stat' {
				os.stat(path) or { return signed_parser_error(err, false) }
			} else {
				os.lstat(path) or { return signed_parser_error(err, false) }
			}
			return runtime_os_success(e.runtime_os_stat(value))
		}
		'file_size' {
			return runtime_os_value(e.adapt_value_to_type_name(Value(i64(os.file_size(e.expect_string_arg(args, 0)!))),
				flat.source_type_u64))
		}
		'file_last_mod_unix' {
			return runtime_os_value(e.adapt_value_to_type_name(Value(os.file_last_mod_unix(e.expect_string_arg(args, 0)!)),
				flat.source_type_i64))
		}
		'write_file' {
			os.write_file(e.expect_string_arg(args, 0)!, e.expect_string_arg(args, 1)!) or {
				return signed_parser_error(err, false)
			}
			return runtime_os_success(void_value())
		}
		'write_file_array' {
			bytes := e.runtime_os_byte_array_arg(args, 1)!
			os.write_file_array(e.expect_string_arg(args, 0)!, bytes) or {
				return signed_parser_error(err, false)
			}
			return runtime_os_success(void_value())
		}
		'write_lines' {
			if args.len != 2 || args[1] !is ArrayValue {
				return error('v.eval: os.write_lines expects a path and a string array')
			}
			array := args[1] as ArrayValue
			values := e.array_values(array)!
			os.write_lines(e.expect_string_arg(args, 0)!, values.map(e.value_string(it))) or {
				return signed_parser_error(err, false)
			}
			return runtime_os_success(void_value())
		}
		'mkdir', 'mkdir_all' {
			path := e.expect_string_arg(args, 0)!
			mut mode := u32(0o777)
			if args.len > 1 {
				if args[1] !is StructValue {
					return error('v.eval: os.${fn_name} expects MkdirParams')
				}
				params := args[1] as StructValue
				if value := params.fields['mode'] { mode = u32(e.value_as_int(value)!) }
			}
			if fn_name == 'mkdir' {
				os.mkdir(path, mode: mode) or { return signed_parser_error(err, false) }
			} else {
				os.mkdir_all(path, mode: mode) or { return signed_parser_error(err, false) }
			}
			return runtime_os_success(void_value())
		}
		'chdir' {
			os.chdir(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'rm' {
			os.rm(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'rmdir' {
			os.rmdir(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'rmdir_all' {
			os.rmdir_all(e.expect_string_arg(args, 0)!) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'rename' {
			os.rename(e.expect_string_arg(args, 0)!, e.expect_string_arg(args, 1)!) or {
				return signed_parser_error(err, false)
			}
			return runtime_os_success(void_value())
		}
		'cp' {
			mut fail_if_exists := false
			if args.len > 2 {
				if args[2] !is StructValue { return error('v.eval: os.cp expects CopyParams') }
				params := args[2] as StructValue
				if value := params.fields['fail_if_exists'] {
					fail_if_exists = e.value_as_bool(value)!
				}
			}
			os.cp(e.expect_string_arg(args, 0)!, e.expect_string_arg(args, 1)!,
				fail_if_exists: fail_if_exists
			) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'mv' {
			mut overwrite := true
			if args.len > 2 {
				if args[2] !is StructValue { return error('v.eval: os.mv expects MvParams') }
				params := args[2] as StructValue
				if value := params.fields['overwrite'] { overwrite = e.value_as_bool(value)! }
			}
			os.mv(e.expect_string_arg(args, 0)!, e.expect_string_arg(args, 1)!,
				overwrite: overwrite
			) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'chmod' {
			if args.len != 2 { return error('v.eval: os.chmod expects a path and mode') }
			os.chmod(e.expect_string_arg(args, 0)!, int(e.value_as_int(args[1])!)) or {
				return signed_parser_error(err, false)
			}
			return runtime_os_success(void_value())
		}
		else { return e.maybe_call_runtime_process_builtin(fn_name, args) }
	}
}

fn (mut e Eval) runtime_os_file(file os.File) Value {
	e.runtime_os_next_file++
	id := e.runtime_os_next_file
	e.runtime_os_files[id] = file
	return StructValue{
		type_name: flat.source_type_id('os.File')
		fields:    {
			'fd':             Value(i64(file.fd))
			'is_opened':      Value(file.is_opened)
			'__eval_file_id': Value(i64(id))
		}
	}
}

// Release handles even when the interpreted program exits through an error.
fn (mut e Eval) close_runtime_os_files() {
	for _, stored in e.runtime_os_files {
		mut file := stored
		if file.is_opened { file.close() }
	}
	e.runtime_os_files.clear()
}

fn (mut e Eval) maybe_call_runtime_os_method(receiver StructValue, method_name string, args []Value) !MaybeValue {
	if receiver.type_name == flat.source_type_id('os.Stat')
		&& method_name in ['get_filetype', 'get_mode'] {
		if e.comptime_mode {
			return error('vmeta: host operation `os.Stat.${method_name}` is not available at compile time')
		}
		mode := u32(e.value_as_int(receiver.fields['mode'] or { Value(i64(0)) })!)
		stat := os.Stat{ mode: mode }
		if method_name == 'get_filetype' {
			return runtime_os_value(Value(EnumValue{
				type_name: flat.source_type_id('os.FileType')
				value:     i64(stat.get_filetype())
			}))
		}
		return runtime_os_value(runtime_os_file_mode(stat.get_mode()))
	}
	if receiver.type_name != flat.source_type_id('os.File')
		|| method_name !in ['close', 'flush', 'write_string', 'writeln', 'write', 'write_full_buffer',
			'write_ptr', 'read', 'read_bytes', 'read_bytes_at', 'read_into_ptr', 'eof', 'seek',
			'tell'] {
		return MaybeValue{}
	}
	if e.comptime_mode {
		return error('vmeta: host operation `os.File.${method_name}` is not available at compile time')
	}
	id := int(e.value_as_int(receiver.fields['__eval_file_id'] or { Value(i64(0)) })!)
	mut file := e.runtime_os_files[id] or {
		return signed_parser_error(error('file is not opened by this evaluator'), false)
	}
	defer { e.runtime_os_files[id] = file }
	match method_name {
		'close' {
			if file.is_opened { file.close() }
			return runtime_os_value(void_value())
		}
		'flush' {
			if file.is_opened { file.flush() }
			return runtime_os_value(void_value())
		}
		'write_string', 'writeln' {
			text := e.expect_string_arg(args, 0)!
			count := if method_name == 'write_string' {
				file.write_string(text) or { return signed_parser_error(err, false) }
			} else {
				file.writeln(text) or { return signed_parser_error(err, false) }
			}
			return runtime_os_success(Value(i64(count)))
		}
		'write' {
			bytes := e.runtime_os_byte_array_arg(args, 0)!
			count := file.write(bytes) or { return signed_parser_error(err, false) }
			return runtime_os_success(Value(i64(count)))
		}
		'write_full_buffer', 'write_ptr' {
			if args.len != 2 {
				return error('v.eval: os.File.${method_name} expects a pointer and byte count')
			}
			count := e.value_as_int(args[1])!
			if count < 0 || count > 0x7fffffff {
				return error('v.eval: invalid file buffer size ${count}')
			}
			bytes := e.native_read_bytes(args[0], int(count))!
			if method_name == 'write_ptr' {
				written := file.write(bytes) or { return runtime_os_value(Value(i64(0))) }
				return runtime_os_value(Value(i64(written)))
			}
			file.write_string(bytes.bytestr()) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'read_bytes', 'read_bytes_at' {
			if args.len == 0 { return error('v.eval: os.File.${method_name} expects a byte count') }
			count := e.value_as_int(args[0])!
			if count < 0 || count > 0x7fffffff {
				return error('v.eval: invalid file buffer size ${count}')
			}
			bytes := if method_name == 'read_bytes' {
				file.read_bytes(int(count))
			} else {
				if args.len < 2 { return error('v.eval: os.File.read_bytes_at expects an offset') }
				file.read_bytes_at(int(count), u64(e.value_as_int(args[1])!))
			}
			return runtime_os_value(e.runtime_os_bytes(bytes))
		}
		'read_into_ptr' {
			if args.len != 2 {
				return error('v.eval: os.File.read_into_ptr expects a pointer and byte count')
			}
			count := e.value_as_int(args[1])!
			if count < 0 || count > 0x7fffffff {
				return error('v.eval: invalid file buffer size ${count}')
			}
			mut bytes := []u8{len: int(count)}
			read := file.read(mut bytes) or { return runtime_os_read_error(err) }
			e.native_write_bytes(args[0], bytes[..read])!
			return runtime_os_success(Value(i64(read)))
		}
		'read' {
			if args.len != 1 {
				return error('v.eval: os.File.read expects a byte array')
			}
			argument := args[0]
			buffer := if argument is ReferenceValue {
				e.reference_read(argument)!
			} else {
				argument
			}
			if buffer !is ArrayValue { return error('v.eval: os.File.read expects a byte array') }
			array := buffer as ArrayValue
			if e.normalize_type_name(array.elem_type_name) != flat.source_type_u8 {
				return error('v.eval: os.File.read expects []u8')
			}
			mut bytes := []u8{len: array.array_len()}
			read := file.read(mut bytes) or { return runtime_os_read_error(err) }
			if read > 0 {
				e.native_write_bytes(Value(e.array_data_reference(array)!), bytes[..read])!
			}
			return runtime_os_success(Value(i64(read)))
		}
		'eof' {
			if !file.is_opened { return error('v.eval: os.File.eof called on a closed file') }
			return runtime_os_value(Value(file.eof()))
		}
		'seek' {
			if args.len != 2 { return error('v.eval: os.File.seek expects an offset and mode') }
			position := e.value_as_int(args[0])!
			mode := e.value_as_int(args[1])!
			if mode < 0 || mode > 2 { return error('v.eval: invalid seek mode ${mode}') }
			seek_mode := match mode {
				0 { os.SeekMode.start }
				1 { os.SeekMode.current }
				else { os.SeekMode.end }
			}
			file.seek(position, seek_mode) or { return signed_parser_error(err, false) }
			return runtime_os_success(void_value())
		}
		'tell' {
			position := file.tell() or { return signed_parser_error(err, false) }
			return runtime_os_success(e.adapt_value_to_type_name(Value(position), flat.source_type_i64))
		}
		else { return MaybeValue{} }
	}
}

// C output gathers owned strings and byte arrays into iovecs. Resolve every
// simulated pointer before giving the host writer a native byte slice.
fn (mut e Eval) runtime_os_writev(args []Value) !MaybeValue {
	if e.comptime_mode {
		return error('vmeta: host operation `C.writev` is not available at compile time')
	}
	if args.len != 3 || args[1] !is ReferenceValue {
		return error('v.eval: C.writev expects a file descriptor, iovec pointer, and count')
	}
	fd := int(e.value_as_int(args[0])!)
	count := e.value_as_int(args[2])!
	if count < 0 || count > 0x7fffffff {
		e.runtime_os_errno = runtime_os_errno_code('EINVAL')
		return runtime_os_value(Value(i64(-1)))
	}
	mut id := 0
	for key, file in e.runtime_os_files {
		if file.is_opened && file.fd == fd {
			id = key
			break
		}
	}
	if id == 0 {
		e.runtime_os_errno = runtime_os_errno_code('EBADF')
		return runtime_os_value(Value(i64(-1)))
	}
	mut file := e.runtime_os_files[id] or { return error('v.eval: missing host file') }
	defer { e.runtime_os_files[id] = file }
	pointer := args[1] as ReferenceValue
	mut written := i64(0)
	for i in 0 .. int(count) {
		value := e.reference_read(e.reference_offset(pointer, i)!)!
		if value !is StructValue { return error('v.eval: C.writev expects iovec elements') }
		length := e.value_as_int(value.fields['iov_len'] or { return error('v.eval: missing iov_len') })!
		if length < 0 || length > 0x7fffffff {
			return error('v.eval: invalid iovec byte count ${length}')
		}
		buffer := value.fields['iov_base'] or { return error('v.eval: missing iov_base') }
		bytes := e.native_read_bytes(buffer, int(length))!
		file.write_string(bytes.bytestr()) or {
			e.runtime_os_errno = if err.code() > 0 {
				err.code()
			} else {
				runtime_os_errno_code('EIO')
			}
			return runtime_os_value(Value(if written > 0 { written } else { i64(-1) }))
		}
		written += length
	}
	return runtime_os_value(Value(written))
}

fn runtime_os_read_error(err IError) MaybeValue {
	if err is os.Eof {
		return runtime_os_value(Value(StructValue{
			type_name: eval_type_result
			fields:    {
				'is_error': Value(true)
				'err':      Value(StructValue{ type_name: flat.source_type_id('os.Eof') })
				'data':     void_value()
			}
		}))
	}
	return signed_parser_error(err, false)
}

fn runtime_os_errno_code(name string) int {
	constant := runtime_os_c_constant(name)
	if constant.value is i64 { return int(constant.value) }
	return 0
}

fn (e &Eval) runtime_os_byte_array_arg(args []Value, index int) ![]u8 {
	if index >= args.len || args[index] !is ArrayValue {
		return error('v.eval: expected a byte array')
	}
	array := args[index] as ArrayValue
	if e.normalize_type_name(array.elem_type_name) != flat.source_type_u8 {
		return error('v.eval: expected []u8')
	}
	mut bytes := []u8{cap: array.array_len()}
	for value in e.array_values(array)! { bytes << u8(e.value_as_int(value)!) }
	return bytes
}

fn (e &Eval) runtime_os_bytes(bytes []u8) Value {
	return ArrayValue{
		elem_type_name: flat.source_type_u8
		values:         bytes.map(e.adapt_value_to_type_name(Value(i64(it)), flat.source_type_u8))
	}
}

fn runtime_os_file_mode(mode os.FileMode) Value {
	return StructValue{
		type_name: flat.source_type_id('os.FileMode')
		fields:    {
			'typ':    Value(EnumValue{ type_name: flat.source_type_id('os.FileType'), value: i64(mode.typ) })
			'owner':  runtime_os_file_permission(mode.owner)
			'group':  runtime_os_file_permission(mode.group)
			'others': runtime_os_file_permission(mode.others)
		}
	}
}

fn runtime_os_file_permission(permission os.FilePermission) Value {
	return StructValue{
		type_name: flat.source_type_id('os.FilePermission')
		fields:    {
			'read':    Value(permission.read)
			'write':   Value(permission.write)
			'execute': Value(permission.execute)
		}
	}
}

fn runtime_os_value(value Value) MaybeValue {
	return MaybeValue{ found: true, value: value }
}

fn runtime_os_success(value Value) MaybeValue {
	return runtime_os_value(Value(StructValue{
		type_name: eval_type_result
		fields:    {
			'is_error': Value(false)
			'err':      Value('')
			'data':     value
		}
	}))
}

fn runtime_os_strings(values []string) Value {
	return ArrayValue{
		elem_type_name: flat.source_type_string
		values:         values.map(Value(it))
	}
}

fn (e &Eval) runtime_os_stat(value os.Stat) Value {
	return StructValue{
		type_name: flat.source_type_id('os.Stat')
		fields:    {
			'dev':   e.adapt_value_to_type_name(Value(i64(value.dev)), flat.source_type_u64)
			'inode': e.adapt_value_to_type_name(Value(i64(value.inode)), flat.source_type_u64)
			'mode':  e.adapt_value_to_type_name(Value(i64(value.mode)), flat.source_type_u32)
			'nlink': e.adapt_value_to_type_name(Value(i64(value.nlink)), flat.source_type_u64)
			'uid':   e.adapt_value_to_type_name(Value(i64(value.uid)), flat.source_type_u32)
			'gid':   e.adapt_value_to_type_name(Value(i64(value.gid)), flat.source_type_u32)
			'rdev':  e.adapt_value_to_type_name(Value(i64(value.rdev)), flat.source_type_u64)
			'size':  e.adapt_value_to_type_name(Value(i64(value.size)), flat.source_type_u64)
			'atime': e.adapt_value_to_type_name(Value(value.atime), flat.source_type_i64)
			'mtime': e.adapt_value_to_type_name(Value(value.mtime), flat.source_type_i64)
			'ctime': e.adapt_value_to_type_name(Value(value.ctime), flat.source_type_i64)
		}
	}
}
