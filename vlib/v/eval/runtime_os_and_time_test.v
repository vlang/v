module eval

import os
import runtime
import time
import v.parser

fn test_eval_host_files_preserve_results_and_metadata() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_files_${os.getpid()}')
	os.rmdir_all(dir) or {}
	defer { os.rmdir_all(dir) or {} }
	mut e := create()
	e.set_script_args(['probe', dir])
	e.run_text('import os
fn main() {
	dir := os.args[1]
	os.mkdir_all(dir) or { panic("mkdir failed") }
	path := os.join_path(dir, "sample.v")
	os.write_file(path, "alpha\\nbeta\\n") or { panic("write failed") }
	text := os.read_file(path) or { panic("read failed") }
	assert text == "alpha\\nbeta\\n"
	lines := os.read_lines(path) or { panic("lines failed") }
	assert lines == ["alpha", "beta"]
	bytes := os.read_bytes(path) or { panic("bytes failed") }
	assert bytes.len == 11
	assert bytes[0] == u8(97)
	assert sizeof(bytes[0]) == 1
	os.write_file_array(path, bytes) or { panic("write bytes failed") }
	assert (os.read_bytes(path) or { []u8{} }) == bytes
	entries := os.ls(dir) or { panic("ls failed") }
	assert entries == ["sample.v"]
	stat := os.stat(path) or { panic("stat failed") }
	lstat := os.lstat(path) or { panic("lstat failed") }
	assert stat.size == u64(11)
	assert stat.inode == lstat.inode
	assert stat.dev == lstat.dev
	assert int(stat.get_filetype()) == 1
	assert stat.get_mode().owner.read
	assert stat.mtime == os.file_last_mod_unix(path)
	assert os.file_size(path) == stat.size
	assert os.is_file(path)
	assert os.file_ext(path) == ".v"
	assert os.file_name(path) == "sample.v"
	assert os.base(path) == "sample.v"
	assert os.is_abs_path(os.abs_path(path))
	assert os.page_size() >= 4096
	assert os.real_path(path) == os.norm_path(os.join_path(os.real_path(dir), ".", "sample.v"))
	new_path := os.join_path(dir, "renamed.v")
	os.rename(path, new_path) or { panic("rename failed") }
	assert !os.exists(path)
	os.write_lines(new_path, ["one", "two"]) or { panic("write_lines failed") }
	assert (os.read_lines(new_path) or { []string{} }) == ["one", "two"]
	copy_path := os.join_path(dir, "copy.v")
	os.cp(new_path, copy_path) or { panic("copy failed") }
	mut protected := false
	os.cp(new_path, copy_path, fail_if_exists: true) or { protected = true }
	assert protected
	protected = false
	os.mv(new_path, copy_path, overwrite: false) or { protected = true }
	assert protected
	os.chmod(copy_path, 0o600) or { panic("chmod failed") }
	os.mv(copy_path, new_path) or { panic("move failed") }
	assert !os.exists(copy_path)
	os.rm(new_path) or { panic("rm failed") }
	os.rmdir(dir) or { panic("rmdir failed") }
	println("files")
}
') or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == 'files\n'
	assert !os.exists(dir)
}

fn test_eval_host_file_errors_take_or_branches() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_missing_${os.getpid()}')
	os.rmdir_all(dir) or {}
	mut e := create()
	e.set_script_args(['probe', dir])
	e.run_text('import os
fn load(path string) !string {
	return os.read_file(path)!
}
fn main() {
	path := os.args[1]
	assert (load(path) or { "fallback" }) == "fallback"
	assert (os.ls(path) or { ["missing"] }) == ["missing"]
	mut failed := false
	os.write_file(os.join_path(path, "child"), "data") or { failed = true }
	assert failed
	println("errors")
}
') or { panic(err) }
	assert e.stdout() == 'errors\n'
	result := e.maybe_call_runtime_os_builtin('stat', [Value(dir)]) or { panic(err) }
	assert result.found
	wrapped := result.value as StructValue
	assert (wrapped.fields['is_error'] or { void_value() }) == Value(true)
	host_error := (wrapped.fields['err'] or { panic('missing error') }) as StructValue
	assert e.value_string(host_error.fields['msg'] or { Value('') }).len > 0
	assert e.value_as_int(host_error.fields['code'] or { Value(i64(0)) }) or { i64(0) } != 0
}

fn test_eval_host_environment_preserves_missing_and_empty_values() {
	name := 'V_EVAL_HOST_ENV_${os.getpid()}'
	before := os.getenv_opt(name)
	defer {
		if value := before { os.setenv(name, value, true) } else { os.unsetenv(name) }
	}
	// The bridge reports what the host does. On Windows, `os.setenv` stores through the CRT,
	// where `_wputenv("NAME=")` removes the variable instead of keeping an empty value.
	empty_value := $if windows { 'missing' } $else { '' }
	os.setenv(name, '', true)
	assert (os.getenv_opt(name) or { 'missing' }) == empty_value
	os.unsetenv(name)
	mut e := create()
	e.set_script_args(['probe', name, empty_value])
	e.run_text('import os
fn main() {
	name := os.args[1]
	assert (os.getenv_opt(name) or { "missing" }) == "missing"
	assert os.setenv(name, "", true) == 0
	assert (os.getenv_opt(name) or { "missing" }) == os.args[2]
	assert os.setenv(name, "first", true) == 0
	assert os.setenv(name, "second", false) == 0
	assert os.getenv(name) == "first"
	environment := os.environ()
	assert environment[name] == "first"
	assert os.unsetenv(name) == 0
	assert (os.getenv_opt(name) or { "missing" }) == "missing"
	println("environment")
}
') or { panic(err) }
	assert e.stdout() == 'environment\n'
}

fn test_eval_host_working_directory_and_root_queries() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_cwd_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	cwd := os.getwd()
	defer {
		os.chdir(cwd) or {}
		os.rmdir_all(dir) or {}
	}
	mut e := create()
	e.set_script_args(['probe', dir, os.executable(), os.home_dir(), os.cache_dir(), os.vtmp_dir()])
	e.run_text('import os
fn main() {
	os.chdir(os.args[1]) or { panic("chdir failed") }
	assert os.getwd() == os.real_path(os.args[1])
	assert os.executable() == os.args[2]
	assert os.home_dir() == os.args[3]
	assert os.cache_dir() == os.args[4]
	assert os.vtmp_dir() == os.args[5]
	println("paths")
}
') or { panic(err) }
	assert e.stdout() == 'paths\n'
}

fn test_eval_host_adapters_remain_unavailable_to_comptime() {
	mut e := create()
	e.comptime_mode = true
	e.maybe_call_runtime_os_builtin('getwd', []) or {
		assert err.msg() == 'vmeta: host operation `os.getwd` is not available at compile time'
		return
	}
	assert false
}

fn test_eval_host_file_handles_preserve_position_and_closed_identity() {
	path := os.join_path(os.vtmp_dir(), 'eval_host_handle_${os.getpid()}.txt')
	defer { os.rm(path) or {} }
	mut e := create()
	e.set_script_args(['probe', path])
	e.run_text('import os
fn main() {
	path := os.args[1]
	mut file := os.create(path) or { panic("create failed") }
	assert file.is_opened
	assert (file.write_string("first") or { -1 }) == 5
	assert (file.writeln(" line") or { -1 }) == 6
	assert (file.tell() or { i64(-1) }) == 11
	file.flush()
	assert (os.read_file(path) or { "" }) == "first line\\n"
	mut alias := file
	file.close()
	assert !file.is_opened
	mut append := os.open_append(path) or { panic("append failed") }
	assert (alias.write_string("bad") or { -1 }) == -1
	assert (append.write([u8(65), 0, 66]) or { -1 }) == 3
	append.close()
	mut input := os.open(path) or { panic("open failed") }
	assert input.read_bytes_at(3, 11) == [u8(65), 0, 66]
	assert input.read_bytes(5) == "first".bytes()
	input.close()
	mut sequential := os.open(path) or { panic("reopen failed") }
	mut buffer := []u8{len: 20}
	assert (sequential.read(mut buffer) or { -1 }) == 14
	assert buffer[..5] == "first".bytes()
	read := sequential.read(mut buffer) or {
		assert err is os.Eof
		0
	}
	assert read == 0
	sequential.close()
	println("handles")
}
') or { panic(err) }
	assert e.stdout() == 'handles\n'
	mut expected := 'first line\n'.bytes()
	expected << [u8(65), 0, 66]
	assert os.read_bytes(path) or { []u8{} } == expected
}

fn test_eval_host_file_cleanup_closes_unreturned_handles() {
	path := os.join_path(os.vtmp_dir(), 'eval_host_cleanup_${os.getpid()}.txt')
	defer { os.rm(path) or {} }
	mut e := create()
	opened := e.maybe_call_runtime_os_builtin('create', [Value(path)]) or { panic(err) }
	assert opened.found
	assert e.runtime_os_files.len == 1
	e.close_runtime_os_files()
	assert e.runtime_os_files.len == 0
}

fn test_eval_host_file_buffers_and_vectored_output_use_managed_pointers() {
	path := os.join_path(os.vtmp_dir(), 'eval_host_buffers_${os.getpid()}.txt')
	defer { os.rm(path) or {} }
	mut e := create()
	e.set_script_args(['probe', path])
	e.run_text('import os
struct C.iovec {
	iov_base voidptr
	iov_len uint
}
fn C.writev(int, &C.iovec, int) int
fn main() {
	mut file := os.create(os.args[1]) or { panic("create failed") }
	first := "prefix:"
	unsafe { file.write_full_buffer(first.str, uint(first.len)) or { panic("buffer write failed") } }
	file.flush()
	left := "abc"
	right := "def"
	vectors := [C.iovec{ iov_base: left.str, iov_len: uint(left.len) },
		C.iovec{ iov_base: right.str, iov_len: uint(right.len) }]
	assert unsafe { C.writev(file.fd, &vectors[0], 2) } == 6
	assert unsafe { C.writev(-1, &vectors[0], 2) } == -1
	assert C.errno == C.EBADF
	file.close()
	assert (os.read_file(os.args[1]) or { "" }) == "prefix:abcdef"
	println("buffers")
}
') or { panic(err) }
	assert e.stdout() == 'buffers\n'
}

fn test_eval_host_file_read_uses_registered_mutable_parameter_signature() {
	dir := os.join_path(os.vtmp_dir(), 'eval_host_read_signature_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'input.txt')
	os.write_file(path, 'abcdefghij') or { panic(err) }
	source := os.join_path(dir, 'read.v')
	os.write_file(source, 'import os
struct Buffer { mut: data []u8 }
fn main() {
	mut input := os.open(os.args[1]) or { panic(err) }
	mut backing := []u8{len: 8, init: u8(90)}
	alias := unsafe { backing[..] }
	pointer := unsafe { &backing[1] }
	mut view := unsafe { backing[1..6] }
	assert (input.read(mut view) or { panic(err) }) == 5
	assert backing == [u8(90), 97, 98, 99, 100, 101, 90, 90]
	assert alias[1] == u8(97)
	assert unsafe { *pointer } == u8(97)
	mut buffer := Buffer{data: []u8{len: 8, init: u8(88)}}
	field_alias := unsafe { buffer.data[..] }
	assert (input.read(mut buffer.data) or { panic(err) }) == 5
	assert buffer.data == [u8(102), 103, 104, 105, 106, 88, 88, 88]
	assert field_alias[0] == u8(102)
	assert (input.read(mut buffer.data) or { 0 }) == 0
	assert buffer.data[0] == u8(102)
	input.close()
	mut again := os.open(os.args[1]) or { panic(err) }
	unsafe {
		storage := malloc(12)
		vmemset(storage, 81, 12)
		mut native := []u8(array{data: storage, len: 12, cap: 12, element_size: 1})
		assert (again.read(mut native) or { panic(err) }) == 10
		assert native[0] == u8(97)
		assert native[9] == u8(106)
		assert native[10] == u8(81)
		assert (&u8(storage))[0] == u8(97)
		free(storage)
	}
	again.close()
	println("read")
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', source,
		path])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	e.set_script_args([source, path])
	mut p := parser.Parser.new(&e.prefs)
	// Loading the actual declaration gives read its mut []u8 parameter, so the
	// evaluator passes a managed reference instead of an untyped array value.
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'os', 'file.c.v'))
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'os', 'os.c.v'))
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
	assert e.stdout() == 'read\n'
}

fn test_eval_runtime_time_preserves_calendar_and_fractional_timestamps() {
	mut e := create()
	e.run_text('import time
fn main() {
	t := time.unix_nanosecond(1_700_000_000, 123_456_789)
	assert t.year == 2023
	assert t.month == 11
	assert t.day == 14
	assert t.hour == 22
	assert t.minute == 13
	assert t.second == 20
	assert t.nanosecond == 123_456_789
	assert t.unix() == i64(1_700_000_000)
	assert t.unix_milli() == i64(1_700_000_000_123)
	assert t.unix_micro() == i64(1_700_000_000_123_456)
	assert t.unix_nano() == i64(1_700_000_000_123_456_789)
	assert t.is_utc()
	assert t.str() == "2023-11-14 22:13:20"
	assert t.format_ss_milli() == "2023-11-14 22:13:20.123"
	assert t.add(2 * time.second).unix() == i64(1_700_000_002)
	assert t.add_seconds(-2).unix() == i64(1_699_999_998)
	assert t.add_days(1).day == 15
	assert time.unix_nano(1_700_000_000_123_456_789).nanosecond == 123_456_789
	assert time.unix_micro(1_700_000_000_123_456).nanosecond == 123_456_000
	assert time.unix_milli(1_700_000_000_123).nanosecond == 123_000_000
	assert time.unix(0).year == 1970
	assert time.unix(0).unix() == i64(0)
	println("timestamps")
}
') or { panic(err) }
	assert e.stdout() == 'timestamps\n'
}

fn test_eval_runtime_clocks_and_duration_units() {
	mut e := create()
	e.run_text('import time
fn main() {
	before := time.sys_mono_now()
	now := time.now()
	after := time.sys_mono_now()
	assert after >= before
	assert now.year >= 1970
	assert time.utc().is_utc()
	assert time.since(time.unix(0)).seconds() > 0
	assert time.until(time.unix(0)).nanoseconds() < 0
	assert time.second.nanoseconds() == i64(1_000_000_000)
	assert time.second.microseconds() == i64(1_000_000)
	assert time.second.milliseconds() == i64(1_000)
	assert time.second.seconds() == 1.0
	assert time.minute.minutes() == 1.0
	assert time.hour.hours() == 1.0
	assert time.millisecond.str() == "1.000ms"
	assert time.microsecond.str() == "1.000us"
	time.sleep(0)
	println("clocks")
}
') or { panic(err) }
	assert e.stdout() == 'clocks\n'
}

fn test_eval_runtime_used_memory_query() {
	if amount := runtime.used_memory() {
		assert amount > 0
		mut e := create()
		e.run_text('import runtime
fn main() {
	used := runtime.used_memory() or { panic(err) }
	assert used > 0
	assert sizeof(used) == sizeof(u64)
}
') or { panic(err) }
	}
}

fn test_eval_runtime_stopwatch_pause_stop_restart_and_pointer_receivers() {
	mut e := create()
	e.run_text('import time
fn main() {
	mut sw := time.new_stopwatch(auto_start: false)
	assert sw.elapsed().nanoseconds() == i64(0)
	mut pointer := &sw
	pointer.start()
	assert sw.start > 0
	sw.stop()
	stopped := sw.elapsed().nanoseconds()
	assert stopped >= 0
	assert sw.elapsed().nanoseconds() == stopped
	sw.pause()
	assert sw.start == u64(0)
	assert sw.elapsed().nanoseconds() == stopped
	sw.start()
	sw.stop()
	assert sw.elapsed().nanoseconds() >= stopped
	pointer.restart()
	assert sw.start > 0
	assert sw.end == u64(0)
	sw.pause()
	assert sw.elapsed().nanoseconds() >= 0
	println("stopwatch")
}
') or { panic(err) }
	assert e.stdout() == 'stopwatch\n'
}

fn test_eval_runtime_cpu_and_memory_queries_match_host() {
	previous := os.getenv_opt('VJOBS')
	defer {
		if value := previous { os.setenv('VJOBS', value, true) } else { os.unsetenv('VJOBS') }
	}
	os.setenv('VJOBS', '3', true)
	mut e := create()
	e.run_text('import runtime
fn main() {
	assert runtime.nr_jobs() == 3
	println(runtime.nr_cpus())
	println(runtime.is_64bit())
	println(runtime.is_little_endian())
	println(runtime.total_memory() or { uint(0) })
}
') or { panic(err) }
	amount := runtime.total_memory() or { uint(0) }
	assert e.stdout() == '${runtime.nr_cpus()}\n${runtime.is_64bit()}\n${runtime.is_little_endian()}\n${amount}\n'
}

fn test_eval_runtime_time_round_trips_local_and_utc_values() {
	mut e := create()
	for value in [time.now(), time.utc(), time.unix(0), time.unix(-1)] {
		wrapped := e.runtime_time_value(value)
		restored := e.runtime_time_from_value(wrapped) or { panic(err) }
		assert restored.unix() == value.unix()
		assert restored.nanosecond == value.nanosecond
		assert restored.is_local == value.is_local
		assert restored.year == value.year
		assert restored.month == value.month
		assert restored.day == value.day
	}
}

fn test_eval_runtime_clock_queries_are_rejected_at_compile_time() {
	mut e := create()
	e.comptime_mode = true
	e.maybe_call_runtime_time_builtin('time', 'now', []) or {
		assert err.msg() == 'vmeta: host operation `time.now` is not available at compile time'
		return
	}
	assert false
}
