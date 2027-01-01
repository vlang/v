module main

import os
import v.util.vtest.native_fixture

$if macos && arm64 {
	import time
}

const native_test_compiler = os.join_path(os.vtmp_dir(), 'arm64_run_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(native_test_compiler) or {}
}

fn exec_native(args []string) os.Result {
	return native_fixture.run('arm64', @VEXE, native_test_compiler, args)
}

fn test_native_live_reload_program_compiles() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_live_reload_${os.getpid()}.v')
		output := os.join_path(os.vtmp_dir(), 'arm64_live_reload_${os.getpid()}')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.cp(os.join_path(@VEXEROOT, 'examples', 'hot_reload', 'message.v'), path) or { panic(err) }
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'-os', 'macos', '-o', output, path])
		assert result.exit_code == 0, result.output
		assert os.exists(output), 'native live reload program must link'
	}
}

fn test_native_hot_fn_extracts_self_contained_function() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_hot_self_${os.getpid()}.v')
		output := os.join_path(os.vtmp_dir(), 'arm64_hot_self_${os.getpid()}.bin')
		linked := os.join_path(os.vtmp_dir(), 'arm64_hot_self_${os.getpid()}')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
			os.rm(linked) or {}
		}
		os.cp(os.join_path(@VEXEROOT, 'examples', 'hot_reload', 'native_counter.v'), path) or {
			panic(err)
		}
		link := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'-os', 'macos', '-o', linked, path])
		assert link.exit_code == 0, link.output
		extract := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'-os', 'macos', '-hot-fn', 'next_value', '-o', output, path])
		assert extract.exit_code == 0, extract.output
		assert os.file_size(output) > 0, 'extracted function must not be empty'
	}
}

fn test_native_hot_fn_extracts_linux_function() {
	root := os.join_path(os.vtmp_dir(), 'arm64_linux_hot_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'counter.v')
	output := os.join_path(root, 'next_value.bin')
	// Keep the hot function reachable in the source program; -hot-fn builds only its body.
	os.write_file(path, 'fn next_value() int { return 42 }\nfn main() { assert next_value() == 42 }\n')!
	extract := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
		'-os', 'linux', '-hot-fn', 'next_value', '-o', output, path])
	assert extract.exit_code == 0, extract.output
	code := os.read_bytes(output)!
	assert code.len > 0, 'extracted Linux function must not be empty'
	assert code.len % 4 == 0, 'extracted function must contain complete ARM64 instructions'
}

fn test_native_hot_fn_rejects_function_needing_fixups() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_hot_reject_${os.getpid()}.v')
		output := os.join_path(os.vtmp_dir(), 'arm64_hot_reject_${os.getpid()}.bin')
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
		}
		os.cp(os.join_path(@VEXEROOT, 'examples', 'hot_reload', 'message.v'), path) or {
			panic(err)
		}
		// `print_message` calls other functions and uses string literals, so
		// extraction must fail instead of emitting broken machine code.
		extract := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'-os', 'macos', '-hot-fn', 'print_message', '-o', output, path])
		assert extract.exit_code != 0, extract.output
	}
}

fn test_native_linux_object_and_executable_output() {
	root := os.join_path(os.vtmp_dir(), 'arm64_linux_link_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'hello_world.v')
	object := os.join_path(root, 'hello_world.o')
	executable := os.join_path(root, 'hello_world')
	os.write_file(path, 'fn main() { println("hello world") }\n')!
	command := ['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'native', '-arch', 'arm64',
		'-os', 'linux']
	mut object_args := command.clone()
	object_args << ['-o', object, path]
	built := exec_native(object_args)
	assert built.exit_code == 0, built.output
	bytes := os.read_bytes(object)!
	assert bytes[..4] == [u8(0x7f), `E`, `L`, `F`]
	assert bytes[16] == 1 // ET_REL
	assert bytes[18] == 183 // EM_AARCH64
	// Object emission must work even when a target linker is unavailable.
	mut can_link := false
	$if linux && arm64 {
		can_link = true
	}
	for cc in ['aarch64-linux-gnu-gcc', 'aarch64-linux-musl-gcc'] {
		if _ := os.find_abs_path_of_executable(cc) { can_link = true }
	}
	if !can_link { return }
	mut executable_args := command.clone()
	// Exercise the default output name as in `v -b native -arch arm64 hello_world.v`.
	executable_args << path
	linked := exec_native(executable_args)
	assert linked.exit_code == 0, linked.output
	elf := os.read_bytes(executable)!
	assert elf[..4] == [u8(0x7f), `E`, `L`, `F`]
	assert elf[16] == 2 // ET_EXEC
	assert elf[18] == 183 // EM_AARCH64
	$if linux && arm64 {
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'hello world'
	}
}

fn linux_arm64_test_c_compiler() ?string {
	for candidate in ['aarch64-linux-gnu-gcc', 'aarch64-linux-musl-gcc'] {
		if path := os.find_abs_path_of_executable(candidate) {
			return path
		}
	}
	$if linux && arm64 {
		return 'cc'
	}
	return none
}

fn test_native_linux_links_source_library_directives() {
	cc := linux_arm64_test_c_compiler() or { return }
	root := os.join_path(os.vtmp_dir(), 'arm64_linux_flags_${os.getpid()} with spaces')
	dependency := os.join_path(root, 'native_dep')
	os.mkdir_all(dependency)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'arm64_source_flags_test' }\n")!
	c_source := os.join_path(root, 'dependency.c')
	c_object := os.join_path(root, 'dependency.o')
	library := os.join_path(dependency, 'libarm64_source_dependency.a')
	os.write_file(c_source, 'int arm64_source_dependency(void) { return 42; }\n')!
	compiled := os.exec([cc, '-c', c_source, '-o', c_object])
	assert compiled.exit_code == 0, compiled.output
	archiver := os.exec([cc, '-print-prog-name=ar'])
	assert archiver.exit_code == 0, archiver.output
	archived := os.exec([archiver.output.trim_space(), 'rcs', library, c_object])
	assert archived.exit_code == 0, archived.output
	os.write_file(os.join_path(dependency, 'dependency.c.v'), r'module native_dep
#flag linux -L "@DIR"
#flag linux -l arm64_source_dependency
#flag darwin -l arm64_wrong_target
fn C.arm64_source_dependency() int
pub fn value() int { return C.arm64_source_dependency() }
')!
	path := os.join_path(root, 'program.v')
	executable := os.join_path(root, 'program')
	os.write_file(path, 'import native_dep\nfn main() { exit(native_dep.value() - 42) }\n')!
	linked := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64', '-os',
		'linux', '-cc', cc, '-o', executable, path])
	assert linked.exit_code == 0, linked.output
	elf := os.read_bytes(executable)!
	assert elf[..4] == [u8(0x7f), `E`, `L`, `F`]
	$if linux && arm64 {
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
	}
}

fn test_native_linux_keeps_exports_called_from_c_objects() {
	cc := linux_arm64_test_c_compiler() or { return }
	root := os.join_path(os.vtmp_dir(), 'arm64_linux_export_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	c_source := os.join_path(root, 'callback.c')
	c_object := os.join_path(root, 'callback.o')
	os.write_file(c_source, 'extern int external_callback(void);\nint call_callback(void) { return external_callback(); }\n')!
	compiled := os.exec([cc, '-c', c_source, '-o', c_object])
	assert compiled.exit_code == 0, compiled.output
	path := os.join_path(root, 'program.v')
	executable := os.join_path(root, 'program')
	os.write_file(path, r'#flag linux "@DIR/callback.o"
fn C.call_callback() int
fn helper() int { return 42 }
@[export: "external_callback"]
fn callback() int { return helper() }
fn main() { exit(C.call_callback() - 42) }
')!
	linked := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64', '-os',
		'linux', '-cc', cc, '-o', executable, path])
	assert linked.exit_code == 0, linked.output
	$if linux && arm64 {
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
	}
}

fn test_native_linux_links_environment_cflags_before_explicit_flags() {
	cc := linux_arm64_test_c_compiler() or { return }
	root := os.join_path(os.vtmp_dir(), 'arm64_linux_cflags_${os.getpid()} with spaces')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	c_source := os.join_path(root, 'dependency.c')
	c_object := os.join_path(root, 'dependency.o')
	os.write_file(c_source, 'int environment_dependency(void) { return 42; }\n')!
	compiled := os.exec([cc, '-c', c_source, '-o', c_object])
	assert compiled.exit_code == 0, compiled.output
	os.write_file(os.join_path(root, 'order.c'), '#if V_ARM64_LINK_ORDER != 2\n#error explicit flags must follow environment flags\n#endif\n')!
	path := os.join_path(root, 'program.v')
	executable := os.join_path(root, 'program')
	os.write_file(path, r'#flag linux "@DIR/order.c"
fn C.environment_dependency() int
fn main() { exit(C.environment_dependency() - 42) }
')!
	linked := exec_native(['env', 'VFLAGS=',
		'CFLAGS=${os.quoted_path(c_object)} -DV_ARM64_LINK_ORDER=1', @VEXE, '-gc', 'none', '-nocache',
		'-b', 'arm64', '-os', 'linux', '-cc', cc, '-cflags', '-DV_ARM64_LINK_ORDER=2', '-o',
		executable, path])
	assert linked.exit_code == 0, linked.output
	$if linux && arm64 {
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
	}
}

fn test_native_linux_run_variadic_calls_arguments_and_exit_status() {
	$if linux && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_linux_run_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		path := os.join_path(root, 'program.v')
		os.write_file(path, r'fn C.printf(format &u8, ...) int
fn main() {
	args := arguments()
	if args.len != 2 || args[1] != "carried" { exit(23) }
	C.printf(c"%d %.1f %d %d %d %d %d %d %d\n", 42, 3.5, 2, 3, 4, 5, 6, 7, 8)
	exit(17)
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-b', 'native', '-arch', 'arm64', 'run',
			path, 'carried'])
		assert result.exit_code == 17, result.output
		assert result.output.contains('42 3.5 2 3 4 5 6 7 8'), result.output
		assert !os.exists(path.all_before_last('.'))
	}
}

fn test_native_run_forwards_arguments_and_exit_status() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_run_dispatch_${os.getpid()}.v')
		output := path.all_before_last('.')
		kept_output := output + '_kept'
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
			os.rm(kept_output) or {}
		}
		os.write_file(path, r'module main
fn main() {
    args := arguments()
    if args.len != 3 || args[1] != "carried" { exit(23) }
    println("native run: " + args[1])
    if args[2] == "fail" { exit(17) }
}
')!
		command := ['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64']
		for expected_exit in [0, 17] {
			mut args := command.clone()
			args << ['run', path, 'carried', if expected_exit == 0 { 'pass' } else { 'fail' }]
			result := exec_native(args)
			assert result.exit_code == expected_exit, result.output
			assert result.output.contains('native run: carried'), result.output
			assert !os.exists(output), 'run must remove its temporary binary'
		}
		mut args := command.clone()
		args << ['-o', kept_output, 'run', path, 'carried', 'pass']
		result := exec_native(args)
		assert result.exit_code == 0, result.output
		assert result.output.contains('native run: carried'), result.output
		assert os.exists(kept_output), 'an explicit output must survive run'
	}
}

fn test_native_test_compilation_runs_the_test_binary() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_test_dispatch_${os.getpid()}_test.v')
		defer {
			os.rm(path) or {}
			os.rm(path.all_before_last('.')) or {}
		}
		os.write_file(path, r'fn init() { println("module init") }
fn testsuite_begin() { println("suite begin") }
fn testsuite_end() { println("suite end") }
fn before_each() { println("before each") }
fn after_each() { println("after each") }
fn test_native_entrypoint() {
    println("native test executed")
    assert 7 * 6 == 42
}
fn test_second() { println("second test executed") }
')!
		command := ['env', 'VFLAGS=', 'VTEST_ONLY_FN=', @VEXE, '-gc', 'none', '-nocache', '-b',
			'arm64']
		mut all_tests := command.clone()
		all_tests << path
		result := exec_native(all_tests)
		assert result.exit_code == 0, result.output
		assert result.output.contains('module init\nsuite begin\nbefore each\nnative test executed\nafter each\nbefore each\nsecond test executed\nafter each\nsuite end'), result.output
		for pattern in ['test_native*', 'main.test_native*'] {
			mut selected_tests := command.clone()
			selected_tests << ['-run-only', pattern, path]
			selected := exec_native(selected_tests)
			assert selected.exit_code == 0, selected.output
			assert selected.output.contains('native test executed'), selected.output
			assert !selected.output.contains('second test executed'), selected.output
			assert selected.output.contains('suite end'), selected.output
		}
		os.write_file(path, r'fn test_optional() ? { println("optional passed") }
fn test_result() ! { println("result passed") }
')!
		returned := exec_native(all_tests)
		assert returned.exit_code == 0, returned.output
		assert returned.output.contains('optional passed\nresult passed'), returned.output
		os.write_file(path, r'fn test_optional() ? { return none }
')!
		propagation_failure := exec_native(all_tests)
		assert propagation_failure.exit_code != 0, propagation_failure.output
		assert propagation_failure.output.contains('failed propagation'), propagation_failure.output
		os.write_file(path, r'fn test_result() ! { return error("expected failure") }
')!
		result_failure := exec_native(all_tests)
		assert result_failure.exit_code != 0, result_failure.output
		assert result_failure.output.contains('failed propagation'), result_failure.output
		os.write_file(path, r'fn test_native_entrypoint() { assert 7 * 6 == 41 }
')!
		failure := exec_native(all_tests)
		assert failure.exit_code != 0, failure.output
	}
}

fn test_native_isnil_checks_callback_field_value() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_callback_field_${os.getpid()}.v')
		defer {
			os.rm(path) or {}
			os.rm(path.all_before_last('.')) or {}
		}
		os.write_file(path, r'struct Hooks {
mut:
	hook fn (int) int = unsafe { nil }
}

fn double_value(n int) int {
	return 2 * n
}

fn check(h &Hooks) int {
	if !isnil(h.hook) {
		return h.hook(21)
	}
	return -1
}

fn main() {
	mut h := Hooks{}
	println(check(h))
	h.hook = double_value
	println(check(h))
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'run', path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '-1\n42', result.output
	}
}

fn test_native_selective_import_array_field_stride() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_import_field_${os.getpid()}')
		os.mkdir_all(os.join_path(root, 'model'))!
		defer { os.rmdir_all(root) or {} }
		os.mkdir_all(os.join_path(root, 'queue'))!
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'demo' }")!
		os.write_file(os.join_path(root, 'model', 'model.v'), 'module model\npub type Id = i32\n')!
		os.write_file(os.join_path(root, 'queue', 'queue.v'), r'module queue

import model { Id }

struct Queue {
mut:
	ids []Id
}

pub fn run() {
	mut q := Queue{}
	q.ids << [Id(1), Id(2), Id(3)]
	for id in q.ids {
		println(int(id))
	}
}
')!
		os.write_file(os.join_path(root, 'main.v'), 'module main\nimport queue\nfn main() { queue.run() }\n')!
		for flags in [[]string{}, ['-prod']] {
			mut args := ['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64']
			args << flags
			args << ['run', root]
			result := exec_native(args)
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == '1\n2\n3', result.output
		}
	}
}

fn test_native_self_build_array_fields_and_embedded_defaults() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_self_fields_${os.getpid()}')
		os.mkdir_all(os.join_path(root, 'model'))!
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'demo' }")!
		os.write_file(os.join_path(root, 'model', 'model.v'), r'module model

pub struct Data {
pub:
	len int
}

pub type DataRef = &Data

const empty = &Data{}

pub struct Wrapper {
	DataRef = empty
}
')!
		os.write_file(os.join_path(root, 'main.v'), r'module main

import model

struct Watch {
mut:
	ids [2]int
}

fn show(items []model.Wrapper) {
	for item in items {
		println(item.len)
	}
}

fn visit(p voidptr) {
	chunks := unsafe { &[][]model.Wrapper(p) }
	show((*chunks)[1])
}

fn main() {
	mut w := Watch{}
	w.ids = [12, 13]!
	saved := w.ids
	w.ids = [-1, -1]!
	println(w.ids[0])
	w.ids = saved
	println(w.ids[1])
	a := [[model.Wrapper{len: 12}], [model.Wrapper{len: 23}]]
	visit(&a)
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-building-v', '-gc', 'none', '-nocache',
			'-b', 'arm64', 'run', root])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '-1\n13\n23', result.output
	}
}

fn test_native_self_launcher_executes_its_helper() {
	$if macos && arm64 {
		result := exec_native(['env', 'VFLAGS=', 'VTOOLS_NO_CACHE=1', 'VSELF_SHOULD_FAIL=1', @VEXE,
			'-b', 'arm64', 'self', 'x2'])
		assert result.exit_code != 0, result.output
		assert result.output.contains('v self failed'), result.output
	}
}

fn publish_native_live_edit(path string, source string, mtime i64) ! {
	staged := path + '.tmp'
	defer { os.rm(staged) or {} }
	os.write_file(staged, source)!
	os.utime(staged, mtime, mtime)!
	// Publish the contents and timestamp together so the reloader cannot see a partial edit.
	os.rename(staged, path)!
}

fn test_native_live_reload_installs_new_code_after_an_edit() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64 \$ live reload ${os.getpid()}.v')
		output := path.all_before_last('.')
		log := output + '.log'
		defer {
			os.rm(path) or {}
			os.rm(output) or {}
			os.rm(log) or {}
		}
		source := 'module main\nfn C.puts(s &u8) int\nfn C.fflush(f voidptr) int\nfn C.usleep(us u32) int\nfn init() { C.puts(c"initialized") }\nfn helper(n int) int { return n + 3 }\n@[live]\nfn hot(n int) int { return n + 1 }\nstruct LiveHolder { bias int }\nstruct OtherHolder {}\n@[live]\nfn (h LiveHolder) value(n int) int { return n + 1 + h.bias }\nfn (h OtherHolder) value(n int) int { return 99 }\nfn main() { holder := LiveHolder{}; other := OtherHolder{}; mut saved := hot; mut captured := false; for { value := hot(7); if other.value(7) != 99 || holder.value(7) != value { C.puts(c"method mismatch"); C.fflush(unsafe { nil }); return }; if value == 8 { C.puts(c"before") } else if value == 9 { if !captured { saved = hot; captured = true }; C.puts(c"after") } else if value == 10 && saved(7) == 9 { C.puts(c"again") }; C.fflush(unsafe { nil }); C.usleep(100000) } }\n'
		os.write_file(path, source)!
		initial_mtime := os.file_last_mod_unix(path)
		built := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'-os', 'macos', '-o', output, path])
		assert built.exit_code == 0, built.output
		mut process := os.new_process('/bin/sh')
		process.set_args(['-c', 'exec ${os.quoted_path(output)} > ${os.quoted_path(log)} 2>&1'])
		process.run()
		defer {
			if process.is_alive() { process.signal_kill() }
			process.wait()
			process.close()
		}
		mut saw_before := false
		for _ in 0 .. 100 {
			if (os.read_file(log) or { '' }).contains('before') {
				saw_before = true
				break
			}
			if !process.is_alive() {
				break
			}
			time.sleep(50 * time.millisecond)
		}
		assert saw_before, 'process state: ${process.status}; output: ${os.read_file(log) or { '' }}'
		assert (os.read_file(log) or { '' }).contains('initialized')
		publish_native_live_edit(path, source.replace('return n + 1', 'return n + 2'),
			initial_mtime + 1)!
		mut saw_after := false
		for _ in 0 .. 600 {
			if (os.read_file(log) or { '' }).contains('after') {
				saw_after = true
				break
			}
			if !process.is_alive() { break }
			time.sleep(50 * time.millisecond)
		}
		assert saw_after, os.read_file(log) or { '' }
		// One extraction succeeds before the method needs a fixup; publish neither and retry.
		failed_mtime := initial_mtime + 2
		publish_native_live_edit(path, source.replace('return n + 1', 'return n + 3').replace('return n + 3 + h.bias', 'return helper(n)'),
			failed_mtime)!
		mut saw_failure := false
		for _ in 0 .. 600 {
			if (os.read_file(log) or { '' }).contains('[live] rebuild failed') {
				saw_failure = true
				break
			}
			if !process.is_alive() { break }
			time.sleep(50 * time.millisecond)
		}
		assert saw_failure, os.read_file(log) or { '' }
		// Keep the failed timestamp to verify the reloader retries it after the repair.
		publish_native_live_edit(path, source.replace('return n + 1', 'return n + 3'),
			failed_mtime)!
		mut saw_again := false
		for _ in 0 .. 600 {
			if (os.read_file(log) or { '' }).contains('again') {
				saw_again = true
				break
			}
			if !process.is_alive() { break }
			time.sleep(50 * time.millisecond)
		}
		// `again` also checks that the pointer captured after the first reload remains callable.
		assert saw_again, os.read_file(log) or { '' }
	}
}

fn test_native_live_reload_watches_each_source_file() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_live_files_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		main_path := os.join_path(root, 'main.v')
		other_path := os.join_path(root, 'other.v')
		output := os.join_path(root, 'program')
		log := os.join_path(root, 'program.log')
		source := 'module main\nfn C.puts(s &u8) int\nfn C.fflush(f voidptr) int\nfn C.usleep(us u32) int\n@[live]\nfn hot_a(n int) int { return n + 1 }\nfn main() { for { a := hot_a(7); b := hot_b(7); if a == 8 && b == 8 { C.puts(c"before") } else if a == 8 && b == 9 { C.puts(c"secondary changed") } else if a == 9 && b == 9 { C.puts(c"both changed") }; C.fflush(unsafe { nil }); C.usleep(100000) } }\n'
		other_source := 'module main\n@[live]\nfn hot_b(n int) int { return n + 1 }\n'
		os.write_file(main_path, source)!
		os.write_file(other_path, other_source)!
		initial_mtime := os.file_last_mod_unix(main_path)
		built := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'-o', output, root])
		assert built.exit_code == 0, built.output
		mut process := os.new_process('/bin/sh')
		process.set_args(['-c', 'exec ${os.quoted_path(output)} > ${os.quoted_path(log)} 2>&1'])
		process.run()
		defer {
			if process.is_alive() { process.signal_kill() }
			process.wait()
			process.close()
		}
		mut saw_before := false
		for _ in 0 .. 100 {
			if (os.read_file(log) or { '' }).contains('before') {
				saw_before = true
				break
			}
			if !process.is_alive() { break }
			time.sleep(50 * time.millisecond)
		}
		assert saw_before, os.read_file(log) or { '' }
		publish_native_live_edit(other_path, other_source.replace('return n + 1', 'return n + 2'),
			initial_mtime + 10)!
		mut saw_secondary := false
		for _ in 0 .. 600 {
			if (os.read_file(log) or { '' }).contains('secondary changed') {
				saw_secondary = true
				break
			}
			if !process.is_alive() { break }
			time.sleep(50 * time.millisecond)
		}
		assert saw_secondary, os.read_file(log) or { '' }
		// This timestamp remains below the other file's: a single maximum would miss it.
		publish_native_live_edit(main_path, source.replace('return n + 1', 'return n + 2'),
			initial_mtime + 2)!
		mut saw_both := false
		for _ in 0 .. 600 {
			if (os.read_file(log) or { '' }).contains('both changed') {
				saw_both = true
				break
			}
			if !process.is_alive() { break }
			time.sleep(50 * time.millisecond)
		}
		assert saw_both, os.read_file(log) or { '' }
	}
}

fn test_native_join_path_forwards_variadic_components() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_join_path_${os.getpid()}.v')
		defer { os.rm(path) or {} }
		os.write_file(path, r'module main
import os
fn asset(parts ...string) string {
    return os.join_path("data", ...parts)
}
fn main() {
    assert asset() == "data"
    assert asset("logo.png") == "data/logo.png"
    assert asset("models", "hero") == "data/models/hero"
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'run', path])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_c_struct_size_without_declared_fields() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_opaque_options_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'opaque' }")!
		os.write_file(os.join_path(root, 'options.h'), 'struct options { long values[7]; };
struct incomplete;
')!
		os.write_file(os.join_path(root, 'main.c.v'), r'module main
#include "@VMODROOT/options.h"
struct C.options {}
struct C.incomplete {}
fn main() {
    assert sizeof(C.options) == 56
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_darwin_packs_fixed_c_stack_arguments() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_stack_args_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'stack_args' }")!
		os.write_file(os.join_path(root, 'args.h'), 'static inline int packed_args(int a, int b, int c, int d, int e, int f, int g, int h,
    int i, int j, unsigned char k, unsigned short l, long long m) {
    return i == 9 && j == 10 && k == 11 && l == 12 && m == 13;
}
')!
		os.write_file(os.join_path(root, 'main.c.v'), r'module main
#include "@VMODROOT/args.h"
fn C.packed_args(int, int, int, int, int, int, int, int, int, int, u8, u16, i64) int
fn main() {
    assert C.packed_args(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, u8(11), u16(12), i64(13)) == 1
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_prealloc_arena_can_be_reused_across_frames() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_arena_frames_${os.getpid()}.v')
		defer { os.rm(path) or {} }
		os.write_file(path, r'module main
import arena
fn main() {
    mut memory := arena.new()
    for i in 0 .. 3 {
        memory.push()
        assert memory.is_current()
        value := "ab".repeat(i + 2)
        assert memory.owns(value.str)
        memory.pop()
        assert value.len == 2 * (i + 2)
        memory.reset()
        assert memory.used() == 0
    }
    memory.free()
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-prealloc', '-nocache',
			'-d', 'arm64_external_link', '-b', 'arm64', 'run', path])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_float_branch_values_use_result_width() {
	$if macos && arm64 {
		path := os.join_path(os.vtmp_dir(), 'arm64_float_branches_${os.getpid()}.v')
		defer { os.rm(path) or {} }
		os.write_file(path, r'module main
fn scale(x f32) f32 {
    size := if x > 1.6 { f32(1.05) } else { 0.65 }
    return size * x
}
fn factor(i int) f32 {
    return match i {
        0 { f32(1.25) }
        1 { 0.65 }
        else { 0.55 }
    }
}
fn main() {
    assert scale(1) == f32(0.65)
    assert scale(2) == f32(2.1)
    assert factor(0) == f32(1.25)
    assert factor(1) == f32(0.65)
    assert factor(2) == f32(0.55)
}
')!
		result := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-nocache', '-b', 'arm64',
			'run', path])
		assert result.exit_code == 0, result.output
	}
}

fn test_native_live_directory_reloads_saved_callback_and_preserves_state() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64 live project ${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		output := os.join_path(root, 'app')
		log := os.join_path(root, 'log')
		path := os.join_path(root, 'tick.c.v')
		os.write_file(os.join_path(root, 'main.c.v'), r'module main
fn C.usleep(us u32) int
fn C.fflush(f voidptr) int
fn main() {
    mut state := State{}
    saved := tick
    for {
        saved(mut state)
        C.fflush(unsafe { nil })
        C.usleep(50000)
    }
}
')!
		shadow_path := os.join_path(root, 'shadow.v')
		shadow := r'module main
fn (mut s State) cast_hero() {
    amount := 56
    if amount != 56 { println(amount) }
    if true {
        //unused := 12*4*211
        // return
    }
    if true {
        unused := 12*4*5
        //return
    }
    s.drawn = true
}
'
		os.write_file(shadow_path, shadow)!
		source := r'module main
fn C.getpgrp() int
fn C.getpgid(pid int) int
__global count int
struct State {
mut:
    frames int
    drawn bool
}
fn step() int { return 1 }
fn (mut s State) advance() { s.frames += step() }
fn tick(mut s State) {
    C.getpgrp()
    s.advance()
    s.drawn = false
    s.cast_hero()
    count++
    if !s.drawn {
        println("shadow hidden")
        return
    }
    if s.frames > 1 && count > 1 {
        println("before")
    }
}
'
		os.write_file(path, source)!
		// Publish a second save after compilation, before the watcher can install
		// the first image. This makes the race independent of compiler speed.
		compiler := native_fixture.compiler_path('arm64', @VEXE, native_test_compiler)
		wrapper := os.join_path(root, 'compiler')
		next := os.join_path(root, 'next')
		early := os.join_path(root, 'early')
		resave := os.join_path(root, 'resave')
		withhold := os.join_path(root, 'withhold')
		os.cp(compiler, wrapper)!
		os.chmod(wrapper, 0o700)!
		result := os.exec(['env', 'VFLAGS=-enable-globals', 'VJOBS=2', wrapper, '-gc', 'none',
			'-cflags', '-DV_ARM64_LIVE_TEST_SMALL_HISTORY', '-b', 'arm64', '-live', '-cc', 'clang',
			'-o', output, root])
		assert result.exit_code == 0, result.output
		os.rm(wrapper)!
		// Hold the compiler at startup until the watcher notices the edit.
		// Resave before parsing and again after the watcher acknowledges parsing.
		// The output path immediately precedes the project path in live_args.
		// The reload compiler must keep the build directory and options
		// even when the application starts elsewhere with different settings.
		os.write_file(wrapper, '#!/bin/sh\nset -e\ntest "\$VJOBS" = 2\ntest -z "\$VFLAGS"\n' +
			'test . -ef ${os.quoted_path(os.getwd())}\n' +
			r'for arg do output=$previous; previous=$arg; done
' +
			'if test -f ${os.quoted_path(resave)}; then touch ${os.quoted_path(path)}\n' +
			r'i=0
while ! test -d "$output.verify" && test "$i" -lt 100; do
    sleep 0.05
    i=$((i+1))
done
test -d "$output.verify"
fi
' +
			'if test -f ${os.quoted_path(early)}; then mv ${os.quoted_path(early)} ${os.quoted_path(path)}\n' +
			r'i=0
while ! test -d "$output.cancel" && test "$i" -lt 100; do
    sleep 0.05
    i=$((i+1))
done
fi
' +
			'VEXE=${os.quoted_path(compiler)} ${os.quoted_path(compiler)} "\$@"\n' +
			'if test -f ${os.quoted_path(withhold)}; then rm "\$output.key"; echo withheld; fi\n' +
			'if test -f ${os.quoted_path(resave)}; then rm ${os.quoted_path(resave)}\n' +
			r'i=0
while test -d "$output.parsed" && test "$i" -lt 100; do
    sleep 0.05
    i=$((i+1))
done
' +
			'touch ${os.quoted_path(path)}\nfi\n' +
			'if test -f ${os.quoted_path(next)}; then mv ${os.quoted_path(next)} ${os.quoted_path(path)}; fi\n')!
		os.chmod(wrapper, 0o700)!
		mut process := os.new_process('/bin/sh')
		process.set_args(['-c',
			'cd ${os.quoted_path(root)} || exit 1; export VJOBS=1 VFLAGS=-check; exec ${os.quoted_path(output)} > ${os.quoted_path(log)} 2>&1'])
		process.run()
		defer {
			if process.is_alive() { process.signal_kill() }
			process.wait()
			process.close()
		}
		// Drop the only call to getpgrp. Other imports (including fflush)
		// must retain the host's slots. A new getpgid import still fails.
		edited := source.replace('    C.getpgrp()\n', '')
		// Change only the method. Its caller must see the early return even
		// when the saved callback and its frame state predate this edit.
		hidden := shadow.replace('//return', 'return').replace('4*5', '4*21')
		// Wait for the snapshot before changing any files. Each expression
		// must reach code generation, including previously unseen operators.
		for _ in 0 .. 1200 {
			if (os.read_file(log) or { '' }).contains('[live] compiler ready') { break }
			time.sleep(50 * time.millisecond)
		}
		assert os.read_file(log)!.contains('[live] compiler ready')
		for i, body in [shadow.replace('// return', 'return'), hidden,
			shadow.replace('12*4*5', '10+3*4'), shadow.replace('amount := 56', 'amount := 23+5*9')] {
			start := os.read_file(log)!.len
			os.write_file(shadow_path, body)!
			expected := ['shadow hidden', 'shadow hidden', 'before', '\n68\n'][i]
			marker := '[live] installed incremental image'
			mut recent := ''
			for _ in 0 .. 200 {
				recent = os.read_file(log)![start..]
				if !process.is_alive() || recent.contains('[live] rebuilding')
					|| (recent.contains(marker) && recent.all_after(marker).contains(expected)) {
					break
				}
				time.sleep(50 * time.millisecond)
			}
			assert recent.contains('[live] recompiled State.cast_hero'), recent
			assert recent.contains('[live] rebuilt 1 of '), recent
			assert recent.contains(marker) && recent.all_after(marker).contains(expected), recent
			assert !recent.contains('[live] rebuilding'), recent
		}
		restore_start := os.read_file(log)!.len
		os.write_file(shadow_path, shadow)!
		for _ in 0 .. 200 {
			if os.read_file(log)![restore_start..].contains('without rebuilding') { break }
			time.sleep(50 * time.millisecond)
		}
		assert os.read_file(log)![restore_start..].contains('without rebuilding')
		full_start := os.read_file(log)!.len
		again := edited.replace('before', 'again').replace('return 1', 'return 0')
		for expected in ['before', 'sources unchanged', 'rebuild failed', 'after',
			'incompatible program layout or imports', 'again', 'latest'] {
			start := (os.read_file(log) or { '' }).len
			if expected == 'again' {
				os.write_file(resave, '')!
			}
			match expected {
				'before' {}
				'sources unchanged' {
					publish_native_live_edit(path, source, os.file_last_mod_unix(path))!
				}
				'rebuild failed' { os.write_file(path, 'module main\nfn broken(\n')! }
				'incompatible program layout or imports' {
					os.write_file(path, source.replace('C.getpgrp()\n    s.advance()', 'C.getpgid(0)\n    s.advance()'))!
				}
				'latest' {
					// Add a helper that sorts before existing dispatch slots.
					with_helper := edited.replace('println("before")', 'announce()') +
						'\nfn announce() { println("latest") }\n'
					os.write_file(early, with_helper.replace('return 1', 'return 0'))!
					os.write_file(path, source.replace('before', 'obsolete'))!
				}
				'after' {
					os.write_file(next, edited.replace('before', expected).replace('return 1', 'return 0'))!
					os.write_file(path, source.replace('before', 'superseded'))!
				}
				'again' { os.write_file(path, again)! }
				else {
					assert false
				}
			}
			for _ in 0 .. 1200 {
				if !process.is_alive() || (os.read_file(log) or { '' }).contains(expected) { break }
				time.sleep(50 * time.millisecond)
			}
			contents := os.read_file(log) or { '' }
			assert contents.contains(expected), contents
			if expected == 'again' {
				assert !os.exists(resave)
				assert contents[start..].count('[live] rebuilding') == 1, contents
			}
			if expected == 'latest' {
				assert contents.contains('[live] cancelled obsolete build'), contents
				assert contents[full_start..].count('[live] installed') == 3, contents
			}
			if expected == 'sources unchanged' {
				assert !contents.contains('[live] rebuilding'), contents
			}
			if expected == 'after' {
				assert contents.contains('[live] rebuilt '), contents
				assert contents.contains('[live] sources changed during build'), contents
				assert contents[full_start..].count('[live] installed') == 1, contents
			}
			assert process.is_alive()
		}
		// Replace the source during the first verification retry. The new
		// version gets its own retry, then the previous callback stays active.
		offset := os.read_file(log)!.len
		os.write_file(withhold, '')!
		os.write_file(resave, '')!
		unverified := edited.replace('before', 'unverified').replace('return 1', 'return 0')
		replacement := path + '.replacement'
		os.write_file(replacement, unverified.replace('unverified', 'unverified second'))!
		os.write_file(path, unverified)!
		retry := '[live] source verification failed, retrying'
		deadline := time.now().add(60 * time.second)
		for process.is_alive() && time.now() < deadline {
			if os.read_file(log)![offset..].contains(retry) {
				os.rename(replacement, path)!
				break
			}
			time.sleep(2 * time.millisecond)
		}
		assert !os.exists(replacement), os.read_file(log)!
		mut attempts := ''
		for _ in 0 .. 1200 {
			attempts = os.read_file(log)![offset..]
			if !process.is_alive() || attempts.contains('[live] installed')
				|| attempts.count('[live] rebuilding') > 3
				|| (attempts.contains('[live] rebuild failed')
					&& attempts.all_after('[live] rebuild failed').contains('latest')) {
				break
			}
			time.sleep(50 * time.millisecond)
		}
		os.rm(withhold)!
		assert attempts.count('[live] rebuilding') == 3, attempts
		assert attempts.count('withheld') == 3, attempts
		assert attempts.count(retry) == 2, attempts
		assert attempts.contains('[live] rebuild failed'), attempts
		assert attempts.all_after('[live] rebuild failed').contains('latest'), attempts
		assert !attempts.contains('unverified'), attempts
		// Revisit a patch, then exercise both patched and original bodies with
		// new source digests. Only count callbacks after each installation.
		after := edited.replace('before', 'after').replace('return 1', 'return 0')
		comment := '\n// unchanged code\n'
		for body in [after, after + comment, source + comment] {
			expected := if body == source + comment { 'before' } else { 'after' }
			start := os.read_file(log)!.len
			os.write_file(path, body)!
			mut recent := ''
			for _ in 0 .. 1200 {
				recent = os.read_file(log)![start..]
				if !process.is_alive() || recent.all_after('[live] installed').contains(expected) && recent.contains('[live] installed') {
					break
				}
				time.sleep(50 * time.millisecond)
			}
			assert recent.contains('[live] installed cached image'), recent
			assert recent.all_after('[live] installed cached image').contains(expected), recent
			assert process.is_alive()
		}
		// With the compiler gone, redo a previously installed patch and then
		// undo to the host. The saved callback must dispatch to both versions.
		os.rm(wrapper)!
		for expected in ['again', 'before'] {
			start := os.read_file(log)!.len
			edit := if expected == 'again' { again } else { source }
			// An editor can remove the old file before publishing its replacement.
			os.rm(path)!
			for _ in 0 .. 100 {
				if os.read_file(log)![start..].contains('[live] waiting for readable sources') {
					break
				}
				time.sleep(50 * time.millisecond)
			}
			assert os.read_file(log)![start..].contains('[live] waiting for readable sources')
			os.write_file(path, edit)!
			mut recent := ''
			for _ in 0 .. 200 {
				recent = os.read_file(log)![start..]
				if !process.is_alive() || recent.contains('[live] rebuilding') || (recent.contains('without rebuilding')
					&& recent.all_after('without rebuilding').contains(expected)) {
					break
				}
				time.sleep(50 * time.millisecond)
			}
			assert !recent.contains('[live] rebuilding'), recent
			assert recent.contains('without rebuilding'), recent
			assert recent.all_after('without rebuilding').contains(expected), recent
			assert process.is_alive()
		}
		// Successful builds filled all four patch slots. The first patch must
		// now need a compiler, even though the older host was just restored.
		start := os.read_file(log)!.len
		os.write_file(path, after)!
		failure := '[live] rebuild failed, keeping previous code'
		mut evicted := ''
		for _ in 0 .. 200 {
			evicted = os.read_file(log)![start..]
			if !process.is_alive() || evicted.contains('[live] installed')
				|| (evicted.contains(failure) && evicted.all_after(failure).contains('before')) {
				break
			}
			time.sleep(50 * time.millisecond)
		}
		assert evicted.contains('[live] rebuilding'), evicted
		assert evicted.contains(failure), evicted
		assert evicted.all_after(failure).contains('before'), evicted
		assert process.is_alive()
	}
}

fn test_native_live_detects_edit_between_build_and_launch() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_live_launch_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		path := os.join_path(root, 'main.c.v')
		output := os.join_path(root, 'app')
		source := r'module main
fn C.usleep(us u32) int
fn ready() bool { return false }
fn main() {
    for _ in 0 .. 1200 {
        if ready() {
            println("updated")
            return
        }
        C.usleep(50000)
    }
    exit(1)
}
'
		os.write_file(path, source)!
		built := exec_native(['env', 'VFLAGS=', @VEXE, '-gc', 'none', '-b', 'arm64', '-live', '-cc',
			'clang', '-o', output, root])
		assert built.exit_code == 0, built.output
		// A new file is invisible to the executable's original watcher. The
		// resident compiler must report the mismatch before the first edit.
		extra := os.join_path(root, 'extra.v')
		log := os.join_path(root, 'launch.log')
		os.write_file(extra, 'module main\nfn extra() {}\n')!
		mut process := os.new_process('/bin/sh')
		process.set_args(['-c', 'exec ${os.quoted_path(output)} > ${os.quoted_path(log)} 2>&1'])
		process.run()
		mut messages := ''
		for _ in 0 .. 1200 {
			messages = os.read_file(log) or { '' }
			if messages.contains('[live] compiler') || !process.is_alive() { break }
			time.sleep(50 * time.millisecond)
		}
		if process.is_alive() { process.signal_kill() }
		process.wait()
		process.close()
		assert messages.contains('[live] compiler sources differ from executable'), messages
		assert !messages.contains('[live] compiler ready'), messages
		os.rm(extra)!
		os.write_file(path, source.replace('return false', 'return true'))!
		result := os.exec([output])
		assert result.exit_code == 0, result.output
		assert result.output.contains('updated'), result.output
	}
}
