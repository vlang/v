import os
import time
import v.cmdexec
import v.compiler_tests.driver_signals
import v.compiler_tests.module_cache_fixture { write_module_cache_file }
import v.pref
import v.util

const driver_cli_vlib_dir = os.dir(os.dir(os.dir(@FILE)))
const driver_cli_v3_dir = os.dir(os.dir(@FILE))
const driver_cli_v3_src = os.join_path(driver_cli_v3_dir, 'v.v')

fn driver_cli_compilers_dir() string {
	return os.join_path(os.vtmp_dir(), 'v3_driver_cli_compilers_${os.getpid()}')
}

fn testsuite_begin() {
	os.rmdir_all(driver_cli_compilers_dir()) or {}
}

fn testsuite_end() {
	os.rmdir_all(driver_cli_compilers_dir()) or {}
}

fn build_driver_cli_v3() string {
	// Preserve compiler build options inherited by standalone test invocations.
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('VFLAGS') == '' && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(driver_cli_v3_src) {
		return os.real_path(shared)
	}
	// Compiler self-builds already enable preallocation.
	return build_driver_cli_v3_with_flags(os.join_path(driver_cli_compilers_dir(), 'plain'), [])
}

fn build_driver_cli_v3_with_flags(root string, flags []string) string {
	// The compiler appends `.exe` to an extension-less `-o` target on Windows;
	// return the name it actually produces, so the callers can spawn it.
	mut bin := os.join_path(root, 'v3_driver_cli')
	$if windows {
		bin += '.exe'
	}
	if os.is_executable(bin) {
		return bin
	}
	os.mkdir_all(root) or { panic(err) }
	mut args := ['-gc', 'none']
	args << flags
	args << ['-path', '${driver_cli_vlib_dir}|@vlib|@vmodules', '-o', bin, driver_cli_v3_src]
	mut result := os.Result{}
	$if macos {
		mut environment := os.environ()
		environment['V_MACOS_V3_BOOTSTRAP'] = '1'
		result = run_driver_with_environment(@VEXE, args, environment)
	} $else {
		result = cmdexec.run(@VEXE, args)
	}
	if result.exit_code != 0 {
		os.rm(bin) or {}
	}
	assert result.exit_code == 0, result.output
	return bin
}

// driver_cli_executable is the executable that the driver writes for `path`, which
// gets the `.exe` suffix on Windows.
fn driver_cli_executable(path string) string {
	$if windows {
		return path + '.exe'
	}
	return path
}

// driver_cli_module_cache_args prepends to `args` a system C compiler that builds
// through the module cache. `-prod` bypasses that cache, so the tests of it build
// for development, and naming the compiler keeps them off the bundled TinyCC.
// The module cache does not compile with MSVC (only with TinyCC, Clang, GCC and
// MinGW), so on Windows they name the MinGW GCC.
fn driver_cli_module_cache_args(args []string) []string {
	mut result := []string{cap: args.len + 2}
	$if windows {
		result << ['-cc', 'gcc']
	} $else {
		result << ['-cc', 'cc']
	}
	result << args
	return result
}

fn assert_driver_cli_failure(v3_bin string, args []string, message string) {
	result := cmdexec.run(v3_bin, args)
	assert result.exit_code != 0, 'expected failure for ${args}: ${result.output}'
	assert result.output.contains(message), result.output
}

fn assert_driver_n_diagnostics(result os.Result, hidden bool) {
	assert result.exit_code == 0, result.output
	assert result.output.contains('warning:'), result.output
	assert result.output.contains('notice flag warning'), result.output
	assert result.output.contains('notice:') == !hidden, result.output
	assert result.output.contains('unused parameter: `notice_only`') == !hidden, result.output
}

fn test_driver_n_hides_notices() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_no_notices_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source_dir := os.join_path(root, 'input')
	os.mkdir_all(source_dir)!
	source := os.join_path(source_dir, 'main.v')
	// An unused parameter is a notice. (An unused variable, which this used, is a warning,
	// as in V1, so `-n` keeps it.)
	os.write_file(source, r'module main

import os

fn show(notice_only int) {
	println(os.args[1..].join("|"))
}

fn main() {
	$compile_warn("notice flag warning")
	show(1)
}
')!
	output := os.join_path(root, 'program')
	args := ['-nocolor', '-o', output, source]

	// Populate the cache, hide notices on repeated builds, then show them
	// again. Suppression must not discard diagnostics from the cache.
	assert_driver_n_diagnostics(cmdexec.run(v3_bin, args), false)
	for _ in 0 .. 2 {
		mut hidden_args := ['-n']
		hidden_args << args
		assert_driver_n_diagnostics(cmdexec.run(v3_bin, hidden_args), true)
	}
	assert_driver_n_diagnostics(cmdexec.run(v3_bin, args), false)

	assert_driver_n_diagnostics(cmdexec.run(v3_bin, ['-n', '-nocolor', '-check', source]), true)

	// Reproduce the reported directory build without treating the dot as
	// an option value, or changing the test process's working directory.
	directory := cmdexec.run_in(v3_bin, ['-n', '-nocolor', '-o', output, '.'], source_dir)
	assert_driver_n_diagnostics(directory, true)

	// VFLAGS is merged into the arguments by the `v` launcher (cmd/v `merged_v_args`); the
	// compiler built from vlib/v/v.v reads only its own arguments.
	mut environment := os.environ()
	environment['VFLAGS'] = '-n'
	assert_driver_n_diagnostics(run_driver_with_environment(@VEXE, args, environment), true)

	// A second -n after the run target belongs to the program, not V.
	run := cmdexec.run(v3_bin, ['-n', '-nocolor', 'run', source, '-n'])
	assert_driver_n_diagnostics(run, true)
	assert '-n' in run.output.split_into_lines(), run.output

	error_source := os.join_path(root, 'error.v')
	os.write_file(error_source, 'fn show(notice_only int) {
	println(missing_value)
}

fn main() {
	show(1)
}
')!
	// A hidden notice must not consume the one diagnostic slot and
	// prevent the actual error from being printed.
	failed := cmdexec.run(v3_bin, ['-n', '-nocolor', '-check', '-message-limit', '1', error_source])
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('error:'), failed.output
	assert failed.output.contains('missing_value'), failed.output
	assert !failed.output.contains('notice:'), failed.output
	assert !failed.output.contains('unknown option'), failed.output
}

fn v3_profile_counter(profile_output string, fn_name string) int {
	for line in profile_output.split_into_lines() {
		fields := line.fields()
		if fields.len > 0 && fields.last() == fn_name {
			return fields[0].int()
		}
	}
	return -1
}

fn test_driver_v1_compatible_profile_options() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_profile_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()

	api_source := os.join_path(root, 'profile_api.v')
	os.write_file(api_source, '@[has_globals]
module main

import v.profile

__global v__profile_enabled = false

fn abc() {
	println("abc")
}

fn main() {
	profile.on(false)
	abc()
	profile.on(true)
	abc()
}
')!
	api_binary := os.join_path(root, 'profile_api')
	api_profile := os.join_path(root, 'profile_api.txt')
	api_compile := cmdexec.run(v3_bin, ['-silent', '-profile', api_profile, '-o', api_binary,
		api_source])
	assert api_compile.exit_code == 0, api_compile.output
	api_run := cmdexec.run(api_binary, [])
	assert api_run.exit_code == 0, api_run.output
	api_output := os.read_file(api_profile)!
	assert v3_profile_counter(api_output, 'builtin__builtin_init') == 1, api_output
	assert v3_profile_counter(api_output, 'main__main') == 1, api_output
	assert v3_profile_counter(api_output, 'main__abc') == 1, api_output
	assert v3_profile_counter(api_output, 'v__profile__on') == -1, api_output

	missing_profile := os.join_path(root, 'missing', 'profile.txt')
	missing_profile_binary := os.join_path(root, 'missing_profile')
	missing_profile_compile := cmdexec.run(v3_bin, ['-silent', '-profile', missing_profile, '-o',
		missing_profile_binary, api_source])
	assert missing_profile_compile.exit_code == 0, missing_profile_compile.output
	missing_profile_run := cmdexec.run(missing_profile_binary, [])
	assert missing_profile_run.exit_code == 0, missing_profile_run.output
	assert !os.exists(missing_profile)

	user_profile_module := os.join_path(root, 'profile')
	os.mkdir_all(user_profile_module)!
	os.write_file(os.join_path(user_profile_module, 'profile.v'), 'module profile

pub fn answer() int {
	return 42
}
')!
	user_profile_source := os.join_path(root, 'user_profile.v')
	os.write_file(user_profile_source, 'module main

import profile

fn main() {
	println(profile.answer())
}
')!
	user_profile_binary := os.join_path(root, 'user_profile')
	user_profile_output_path := os.join_path(root, 'user_profile.txt')
	user_profile_compile := cmdexec.run(v3_bin, ['-silent', '-profile', user_profile_output_path,
		'-o', user_profile_binary, user_profile_source])
	assert user_profile_compile.exit_code == 0, user_profile_compile.output
	user_profile_run := cmdexec.run(user_profile_binary, [])
	assert user_profile_run.exit_code == 0, user_profile_run.output
	assert user_profile_run.output.trim_space() == '42', user_profile_run.output
	user_profile_output := os.read_file(user_profile_output_path)!
	assert v3_profile_counter(user_profile_output, 'profile__answer') == 1, user_profile_output

	operator_profile_source := os.join_path(root, 'operator_profile.v')
	os.write_file(operator_profile_source, 'module main

struct Number {
	value int
}

fn (left Number) plus(right Number) Number {
	return Number{
		value: left.value + right.value + 1
	}
}

fn (left Number) + (right Number) Number {
	return Number{
		value: left.value + right.value
	}
}

fn main() {
	left := Number{
		value: 20
	}
	right := Number{
		value: 22
	}
	println(left.plus(right).value)
	println((left + right).value)
}
')!
	operator_profile_binary := os.join_path(root, 'operator_profile')
	operator_profile_output_path := os.join_path(root, 'operator_profile.txt')
	operator_profile_compile := cmdexec.run(v3_bin, ['-silent', '-profile-fns',
		'main__Number__plus__operator', '-profile', operator_profile_output_path, '-o',
		operator_profile_binary, operator_profile_source])
	assert operator_profile_compile.exit_code == 0, operator_profile_compile.output
	operator_profile_run := cmdexec.run(operator_profile_binary, [])
	assert operator_profile_run.exit_code == 0, operator_profile_run.output
	assert operator_profile_run.output.trim_space() == '43\n42', operator_profile_run.output
	operator_profile_output := os.read_file(operator_profile_output_path)!
	assert v3_profile_counter(operator_profile_output, 'main__Number__plus__operator') == 1, operator_profile_output

	assert v3_profile_counter(operator_profile_output, 'main__Number__plus') == -1, operator_profile_output

	// With no output path, the following source remains the compiler input and
	// the V1 `-prof` alias writes its report to stdout.
	stdout_binary := os.join_path(root, 'profile_stdout')
	stdout_compile := cmdexec.run(v3_bin, ['-silent', '-prof', '-o', stdout_binary, api_source])
	assert stdout_compile.exit_code == 0, stdout_compile.output
	stdout_run := cmdexec.run(stdout_binary, [])
	assert stdout_run.exit_code == 0, stdout_run.output
	assert v3_profile_counter(stdout_run.output, 'main__main') == 1, stdout_run.output
	assert v3_profile_counter(stdout_run.output, 'main__abc') == 1, stdout_run.output

	reset_binary := os.join_path(root, 'profile_reset')
	reset_profile := os.join_path(root, 'profile_reset.txt')
	reset_compile := cmdexec.run(v3_bin, ['-silent', '-d', 'no_profile_startup', '-profile',
		reset_profile, '-o', reset_binary, api_source])
	assert reset_compile.exit_code == 0, reset_compile.output
	reset_run := cmdexec.run(reset_binary, [])
	assert reset_run.exit_code == 0, reset_run.output
	reset_output := os.read_file(reset_profile)!
	assert v3_profile_counter(reset_output, 'builtin__builtin_init') == -1, reset_output
	assert v3_profile_counter(reset_output, 'main__main') == 1, reset_output
	assert v3_profile_counter(reset_output, 'main__abc') == 1, reset_output

	reset_c := os.join_path(root, 'profile_reset.c')
	reset_c_compile := cmdexec.run(v3_bin, ['-silent', '-d', 'no_profile_startup', '-profile',
		reset_profile, '-o', reset_c, api_source])
	assert reset_c_compile.exit_code == 0, reset_c_compile.output
	reset_c_source := os.read_file(reset_c)!
	reset_body := reset_c_source.all_after('void vreset_profile_stats(void) {').all_before('\n}')
	assert reset_body.contains('_only_current = 0.0;'), reset_body

	no_main_source := os.join_path(root, 'profile_no_main.v')
	os.write_file(no_main_source, "@[export: 'profiled_answer']
pub fn profiled_answer() int {
	return 42
}
")!
	no_main_c := os.join_path(root, 'profile_no_main.c')
	no_main_profile := os.join_path(root, 'profile_no_main.txt')
	// The C is linked by a plain `cc` below, without the runtime objects that V links in
	// itself: the Boehm GC (the default since 02ab53a091) and the native segfault handler
	// object (aae3f51f7d).
	no_main_compile := cmdexec.run(v3_bin, ['-silent', '-gc', 'none', '-d', 'no_segfault_handler',
		'-d', 'no_main', '-profile', no_main_profile, '-o', no_main_c, no_main_source])
	assert no_main_compile.exit_code == 0, no_main_compile.output
	no_main_c_source := os.read_file(no_main_c)!
	no_main_init_body :=
		no_main_c_source.all_after('static void _vno_main_init_caller(void) {').all_before('\n}')
	assert no_main_init_body.contains('atexit(vprint_profile_stats);'), no_main_init_body
	$if !windows {
		no_main_host_source := os.join_path(root, 'profile_no_main_host.c')
		os.write_file(no_main_host_source, 'extern int profiled_answer(void);
int main(void) {
	return profiled_answer() == 42 ? 0 : 1;
}
')!
		no_main_host := os.join_path(root, 'profile_no_main_host')
		cc := os.getenv_opt('CC') or { 'cc' }
		no_main_host_compile := cmdexec.run(cc, ['-std=gnu11', '-w', no_main_c, no_main_host_source,
			'-lpthread', '-lm', '-o', no_main_host])
		assert no_main_host_compile.exit_code == 0, no_main_host_compile.output
		no_main_host_run := cmdexec.run(no_main_host, [])
		assert no_main_host_run.exit_code == 0, no_main_host_run.output
		no_main_output := os.read_file(no_main_profile)!
		assert v3_profile_counter(no_main_output, 'main__profiled_answer') == 1, no_main_output
	}
	shared_c := os.join_path(root, 'profile_shared.c')
	shared_profile := os.join_path(root, 'profile_shared.txt')
	shared_compile := cmdexec.run(v3_bin, ['-silent', '-shared', '-profile', shared_profile, '-o',
		shared_c, no_main_source])
	assert shared_compile.exit_code == 0, shared_compile.output
	shared_c_source := os.read_file(shared_c)!
	shared_init_body :=
		shared_c_source.all_after('static void _vno_main_init_caller(void) {').all_before('\n}')
	assert shared_init_body.contains('atexit(vprint_profile_stats);'), shared_init_body

	synthetic_main_c := os.join_path(root, 'profile_synthetic_main.c')
	synthetic_main_compile := cmdexec.run(v3_bin, ['-silent', '-profile', no_main_profile, '-o',
		synthetic_main_c, no_main_source])
	assert synthetic_main_compile.exit_code == 0, synthetic_main_compile.output
	synthetic_main_c_source := os.read_file(synthetic_main_c)!
	assert synthetic_main_c_source.count('atexit(vprint_profile_stats);') == 1, synthetic_main_c_source

	selective_source := os.join_path(root, 'profile_selective.v')
	os.write_file(selective_source, 'module main

@[inline]
fn inline_fn() {
	println("inline")
}

fn leaf() {
	println("leaf")
}

fn selected() {
	leaf()
	leaf()
	inline_fn()
}

fn ignored() {
	leaf()
}

fn main() {
	ignored()
	selected()
}
')!
	selective_binary := os.join_path(root, 'profile_selective')
	selective_profile := os.join_path(root, 'profile_selective.txt')
	selective_compile := cmdexec.run(v3_bin, ['-silent', '-profile-fns', 'main__selected',
		'-profile-no-inline', '-profile', selective_profile, '-o', selective_binary, selective_source])
	assert selective_compile.exit_code == 0, selective_compile.output
	selective_run := cmdexec.run(selective_binary, [])
	assert selective_run.exit_code == 0, selective_run.output
	selective_output := os.read_file(selective_profile)!
	assert v3_profile_counter(selective_output, 'main__main') == -1, selective_output
	assert v3_profile_counter(selective_output, 'main__ignored') == -1, selective_output
	assert v3_profile_counter(selective_output, 'main__selected') == 1, selective_output
	assert v3_profile_counter(selective_output, 'main__leaf') == 2, selective_output
	assert v3_profile_counter(selective_output, 'main__inline_fn') == -1, selective_output
	assert v3_profile_counter(selective_output, 'builtin__println') == 3, selective_output
}

fn test_driver_only_monomorphizes_when_generics_are_used() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_generics_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	hello_source := os.join_path(root, 'hello.v')
	os.write_file(hello_source, "fn main() { println('ok') }\n") or { panic(err) }
	hello_output := os.join_path(root, 'hello.c')
	hello_compile := cmdexec.run(v3_bin, ['-nocache', '-v', '-o', hello_output, hello_source])
	assert hello_compile.exit_code == 0, hello_compile.output
	assert hello_compile.output.contains('finalize'), hello_compile.output
	assert !hello_compile.output.contains('monomorphize'), hello_compile.output
	hello_c := os.read_file(hello_output)!
	assert !hello_c.contains('struct stdatomic__AtomicVal')
	assert !hello_c.contains('struct sync__ThreadLocalStorage')
	assert !hello_c.contains('struct sync__Channel {')
	assert !hello_c.contains('v3_chan_str')
	assert !hello_c.contains('ChanState__autostr')

	generic_source := os.join_path(root, 'generic.v')
	os.write_file(generic_source, 'fn identity[T](value T) T {
	return value
}

fn main() {
	println(identity(1))
}
') or {
		panic(err)
	}
	generic_output := os.join_path(root, 'generic.c')
	generic_compile := cmdexec.run(v3_bin, ['-nocache', '-v', '-o', generic_output, generic_source])
	assert generic_compile.exit_code == 0, generic_compile.output
	assert generic_compile.output.contains('monomorphize'), generic_compile.output

	channel_dir := os.join_path(root, 'channel_project')
	channel_module_dir := os.join_path(channel_dir, 'worker')
	os.mkdir_all(channel_module_dir)!
	os.write_file(os.join_path(channel_module_dir, 'worker.v'), 'module worker

pub fn value() int {
	ch := chan int{cap: 1}
	ch <- 71
	return <-ch
}
')!
	channel_source := os.join_path(channel_dir, 'main.v')
	os.write_file(channel_source, 'module main

import worker

fn main() {
	println(worker.value())
}
')!
	channel_output := os.join_path(root, 'channel_program')
	channel_compile := cmdexec.run(v3_bin, ['-nocache', '-o', channel_output, channel_source])
	assert channel_compile.exit_code == 0, channel_compile.output
	channel_run := cmdexec.run(channel_output, [])
	assert channel_run.exit_code == 0, channel_run.output
	assert channel_run.output == '71\n'
}

fn test_v3_garbage_collector_modes() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_gc_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'gc_mode.v')
	os.write_file(source, 'fn main() {
	mut values := []string{}
	values << "runtime"
	println(values[0])
	$if gcboehm ? { println("v3_gc_marker_gcboehm_28636") }
	$if gcboehm_full ? { println("v3_gc_marker_gcboehm_full_28636") }
	$if gcboehm_incr ? { println("v3_gc_marker_gcboehm_incr_28636") }
	$if gcboehm_opt ? { println("v3_gc_marker_gcboehm_opt_28636") }
	$if gcboehm_leak ? { println("v3_gc_marker_gcboehm_leak_28636") }
	$if vgc ? { println("v3_gc_marker_vgc_28636") }
}
')!
	cases := {
		'default':        ['gcboehm', 'gcboehm_full', 'gcboehm_opt']
		'boehm':          ['gcboehm', 'gcboehm_full', 'gcboehm_opt']
		'boehm_full':     ['gcboehm', 'gcboehm_full']
		'boehm_incr':     ['gcboehm', 'gcboehm_incr']
		'boehm_full_opt': ['gcboehm', 'gcboehm_full', 'gcboehm_opt']
		'boehm_incr_opt': ['gcboehm', 'gcboehm_incr', 'gcboehm_opt']
		'boehm_leak':     ['gcboehm', 'gcboehm_leak']
		'none':           []string{}
		'vgc':            ['vgc']
	}
	markers := ['gcboehm', 'gcboehm_full', 'gcboehm_incr', 'gcboehm_opt', 'gcboehm_leak', 'vgc']
	for mode, expected in cases {
		output := os.join_path(root, 'gc_${mode}.c')
		mut args := ['-silent']
		if mode != 'default' {
			args << ['-gc', mode]
		}
		args << ['-o', output, source]
		result := cmdexec.run(v3_bin, args)
		assert result.exit_code == 0, '${mode}: ${result.output}'
		generated := os.read_file(output)!
		if mode == 'default' {
			assert generated.contains('GC_set_pages_executable(0);')
			assert generated.contains('void _vinit() {\n\tgc_runtime_init();')
		}
		for marker in markers {
			selected := marker in expected
			assert generated.contains('v3_gc_marker_${marker}_28636') == selected, '${mode}: marker ${marker}, expected ${selected}'
		}
	}

	// Cross-target builds must not emit collector-dependent code. The target
	// runtime/toolchain may not have Boehm headers or libraries available.
	host := pref.host_target()
	cross_os := if host.os == 'linux' { 'macos' } else { 'linux' }
	for mode in ['default', 'boehm'] {
		output := os.join_path(root, 'gc_cross_${mode}.c')
		mut args := ['-silent', '-os', cross_os]
		if mode != 'default' {
			args << ['-gc', mode]
		}
		args << ['-o', output, source]
		result := cmdexec.run(v3_bin, args)
		assert result.exit_code == 0, '${mode}: ${result.output}'
		generated := os.read_file(output)!
		for marker in markers {
			assert !generated.contains('v3_gc_marker_${marker}_28636'), 'cross ${mode}: marker ${marker} must be disabled'
		}
	}
	// vgc needs no library or header of the target's toolchain: it stays in.
	for vgc_os in [cross_os, if host.os == 'windows' { 'linux' } else { 'windows' }] {
		output := os.join_path(root, 'gc_cross_vgc_${vgc_os}.c')
		result := cmdexec.run(v3_bin, ['-silent', '-os', vgc_os, '-gc', 'vgc', '-o', output, source])
		assert result.exit_code == 0, 'vgc ${vgc_os}: ${result.output}'
		generated := os.read_file(output)!
		for marker in markers {
			assert generated.contains('v3_gc_marker_${marker}_28636') == (marker == 'vgc'), 'cross vgc ${vgc_os}: marker ${marker}'
		}
		assert generated.contains('vgc_platform.h')
	}
}

fn test_standard_v3_excludes_ownership_checker() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_no_ownership_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn main() {
	println('no ownership')
}
")!
	output := os.join_path(root, 'no_ownership')
	compile := cmdexec.run(v3_bin, ['-o', output, source])
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'no ownership\n'
	c_stat_source := os.join_path(root, 'c_stat.v')
	os.write_file(c_stat_source, 'fn main() {\n\t_ := C.stat{}\n}\n')!
	c_stat_output := os.join_path(root, 'c_stat')
	c_stat_compile := cmdexec.run(v3_bin, ['-o', c_stat_output, c_stat_source])
	assert c_stat_compile.exit_code == 0, c_stat_compile.output
	assert_driver_cli_failure(v3_bin, ['-ownership', source], 'ownership support is not compiled into this v3 executable')
	assert_driver_cli_failure(v3_bin, ['-d', 'ownership', source], 'ownership support is not compiled into this v3 executable')
	assert_driver_cli_failure(v3_bin, ['-downership', source], 'ownership support is not compiled into this v3 executable')
	unrelated_v3_source := os.join_path(root, 'v.v')
	os.write_file(unrelated_v3_source, 'fn main() {}\n')!
	assert_driver_cli_failure(v3_bin, ['-d', 'ownership', '-o', os.join_path(root, 'unrelated_v3'),
		unrelated_v3_source], 'ownership support is not compiled into this v3 executable')
}

fn test_explicit_arm64_import_unskips_ssa_dependencies() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_arm64_import_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

import v.gen.arm64

fn main() {}
	')!
	output := os.join_path(root, 'arm64_import')
	compile := cmdexec.run(v3_bin, ['-no-memory-limit', '-o', output, source])
	assert compile.exit_code == 0, compile.output
}

fn test_driver_cflags_include_dir_is_visible_to_c_compiler() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_cflags_include_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	include_dir := os.join_path(root, 'headers with spaces')
	os.mkdir_all(include_dir) or { panic(err) }
	os.write_file(os.join_path(include_dir, 'cli_header.h'), 'typedef struct CliHeaderValue {
	int value;
} CliHeaderValue;

static inline int cli_header_value(CliHeaderValue* item) {
	return item->value;
}
') or {
		panic(err)
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

#include "cli_header.h"

@[typedef]
struct C.CliHeaderValue {
	value int
}

fn C.cli_header_value(item &C.CliHeaderValue) int

fn main() {
	mut item := C.CliHeaderValue{
		value: 73
	}
	println(C.cli_header_value(&item))
}
') or {
		panic(err)
	}
	output := os.join_path(root, 'cli_header_program')
	keep_c_dir := os.join_path(root, 'kept_c')
	os.mkdir(keep_c_dir)!
	mut environment := os.environ()
	environment['VTMP'] = keep_c_dir
	compile := run_driver_with_environment(v3_bin, ['-nocache', '-keepc', '-cflags',
		'-I "${include_dir}"', '-o', output, source], environment)
	assert compile.exit_code == 0, compile.output
	assert !os.exists(output + '.c')
	kept_files := kept_c_files(keep_c_dir)
	assert kept_files.len == 1, kept_files.str()
	generated_c := os.read_file(kept_files[0])!
	assert generated_c.contains('#include "cli_header.h"'), generated_c
	assert !generated_c.contains('static inline int cli_header_value(CliHeaderValue* item)')
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '73'
}

// windows_suffixing_c_compiler returns a C compiler on PATH that appends `.exe`
// to an extension-less output name (MinGW gcc, llvm-mingw clang), or '' when
// none is installed.
fn windows_suffixing_c_compiler() string {
	for name in ['gcc', 'clang'] {
		if path := os.find_abs_path_of_executable(name) {
			return path
		}
	}
	return ''
}

fn test_driver_finalizes_binaries_from_suffixing_c_compilers_on_windows() {
	$if !windows {
		return
	}
	c_compiler := windows_suffixing_c_compiler()
	if c_compiler == '' {
		eprintln('skipping ${@FN}: neither gcc nor clang is on PATH')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_driver_out_suffix_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(41 + 1)\n}\n') or { panic(err) }
	// The driver compiles to an extension-less `out` inside its build directory;
	// gcc and clang write `out.exe` instead, which used to make the final move
	// fail with "failed to finalize ...: Source path doesn't exist" (#28625).
	output := os.join_path(root, 'suffixed_program.exe')
	compile := cmdexec.run(v3_bin, ['-nocache', '-cc', c_compiler, '-o', output, source])
	assert compile.exit_code == 0, compile.output
	assert os.exists(output), compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42'
}

fn test_driver_ldflags_are_appended_to_the_link_command() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_ldflags_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	// `make LDFLAGS=...` bootstraps V with `-ldflags`, so the driver has to accept
	// the option instead of rejecting it as unknown.
	library_dir := os.join_path(root, 'link libs')
	os.mkdir_all(library_dir) or { panic(err) }
	environment_library_dir := os.join_path(root, 'env libs')
	os.mkdir_all(environment_library_dir) or { panic(err) }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

fn main() {
	println(73)
}
') or { panic(err) }
	output := os.join_path(root, 'ldflags_program')
	mut environment := os.environ()
	environment['LDFLAGS'] = '-L "${environment_library_dir}"'
	compile := run_driver_with_environment(v3_bin, ['-silent', '-showcc', '-nocache', '-ldflags',
		'-L "${library_dir}"', '-o', output, source], environment)
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('unknown option'), compile.output
	// The ambient LDFLAGS come first, so an explicitly passed `-ldflags` wins, the
	// same order V1 uses for `env_ldflags` and `-ldflags`.
	environment_index := compile.output.index(environment_library_dir) or {
		assert false, compile.output
		return
	}
	option_index := compile.output.index(library_dir) or {
		assert false, compile.output
		return
	}
	assert environment_index < option_index, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '73'

	// The flags really reach the linker, so an unknown library still fails the build.
	missing_output := os.join_path(root, 'ldflags_missing_library')
	missing := cmdexec.run(v3_bin, ['-silent', '-nocache', '-ldflags', '-lv3_missing_link_library',
		'-o', missing_output, source])
	assert missing.exit_code != 0, missing.output
	assert !os.exists(missing_output)

	// A cached `run` (no `-o`) links through its own path on macOS, so the flags
	// have to reach that link command and its executable cache key as well.
	warm_run := cmdexec.run(v3_bin, ['-silent', 'run', source])
	assert warm_run.exit_code == 0, warm_run.output
	assert warm_run.output.trim_space() == '73'
	cached_missing := cmdexec.run(v3_bin, ['-silent', '-ldflags', '-lv3_missing_link_library',
		'run', source])
	assert cached_missing.exit_code != 0, cached_missing.output

	assert_driver_cli_failure(v3_bin, ['-ldflags'], 'option `-ldflags` requires a value')
}

fn run_driver_with_stdin_file(v3_bin string, args []string, stdin_path string) os.Result {
	mut process := os.new_process(v3_bin)
	process.set_args(args)
	process.set_stdin_path(stdin_path)
	return collect_driver_process_result(mut process)
}

fn collect_driver_process_result(mut process os.Process) os.Result {
	process.set_redirect_stdio_merged()
	process.run()
	mut output := process.stdout_slurp()
	process.wait()
	if process.err.len > 0 {
		output += process.err
	}
	exit_code := if process.code >= 0 { process.code } else { 1 }
	process.close()
	return os.Result{
		exit_code: exit_code
		output:    output
	}
}

fn run_driver_with_environment(v3_bin string, args []string, environment map[string]string) os.Result {
	mut process := os.new_process(v3_bin)
	process.set_args(args)
	process.set_environment(environment)
	return collect_driver_process_result(mut process)
}

fn run_driver_in_work_folder(v3_bin string, args []string, work_folder string) os.Result {
	mut process := os.new_process(v3_bin)
	process.set_args(args)
	process.set_work_folder(work_folder)
	return collect_driver_process_result(mut process)
}

fn test_driver_persistent_macos_output_survives_cache_removal() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_driver_persistent_output_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'persistent.v')
	os.write_file(source, "fn main() {
	println('persistent-output-ok')
}
")!
	output := source.all_before_last('.v')
	cache_dir := os.join_path(root, 'cache')
	os.mkdir_all(cache_dir) or { panic(err) }
	mut environment := os.environ()
	environment['V3CACHE'] = cache_dir
	compile := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-no-memory-limit',
		source], environment)
	assert compile.exit_code == 0, compile.output
	assert os.is_file(output)
	os.rmdir_all(cache_dir) or { panic(err) }
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'persistent-output-ok\n', run.output
}

fn kept_c_files(dir string) []string {
	mut files := (os.ls(dir) or { return []string{} }).filter(it.ends_with('.tmp.c'))
	files.sort()
	return files.map(os.join_path_single(dir, it))
}

fn test_driver_macos_wrapv_and_cg_link_flags() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_driver_macos_c_flags_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'signed_overflow.v')
	// `int` is 64-bit on a 64-bit target, so the overflow point is spelled with the
	// fixed-width types: each one must wrap (`-fwrapv`) instead of being folded away
	// as undefined signed overflow.
	os.write_file(source, '#flag -O2

fn i32_increment_is_greater(value i32) bool {
	return value + 1 > value
}

fn i64_increment_is_greater(value i64) bool {
	return value + 1 > value
}

fn main() {
	println(i32_increment_is_greater(i32(2147483647)))
	println(i64_increment_is_greater(i64(9223372036854775807)))
}
')!
	output := os.join_path(root, 'signed_overflow')
	compile := cmdexec.run(v3_bin, ['-nocache', '-no-memory-limit', '-prod', '-showcc', '-o', output,
		source])
	assert compile.exit_code == 0, compile.output
	assert compile.output.contains('-fwrapv'), compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'false\nfalse\n', run.output

	tcc_output := os.join_path(root, 'signed_overflow_tcc')
	tcc_compile := cmdexec.run(v3_bin, ['-nocache', '-no-memory-limit', '-showcc', '-o', tcc_output,
		source])
	assert tcc_compile.exit_code == 0, tcc_compile.output
	assert tcc_compile.output.contains('tcc.exe'), tcc_compile.output
	assert tcc_compile.output.contains('-fwrapv'), tcc_compile.output

	cg_output := os.join_path(root, 'signed_overflow_cg')
	cg_compile := cmdexec.run(v3_bin, ['-nocache', '-no-memory-limit', '-prod', '-showcc', '-cg',
		'-o', cg_output, source])
	assert cg_compile.exit_code == 0, cg_compile.output
	assert cg_compile.output.contains('-Wl,-export_dynamic'), cg_compile.output

	g_output := os.join_path(root, 'signed_overflow_g')
	g_compile := cmdexec.run(v3_bin, ['-nocache', '-no-memory-limit', '-prod', '-showcc', '-g',
		'-o', g_output, source])
	assert g_compile.exit_code == 0, g_compile.output
	assert !g_compile.output.contains('-Wl,-export_dynamic'), g_compile.output

	c99_c_source := os.join_path(root, 'compat_c99.c')
	os.write_file(c99_c_source, '#if !defined(__STDC_VERSION__) || __STDC_VERSION__ != 199901L
#error expected strict C99
#endif

int v3_compat_c99_probe(void) {
	return 99;
}
')!
	c99_source := os.join_path(root, 'compat_c99.v')
	os.write_file(c99_source, "#flag @DIR/compat_c99.c

fn C.v3_compat_c99_probe() int

fn main() {
	\$if c99 ? {
		println('defined')
	} \$else {
		println(C.v3_compat_c99_probe())
	}
}
")!
	c99_output := os.join_path(root, 'compat_c99')
	c99_compile := cmdexec.run(v3_bin, ['-nocache', '-no-memory-limit', '-prod', '-showcc',
		'-macos-v3-compat-c99', '-o', c99_output, c99_source])
	assert c99_compile.exit_code == 0, c99_compile.output
	assert c99_compile.output.contains('-std=c99'), c99_compile.output
	assert !c99_compile.output.contains('-std=gnu11'), c99_compile.output
	c99_run := cmdexec.run(c99_output, [])
	assert c99_run.exit_code == 0, c99_run.output
	assert c99_run.output == '99\n', c99_run.output

	native_object := os.join_path(root, 'compat_c99.o')
	native_object_compile := cmdexec.run('cc', ['-std=c99', '-c', c99_c_source, '-o', native_object])
	assert native_object_compile.exit_code == 0, native_object_compile.output
	object_source := os.join_path(root, 'compat_object.v')
	os.write_file(object_source, '#flag @DIR/compat_c99.o

fn C.v3_compat_c99_probe() int

fn main() {
	println(C.v3_compat_c99_probe())
}
')!
	object_output := os.join_path(root, 'compat_object')
	object_compile := cmdexec.run(v3_bin, ['-nocache', '-no-memory-limit', '-showcc', '-o',
		object_output, object_source])
	assert object_compile.exit_code == 0, object_compile.output
	assert !object_compile.output.contains('tcc.exe'), object_compile.output
	object_run := cmdexec.run(object_output, [])
	assert object_run.exit_code == 0, object_run.output
	assert object_run.output == '99\n', object_run.output
}

fn test_driver_c_project_and_dump_include_effective_dependency_flags() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_effective_c_flags_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	cc := $if windows { 'gcc' } $else { 'cc' }
	native_source := os.join_path(root, 'native_dependency.c')
	os.write_file(native_source, '#ifndef V3_REVIEW_DEPENDENCY_FLAG
#error missing generated dependency flag
#endif

int v3_review_dependency_value(void) {
	return 42;
}
')!
	resolved_native_source := os.real_path(native_source)
	source := os.join_path(root, 'effective_flags.v')
	os.write_file(source, '#flag -DV3_REVIEW_DEPENDENCY_FLAG=1
#flag @DIR/native_dependency.o

fn C.v3_review_dependency_value() int

fn main() {
	println(C.v3_review_dependency_value())
}
')!
	project_dir := os.join_path(root, r'project $with spaces')
	project_dump := os.join_path(root, 'project_flags.txt')
	generate := cmdexec.run(v3_bin, ['-silent', '-cc', cc, '-prod', '-dump-c-flags', project_dump,
		'-generate-c-project', project_dir, source])
	assert generate.exit_code == 0, generate.output
	build_command := os.read_file(os.join_path(project_dir, 'build_command.txt'))!
	project_flags := os.read_lines(project_dump)!
	for expected in ['-std=gnu11', '-O3', '-flto', '-DV3_REVIEW_DEPENDENCY_FLAG=1'] {
		assert build_command.contains(expected), build_command
		assert expected in project_flags, project_flags.str()
	}
	assert project_flags.any(it.ends_with('native_dependency.c')
		&& os.real_path(it) == resolved_native_source), project_flags.str()
	assert build_command.replace('\\', '/').contains(resolved_native_source.replace('\\', '/')), build_command
	assert !build_command.contains('native_dependency.o'), build_command
	batch_command := os.read_file(os.join_path(project_dir, 'build.bat'))!
	assert batch_command.replace('\\', '/').contains('"${project_dir.replace('\\', '/')}'), batch_command
	assert !batch_command.contains("'${project_dir}"), batch_command
	makefile := os.read_file(os.join_path(project_dir, 'Makefile'))!
	assert makefile.contains(r'project $$with spaces'), makefile
	$if windows {
		batch_build := cmdexec.run(os.join_path(project_dir, 'build.bat'), [])
		assert batch_build.exit_code == 0, batch_build.output
	} $else {
		make_build := cmdexec.run('make', ['-C', project_dir])
		assert make_build.exit_code == 0, make_build.output
		project_build := cmdexec.run('sh', [os.join_path(project_dir, 'build.sh')])
		assert project_build.exit_code == 0, project_build.output
		backslash_project_dir := os.join_path(root, r'project\backslash')
		backslash_generate := cmdexec.run(v3_bin, ['-silent', '-generate-c-project',
			backslash_project_dir, source])
		assert backslash_generate.exit_code == 0, backslash_generate.output
		backslash_build := cmdexec.run('sh', [
			os.join_path(backslash_project_dir, 'build.sh'),
		])
		assert backslash_build.exit_code == 0, backslash_build.output
		backslash_make := cmdexec.run('make', ['-C', backslash_project_dir])
		assert backslash_make.exit_code == 0, backslash_make.output
	}
	project_run := cmdexec.run(os.join_path(project_dir, 'effective_flags'), [])
	assert project_run.exit_code == 0, project_run.output
	assert project_run.output == '42\n', project_run.output

	bin_output := os.join_path(root, 'effective_flags')
	bin_dump := os.join_path(root, 'binary_flags.txt')
	compile := cmdexec.run(v3_bin, ['-silent', '-cc', cc, '-prod', '-showcc', '-dump-c-flags',
		bin_dump, '-o', bin_output, source])
	assert compile.exit_code == 0, compile.output
	bin_flags := os.read_lines(bin_dump)!
	for expected in ['-std=gnu11', '-O3', '-flto', '-w', '-Wno-int-conversion',
		'-DV3_REVIEW_DEPENDENCY_FLAG=1', $if windows { '-municode' } $else { '-lm' }] {
		assert expected in bin_flags, bin_flags.str()
		assert compile.output.contains(expected), compile.output
	}
	assert bin_flags.any(it.ends_with('.o')), bin_flags.str()
	bin_run := cmdexec.run(bin_output, [])
	assert bin_run.exit_code == 0, bin_run.output
	assert bin_run.output == '42\n', bin_run.output
}

fn test_driver_doc_detection_skips_all_option_values() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_doc_option_values_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'app.v')
	os.write_file(source, "fn main() { println('option-value-doc') }\n")!
	for define_option in ['-d', '-define'] {
		define_case := os.join_path(root, define_option.trim_left('-'))
		os.mkdir_all(define_case)!
		define := run_driver_in_work_folder(v3_bin, ['-silent', define_option, 'doc', 'run', source], define_case)
		assert define.exit_code == 0, '${define_option}: ${define.output}'
		assert define.output == 'option-value-doc\n', define.output
	}

	project_case := os.join_path(root, 'project_case')
	os.mkdir_all(project_case)!
	project := run_driver_in_work_folder(v3_bin, ['-silent', '-generate-c-project', 'doc', source], project_case)
	assert project.exit_code == 0, project.output
	assert os.is_file(os.join_path(project_case, 'doc', 'app.c'))

	for coverage_option in ['-cov', '-coverage'] {
		coverage_case := os.join_path(root, coverage_option.trim_left('-'))
		os.mkdir_all(coverage_case)!
		coverage := run_driver_in_work_folder(v3_bin, ['-silent', coverage_option, 'doc', 'run',
			source], coverage_case)
		assert coverage.exit_code == 0, '${coverage_option}: ${coverage.output}'
		assert coverage.output == 'option-value-doc\n', coverage.output
	}

	file_list_case := os.join_path(root, 'file_list_case')
	os.mkdir_all(os.join_path(file_list_case, 'doc'))!
	os.write_file(os.join_path(file_list_case, 'doc', 'extra.v'), "module main\n\nfn doc_option_value() string { return 'option-value-doc' }\n")!
	file_list_main := os.join_path(file_list_case, 'main.v')
	os.write_file(file_list_main, 'module main\n\nfn main() { println(doc_option_value()) }\n')!
	file_list := run_driver_in_work_folder(v3_bin, ['-silent', '-file-list', 'doc', '-o', 'out',
		file_list_main], file_list_case)
	assert file_list.exit_code == 0, file_list.output
	file_list_run := cmdexec.run(os.join_path(file_list_case, 'out'), [])
	assert file_list_run.exit_code == 0, file_list_run.output
	assert file_list_run.output == 'option-value-doc\n', file_list_run.output

	dump_case := os.join_path(root, 'dump-c-flags')
	os.mkdir_all(dump_case)!
	dump_output := os.join_path(dump_case, 'out')
	dump_result := run_driver_in_work_folder(v3_bin, ['-silent', '-dump-c-flags', 'doc', '-o',
		dump_output, source], dump_case)
	assert dump_result.exit_code == 0, dump_result.output
	assert os.is_file(dump_output + $if windows { '.exe' } $else { '' })
	assert os.is_file(os.join_path(dump_case, 'doc'))

	// `-message-limit` takes a number (156d46a47f), so `doc` is an invalid limit; it is
	// still read as the option's value, not as the `doc` command.
	limit_case := os.join_path(root, 'message-limit')
	os.mkdir_all(limit_case)!
	limit := run_driver_in_work_folder(v3_bin, ['-silent', '-message-limit', 'doc', '-o',
		os.join_path(limit_case, 'out'), source], limit_case)
	assert limit.exit_code != 0, limit.output
	assert limit.output.contains('invalid message limit: doc'), limit.output
}

fn test_driver_no_skip_unused_bypasses_warm_cgen_cache() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_no_skip_unused_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	write_module_cache_file(root, 'cached/cached.v', 'module cached\n\npub fn value() int { return 40 }\n')
	write_module_cache_file(root, 'main.v', 'module main\n\nimport cached\n\nfn identity[T](value T) T { return value }\n\nfn unused_value() int { return 7 }\n\nfn main() { println(identity(cached.value() + 2)) }\n')
	mut environment := os.environ()
	environment['VTMP'] = os.join_path(root, 'vtmp')
	environment['V3CACHE'] = os.join_path(root, 'cache')

	cold_output := os.join_path(root, 'cold')
	cold := run_driver_with_environment(v3_bin, driver_cli_module_cache_args(['-v', '-no-parallel',
		'-o', cold_output, source]), environment)
	assert cold.exit_code == 0, cold.output
	assert !cold.output.contains('(cached)'), cold.output

	warm_output := os.join_path(root, 'warm')
	warm := run_driver_with_environment(v3_bin, driver_cli_module_cache_args(['-v', '-no-parallel',
		'-o', warm_output, source]), environment)
	assert warm.exit_code == 0, warm.output
	assert warm.output.contains('cgen (cached)'), warm.output

	no_skip_output := os.join_path(root, 'no_skip')
	no_skip := run_driver_with_environment(v3_bin, driver_cli_module_cache_args(['-v', '-no-parallel',
		'-no-skip-unused', '-o', no_skip_output, source]), environment)
	assert no_skip.exit_code == 0, no_skip.output
	assert !no_skip.output.contains('(cached)'), no_skip.output
	no_skip_run := cmdexec.run(no_skip_output, [])
	assert no_skip_run.exit_code == 0, no_skip_run.output
	assert no_skip_run.output == '42\n', no_skip_run.output

	stripped_c_path := os.join_path(root, 'stripped.c')
	stripped_c := run_driver_with_environment(v3_bin, ['-no-parallel', '-b', 'c', '-o',
		stripped_c_path, source], environment)
	assert stripped_c.exit_code == 0, stripped_c.output
	assert !os.read_file(stripped_c_path)!.contains('unused_value(')

	no_skip_c_path := os.join_path(root, 'no_skip.c')
	no_skip_c := run_driver_with_environment(v3_bin, ['-no-parallel', '-no-skip-unused', '-b',
		'c', '-o', no_skip_c_path, source], environment)
	assert no_skip_c.exit_code == 0, no_skip_c.output
	assert os.read_file(no_skip_c_path)!.contains('unused_value(')
	for flags in [['-skip-unused'], ['-skip-unused', '-no-skip-unused'],
		['-no-skip-unused', '-skip-unused']] {
		mut args := flags.clone()
		args << ['-w', '-o', no_skip_c_path, source]
		obsolete := run_driver_with_environment(v3_bin, args, environment)
		assert obsolete.exit_code == 0, obsolete.output
		assert obsolete.output.contains('notice: `-skip-unused` is no longer needed'), obsolete.output
		assert os.read_file(no_skip_c_path)!.contains('unused_value(') == ('-no-skip-unused' in flags)
	}
}

fn test_driver_user_native_header_bypasses_cgen_cache() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_user_native_cache_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	mut environment := os.environ()
	environment['VTMP'] = os.join_path(root, 'vtmp')
	environment['V3CACHE'] = os.join_path(root, 'cache')
	environment['V3_CACHE_TRACE'] = '1'
	bypass := 'native C inputs require compilation without header inspection'

	// System headers are versioned with the platform and keep the cache.
	system_source := os.join_path(root, 'system.v')
	write_module_cache_file(root, 'system.v', 'module main\n\n#include <stddef.h>\n\nfn main() { println(42) }\n')
	for attempt in 0 .. 2 {
		system_args := driver_cli_module_cache_args(['-v', '-no-parallel', '-o',
			os.join_path(root, 'system_${attempt}'), system_source])
		system := run_driver_with_environment(v3_bin, system_args, environment)
		assert system.exit_code == 0, system.output
		assert !system.output.contains(bypass), system.output
		assert attempt == 0 || system.output.contains('cgen (cached)'), system.output
	}

	// V cannot account for what a user header includes, so it is never cached.
	header := os.join_path(root, 'native.h')
	user_source := os.join_path(root, 'user.v')
	os.write_file(user_source, 'module main\n\n#include "@DIR/native.h"\n\nfn C.native_value() int\n\nfn main() { println(C.native_value() + 1) }\n')!
	for value in [41, 42] {
		os.write_file(header, 'static inline int native_value(void) { return ${value}; }\n')!
		output := os.join_path(root, 'user_${value}')
		user := run_driver_with_environment(v3_bin, driver_cli_module_cache_args(['-v', '-no-parallel',
			'-o', output, user_source]), environment)
		assert user.exit_code == 0, user.output
		assert user.output.contains(bypass), user.output
		assert !user.output.contains('(cached)'), user.output
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output == '${value + 1}\n', run.output
	}
}

fn test_driver_valued_define_activates_optional_flag_and_source_suffix() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_valued_define_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	project := os.join_path(root, 'project')
	os.mkdir_all(project)!
	os.write_file(os.join_path(project, 'main.v'), "module main

fn main() {
	\$if feature ? {
		println('optional:on')
	} \$else {
		println('optional:off')
	}
	println(feature_source())
	println(\$d('feature', 'missing'))
}
")!
	os.write_file(os.join_path(project, 'source_d_feature.v'), "module main

fn feature_source() string {
	return 'source:on'
}
")!
	os.write_file(os.join_path(project, 'source_notd_feature.v'), "module main

fn feature_source() string {
	return 'source:off'
}
")!
	for define_option in ['-d', '-define'] {
		output := os.join_path(root, 'app_${define_option.trim_left('-')}')
		compile := cmdexec.run(v3_bin, ['-nocache', define_option, 'feature=enabled', '-o', output,
			project])
		assert compile.exit_code == 0, '${define_option}: ${compile.output}'
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, '${define_option}: ${run.output}'
		assert run.output == 'optional:on\nsource:on\nenabled\n', '${define_option}: ${run.output}'
	}
}

fn test_driver_explicit_silent_define_is_distinct_from_internal_quiet_mode() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_silent_define_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, "@[if silent ?]\nfn print_silent_attribute() {\n\tprintln('attribute silent')\n}\n\nfn main() {\n\t\$if silent ? {\n\t\tprintln('silent')\n\t} \$else {\n\t\tprintln('not silent')\n\t}\n\tprint_silent_attribute()\n}\n")!

	for option, expected in {
		'-silent':                  'silent\nattribute silent\n'
		'-macos-v3-internal-quiet': 'not silent\n'
	} {
		output := os.join_path(root, option.trim_left('-'))
		compile := cmdexec.run(v3_bin, [option, '-o', output, source])
		assert compile.exit_code == 0, '${option}: ${compile.output}'
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, '${option}: ${run.output}'
		assert run.output == expected, '${option}: ${run.output}'
	}
}

fn test_driver_compiles_inline_assembly() {
	$if amd64 || arm64 {
		root := os.join_path(os.vtmp_dir(), 'v3_driver_inline_asm_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		v3_bin := build_driver_cli_v3()
		source := os.join_path(root, 'inline_asm.v')
		arch := pref.host_arch()
		os.write_file(source, 'fn main() {
	asm ${arch} {
		nop
	}
}
')!
		output := os.join_path(root, 'inline_asm_program')
		result := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-o', output, source])
		assert result.exit_code == 0, result.output
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
	}
}

fn test_linux_pool_limit_stays_out_of_run_environment() {
	$if linux {
		root := os.join_path(os.vtmp_dir(), 'v3_driver_pool_environment_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		v3_bin := build_driver_cli_v3_with_flags(root, ['-prealloc', '-parallel-cc'])
		source := os.join_path(root, 'pool_environment.v')
		os.write_file(source, "import os

const compile_pool_limit = \$env('V3_INTERNAL_POOL_SIZE_LIMIT')

fn main() {
	println(compile_pool_limit + '|' + os.getenv('V3_INTERNAL_POOL_SIZE_LIMIT'))
}
")!
		mut environment := os.environ()
		environment.delete('V3_INTERNAL_POOL_SIZE_LIMIT')
		environment['VJOBS'] = '8'
		run := run_driver_with_environment(v3_bin, ['-nocache', '-no-memory-limit', '-v', 'run',
			source], environment)
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines().any(it == '|'), run.output
		assert run.output.contains('persistent worker threads    3 threads'), run.output
	}
}

fn test_driver_compiles_chained_generic_calls() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_generic_chain_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'generic_fn_call.v')
	os.write_file(source, 'struct Opt[T] {
	val T
	some bool
}

fn some[T](val T) Opt[T] {
	return Opt[T]{
		val: val
		some: true
	}
}

fn (f Opt[T]) map[U](op fn (T) U) Opt[U] {
	if f.some {
		return some[U](op(f.val))
	}
	return Opt[U]{}
}

fn main() {
	result := some("hello").map(|s| s.len)
	assert result.some && result.val == 5
}
')!
	output := os.join_path(root, 'generic_fn_call')
	result := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-nocache', '-no-memory-limit', '-o',
		output, source])
	assert result.exit_code == 0, result.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output

	nonzero_source := os.join_path(root, 'nonzero_run.v')
	os.write_file(nonzero_source, 'fn main() {
	exit(23)
}
')!
	nonzero_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-nocache', '-no-memory-limit',
		'run', nonzero_source])
	assert nonzero_run.exit_code == 23, nonzero_run.output
}

fn test_driver_reports_c_compilation_errors_directly() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_c_error_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'missing_symbol.c.v')
	os.write_file(source, 'fn C.v3_missing_symbol()

fn main() {
	C.v3_missing_symbol()
}
')!
	compiler := $if windows { 'gcc' } $else { 'cc' }
	result := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-nocache', '-gc', 'none',
		'-no-memory-limit', '-cc', compiler, source])
	assert result.exit_code != 0, result.output
	assert result.output.contains('C compilation'), result.output
	assert result.output.contains('v3_missing_symbol'), result.output
}

fn test_driver_cg_selects_debug_module_files() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_cg_debug_files_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	project := os.join_path(root, 'project')
	variant_dir := os.join_path(project, 'variant')
	os.mkdir_all(variant_dir) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), "Module {
	name: 'debug_file_selection'
}
")!
	os.write_file(os.join_path(project, 'main.v'), 'module main

import variant

fn main() {
	println(variant.selected())
}
')!
	os.write_file(os.join_path(variant_dir, 'variant_d_debug.v'), "module variant

pub fn selected() string {
	return 'debug'
}
")!
	os.write_file(os.join_path(variant_dir, 'variant_notd_debug.v'), "module variant

pub fn selected() string {
	return 'release'
}
")!
	output := os.join_path(root, 'debug_file_selection')
	compile := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-no-memory-limit', '-cg', '-o',
		output, project])
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'debug\n', run.output
}

fn test_driver_propagates_default_compiler_and_hash_pseudos() {
	$if macos {
		root := os.join_path(os.vtmp_dir(), 'v3_driver_compiler_hashes_${os.getpid()}')
		os.rmdir_all(root) or {}
		os.mkdir_all(root) or { panic(err) }
		defer {
			os.rmdir_all(root) or {}
		}
		v3_bin := build_driver_cli_v3()
		project := os.join_path(root, 'project')
		module_dir := os.join_path(project, 'compilerinfo')
		os.mkdir_all(module_dir) or { panic(err) }
		os.write_file(os.join_path(project, 'v.mod'), "Module {
	name: 'compiler_hash_selection'
}
")!
		os.write_file(os.join_path(project, 'main.v'), 'module main

import compilerinfo
import os

fn main() {
	println(compilerinfo.values().join("|"))
	println(os.getenv("V_MACOS_V3_VHASH") + "|" + os.getenv("V_MACOS_V3_VCURRENT_HASH"))
}
')!
		os.write_file(os.join_path(module_dir, 'compilerinfo.v'), 'module compilerinfo

pub fn values() []string {
	mut rows := []string{}
	$if clang {
		rows << "clang"
	} $else $if gcc {
		rows << "gcc"
	} $else {
		rows << "other"
	}
	rows << @CCOMPILER
	rows << @VHASH
	rows << @VCURRENTHASH
	$if @VHASH == "delegated-build-hash" && @VCURRENTHASH == "delegated-current-hash" {
		rows << "hash-condition"
	}
	return rows
}
')!
		output := os.join_path(root, 'compiler_hash_selection')
		mut environment := os.environ()
		environment['V_MACOS_V3_VHASH'] = 'delegated-build-hash'
		environment['V_MACOS_V3_VCURRENT_HASH'] = 'delegated-current-hash'
		environment['V3CACHE'] = os.join_path(root, 'cache')
		// Pin the C compiler: the point here is that the selection reaches `$if clang`
		// and `@CCOMPILER`, not which compiler the driver would pick by default (on
		// macOS a non-prod build defaults to the bundled TCC).
		compile := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-no-memory-limit',
			'-cc', 'clang', '-o', output, 'run', project], environment)
		assert compile.exit_code == 0, compile.output
		assert compile.output == 'clang|clang|delegated-build-hash|delegated-current-hash|hash-condition\n|\n', compile.output

		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'clang|clang|delegated-build-hash|delegated-current-hash|hash-condition\n|\n', run.output

		environment['V_MACOS_V3_VHASH'] = 'second-build-hash'
		environment['V_MACOS_V3_VCURRENT_HASH'] = 'second-current-hash'
		second_output := os.join_path(root, 'compiler_hash_selection_second')
		second_compile := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel',
			'-no-memory-limit', '-cc', 'clang', '-o', second_output, project], environment)
		assert second_compile.exit_code == 0, second_compile.output
		second_run := cmdexec.run(second_output, [])
		assert second_run.exit_code == 0, second_run.output
		assert second_run.output == 'clang|clang|second-build-hash|second-current-hash\n|\n', second_run.output

		// Self-builds must embed the hash of the compiler sources in the checkout,
		// rather than carrying the bootstrap compiler's hash into the new binary.
		self_output := os.join_path(root, 'compiler_hash_selection_self')
		self_compile := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel',
			'-no-memory-limit', '-building-v', '-cc', 'clang', '-o', self_output, project], environment)
		assert self_compile.exit_code == 0, self_compile.output
		self_run := cmdexec.run(self_output, [])
		assert self_run.exit_code == 0, self_run.output
		checkout_hash := util.githash(@VMODROOT)!
		assert self_run.output == 'clang|clang|second-build-hash|${checkout_hash}\n|\n', self_run.output
	}
}

fn test_driver_preserves_macos_launcher_caller_environment() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_caller_environment_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'caller_environment.v')
	os.write_file(source, "import os

const compile_vexe = \$env('VEXE')
const compile_vchild = \$env('VCHILD')
const compile_private = \$env('V_MACOS_V3_CALLER_VEXE')
const compile_crun_identity = \$env('V3_CRUN_BUILD_IDENTITY')
const compile_internal_restart = \$env('V3_INTERNAL_RESTART')

fn env_value(name string) string {
	return os.getenv_opt(name) or { '<unset>' }
}

fn main() {
	println('compile:' + compile_vexe + '|' + compile_vchild)
	println('runtime:' + env_value('VEXE') + '|' + env_value('VCHILD'))
	println('private:' + compile_private + '|' + env_value('V_MACOS_V3_CALLER_VEXE') + '|' +
		env_value('V_MACOS_V3_CALLER_VCHILD'))
	println('crun-private:' + compile_crun_identity + '|' + compile_internal_restart + '|' +
		env_value('V3_CRUN_BUILD_IDENTITY') + '|' + env_value('V3_INTERNAL_RESTART'))
}
")!
	cache_dir := os.join_path(root, 'cache')
	mut unset_environment := os.environ()
	unset_environment['VEXE'] = @VEXE
	unset_environment['VCHILD'] = 'true'
	unset_environment['V_MACOS_V3_CALLER_VEXE'] = ''
	unset_environment['V_MACOS_V3_CALLER_VEXE_PRESENT'] = '0'
	unset_environment['V_MACOS_V3_CALLER_VCHILD'] = ''
	unset_environment['V_MACOS_V3_CALLER_VCHILD_PRESENT'] = '0'
	unset_environment['V3_CRUN_BUILD_IDENTITY'] = 'private-crun-identity'
	unset_environment['V3_INTERNAL_RESTART'] = '1'
	unset_environment['V3CACHE'] = cache_dir
	unset_output := os.join_path(root, 'caller_unset')
	unset_run := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-no-memory-limit',
		'-o', unset_output, 'run', source], unset_environment)
	assert unset_run.exit_code == 0, unset_run.output
	assert unset_run.output == 'compile:|\nruntime:<unset>|<unset>\nprivate:|<unset>|<unset>\ncrun-private:||<unset>|<unset>\n', unset_run.output

	mut set_environment := unset_environment.clone()
	set_environment['V_MACOS_V3_CALLER_VEXE'] = 'caller-vexe'
	set_environment['V_MACOS_V3_CALLER_VEXE_PRESENT'] = '1'
	set_environment['V_MACOS_V3_CALLER_VCHILD'] = 'caller-vchild'
	set_environment['V_MACOS_V3_CALLER_VCHILD_PRESENT'] = '1'
	set_output := os.join_path(root, 'caller_set')
	set_run := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-no-memory-limit',
		'-o', set_output, 'run', source], set_environment)
	assert set_run.exit_code == 0, set_run.output
	assert set_run.output == 'compile:caller-vexe|caller-vchild\nruntime:caller-vexe|caller-vchild\nprivate:|<unset>|<unset>\ncrun-private:||<unset>|<unset>\n', set_run.output
}

fn test_driver_resolves_boolean_d_and_documented_pseudos() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_comptime_values_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	project := os.join_path(root, 'project')
	git_refs := os.join_path(project, '.git', 'refs', 'heads')
	os.mkdir_all(git_refs) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'driver_comptime_values' }\n")!
	os.write_file(os.join_path(project, '.git', 'HEAD'), 'ref: refs/heads/main\n')!
	os.write_file(os.join_path(git_refs, 'main'), '0123456789abcdef0123456789abcdef01234567\n')!
	source := os.join_path(project, 'main.v')
	os.write_file(source, "module main

const enabled = \$d('feature', false)
const column = @COLUMN
const project_hash = @VMODHASH
const legacy_root_matches = @VROOT == @VEXEROOT
const column_condition = \$if @COLUMN != '' { true } \$else { false }
const hash_condition = \$if @VMODHASH == '0123456' { true } \$else { false }
const legacy_root_condition = \$if @VROOT == @VEXEROOT { true } \$else { false }

fn main() {
	println(enabled)
	println(column)
	println(project_hash)
	println(legacy_root_matches)
	println(column_condition)
	println(hash_condition)
	println(legacy_root_condition)
}
")!
	for i, define_args in [
		['-d', 'feature'],
		['-dfeature'],
	] {
		output := os.join_path(root, 'comptime_values_${i}')
		mut args := define_args.clone()
		args << ['-silent', '-no-parallel', '-o', output, source]
		compile := cmdexec.run(v3_bin, args)
		assert compile.exit_code == 0, compile.output
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'true\n16\n0123456\ntrue\ntrue\ntrue\ntrue\n', run.output
	}
	os.write_file(os.join_path(git_refs, 'main'), 'abcdef0123456789abcdef0123456789abcdef01\n')!
	updated_output := os.join_path(root, 'comptime_values_updated_hash')
	updated_compile := cmdexec.run(v3_bin, ['-d', 'feature', '-silent', '-no-parallel', '-o',
		updated_output, source])
	assert updated_compile.exit_code == 0, updated_compile.output
	updated_run := cmdexec.run(updated_output, [])
	assert updated_run.exit_code == 0, updated_run.output
	assert updated_run.output == 'true\n16\nabcdef0\ntrue\ntrue\nfalse\ntrue\n', updated_run.output

	invalid_source := os.join_path(project, 'invalid_define.v')
	os.write_file(invalid_source, "module main

const value = \$d('feature', 1)

fn main() {
	println(value)
}
")!
	assert_driver_cli_failure(v3_bin, ['-d', 'feature', '-silent', '-no-parallel', invalid_source], 'i64 literal expected, found "true"')
}

fn test_driver_finds_parent_vmod_and_git_from_relative_input() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_parent_vmod_${os.getpid()}')
	os.rmdir_all(root) or {}
	project := os.join_path(root, 'project')
	work_dir := os.join_path(project, 'nested')
	support_dir := os.join_path(project, 'support')
	git_refs := os.join_path(project, '.git', 'refs', 'heads')
	os.mkdir_all(work_dir) or { panic(err) }
	os.mkdir_all(support_dir) or { panic(err) }
	os.mkdir_all(git_refs) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'parent_vmod' }\n")!
	os.write_file(os.join_path(project, '.git', 'HEAD'), 'ref: refs/heads/main\n')!
	os.write_file(os.join_path(git_refs, 'main'), '0123456789abcdef0123456789abcdef01234567\n')!
	os.write_file(os.join_path(project, 'api.h'), '#ifndef V3_PARENT_VMOD_API_H\n#define V3_PARENT_VMOD_API_H\nstatic inline int parent_answer(void) { return 42; }\n#endif\n')!
	os.write_file(os.join_path(work_dir, 'main.c.v'), 'module main

import support

#flag -I @VMODROOT
#include "api.h"

fn C.parent_answer() int

fn main() {
	println(@VMODROOT)
	println(@VMODHASH)
	println(support.answer() + C.parent_answer())
}
')!
	os.write_file(os.join_path(support_dir, 'support.v'), 'module support

pub fn answer() int {
	return 42
}
')!
	output := os.join_path(root, 'parent_vmod')
	compile := cmdexec.run_in(v3_bin, ['-silent', '-no-parallel', '-o', output, 'main.c.v'], work_dir)
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == '${os.real_path(project)}\n0123456\n84\n', run.output
}

fn test_delegated_driver_preserves_invoking_vroot() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_invoking_vroot_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	other_checkout := os.join_path(root, 'other_checkout')
	os.mkdir_all(os.join_path(other_checkout, 'vlib', 'builtin')) or { panic(err) }
	source := os.join_path(other_checkout, 'main.v')
	os.write_file(source, 'module main

fn main() {
	println(@VEXEROOT)
	println(@VROOT)
	println(\$if @VROOT == @VEXEROOT { true } \$else { false })
}
')!
	output := os.join_path(root, 'invoking_vroot')
	mut environment := os.environ()
	environment['VEXE'] = @VEXE
	environment['V_MACOS_V3_CALLER_VEXE'] = ''
	environment['V_MACOS_V3_CALLER_VEXE_PRESENT'] = '0'
	environment['V_MACOS_V3_CALLER_VCHILD'] = ''
	environment['V_MACOS_V3_CALLER_VCHILD_PRESENT'] = '0'
	compile := run_driver_with_environment(v3_bin, ['-nocache', '-silent', '-no-parallel', '-o',
		output, source], environment)
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	invoking_root := os.real_path(os.dir(@VEXE))
	assert run.output == '${invoking_root}\n${invoking_root}\ntrue\n', run.output
}

fn test_driver_run_preserves_stdin() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_stdin_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'stdin_program.v')
	output := os.join_path(root, 'stdin_program')
	input_file := os.join_path(root, 'input.txt')
	os.write_file(source, "import os\n\nfn main() { println('read:' + os.input('')) }\n")!
	os.write_file(input_file, 'from-stdin\n')!
	result := run_driver_with_stdin_file(v3_bin, ['-o', output, 'run', source], input_file)
	assert result.exit_code == 0, result.output
	assert result.output.contains('read:from-stdin'), result.output
}

fn test_explicit_c_backend_retains_complete_cached_translation_unit() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_retained_c_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	module_dir := os.join_path(root, 'retainedmod')
	os.mkdir_all(module_dir) or { panic(err) }
	os.write_file(os.join_path(module_dir, 'retainedmod.v'), "module retainedmod\n\npub fn message() string {\n\treturn 'complete cached translation unit'\n}\n")!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main\n\nimport retainedmod\n\nfn main() {\n\tprintln(retainedmod.message())\n}\n')!
	mut environment := os.environ()
	environment['V3CACHE'] = os.join_path(root, 'cache')
	mut retained_c := ''
	for build_name in ['cold', 'warm'] {
		output := os.join_path(root, build_name)
		// The retained C is linked by a plain `cc` below, without the runtime objects that V
		// links in itself (Boehm GC since 02ab53a091, the segfault handler since aae3f51f7d).
		// Disable TinyCC's backtracer for the same reason.
		compile := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-gc', 'none',
			'-d', 'no_segfault_handler', '-d', 'no_backtrace', '-b', 'c', '-o', output, source], environment)
		assert compile.exit_code == 0, compile.output
		retained_c = output + '.c'
		assert os.is_file(retained_c)
	}
	retained_source := os.read_file(retained_c)!
	assert retained_source.contains('retainedmod__message'), retained_source
	assert retained_source.contains('complete cached translation unit'), retained_source
	$if !windows {
		rebuilt := os.join_path(root, 'rebuilt_from_retained_c')
		rebuild := cmdexec.run('cc', ['-std=gnu11', '-w', '-o', rebuilt, retained_c, '-lm'])
		assert rebuild.exit_code == 0, rebuild.output
		run := cmdexec.run(rebuilt, [])
		assert run.exit_code == 0, run.output
		assert run.output == 'complete cached translation unit\n', run.output
	}
}

fn test_cached_module_keeps_synthesized_default_clone_helper() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_driver_cached_default_clone_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	module_dir := os.join_path(root, 'cachedclone')
	os.mkdir_all(module_dir) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'cached_default_clone' }\n")!
	os.write_file(os.join_path(module_dir, 'cachedclone.v'), 'module cachedclone

pub struct Node {
pub:
	children []Node
}

pub fn (node Node) flatten() []Node {
	mut result := []Node{}
	for i in 0 .. node.children.len {
		result << node.children[i]
		result << node.children[i].flatten()
	}
	return result
}

pub fn marker() int {
	return 42
}
')!
	first_source := os.join_path(root, 'first.v')
	second_source := os.join_path(root, 'second.v')
	os.write_file(first_source, 'module main

import cachedclone

fn main() {
	println(cachedclone.marker())
}
')!
	os.write_file(second_source, 'module main

import cachedclone

fn main() {
	println(cachedclone.marker() + 1 - 1)
}
')!
	mut environment := os.environ()
	environment['V3CACHE'] = os.join_path(root, 'cache')
	first_output := os.join_path(root, 'first')
	first := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-cc', 'cc',
		'-skip-running', '-o', first_output, first_source], environment)
	assert first.exit_code == 0, first.output
	second_output := os.join_path(root, 'second')
	second := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-cc', 'cc',
		'-skip-running', '-o', second_output, second_source], environment)
	assert second.exit_code == 0, second.output
	run := cmdexec.run(second_output, [])
	assert run.exit_code == 0, run.output
	assert run.output == '42\n', run.output
}

fn test_driver_accepts_dispatcher_arguments_and_runs_vsh_files() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_vsh_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	program := os.join_path(root, 'dispatcher_build.v')
	binary := os.join_path(root, 'dispatcher_build')
	os.write_file(program, "println('built')")!
	build := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-cstrict', '-skip-running', 'build',
		'-o', binary, program])
	assert build.exit_code == 0, build.output
	assert !os.exists(binary + '.c')
	built := cmdexec.run(binary, [])
	assert built.exit_code == 0, built.output
	assert built.output == 'built\n', built.output
	implicit_program := os.join_path(root, 'implicit_build.v')
	implicit_binary_base := os.join_path(root, 'implicit_build')
	mut implicit_binary := implicit_binary_base
	$if windows {
		implicit_binary += '.exe'
	}
	implicit_c := implicit_binary_base + '.c'
	os.write_file(implicit_program, "println('implicit')")!
	os.write_file(implicit_c, 'existing C source')!
	implicit_build := cmdexec.run(v3_bin, ['-silent', '-no-parallel', implicit_program])
	assert implicit_build.exit_code == 0, implicit_build.output
	assert os.is_file(implicit_binary)
	assert os.read_file(implicit_c)! == 'existing C source'
	showcc_binary := os.join_path(root, 'showcc_build')
	showcc_build := cmdexec.run(v3_bin, ['-silent', '-showcc', '-no-parallel', '-o', showcc_binary,
		implicit_program])
	assert showcc_build.exit_code == 0, showcc_build.output
	assert showcc_build.output.contains('  > '), showcc_build.output
	assert !showcc_build.output.contains('=== V compiler benchmark ==='), showcc_build.output
	assert !showcc_build.output.contains('MB RSS'), showcc_build.output
	keep_c_dir := os.join_path(root, 'kept_c')
	os.mkdir(keep_c_dir)!
	mut keep_c_environment := os.environ()
	keep_c_environment['VTMP'] = keep_c_dir
	keep_c_build := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-keepc',
		implicit_program], keep_c_environment)
	assert keep_c_build.exit_code == 0, keep_c_build.output
	assert os.read_file(implicit_c)! == 'existing C source'
	kept_files := kept_c_files(keep_c_dir)
	assert kept_files.len == 1, kept_files.str()
	assert os.file_size(kept_files[0]) > 0
	assert os.file_name(kept_files[0]).starts_with('implicit_build.')
	keep_c_module_dir := os.join_path(root, 'keepcmod')
	os.mkdir_all(keep_c_module_dir)!
	os.write_file(os.join_path(keep_c_module_dir, 'keepcmod.v'), "module keepcmod

pub fn message() string {
	return 'cached module code retained'
}
")!
	keep_c_module_program := os.join_path(root, 'keepc_modules.v')
	keep_c_module_binary := keep_c_module_program.all_before_last('.v')
	os.write_file(keep_c_module_program, 'import keepcmod

fn main() {
	println(keepcmod.message())
}
')!
	keep_c_environment['V3CACHE'] = os.join_path(root, 'keepc_cache')
	keep_c_module_build := run_driver_with_environment(v3_bin, ['-silent', '-no-parallel', '-keepc',
		keep_c_module_program], keep_c_environment)
	assert keep_c_module_build.exit_code == 0, keep_c_module_build.output
	keep_c_module_run := cmdexec.run(keep_c_module_binary, [])
	assert keep_c_module_run.exit_code == 0, keep_c_module_run.output
	assert keep_c_module_run.output == 'cached module code retained\n', keep_c_module_run.output
	kept_module_files :=
		kept_c_files(keep_c_dir).filter(os.file_name(it).starts_with('keepc_modules.'))
	assert kept_module_files.len == 1, kept_module_files.str()
	kept_module_source := os.read_file(kept_module_files[0])!
	assert kept_module_source.contains('keepcmod__message'), kept_module_source
	assert kept_module_source.contains('cached module code retained'), kept_module_source
	run_program := os.join_path(root, 'implicit_run.v')
	run_binary := run_program.all_before_last('.v')
	os.write_file(run_program, "println('ran once')")!
	implicit_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', 'run', run_program])
	assert implicit_run.exit_code == 0, implicit_run.output
	assert implicit_run.output == 'ran once\n', implicit_run.output
	assert !os.exists(run_binary + $if windows { '.exe' } $else { '' })
	assert !os.exists(run_binary + '.c')
	$if !windows {
		interrupted_program := os.join_path(root, 'interrupted_run.v')
		interrupted_binary := interrupted_program.all_before_last('.v')
		interrupted_marker := os.join_path(root, 'interrupted_run_started')
		os.write_file(interrupted_program, "import os

fn main() {
	os.write_file('${interrupted_marker}', os.getpid().str()) or { exit(2) }
	for {}
}
")!
		mut interrupted_run := os.new_process(v3_bin)
		interrupted_run.use_pgroup = true
		interrupted_run.set_args(['-silent', '-no-parallel', 'run', interrupted_program])
		// A test runner started as a background job of a non-interactive shell
		// ignores SIGINT, and the driver keeps an inherited ignore for the program
		// it runs, as nohup expects, so the interrupt below would never reach it.
		// While SIGINT is caught here, the exec of the driver resets it to the
		// default.
		previous_int_handler := os.signal_opt(.int, fn (_ os.Signal) {})!
		interrupted_run.run()
		os.signal_opt(.int, previous_int_handler)!
		mut program_pid := 0
		for _ in 0 .. 600 {
			program_pid = (os.read_file(interrupted_marker) or { '' }).int()
			if program_pid > 0 {
				break
			}
			if !interrupted_run.is_alive() {
				break
			}
			time.sleep(100 * time.millisecond)
		}
		if program_pid <= 0 {
			if interrupted_run.is_alive() {
				interrupted_run.signal_pgkill()
			}
			interrupted_run.wait()
			run_error := interrupted_run.err
			interrupted_run.close()
			assert false, 'interrupted run did not start: ${run_error}'
		}
		// Signal the group directly: external kill utilities parse negative IDs differently.
		driver_signals.interrupt_process_group(interrupted_run.pid) or {
			os.exec(['kill', '-KILL', '${program_pid}'])
			interrupted_run.signal_pgkill()
			interrupted_run.wait()
			interrupted_run.close()
			assert false, err.msg()
		}
		// The program runs in its own process group, so killing the group of the
		// driver does not stop it: kill it by its pid if the interrupt is lost.
		mut interrupted_stopped := false
		for _ in 0 .. 600 {
			if !interrupted_run.is_alive() {
				interrupted_stopped = true
				break
			}
			time.sleep(100 * time.millisecond)
		}
		if !interrupted_stopped {
			os.exec(['kill', '-KILL', '${program_pid}'])
			interrupted_run.signal_pgkill()
			interrupted_run.wait()
			interrupted_run.close()
			assert false, 'the interrupted run did not stop within 60 seconds'
		}
		interrupted_run.wait()
		interrupted_exit_code := interrupted_run.code
		interrupted_run.close()
		assert interrupted_exit_code != 0
		assert !os.exists(interrupted_binary)
	}
	debug_define_program := os.join_path(root, 'debug_define.v')
	os.write_file(debug_define_program, '@[if debug]
fn enabled_by_define() {
	println("attribute debug")
}

fn main() {
	$if debug {
		println("comptime debug")
	}
	enabled_by_define()
}
')!
	debug_define_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-d', 'debug', 'run',
		debug_define_program])
	assert debug_define_run.exit_code == 0, debug_define_run.output
	assert debug_define_run.output == 'attribute debug\n', debug_define_run.output
	crun_module_dir := os.join_path(root, 'crunmod')
	crun_module_file := os.join_path(crun_module_dir, 'crunmod.v')
	os.mkdir_all(crun_module_dir)!
	os.write_file(crun_module_file, "module crunmod

pub fn message() string {
	return 'cached module'
}
")!
	source := os.join_path(root, 'implicit_script.vsh')
	os.write_file(source, "import crunmod
import os

println(os.executable().ends_with('.vsh'))
println(crunmod.message())
println(os.args[1..].join('|'))
")!
	run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', source, 'one', '--two'])
	assert run.exit_code == 0, run.output
	assert run.output == 'false\ncached module\none|--two\n', run.output
	script_binary := driver_cli_executable(source.all_before_last('.vsh'))
	assert os.is_file(script_binary)
	assert !os.exists(source.all_before_last('.vsh') + '.c')
	warm_cache_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', source, 'warm'])
	assert warm_cache_run.exit_code == 0, warm_cache_run.output
	assert warm_cache_run.output == 'false\ncached module\nwarm\n', warm_cache_run.output
	other_source := os.join_path(root, 'different_script_binary.v')
	os.write_file(other_source, "fn main() {
	println('different binary')
}
")!
	other_build := cmdexec.run(v3_bin, ['-o', script_binary, other_source])
	assert other_build.exit_code == 0, other_build.output
	other_run := cmdexec.run(script_binary, [])
	assert other_run.exit_code == 0, other_run.output
	assert other_run.output == 'different binary\n', other_run.output
	rebound_v3_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', source, 'after-replacement'])
	assert rebound_v3_run.exit_code == 0, rebound_v3_run.output
	assert rebound_v3_run.output == 'false\ncached module\nafter-replacement\n', rebound_v3_run.output
	cache_stamp := os.file_last_mod_unix(script_binary) + 3600
	os.utime(script_binary, cache_stamp, cache_stamp)!
	cached_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', source, 'cached'])
	assert cached_run.exit_code == 0, cached_run.output
	assert cached_run.output == 'false\ncached module\ncached\n', cached_run.output
	assert os.file_last_mod_unix(script_binary) == cache_stamp
	os.write_file(crun_module_file, "module crunmod

pub fn message() string {
	return 'rebuilt module'
}
")!
	rebuilt_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', source, 'new'])
	assert rebuilt_run.exit_code == 0, rebuilt_run.output
	assert rebuilt_run.output == 'false\nrebuilt module\nnew\n', rebuilt_run.output
	assert os.file_last_mod_unix(script_binary) != cache_stamp
	explicit_run_source := os.join_path(root, 'explicit_run_script.vsh')
	explicit_run_binary := driver_cli_executable(explicit_run_source.all_before_last('.vsh'))
	os.write_file(explicit_run_source, "println('explicit run')")!
	explicit_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', 'run', explicit_run_source])
	assert explicit_run.exit_code == 0, explicit_run.output
	assert explicit_run.output == 'explicit run\n', explicit_run.output
	assert !os.exists(explicit_run_binary)
	compile_only_source := os.join_path(root, 'compile_only.vsh')
	compile_only_binary := driver_cli_executable(compile_only_source.all_before_last('.vsh'))
	run_marker := os.join_path(root, 'compile_only_ran')
	os.write_file(compile_only_source, "import os

os.write_file('${run_marker}', 'ran')!
")!
	skip_run := cmdexec.run(v3_bin, ['-silent', '-no-parallel', '-skip-running', compile_only_source])
	assert skip_run.exit_code == 0, skip_run.output
	assert os.is_file(compile_only_binary)
	assert !os.exists(run_marker)
	os.rm(compile_only_binary)!
	build_script := cmdexec.run(v3_bin, ['-silent', '-no-parallel', 'build', compile_only_source])
	assert build_script.exit_code == 0, build_script.output
	assert os.is_file(compile_only_binary)
	assert !os.exists(run_marker)
}

fn assert_driver_wasm_output(path string) {
	bytes := os.read_bytes(path) or { panic(err) }
	assert bytes.len > 8
	assert bytes[..4] == [u8(0), 0x61, 0x73, 0x6d]
}

fn test_driver_platform_pseudo_uses_selected_target_arch() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_platform_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'platform.v')
	os.write_file(source, "fn main() {
	platform := @PLATFORM
	println(platform)
	\$if @PLATFORM == 'amd64' {
		println('selected-amd64')
	} \$else \$if @PLATFORM == 'arm64' {
		println('selected-arm64')
	}
}
")!
	for target_arch, platform in {
		'x86_64': 'amd64'
		'arm64':  'arm64'
	} {
		output := os.join_path(root, 'platform_${platform}.c')
		compile := cmdexec.run(v3_bin, ['-nocache', '-no-parallel', '-os', 'macos', '-arch',
			target_arch, '-o', output, source])
		assert compile.exit_code == 0, compile.output
		generated_c := os.read_file(output)!
		// String literals are declared with the `_SL(id, "text", len)` macro (f2b0baa611).
		assert generated_c.contains(', "${platform}", ${platform.len});'), generated_c
		assert generated_c.contains('selected-${platform}'), generated_c
		other_platform := if platform == 'amd64' { 'arm64' } else { 'amd64' }
		assert !generated_c.contains('selected-${other_platform}'), generated_c
	}
}

fn test_wasm_backend_defaults_target_unless_explicit() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_wasm_target_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	// A compiler built from vlib/v/v.v includes WebAssembly only on request (a35cd0a69f).
	v3_bin := build_driver_cli_v3_with_flags(root, ['-compile-backend', 'wasm'])

	default_dir := os.join_path(root, 'default_target')
	os.mkdir_all(default_dir) or { panic(err) }
	os.write_file(os.join_path(default_dir, 'main.v'), 'module main

\$if wasm32 {
fn wasm_arch_selected() {}
}

fn main() {
	wasm_os_selected()
	wasm_arch_selected()
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(default_dir, 'target_wasm32_emscripten.v'), 'module main\n\nfn wasm_os_selected() {}\n') or { panic(err) }
	default_output := os.join_path(root, 'default_target.wasm')
	default_compile := cmdexec.run(v3_bin, ['-b', 'wasm', '-o', default_output, default_dir])
	assert default_compile.exit_code == 0, default_compile.output
	assert_driver_wasm_output(default_output)

	host := pref.host_target()
	explicit_dir := os.join_path(root, 'explicit_target')
	os.mkdir_all(explicit_dir) or { panic(err) }
	os.write_file(os.join_path(explicit_dir, 'main.v'), 'module main\n\nfn main() { host_os_selected() }\n') or { panic(err) }
	os.write_file(os.join_path(explicit_dir, 'target_${host.os}.v'), 'module main\n\nfn host_os_selected() {}\n') or { panic(err) }
	explicit_output := os.join_path(root, 'explicit_target.wasm')
	explicit_compile := cmdexec.run(v3_bin, ['-b', 'wasm', '-os', host.os, '-arch', host.arch,
		'-o', explicit_output, explicit_dir])
	assert explicit_compile.exit_code == 0, explicit_compile.output
	assert_driver_wasm_output(explicit_output)
}

fn test_driver_enforces_require_vprod_for_the_input_project() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_require_vprod_${os.getpid()}')
	src_dir := os.join_path(root, 'src')
	os.mkdir_all(src_dir)!
	defer {
		os.rmdir_all(root) or {}
	}
	manifest := os.join_path(root, 'v.mod')
	source := os.join_path(src_dir, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	os.write_file(manifest, 'Module { require_vprod: true }\n')!
	v3_bin := build_driver_cli_v3()
	// The unit-test runner can supply an optimized driver to an unoptimized test.
	shared_prod := os.getenv('V3_TEST_PROD_COMPILER') == '1'
		&& v3_bin == os.real_path(os.getenv('V3_TEST_UNIT_SHARED_V3'))
	vflags := cmdexec.split_args(os.getenv('VFLAGS'))!
	for args in [['-check', source], ['-prod', '-cc', 'clang', '-check', source],
		['-b', 'c', '-check', src_dir]] {
		if shared_prod || '-prod' in vflags {
			result := cmdexec.run(v3_bin, args)
			assert result.exit_code == 0, result.output
		} else {
			assert_driver_cli_failure(v3_bin, args, 'require_vprod requires a V compiler built with -prod')
		}
	}
	os.write_file(manifest, 'Module { require_vprod: false }\n')!
	result := cmdexec.run(v3_bin, ['-check', source])
	assert result.exit_code == 0, result.output
}

fn test_emscripten_missing_emcc_suggests_native_wasm() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_emscripten_toolchain_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'hello.v')
	os.write_file(source, 'module main\n\nfn main() {\n\tprintln("hi")\n}\n') or {
		panic(err)
	}
	if _ := os.find_abs_path_of_executable('emcc') {
		println('skipping ${@FN}: emcc is on PATH, so the missing-toolchain guidance cannot trigger')
	} else {
		html_output := os.join_path(root, 'hello.html')
		assert_driver_cli_failure(v3_bin, ['-os', 'wasm32_emscripten', '-cc', 'emcc', '-o',
			html_output, source], 'was not found')
		missing := cmdexec.run(v3_bin, ['-os', 'wasm32_emscripten', '-cc', 'emcc', '-o', html_output,
			source])
		assert missing.output.contains('Emscripten SDK'), missing.output
		assert missing.output.contains('v -b wasm'), missing.output
	}
	// Emitting only C never invokes a C compiler, so it must work without emcc.
	c_output := os.join_path(root, 'hello_emscripten.c')
	c_only := cmdexec.run(v3_bin, ['-os', 'wasm32_emscripten', '-o', c_output, source])
	assert c_only.exit_code == 0, c_only.output
	assert os.is_file(c_output)
}

fn test_driver_rejects_invalid_cli_and_parses_vmod_subdirs() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_cli_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { message := 'ok'; println(message) }\n") or { panic(err) }

	path_output := os.join_path(root, 'hello_path')
	path_compile := cmdexec.run(v3_bin, ['-path', '${driver_cli_vlib_dir}|@vlib|@vmodules', '-o',
		path_output, source])
	assert path_compile.exit_code == 0, path_compile.output
	mut expected_path_output := path_output
	$if windows {
		expected_path_output += '.exe'
	}
	assert os.is_file(expected_path_output)
	path_run := cmdexec.run(expected_path_output, [])
	assert path_run.exit_code == 0, path_run.output
	assert path_run.output == 'ok\n', path_run.output

	help := cmdexec.run(v3_bin, ['--help'])
	assert help.exit_code == 0
	assert help.output.contains('-cc <compiler>')
	assert help.output.contains('-no-memory-limit             disable the 10176 MiB user-build memory safety limit')
	c_output := os.join_path(root, 'hello.c')
	c_compile := cmdexec.run(v3_bin, ['-no-memory-limit', '-o', c_output, source])
	assert c_compile.exit_code == 0, c_compile.output
	assert !c_compile.output.contains('[ttime]'), c_compile.output
	assert c_compile.output == '', c_compile.output
	c_source := os.read_file(c_output)!
	assert c_source.len > 100
	// The Windows builtin includes <io.h> and <fcntl.h>, so C for Windows takes the system
	// libc preamble, which names the fixed-width types of <stdint.h> (see cgen `preamble`).
	assert c_source.contains($if windows { 'typedef int8_t i8;' } $else { 'typedef signed char i8;' })
	internal_define_source := os.join_path(root, 'internal_define.v')
	os.write_file(internal_define_source, "fn main() {\n\tmessage := 'runtime'\n\tprintln(message)\n\t\$if v3_backend ? {\n\t\tprintln('v3_backend_leaked_to_user')\n\t} \$else {\n\t\tprintln('v3_backend_stays_internal')\n\t}\n}\n")!
	internal_define_c := os.join_path(root, 'internal_define.c')
	internal_define_compile := cmdexec.run(v3_bin, ['-prealloc', '-o', internal_define_c,
		internal_define_source])
	assert internal_define_compile.exit_code == 0, internal_define_compile.output
	internal_define_output := os.read_file(internal_define_c)!
	// builtin_init starts the arena under `prealloc && v3_backend`, except on Windows, whose
	// builtin_init does not: there the arena takes its first block on the first allocation.
	arena_start := $if windows { 'return prealloc_malloc(' } $else { 'prealloc_vinit();' }
	assert internal_define_output.contains(arena_start)
	assert internal_define_output.contains('v3_backend_stays_internal')
	assert !internal_define_output.contains('v3_backend_leaked_to_user')
	verbose_output := os.join_path(root, 'hello_verbose.c')
	verbose_compile := cmdexec.run(v3_bin, ['-nocache', '-v', '-o', verbose_output, source])
	assert verbose_compile.exit_code == 0, verbose_compile.output
	assert verbose_compile.output.contains('[ttime]'), verbose_compile.output
	compat_output := os.join_path(root, 'hello_compat')
	kept_before := kept_c_files(os.vtmp_dir())
	compat_compile := cmdexec.run(v3_bin, ['-stats', '-show-timings', '-showcc', '-keepc', '-w',
		'-g', '-cflags', '-w', '-enable-globals', '-o', compat_output, source])
	assert compat_compile.exit_code == 0, compat_compile.output
	assert os.is_file(driver_cli_executable(compat_output))
	assert !os.exists(compat_output + '.c')
	new_kept_files := kept_c_files(os.vtmp_dir()).filter(it !in kept_before
		&& os.file_name(it).starts_with('hello_compat.'))
	assert new_kept_files.len == 1, new_kept_files.str()
	os.rm(new_kept_files[0])!
	debug_source := os.join_path(root, 'debug_comptime.v')
	os.write_file(debug_source, "fn main() {\n\t\$if debug {\n\t\tprintln('debug')\n\t} \$else {\n\t\tprintln('release')\n\t}\n}\n") or {
		panic(err)
	}
	release_output := os.join_path(root, 'debug_comptime_release')
	release_compile := cmdexec.run(v3_bin, ['-o', release_output, debug_source])
	assert release_compile.exit_code == 0, release_compile.output
	release_run := cmdexec.run(release_output, [])
	assert release_run.exit_code == 0, release_run.output
	assert release_run.output.trim_space() == 'release'
	debug_output := os.join_path(root, 'debug_comptime_debug')
	debug_compile := cmdexec.run(v3_bin, ['-g', '-o', debug_output, debug_source])
	assert debug_compile.exit_code == 0, debug_compile.output
	debug_run := cmdexec.run(debug_output, [])
	assert debug_run.exit_code == 0, debug_run.output
	assert debug_run.output.trim_space() == 'debug'
	wasm_c_output := os.join_path(root, 'hello_emscripten.c')
	wasm_compile := cmdexec.run(v3_bin, ['-os', 'wasm32_emscripten', '-o', wasm_c_output, source])
	assert wasm_compile.exit_code == 0, wasm_compile.output
	assert os.is_file(wasm_c_output)
	assert_driver_cli_failure(v3_bin, ['-os', 'wasm32_emscripten', '-arch', 'arm64', '-o',
		wasm_c_output, source], 'target OS `wasm32_emscripten` requires architecture `wasm32`')
	bits_source := os.join_path(root, 'bits_fallback.v')
	os.write_file(bits_source, 'import math.bits

fn main() {
	hi, lo := bits.mul_64(u64(0xffffffffffffffff), u64(2))
	println(hi.str() + ":" + lo.str())
}
') or {
		panic(err)
	}
	bits_output := os.join_path(root, 'bits_fallback')
	bits_compile := cmdexec.run(v3_bin, ['-prod', '-o', bits_output, bits_source])
	assert bits_compile.exit_code == 0, bits_compile.output
	bits_run := cmdexec.run(bits_output, [])
	assert bits_run.exit_code == 0, bits_run.output
	assert bits_run.output.trim_space() == '1:18446744073709551614'

	file_list_dir := os.join_path(root, 'file_list_sources')
	file_list_nested_dir := os.join_path(file_list_dir, 'parts', 'nested')
	os.mkdir_all(file_list_nested_dir) or { panic(err) }
	os.write_file(os.join_path(file_list_dir, 'v.mod'), "Module {\n\tname: 'file_list_sources'\n\tsubdirs: ['parts']\n}\n") or { panic(err) }
	os.write_file(os.join_path(file_list_dir, 'root.v'), 'module main\n\nfn file_list_root_value() int { return 20 }\n') or { panic(err) }
	os.write_file(os.join_path(file_list_nested_dir, 'nested.v'), 'module main\n\nfn file_list_nested_value() int { return 22 }\n') or { panic(err) }
	file_list_main := os.join_path(root, 'file_list_main.v')
	os.write_file(file_list_main, 'module main\n\nfn main() { println(file_list_root_value() + file_list_nested_value()) }\n') or {
		panic(err)
	}
	file_list_output := os.join_path(root, 'file_list_output')
	file_list_compile := cmdexec.run(v3_bin, ['-nocache', '-o', file_list_output, file_list_main,
		'-file-list', file_list_dir])
	assert file_list_compile.exit_code == 0, file_list_compile.output
	file_list_run := cmdexec.run(file_list_output, [])
	assert file_list_run.exit_code == 0, file_list_run.output
	assert file_list_run.output.trim_space() == '42'

	// vab passes `-dump-modules <file>`; the value must not become a second input path.
	dump_modules_file := os.join_path(root, 'dump.modules')
	dump_defines_file := os.join_path(root, 'dump.defines')
	dump_compile := cmdexec.run(v3_bin, ['-nocache', '-dump-modules', dump_modules_file, '-dump-defines',
		dump_defines_file, '-d', 'dump_probe', '-o', c_output, bits_source])
	assert dump_compile.exit_code == 0, dump_compile.output
	dumped_modules := os.read_lines(dump_modules_file)!
	assert 'main' in dumped_modules, dumped_modules.str()
	assert 'builtin' in dumped_modules, dumped_modules.str()
	// vab looks up the full module names, like `sokol.sapp`.
	assert 'math.bits' in dumped_modules, dumped_modules.str()
	dumped_defines := os.read_lines(dump_defines_file)!
	assert 'system,${os.user_os()},true' in dumped_defines, dumped_defines.str()
	assert 'user,dump_probe,true' in dumped_defines, dumped_defines.str()
	// vab reads `-dump-c-flags` after a C object fails to build for a target the host lacks.
	broken_object_source := os.join_path(root, 'dump_broken.c')
	os.write_file(broken_object_source, '#include "dump_missing_header.h"\n')!
	dump_include_dir := os.join_path(root, 'dump inc')
	os.mkdir_all(dump_include_dir)!
	broken_main := os.join_path(root, 'dump_broken_main.v')
	os.write_file(broken_main, '#flag -DDUMP_PROBE_DEFINE\n#flag -I "${dump_include_dir}"\n#flag ${os.join_path(root, 'dump_broken.o')}\n\nfn main() {}\n')!
	dump_c_flags_file := os.join_path(root, 'dump.cflags')
	broken_compile := cmdexec.run(v3_bin, ['-nocache', '-dump-c-flags', dump_c_flags_file, '-o',
		c_output, broken_main])
	assert broken_compile.exit_code != 0, broken_compile.output
	dumped_c_flags := os.read_lines(dump_c_flags_file)!
	assert '-DDUMP_PROBE_DEFINE' in dumped_c_flags, dumped_c_flags.str()
	// vab parses the dump line by line, so a value-taking flag keeps its value on its line.
	assert '-I "${dump_include_dir}"' in dumped_c_flags, dumped_c_flags.str()

	assert_driver_cli_failure(v3_bin, ['--bogus'], 'unknown option `--bogus`')
	assert_driver_cli_failure(v3_bin, ['-o'], 'option `-o` requires a value')
	assert_driver_cli_failure(v3_bin, ['-b', 'bogus', source], 'unknown backend `bogus`')
	assert_driver_cli_failure(v3_bin, ['-gc', 'bogus', source], 'unknown garbage collection mode `-gc bogus`')
	assert_driver_cli_failure(v3_bin, ['-d', 'gcboehm', source], 'v3 programs must not use a garbage collector')
	assert_driver_cli_failure(v3_bin, ['-dvgc', source], 'v3 programs must not use a garbage collector')
	assert_driver_cli_failure(v3_bin, [source, source], 'multiple input paths are not supported')
	assert_driver_cli_failure(v3_bin, ['-compile-backend', 'bogus', source], 'unknown compile backend `bogus`')
	assert_driver_cli_failure(v3_bin, ['-target-libc-headers', '-os', 'cross', '-o', c_output,
		source], 'option `-target-libc-headers` does not support portable cross output')
	assert_driver_cli_failure(v3_bin, ['-target-libc-headers', '-cross', '-o', c_output, source],
		'option `-target-libc-headers` does not support portable cross output')
	for backend in ['fastc', 'arm64', 'wasm', 'eval', 'js'] {
		assert_driver_cli_failure(v3_bin, ['-b', backend, '-target-libc-headers', '-o', c_output,
			source], 'option `-target-libc-headers` requires the C backend')
	}

	if false_exe := os.find_abs_path_of_executable('false') {
		// Exercise the final C compiler command without needing runtime objects
		// to be built by the deliberately failing compiler first.
		false_cc_source := os.join_path(root, 'false_cc.v')
		os.write_file(false_cc_source, "fn main() { println('ok') }\n")!
		cc_result := cmdexec.run(v3_bin, ['-prod', '-showcc', '-cc', false_exe, '-o',
			os.join_path(root, 'false_cc'), false_cc_source])
		assert cc_result.exit_code != 0
		plain_command := cmdexec.display(false_exe, ['-std=gnu11'])
		feature_command := cmdexec.display(false_exe, ['-D_GNU_SOURCE', '-std=gnu11'])
		assert cc_result.output.contains(plain_command) || cc_result.output.contains(feature_command), cc_result.output
		assert cc_result.output.contains('-O3'), cc_result.output
		assert cc_result.output.contains('-flto'), cc_result.output
		assert !cc_result.output.contains('-O2'), cc_result.output
		custom_prod_result := cmdexec.run(v3_bin, ['-prod', '-no-prod-options', '-showcc', '-cc',
			false_exe, '-o', os.join_path(root, 'false_cc_custom_prod'), false_cc_source])
		assert custom_prod_result.exit_code != 0
		assert !custom_prod_result.output.contains('-O3'), custom_prod_result.output
		assert !custom_prod_result.output.contains('-flto'), custom_prod_result.output
	}

	work_dir := os.join_path(root, 'work')
	project := os.join_path(root, 'project.with.dots')
	os.mkdir_all(os.join_path(project, 'one')) or { panic(err) }
	os.mkdir_all(os.join_path(project, 'two')) or { panic(err) }
	os.mkdir_all(work_dir) or { panic(err) }
	os.write_file(os.join_path(project, 'v.mod'), 'Module {\n' + "  name: 'driver_cli'\n" + "  description: 'subdirs: [wrong, value]'\n" + "  subdirs: ['one', 'two']\n" + '}\n') or {
		panic(err)
	}
	os.write_file(os.join_path(project, 'main.v'), 'module main

import collision

struct App {
	value int
	other string
}

fn main() {
	app := App{value: one()}
	println(app.value + collision.value())
}
') or {
		panic(err)
	}
	os.write_file(os.join_path(project, 'one', 'one.v'), 'module main\n\nfn one() int { return 40 }\n') or { panic(err) }
	os.write_file(os.join_path(project, 'two', 'two.v'), 'module main\n\nfn two() int { return 2 }\n') or { panic(err) }
	collision_dir := os.join_path(project, 'collision')
	os.mkdir_all(collision_dir) or { panic(err) }
	os.write_file(os.join_path(collision_dir, 'collision.v'), 'module collision

pub struct App {
pub:
	value int
}

pub fn value() int {
	return App{value: 2}.value
}
') or {
		panic(err)
	}

	compile := cmdexec.run_in(v3_bin, [project], work_dir)
	assert compile.exit_code == 0, compile.output
	output := driver_cli_executable(os.join_path(project, 'project.with.dots'))
	assert os.exists(output)
	assert !os.exists(driver_cli_executable(os.join_path(work_dir, 'project.with.dots')))
	assert !os.exists(driver_cli_executable(os.join_path(work_dir, 'project')))
	run := cmdexec.run(output, [])
	assert run.exit_code == 0
	assert run.output.trim_space() == '42'
}

fn test_driver_cli_cross_refusal_matrix() {
	// P0 contract: every host x target combination has exactly one verdict:
	// native binary, C-output only, or refusal with a toolchain hint. This pins
	// the refusal side; the native side is covered by every other test here.
	root := os.join_path(os.vtmp_dir(), 'v3_driver_refusal_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { println('ok') }\n") or { panic(err) }
	output := os.join_path(root, 'hello_probe')
	// Unknown OS/arch never reach the backend: target validation fails first.
	assert_driver_cli_failure(v3_bin, ['-o', output, '-os', 'bogus', source],
		'unsupported target OS `bogus`')
	assert_driver_cli_failure(v3_bin, ['-o', output, '-arch', 'bogus', source],
		'unsupported target architecture `bogus`')
	native_os := os.user_os()
	// A binary for a foreign OS refuses with a toolchain hint. `freebsd` is
	// foreign on every host except native FreeBSD (a supported build platform
	// where host == target links successfully): there `openbsd` is foreign
	// instead. Unlike `-os windows`, neither hits the MinGW rewrite, and unlike
	// macos->linux neither is a supported cross, so both always reach the
	// refusal below.
	foreign_os := if native_os == 'freebsd' { 'openbsd' } else { 'freebsd' }
	assert_driver_cli_failure(v3_bin, ['-o', output, '-os', foreign_os, source],
		'is not supported by the default C compiler')
	// Same OS, foreign arch refuses the same way: only the host pair links
	// (macOS is exempt: Apple dual-arch `-arch` pairs are supported).
	foreign_arch := if pref.host_arch() == 'arm64' { 'amd64' } else { 'arm64' }
	if native_os in ['windows', 'linux'] {
		assert_driver_cli_failure(v3_bin, ['-o', output, '-os', native_os, '-arch', foreign_arch,
			source], 'is not supported by the default C compiler')
	}
	// C output has no link step, so it never hits the toolchain refusal: both
	// `-os cross` (portable snapshot) and a foreign `-os` emit C successfully.
	// The content assert proves user code was emitted, not just an empty file.
	for target in ['cross', foreign_os] {
		c_output := os.join_path(root, 'hello_${target}.c')
		c_compile := cmdexec.run(v3_bin, ['-o', c_output, '-os', target, source])
		assert c_compile.exit_code == 0, c_compile.output
		assert os.is_file(c_output)
		assert os.read_file(c_output)!.contains('"ok"'), c_output
	}
}

fn test_driver_cli_opt_level_flags() {
	root := os.join_path(os.vtmp_dir(), 'v3_driver_opt_level_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'hello.v')
	os.write_file(source, "fn main() { println('ok') }\n") or { panic(err) }
	output := os.join_path(root, 'hello')
	// Two different levels cannot both apply, so the driver refuses with a
	// naming diagnostic instead of silently following "last wins". This fails
	// during argument parsing, before any compiler runs.
	assert_driver_cli_failure(v3_bin, ['-O2', '-O3', '-o', output, source],
		'conflicting optimization levels')
	assert_driver_cli_failure(v3_bin, ['-Os', '-O0', '-o', output, source],
		'conflicting optimization levels')
	assert_driver_cli_failure(v3_bin, ['-prod', '-Oz', '-O1', '-o', output, source],
		'conflicting optimization levels')
	// A level smuggled through -cflags conflicts the same way: two levels
	// cannot both apply wherever they come from.
	assert_driver_cli_failure(v3_bin, ['-O2', '-cflags', '-O3', '-o', output, source],
		'conflicting optimization levels')
	assert_driver_cli_failure(v3_bin, ['-cflags', '-O3', '-O2', '-o', output, source],
		'conflicting optimization levels')
	if false_exe := os.find_abs_path_of_executable('false') {
		// Exercise the final C compiler command without needing runtime objects
		// to be built by the deliberately failing compiler first.
		check_opt_level := fn (v3_bin string, false_exe string, root string, source string, extra []string, want []string, unwanted []string) {
			mut args := ['-showcc', '-cc', false_exe, '-o', os.join_path(root, 'opt_probe')]
			args << extra
			args << source
			result := cmdexec.run(v3_bin, args)
			assert result.exit_code != 0
			// The C command itself must be on display: bare flag substrings
			// also match driver diagnostics, which prove nothing was compiled.
			plain_command := cmdexec.display(false_exe, ['-std=gnu11'])
			feature_command := cmdexec.display(false_exe, ['-D_GNU_SOURCE', '-std=gnu11'])
			assert result.output.contains(plain_command) || result.output.contains(feature_command), result.output
			for flag in want {
				assert result.output.contains(flag), result.output
			}
			for flag in unwanted {
				assert !result.output.contains(flag), result.output
			}
		}
		// An explicit level travels verbatim and never enables LTO on its own.
		check_opt_level(v3_bin, false_exe, root, source, ['-O2'], ['-O2'], ['-O3', '-flto'])
		check_opt_level(v3_bin, false_exe, root, source, ['-Os'], ['-Os'], ['-O3', '-flto'])
		// Repeating the same level is accepted: only differing levels conflict.
		check_opt_level(v3_bin, false_exe, root, source, ['-O2', '-O2'], ['-O2'], [
			'-O3',
			'-flto',
		])
		// With -prod the explicit level replaces the default but keeps the rest.
		check_opt_level(v3_bin, false_exe, root, source, ['-prod', '-O1'], ['-O1', '-flto'], [
			'-O3',
			'-O2',
		])
		// -prod -no-prod-options drops the automatic flags but keeps the explicit level.
		check_opt_level(v3_bin, false_exe, root, source, ['-prod', '-no-prod-options', '-Oz'],
			['-Oz'], ['-O3', '-flto'])
		// The same level through -cflags agrees with the explicit one: a real
		// build succeeds. (showcc with a deliberately failing -cc cannot be
		// used here: runtime objects under novel user flags miss the object
		// cache and would be built with the failing compiler.)
		mut same_output := os.join_path(root, 'opt_same')
		$if windows {
			same_output += '.exe'
		}
		same := cmdexec.run(v3_bin, ['-O2', '-cflags', '-O2', '-o', same_output, source])
		assert same.exit_code == 0, same.output
		assert os.is_file(same_output)
		same_run := cmdexec.run(same_output, [])
		assert same_run.exit_code == 0, same_run.output
		assert same_run.output.trim_space() == 'ok'
		// A CFLAGS-carried level composes the same way: differing refuses,
		// agreeing reaches the C command.
		mut cflags_conflict := os.environ()
		cflags_conflict['CFLAGS'] = '-O3'
		conflict := run_driver_with_environment(v3_bin, ['-O1', '-o', os.join_path(root,
			'cflags_conflict'), source], cflags_conflict)
		assert conflict.exit_code != 0, conflict.output
		assert conflict.output.contains('conflicting optimization levels'), conflict.output
		assert conflict.output.contains('(from CFLAGS)'), conflict.output
		mut cflags_same := os.environ()
		cflags_same['CFLAGS'] = '-O1'
		mut agreed_output := os.join_path(root, 'cflags_same')
		$if windows {
			agreed_output += '.exe'
		}
		agreed := run_driver_with_environment(v3_bin, ['-O1', '-o', agreed_output, source],
			cflags_same)
		assert agreed.exit_code == 0, agreed.output
		agreed_run := cmdexec.run(agreed_output, [])
		assert agreed_run.exit_code == 0, agreed_run.output
		assert agreed_run.output.trim_space() == 'ok'
	}
}

fn test_driver_cli_opt_level_warmed_cache() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v3_driver_opt_warm_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v3_bin := build_driver_cli_v3()
	source := os.join_path(root, 'warm.v')
	// NOTE: the warmed-cache fixture must be cache-eligible. A literal-only
	// `println('ok')` program takes the minimal-literal-output fast path,
	// which `cache_candidate_enabled` explicitly excludes, so it never
	// creates/restores the program executable cache entry.
	write_module_cache_file(root, 'warm.v', 'fn main() { a := [1, 2, 3]\n\tprintln(a.len) }\n')
	cache := os.join_path(root, 'cache')
	tmp := os.join_path(root, 'tmp')
	os.mkdir_all(cache) or { panic(err) }
	os.mkdir_all(tmp) or { panic(err) }
	environment := {
		'VFLAGS':                 ''
		'VTMP':                   tmp
		'V3CACHE':                cache
		'V3_CACHE_TRACE':         '1'
		'V_MACOS_V3_NO_FALLBACK': '1'
	}
	build := fn (v3_bin string, source string, output string, extra []string, environment map[string]string) os.Result {
		mut args := []string{}
		args << extra
		args << ['-o', output, source]
		return run_driver_with_environment(v3_bin, args, environment)
	}
	output0 := os.join_path(root, 'opt_warm_0')
	output3 := os.join_path(root, 'opt_warm_3')
	first0 := build(v3_bin, source, output0, ['-O0'], environment)
	assert first0.exit_code == 0, first0.output
	assert !first0.output.contains('V3 program executable restored'), first0.output
	second0 := build(v3_bin, source, output0, ['-O0'], environment)
	assert second0.exit_code == 0, second0.output
	assert second0.output.contains('V3 program executable restored'), second0.output
	// A warmed -O0 executable must not satisfy an -O3 build: the level is
	// part of the executable identity, so this is a miss, not a restore.
	first3 := build(v3_bin, source, output3, ['-O3'], environment)
	assert first3.exit_code == 0, first3.output
	assert !first3.output.contains('V3 program executable restored'), first3.output
	second3 := build(v3_bin, source, output3, ['-O3'], environment)
	assert second3.exit_code == 0, second3.output
	assert second3.output.contains('V3 program executable restored'), second3.output
	for output in [output0, output3] {
		run := cmdexec.run(output, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '3', run.output
	}
}
