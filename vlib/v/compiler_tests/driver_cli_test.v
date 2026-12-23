import arrays.parallel
import os
import v.cmdexec
import v.compiler_tests.driver_cli_fixture { assert_driver_cli_failure, build_driver_cli_v3, build_driver_cli_v_with_flags, collect_driver_process_result, driver_cli_compilers_dir, driver_cli_executable, driver_cli_module_cache_args, kept_c_files, run_driver_in_work_folder, run_driver_with_environment, run_driver_with_stdin_file }
import v.pref

// The checks of the driver's command line are split over driver_cli_test.v and
// driver_cli_build_test.v, which run at the same time: together they ran close to the
// 300 s limit of one test program.

fn testsuite_begin() {
	os.rmdir_all(driver_cli_compilers_dir()) or {}
}

fn testsuite_end() {
	os.rmdir_all(driver_cli_compilers_dir()) or {}
}

fn assert_driver_n_diagnostics(result os.Result, hidden bool) {
	assert result.exit_code == 0, result.output
	assert result.output.contains('warning:'), result.output
	assert result.output.contains('notice flag warning'), result.output
	assert result.output.contains('notice:') == !hidden, result.output
	assert result.output.contains('unused parameter: `notice_only`') == !hidden, result.output
}

fn v_profile_counter(profile_output string, fn_name string) int {
	for line in profile_output.split_into_lines() {
		fields := line.fields()
		if fields.len > 0 && fields.last() == fn_name {
			return fields[0].int()
		}
	}
	return -1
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

fn test_driver_n_hides_notices() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_no_notices_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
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
	error_job := spawn cmdexec.run(v_bin, ['-n', '-nocolor', '-check', '-message-limit', '1',
		error_source])

	// Populate the cache, hide notices on repeated builds, then show them
	// again. Suppression must not discard diagnostics from the cache.
	initial := cmdexec.run(v_bin, args)
	failed := error_job.wait()
	assert_driver_n_diagnostics(initial, false)
	for _ in 0 .. 2 {
		mut hidden_args := ['-n']
		hidden_args << args
		assert_driver_n_diagnostics(cmdexec.run(v_bin, hidden_args), true)
	}
	assert_driver_n_diagnostics(cmdexec.run(v_bin, args), false)

	check_job := spawn cmdexec.run(v_bin, ['-n', '-nocolor', '-check', source])

	// Reproduce the reported directory build without treating the dot as
	// an option value, or changing the test process's working directory.
	directory_output := os.join_path(root, 'directory_program')
	directory_job := spawn cmdexec.run_in(v_bin, ['-n', '-nocolor', '-o', directory_output, '.'], source_dir)

	// VFLAGS is merged into the arguments by the `v` launcher (cmd/v `merged_v_args`); the
	// compiler built from vlib/v/v.v reads only its own arguments.
	mut environment := os.environ()
	environment['VFLAGS'] = '-n'
	launcher_job := spawn run_driver_with_environment(@VEXE, args, environment)

	// A second -n after the run target belongs to the program, not V.
	run := cmdexec.run(v_bin, ['-n', '-nocolor', 'run', source, '-n'])
	checked := check_job.wait()
	directory := directory_job.wait()
	launcher := launcher_job.wait()
	assert_driver_n_diagnostics(checked, true)
	assert_driver_n_diagnostics(directory, true)
	assert_driver_n_diagnostics(launcher, true)
	assert_driver_n_diagnostics(run, true)
	assert '-n' in run.output.split_into_lines(), run.output
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('error:'), failed.output
	assert failed.output.contains('missing_value'), failed.output
	assert !failed.output.contains('notice:'), failed.output
	assert !failed.output.contains('unknown option'), failed.output
}

fn test_driver_v1_compatible_profile_options() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_profile_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()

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

	api_binary := os.join_path(root, 'profile_api')
	api_profile := os.join_path(root, 'profile_api.txt')
	missing_profile := os.join_path(root, 'missing', 'profile.txt')
	missing_profile_binary := os.join_path(root, 'missing_profile')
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
	no_main_build := spawn cmdexec.run(v_bin, ['-silent', '-gc', 'none', '-d', 'no_segfault_handler',
		'-d', 'no_main', '-profile', no_main_profile, '-o', no_main_c, no_main_source])
	selective_build := spawn cmdexec.run(v_bin, ['-silent', '-profile-fns', 'main__selected',
		'-profile-no-inline', '-profile', selective_profile, '-o', selective_binary, selective_source])
	api_build := spawn cmdexec.run(v_bin, ['-silent', '-profile', api_profile, '-o', api_binary,
		api_source])
	missing_profile_compile := cmdexec.run(v_bin, ['-silent', '-profile', missing_profile, '-o',
		missing_profile_binary, api_source])
	no_main_compile := no_main_build.wait()
	api_compile := api_build.wait()
	selective_compile := selective_build.wait()

	assert api_compile.exit_code == 0, api_compile.output
	api_run := cmdexec.run(api_binary, [])
	assert api_run.exit_code == 0, api_run.output
	api_output := os.read_file(api_profile)!
	assert v_profile_counter(api_output, 'builtin__builtin_init') == 1, api_output
	assert v_profile_counter(api_output, 'main__main') == 1, api_output
	assert v_profile_counter(api_output, 'main__abc') == 1, api_output
	assert v_profile_counter(api_output, 'v__profile__on') == -1, api_output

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
	stdout_binary := os.join_path(root, 'profile_stdout')
	reset_binary := os.join_path(root, 'profile_reset')
	reset_profile := os.join_path(root, 'profile_reset.txt')
	user_profile_build := spawn cmdexec.run(v_bin, ['-silent', '-profile', user_profile_output_path,
		'-o', user_profile_binary, user_profile_source])
	operator_profile_build := spawn cmdexec.run(v_bin, ['-silent', '-profile-fns',
		'main__Number__plus__operator', '-profile', operator_profile_output_path, '-o',
		operator_profile_binary, operator_profile_source])
	// With no output path, the following source remains the compiler input and
	// the V1 `-prof` alias writes its report to stdout.
	stdout_build := spawn cmdexec.run(v_bin, ['-silent', '-prof', '-o', stdout_binary, api_source])
	reset_compile := cmdexec.run(v_bin, ['-silent', '-d', 'no_profile_startup', '-profile',
		reset_profile, '-o', reset_binary, api_source])
	user_profile_compile := user_profile_build.wait()
	operator_profile_compile := operator_profile_build.wait()
	stdout_compile := stdout_build.wait()

	assert user_profile_compile.exit_code == 0, user_profile_compile.output
	user_profile_run := cmdexec.run(user_profile_binary, [])
	assert user_profile_run.exit_code == 0, user_profile_run.output
	assert user_profile_run.output.trim_space() == '42', user_profile_run.output
	user_profile_output := os.read_file(user_profile_output_path)!
	assert v_profile_counter(user_profile_output, 'profile__answer') == 1, user_profile_output

	assert operator_profile_compile.exit_code == 0, operator_profile_compile.output
	operator_profile_run := cmdexec.run(operator_profile_binary, [])
	assert operator_profile_run.exit_code == 0, operator_profile_run.output
	assert operator_profile_run.output.trim_space() == '43\n42', operator_profile_run.output
	operator_profile_output := os.read_file(operator_profile_output_path)!
	assert v_profile_counter(operator_profile_output, 'main__Number__plus__operator') == 1, operator_profile_output

	assert v_profile_counter(operator_profile_output, 'main__Number__plus') == -1, operator_profile_output

	assert stdout_compile.exit_code == 0, stdout_compile.output
	stdout_run := cmdexec.run(stdout_binary, [])
	assert stdout_run.exit_code == 0, stdout_run.output
	assert v_profile_counter(stdout_run.output, 'main__main') == 1, stdout_run.output
	assert v_profile_counter(stdout_run.output, 'main__abc') == 1, stdout_run.output

	assert reset_compile.exit_code == 0, reset_compile.output
	reset_run := cmdexec.run(reset_binary, [])
	assert reset_run.exit_code == 0, reset_run.output
	reset_output := os.read_file(reset_profile)!
	assert v_profile_counter(reset_output, 'builtin__builtin_init') == -1, reset_output
	assert v_profile_counter(reset_output, 'main__main') == 1, reset_output
	assert v_profile_counter(reset_output, 'main__abc') == 1, reset_output

	assert no_main_compile.exit_code == 0, no_main_compile.output
	no_main_c_source := os.read_file(no_main_c)!
	no_main_init_body :=
		no_main_c_source.all_after('static void _vno_main_init_caller(void) {').all_before('\n}')
	assert no_main_init_body.contains('atexit(vprint_profile_stats);'), no_main_init_body
	no_main_host_source := os.join_path(root, 'profile_no_main_host.c')
	no_main_host := os.join_path(root, 'profile_no_main_host')
	mut no_main_host_compile := os.Result{}
	$if !windows {
		os.write_file(no_main_host_source, 'extern int profiled_answer(void);
int main(void) {
	return profiled_answer() == 42 ? 0 : 1;
}
')!
	}
	shared_c := os.join_path(root, 'profile_shared.c')
	shared_profile := os.join_path(root, 'profile_shared.txt')
	synthetic_main_c := os.join_path(root, 'profile_synthetic_main.c')
	reset_c := os.join_path(root, 'profile_reset.c')
	reset_c_build := spawn cmdexec.run(v_bin, ['-silent', '-d', 'no_profile_startup', '-profile',
		reset_profile, '-o', reset_c, api_source])
	shared_build := spawn cmdexec.run(v_bin, ['-silent', '-shared', '-profile', shared_profile,
		'-o', shared_c, no_main_source])
	synthetic_main_build := spawn cmdexec.run(v_bin, ['-silent', '-profile', no_main_profile, '-o',
		synthetic_main_c, no_main_source])
	$if !windows {
		cc := os.getenv_opt('CC') or { 'cc' }
		no_main_host_compile = cmdexec.run(cc, ['-std=gnu11', '-w', no_main_c, no_main_host_source,
			'-lpthread', '-lm', '-o', no_main_host])
	}
	synthetic_main_compile := synthetic_main_build.wait()
	shared_compile := shared_build.wait()
	reset_c_compile := reset_c_build.wait()
	assert reset_c_compile.exit_code == 0, reset_c_compile.output
	reset_c_source := os.read_file(reset_c)!
	reset_body := reset_c_source.all_after('void vreset_profile_stats(void) {').all_before('\n}')
	assert reset_body.contains('_only_current = 0.0;'), reset_body

	$if !windows {
		assert no_main_host_compile.exit_code == 0, no_main_host_compile.output
		no_main_host_run := cmdexec.run(no_main_host, [])
		assert no_main_host_run.exit_code == 0, no_main_host_run.output
		no_main_output := os.read_file(no_main_profile)!
		assert v_profile_counter(no_main_output, 'main__profiled_answer') == 1, no_main_output
	}
	assert shared_compile.exit_code == 0, shared_compile.output
	shared_c_source := os.read_file(shared_c)!
	shared_init_body :=
		shared_c_source.all_after('static void _vno_main_init_caller(void) {').all_before('\n}')
	assert shared_init_body.contains('atexit(vprint_profile_stats);'), shared_init_body

	assert synthetic_main_compile.exit_code == 0, synthetic_main_compile.output
	synthetic_main_c_source := os.read_file(synthetic_main_c)!
	assert synthetic_main_c_source.count('atexit(vprint_profile_stats);') == 1, synthetic_main_c_source

	assert selective_compile.exit_code == 0, selective_compile.output
	selective_run := cmdexec.run(selective_binary, [])
	assert selective_run.exit_code == 0, selective_run.output
	selective_output := os.read_file(selective_profile)!
	assert v_profile_counter(selective_output, 'main__main') == -1, selective_output
	assert v_profile_counter(selective_output, 'main__ignored') == -1, selective_output
	assert v_profile_counter(selective_output, 'main__selected') == 1, selective_output
	assert v_profile_counter(selective_output, 'main__leaf') == 2, selective_output
	assert v_profile_counter(selective_output, 'main__inline_fn') == -1, selective_output
	assert v_profile_counter(selective_output, 'builtin__println') == 3, selective_output
}

fn test_driver_only_monomorphizes_when_generics_are_used() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_generics_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	hello_source := os.join_path(root, 'hello.v')
	os.write_file(hello_source, "fn main() { println('ok') }\n") or { panic(err) }
	hello_output := os.join_path(root, 'hello.c')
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
	hello_build := spawn cmdexec.run(v_bin, ['-nocache', '-v', '-o', hello_output, hello_source])
	generic_build := spawn cmdexec.run(v_bin, ['-nocache', '-v', '-o', generic_output, generic_source])
	channel_compile := cmdexec.run(v_bin, ['-nocache', '-o', channel_output, channel_source])
	hello_compile := hello_build.wait()
	generic_compile := generic_build.wait()
	assert hello_compile.exit_code == 0, hello_compile.output
	assert hello_compile.output.contains('finalize'), hello_compile.output
	assert !hello_compile.output.contains('monomorphize'), hello_compile.output
	hello_c := os.read_file(hello_output)!
	assert !hello_c.contains('struct stdatomic__AtomicVal')
	assert !hello_c.contains('struct sync__ThreadLocalStorage')
	assert !hello_c.contains('struct sync__Channel {')
	assert !hello_c.contains('v_chan_str')
	assert !hello_c.contains('ChanState__autostr')

	assert generic_compile.exit_code == 0, generic_compile.output
	assert generic_compile.output.contains('monomorphize'), generic_compile.output

	assert channel_compile.exit_code == 0, channel_compile.output
	channel_run := cmdexec.run(channel_output, [])
	assert channel_run.exit_code == 0, channel_run.output
	assert channel_run.output == '71\n'
}

struct DriverGcCase {
	name     string
	flags    []string
	expected []string
}

fn test_v_garbage_collector_modes() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_gc_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'gc_mode.v')
	os.write_file(source, 'fn main() {
	mut values := []string{}
	values << "runtime"
	println(values[0])
	$if gcboehm ? { println("v_gc_marker_gcboehm_28636") }
	$if gcboehm_full ? { println("v_gc_marker_gcboehm_full_28636") }
	$if gcboehm_incr ? { println("v_gc_marker_gcboehm_incr_28636") }
	$if gcboehm_opt ? { println("v_gc_marker_gcboehm_opt_28636") }
	$if gcboehm_leak ? { println("v_gc_marker_gcboehm_leak_28636") }
	$if vgc ? { println("v_gc_marker_vgc_28636") }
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
	mut builds := []DriverGcCase{}
	for mode, expected in cases {
		flags := if mode == 'default' { []string{} } else { ['-gc', mode] }
		builds << DriverGcCase{mode, flags, expected}
	}

	// C source for another target omits Boehm by default. An explicit mode
	// requests the collector provided by the target toolchain.
	host := pref.host_target()
	cross_os := if host.os == 'linux' { 'macos' } else { 'linux' }
	// macOS can bundle the collector for Linux amd64 even in default mode.
	cross_flags := ['-os', cross_os, '-arch', 'arm64']
	builds << DriverGcCase{'cross_default', cross_flags, []string{}}
	builds << DriverGcCase{'cross_boehm', [...cross_flags, '-gc', 'boehm'], cases['boehm']}
	// vgc needs no library or header of the target's toolchain: it stays in.
	for i, vgc_os in [cross_os, if host.os == 'windows' { 'linux' } else { 'windows' }] {
		builds << DriverGcCase{'cross_vgc_${vgc_os}_${i}', ['-os', vgc_os, '-gc', 'vgc'], ['vgc']}
	}

	results := parallel.amap(builds, fn [v_bin, root, source] (build DriverGcCase) os.Result {
		output := os.join_path(root, 'gc_${build.name}.c')
		return cmdexec.run(v_bin, ['-silent', ...build.flags, '-o', output, source])
	}, workers: 4)
	for i, build in builds {
		result := results[i]
		assert result.exit_code == 0, '${build.name}: ${result.output}'
		generated := os.read_file(os.join_path(root, 'gc_${build.name}.c'))!
		if build.name == 'default' {
			assert generated.contains('GC_set_pages_executable(0);')
			assert generated.contains('void _vinit() {\n\tgc_runtime_init();')
		}
		if build.name.starts_with('cross_vgc_') {
			assert generated.contains('vgc_platform.h')
		}
		for marker in markers {
			selected := marker in build.expected
			assert generated.contains('v_gc_marker_${marker}_28636') == selected, '${build.name}: marker ${marker}, expected ${selected}'
		}
	}
}

fn test_standard_v_excludes_ownership_checker() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_no_ownership_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn main() {
	println('no ownership')
}
")!
	output := os.join_path(root, 'no_ownership')
	c_stat_source := os.join_path(root, 'c_stat.v')
	os.write_file(c_stat_source, 'fn main() {\n\t_ := C.stat{}\n}\n')!
	c_stat_output := os.join_path(root, 'c_stat')
	c_stat_build := spawn cmdexec.run(v_bin, ['-o', c_stat_output, c_stat_source])
	compile := cmdexec.run(v_bin, ['-o', output, source])
	c_stat_compile := c_stat_build.wait()
	assert compile.exit_code == 0, compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'no ownership\n'
	assert c_stat_compile.exit_code == 0, c_stat_compile.output
	assert_driver_cli_failure(v_bin, ['-ownership', source], 'ownership support is not compiled into this v3 executable')
	assert_driver_cli_failure(v_bin, ['-d', 'ownership', source], 'ownership support is not compiled into this v3 executable')
	assert_driver_cli_failure(v_bin, ['-downership', source], 'ownership support is not compiled into this v3 executable')
	unrelated_v_source := os.join_path(root, 'v.v')
	os.write_file(unrelated_v_source, 'fn main() {}\n')!
	assert_driver_cli_failure(v_bin, ['-d', 'ownership', '-o', os.join_path(root, 'unrelated_v3'),
		unrelated_v_source], 'ownership support is not compiled into this v3 executable')
}

fn test_explicit_arm64_import_unskips_ssa_dependencies() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_arm64_import_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main

import v.gen.arm64

fn main() {}
	')!
	output := os.join_path(root, 'arm64_import')
	compile := cmdexec.run(v_bin, ['-nocache', '-no-memory-limit', '-o', output, source])
	assert compile.exit_code == 0, compile.output
}

fn test_driver_cflags_include_dir_is_visible_to_c_compiler() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_cflags_include_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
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
	compile := run_driver_with_environment(v_bin, ['-nocache', '-keepc', '-cflags',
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

fn test_driver_finalizes_binaries_from_suffixing_c_compilers_on_windows() {
	$if !windows {
		return
	}
	c_compiler := windows_suffixing_c_compiler()
	if c_compiler == '' {
		eprintln('skipping ${@FN}: neither gcc nor clang is on PATH')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_driver_out_suffix_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(41 + 1)\n}\n') or { panic(err) }
	// The driver compiles to an extension-less `out` inside its build directory;
	// gcc and clang write `out.exe` instead, which used to make the final move
	// fail with "failed to finalize ...: Source path doesn't exist" (#28625).
	output := os.join_path(root, 'suffixed_program.exe')
	compile := cmdexec.run(v_bin, ['-nocache', '-cc', c_compiler, '-o', output, source])
	assert compile.exit_code == 0, compile.output
	assert os.exists(output), compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42'
}

fn test_driver_ldflags_are_appended_to_the_link_command() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_ldflags_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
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
	missing_output := os.join_path(root, 'ldflags_missing_library')
	missing_build := spawn cmdexec.run(v_bin, ['-silent', '-nocache', '-ldflags',
		'-lv_missing_link_library', '-o', missing_output, source])
	build := spawn run_driver_with_environment(v_bin, ['-silent', '-showcc', '-nocache', '-ldflags',
		'-L "${library_dir}"', '-o', output, source], environment)

	// A cached `run` (no `-o`) links through its own path on macOS, so the flags
	// have to reach that link command and its executable cache key as well.
	warm_run := cmdexec.run(v_bin, ['-silent', 'run', source])
	cached_missing := cmdexec.run(v_bin, ['-silent', '-ldflags', '-lv_missing_link_library', 'run',
		source])
	missing := missing_build.wait()
	compile := build.wait()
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
	assert missing.exit_code != 0, missing.output
	assert !os.exists(missing_output)

	assert warm_run.exit_code == 0, warm_run.output
	assert warm_run.output.trim_space() == '73'
	assert cached_missing.exit_code != 0, cached_missing.output

	assert_driver_cli_failure(v_bin, ['-ldflags'], 'option `-ldflags` requires a value')
}

fn test_driver_persistent_macos_output_survives_cache_removal() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_driver_persistent_output_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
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
	compile := run_driver_with_environment(v_bin, ['-silent', '-no-parallel', '-no-memory-limit',
		source], environment)
	assert compile.exit_code == 0, compile.output
	assert os.is_file(output)
	os.rmdir_all(cache_dir) or { panic(err) }
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'persistent-output-ok\n', run.output
}

fn test_driver_macos_wrapv_and_cg_link_flags() {
	$if !macos {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_driver_macos_c_flags_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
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
	tcc_output := os.join_path(root, 'signed_overflow_tcc')
	// The debug link checks do not need the overflow fixture's -O2 directive.
	debug_source := os.join_path(root, 'debug_link.v')
	os.write_file(debug_source, 'fn main() {}\n')!
	cg_output := os.join_path(root, 'signed_overflow_cg')
	g_output := os.join_path(root, 'signed_overflow_g')
	c99_c_source := os.join_path(root, 'compat_c99.c')
	os.write_file(c99_c_source, '#if !defined(__STDC_VERSION__) || __STDC_VERSION__ != 199901L
#error expected strict C99
#endif

int v_compat_c99_probe(void) {
	return 99;
}
')!
	c99_source := os.join_path(root, 'compat_c99.v')
	os.write_file(c99_source, "#flag @DIR/compat_c99.c

fn C.v_compat_c99_probe() int

fn main() {
	\$if c99 ? {
		println('defined')
	} \$else {
		println(C.v_compat_c99_probe())
	}
}
")!
	c99_output := os.join_path(root, 'compat_c99')
	// Keep the prebuilt object separate from the C99 source build.
	native_object := os.join_path(root, 'prebuilt.o')
	native_object_compile := cmdexec.run('cc', ['-std=c99', '-c', c99_c_source, '-o', native_object])
	assert native_object_compile.exit_code == 0, native_object_compile.output
	object_source := os.join_path(root, 'compat_object.v')
	os.write_file(object_source, '#flag @DIR/prebuilt.o

fn C.v_compat_c99_probe() int

fn main() {
	println(C.v_compat_c99_probe())
}
')!
	object_output := os.join_path(root, 'compat_object')
	c99_build := spawn cmdexec.run(v_bin, ['-nocache', '-no-memory-limit', '-prod', '-showcc',
		'-macos-v3-compat-c99', '-o', c99_output, c99_source])
	prod_build := spawn cmdexec.run(v_bin, ['-nocache', '-no-memory-limit', '-prod', '-showcc',
		'-o', output, source])
	cg_build := spawn cmdexec.run(v_bin, ['-nocache', '-no-memory-limit', '-prod', '-no-prod-options',
		'-showcc', '-cg', '-o', cg_output, debug_source])
	object_build := spawn cmdexec.run(v_bin, ['-nocache', '-no-memory-limit', '-showcc', '-o',
		object_output, object_source])
	g_compile := cmdexec.run(v_bin, ['-nocache', '-no-memory-limit', '-prod', '-no-prod-options',
		'-showcc', '-g', '-o', g_output, debug_source])
	tcc_compile := cmdexec.run(v_bin, ['-nocache', '-no-memory-limit', '-showcc', '-o', tcc_output,
		source])
	object_compile := object_build.wait()
	prod_compile := prod_build.wait()
	cg_compile := cg_build.wait()
	c99_compile := c99_build.wait()

	assert prod_compile.exit_code == 0, prod_compile.output
	assert prod_compile.output.contains('-fwrapv'), prod_compile.output
	run := cmdexec.run(output, [])
	assert run.exit_code == 0, run.output
	assert run.output == 'false\nfalse\n', run.output

	assert tcc_compile.exit_code == 0, tcc_compile.output
	assert tcc_compile.output.contains('tcc.exe'), tcc_compile.output
	assert tcc_compile.output.contains('-fwrapv'), tcc_compile.output

	assert cg_compile.exit_code == 0, cg_compile.output
	assert cg_compile.output.contains('-Wl,-export_dynamic'), cg_compile.output

	assert g_compile.exit_code == 0, g_compile.output
	assert !g_compile.output.contains('-Wl,-export_dynamic'), g_compile.output

	assert c99_compile.exit_code == 0, c99_compile.output
	assert c99_compile.output.contains('-std=c99'), c99_compile.output
	assert !c99_compile.output.contains('-std=gnu11'), c99_compile.output
	c99_run := cmdexec.run(c99_output, [])
	assert c99_run.exit_code == 0, c99_run.output
	assert c99_run.output == '99\n', c99_run.output

	assert object_compile.exit_code == 0, object_compile.output
	assert !object_compile.output.contains('tcc.exe'), object_compile.output
	object_run := cmdexec.run(object_output, [])
	assert object_run.exit_code == 0, object_run.output
	assert object_run.output == '99\n', object_run.output
}

fn test_driver_c_project_and_dump_include_effective_dependency_flags() {
	root := os.join_path(os.vtmp_dir(), 'v_driver_effective_c_flags_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	v_bin := build_driver_cli_v3()
	cc := $if windows { 'gcc' } $else { 'cc' }
	native_source := os.join_path(root, 'native_dependency.c')
	os.write_file(native_source, '#ifndef V3_REVIEW_DEPENDENCY_FLAG
#error missing generated dependency flag
#endif

int v_review_dependency_value(void) {
	return 42;
}
')!
	resolved_native_source := os.real_path(native_source)
	source := os.join_path(root, 'effective_flags.v')
	os.write_file(source, '#flag -DV3_REVIEW_DEPENDENCY_FLAG=1
#flag @DIR/native_dependency.o

fn C.v_review_dependency_value() int

fn main() {
	println(C.v_review_dependency_value())
}
')!
	project_dir := os.join_path(root, r'project $with spaces')
	project_dump := os.join_path(root, 'project_flags.txt')
	generate_job := spawn cmdexec.run(v_bin, ['-silent', '-gc', 'none', '-cc', cc, '-prod',
		'-dump-c-flags', project_dump, '-generate-c-project', project_dir, source])
	backslash_project_dir := os.join_path(root, r'project\backslash')
	mut backslash_generate := os.Result{}
	$if !windows {
		backslash_generate = cmdexec.run(v_bin, ['-silent', '-gc', 'none', '-generate-c-project',
			backslash_project_dir, source])
	}
	generate := generate_job.wait()
	$if !windows {
		assert backslash_generate.exit_code == 0, backslash_generate.output
	}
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
	// Each project has its own output. Keep make and the script sequential within each one.
	bin_output := os.join_path(root, 'effective_flags')
	bin_dump := os.join_path(root, 'binary_flags.txt')
	binary_build := spawn cmdexec.run(v_bin, ['-silent', '-gc', 'none', '-cc', cc, '-prod', '-showcc',
		'-dump-c-flags', bin_dump, '-o', bin_output, source])
	mut compile := os.Result{}
	$if windows {
		batch_build := cmdexec.run(os.join_path(project_dir, 'build.bat'), [])
		compile = binary_build.wait()
		assert batch_build.exit_code == 0, batch_build.output
	} $else {
		make_job := spawn cmdexec.run('make', ['-C', project_dir])
		backslash_build := cmdexec.run('sh', [os.join_path(backslash_project_dir, 'build.sh')])
		make_build := make_job.wait()
		backslash_job := spawn cmdexec.run('make', ['-C', backslash_project_dir])
		project_build := cmdexec.run('sh', [os.join_path(project_dir, 'build.sh')])
		backslash_make := backslash_job.wait()
		compile = binary_build.wait()
		assert make_build.exit_code == 0, make_build.output
		assert backslash_build.exit_code == 0, backslash_build.output
		assert project_build.exit_code == 0, project_build.output
		assert backslash_make.exit_code == 0, backslash_make.output
	}
	project_run := cmdexec.run(os.join_path(project_dir, 'effective_flags'), [])
	assert project_run.exit_code == 0, project_run.output
	assert project_run.output == '42\n', project_run.output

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
