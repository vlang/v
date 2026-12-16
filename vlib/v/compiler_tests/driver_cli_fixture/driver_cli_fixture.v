module driver_cli_fixture

import os
import v.cmdexec

// Helpers of the driver_cli*_test.v files. Each of those is a test program of its own, so
// that the test runner can run them at the same time.

const driver_cli_vlib_dir = os.dir(os.dir(os.dir(os.dir(@FILE))))
const driver_cli_v3_src = os.join_path(os.dir(os.dir(os.dir(@FILE))), 'v.v')

// driver_cli_compilers_dir returns the folder of the compilers that this test program builds.
pub fn driver_cli_compilers_dir() string {
	return os.join_path(os.vtmp_dir(), 'v3_driver_cli_compilers_${os.getpid()}')
}

// build_driver_cli_v3 returns a compiler built from the V3 sources of this checkout,
// or the shared one of a V3 unit test run.
pub fn build_driver_cli_v3() string {
	// Preserve compiler build options inherited by standalone test invocations.
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('VFLAGS') == '' && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(driver_cli_v3_src) {
		return os.real_path(shared)
	}
	// Compiler self-builds already enable preallocation.
	return build_driver_cli_v3_with_flags(os.join_path(driver_cli_compilers_dir(), 'plain'), [])
}

// build_driver_cli_v3_with_flags builds the V3 compiler with `flags` into `root`, once.
pub fn build_driver_cli_v3_with_flags(root string, flags []string) string {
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
pub fn driver_cli_executable(path string) string {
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
pub fn driver_cli_module_cache_args(args []string) []string {
	mut result := []string{cap: args.len + 2}
	$if windows {
		result << ['-cc', 'gcc']
	} $else {
		result << ['-cc', 'cc']
	}
	result << args
	return result
}

// assert_driver_cli_failure checks that `args` fail with an output that contains `message`.
pub fn assert_driver_cli_failure(v3_bin string, args []string, message string) {
	result := cmdexec.run(v3_bin, args)
	assert result.exit_code != 0, 'expected failure for ${args}: ${result.output}'
	assert result.output.contains(message), result.output
}

// run_driver_with_stdin_file runs `v3_bin` with its standard input read from `stdin_path`.
pub fn run_driver_with_stdin_file(v3_bin string, args []string, stdin_path string) os.Result {
	mut process := os.new_process(v3_bin)
	process.set_args(args)
	process.set_stdin_path(stdin_path)
	return collect_driver_process_result(mut process)
}

// collect_driver_process_result runs `process` and returns its exit code and merged output.
pub fn collect_driver_process_result(mut process os.Process) os.Result {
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

// run_driver_with_environment runs `v3_bin` with exactly the variables of `environment`.
pub fn run_driver_with_environment(v3_bin string, args []string, environment map[string]string) os.Result {
	mut process := os.new_process(v3_bin)
	process.set_args(args)
	process.set_environment(environment)
	return collect_driver_process_result(mut process)
}

// run_driver_in_work_folder runs `v3_bin` in the folder `work_folder`.
pub fn run_driver_in_work_folder(v3_bin string, args []string, work_folder string) os.Result {
	mut process := os.new_process(v3_bin)
	process.set_args(args)
	process.set_work_folder(work_folder)
	return collect_driver_process_result(mut process)
}

// kept_c_files returns the `.tmp.c` files in `dir`, sorted.
pub fn kept_c_files(dir string) []string {
	mut files := (os.ls(dir) or { return []string{} }).filter(it.ends_with('.tmp.c'))
	files.sort()
	return files.map(os.join_path_single(dir, it))
}
