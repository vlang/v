module driver

import os
import v.cmdexec

// These tests drive `-b ext:<command>` end to end: the compiler generates C,
// then the external command owns the compile and link. They use the local
// compiler (@VEXE) and the reference backend in examples/backend.

fn ext_test_cc() string {
	return $if windows { 'gcc' } $else { 'cc' }
}

// ext_test_clean_environment keeps an inherited VFLAGS/VOSARGS from changing
// the child compilations these tests assert on, as the other driver tests do.
struct ExtTestEnvironment {
mut:
	old_values map[string]string
	was_set    map[string]bool
}

fn ext_test_clean_environment() ExtTestEnvironment {
	mut snapshot := ExtTestEnvironment{
		old_values: map[string]string{}
		was_set:    map[string]bool{}
	}
	for name in ['VFLAGS', 'VOSARGS'] {
		snapshot.was_set[name] = name in os.environ()
		snapshot.old_values[name] = os.getenv(name)
		os.unsetenv(name)
	}
	return snapshot
}

fn (snapshot &ExtTestEnvironment) restore() {
	for name in ['VFLAGS', 'VOSARGS'] {
		if snapshot.was_set[name] {
			os.setenv(name, snapshot.old_values[name], true)
		} else {
			os.unsetenv(name)
		}
	}
}

fn ext_test_exe(path string) string {
	return path + $if windows { '.exe' } $else { '' }
}

fn ext_test_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'v_ext_backend_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

// ext_test_c_compiler_links skips the test cleanly when the host has no C
// compiler that can link, instead of failing for an environment reason.
fn ext_test_c_compiler_links(root string) bool {
	source := os.join_path(root, 'probe.c')
	output := ext_test_exe(os.join_path(root, 'probe'))
	os.write_file(source, 'int main(void) { return 0; }\n') or { return false }
	result := cmdexec.run(ext_test_cc(), [source, '-o', output])
	return result.exit_code == 0
}

fn ext_test_build_backend(root string, name string, source_file string) !string {
	exe := ext_test_exe(os.join_path(root, name))
	result := cmdexec.run_with_timeout(@VEXE, ['-cc', ext_test_cc(), '-o', exe, source_file],
		120_000)
	if result.exit_code != 0 {
		return error(result.output)
	}
	return exe
}

fn ext_test_hello() string {
	return os.join_path(@VEXEROOT, 'examples', 'hello_world.v')
}

fn test_external_c_backend_builds_and_runs_hello_world() {
	environment := ext_test_clean_environment()
	defer {
		environment.restore()
	}
	root := ext_test_root('hello')!
	defer {
		os.rmdir_all(root) or {}
	}
	if !ext_test_c_compiler_links(root) {
		eprintln('> skipping: C compiler `${ext_test_cc()}` cannot link on this host')
		return
	}
	backend := ext_test_build_backend(root, 'ext_c_backend',
		os.join_path(@VEXEROOT, 'examples', 'backend', 'ext_c_backend.v')) or { panic(err) }
	output := ext_test_exe(os.join_path(root, 'hello'))
	verbose := cmdexec.run_with_timeout(@VEXE, ['-cc', ext_test_cc(), '-v', '-b', 'ext:${backend}',
		'-o', output, ext_test_hello()], 120_000)
	assert verbose.exit_code == 0, verbose.output
	// -v prints the exact command handed to the backend.
	assert verbose.output.contains('--c '), verbose.output
	assert verbose.output.contains('--cc ${ext_test_cc()}'), verbose.output
	assert verbose.output.contains('--emit exe'), verbose.output
	assert verbose.output.contains('--out '), verbose.output
	run := cmdexec.run_with_timeout(output, [], 10_000)
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'Hello, World!', run.output
}

fn test_external_backend_failure_is_a_compilation_error() {
	environment := ext_test_clean_environment()
	defer {
		environment.restore()
	}
	root := ext_test_root('failure')!
	defer {
		os.rmdir_all(root) or {}
	}
	if !ext_test_c_compiler_links(root) {
		eprintln('> skipping: C compiler `${ext_test_cc()}` cannot link on this host')
		return
	}
	source := os.join_path(root, 'failing_backend.v')
	os.write_file(source, "fn main() {\n\teprintln('the backend refuses this build')\n\texit(1)\n}\n")!
	backend := ext_test_build_backend(root, 'failing_backend', source) or { panic(err) }
	output := ext_test_exe(os.join_path(root, 'hello'))
	result := cmdexec.run_with_timeout(@VEXE, ['-cc', ext_test_cc(), '-b', 'ext:${backend}', '-o',
		output, ext_test_hello()], 120_000)
	assert result.exit_code != 0, result.output
	assert result.output.contains('external backend'), result.output
	assert result.output.contains(backend), result.output
	assert result.output.contains('the backend refuses this build'), result.output
	assert !os.exists(output), result.output
}

fn test_external_backend_without_artifact_is_refused() {
	environment := ext_test_clean_environment()
	defer {
		environment.restore()
	}
	root := ext_test_root('no_artifact')!
	defer {
		os.rmdir_all(root) or {}
	}
	if !ext_test_c_compiler_links(root) {
		eprintln('> skipping: C compiler `${ext_test_cc()}` cannot link on this host')
		return
	}
	source := os.join_path(root, 'empty_backend.v')
	os.write_file(source, 'fn main() {}\n')!
	backend := ext_test_build_backend(root, 'empty_backend', source) or { panic(err) }
	output := ext_test_exe(os.join_path(root, 'hello'))
	result := cmdexec.run_with_timeout(@VEXE, ['-cc', ext_test_cc(), '-b', 'ext:${backend}', '-o',
		output, ext_test_hello()], 120_000)
	assert result.exit_code != 0, result.output
	assert result.output.contains('external backend'), result.output
	assert result.output.contains('did not write a non-empty artifact'), result.output
	assert !os.exists(output), result.output
}

fn test_external_backend_rejects_shared_output() {
	environment := ext_test_clean_environment()
	defer {
		environment.restore()
	}
	for args in [['-shared', '-b', 'ext:missing'], ['-b', 'ext:missing', '-shared']] {
		res := cmdexec.run(@VEXE, [...args, ext_test_hello()])
		assert res.exit_code != 0, res.output
		assert res.output.contains('external backends do not support shared libraries'), res.output
	}
}

fn test_external_backend_rejects_inprocess_backend_source() {
	environment := ext_test_clean_environment()
	defer {
		environment.restore()
	}
	for args in [['-backend-source', 'missing', '-b', 'ext:missing'],
		['-b=ext:missing', '-backend-source=missing']] {
		res := cmdexec.run(@VEXE, [...args, ext_test_hello()])
		assert res.exit_code != 0, res.output
		assert res.output.contains('external backends cannot be combined with `-backend-source`'), res.output
	}
}
