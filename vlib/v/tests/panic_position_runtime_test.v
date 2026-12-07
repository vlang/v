import os
import v.cmdexec

const vexe = @VEXE
const vtmp_folder = os.join_path(os.vtmp_dir(), 'panic_position_runtime_tests_${os.getpid()}')

const panic_probe_env = {
	'VCOLORS': 'never'
}

const panic_program = "fn inner(x int) int {
	if x > 2 {
		panic('boom \${x}')
	}
	return x
}

fn middle(x int) int {
	return inner(x + 1)
}

fn main() {
	println(middle(2))
}
"

fn testsuite_begin() {
	os.mkdir_all(vtmp_folder) or {}
}

fn testsuite_end() {
	os.rmdir_all(vtmp_folder) or {}
}

// test_debug_panic_shows_the_v_line_of_every_frame checks the Go-like stack trace of a
// `-g` build: every V frame is followed by its .v file:line.
fn test_debug_panic_shows_the_v_line_of_every_frame() {
	$if !macos {
		// Other systems resolve frames with tools that are not always installed.
		return
	}
	if os.exec(['clang', '--version']).exit_code != 0 {
		return
	}
	source_path, output := compile_and_run_panic_program('debug', ['-cc', 'clang', '-g'])
	assert output.contains('     file: ${source_path}:3'), output
	real_source := os.real_path(source_path)
	assert output.contains('inner()\n\t${real_source}:3\nmiddle()\n\t${real_source}:9\nmain()\n\t${real_source}:13'), output
}

// The panics are on lines 11, 19 and 27.
const generic_module_source = "module probe

pub fn ok() int {
	return 1
}

// fail panics for every value.
pub fn fail[T](x T) T {
	y := x
	if true {
		panic('probe fail')
	}
	return y
}

pub fn fail_spaced[T](x T) T {
	y := x
	if true {
		panic ('spaced')
	}
	return y
}

pub fn fail_commented[T](x T) T {
	y := x
	if true {
		panic/* why */('commented')
	}
	return y
}
"

const generic_module_second_source = 'module probe

pub fn length_of[T](value T) int {
	return value.len
}
'

// test_cached_generic_panic_keeps_its_source_position checks that a generic body,
// which a warm build reparses from the module cache header, still reports the line
// of its original source file.
fn test_cached_generic_panic_keeps_its_source_position() {
	$if windows {
		// The module cache needs a C compiler other than the bundled TinyCC.
		return
	}
	os.find_abs_path_of_executable('cc') or { return }
	mut compiler_flags := ['-cc', 'cc']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan_glibc := $if glibc ? { job == 'sanitize-address-clang-without-gc' } $else { false }
		if job in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// Keep the same GC mode for the cached probes and the diagnostic build.
			compiler_flags << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Use the shard's libc choice throughout the fixture.
			compiler_flags << '-glibc'
		}
		if job == 'sanitize-memory-clang' {
			compiler_flags << ['-d', 'no_segfault_handler']
		}
	}
	root := os.join_path(vtmp_folder, 'generic_module')
	module_dir := os.join_path(root, 'modules', 'probe')
	os.mkdir_all(module_dir) or { panic(err) }
	module_path := os.join_path(module_dir, 'a.v')
	os.write_file(module_path, generic_module_source) or { panic(err) }
	os.write_file(os.join_path(module_dir, 'b.v'), generic_module_second_source) or {
		panic(err)
	}
	environment := {
		'VCOLORS':  'never'
		'VMODULES': os.join_path(root, 'modules')
		'VTMP':     os.join_path(root, 'vtmp')
	}
	// The cold build caches `probe`. The warm build specializes its functions
	// from the cached header.
	cases := {
		'probe.fail[int](3)':                      11
		"probe.fail[string]('s')":                 11
		"probe.fail_spaced[string]('s')":          19
		'probe.fail_commented[f64](1.5)':          27
		"println(probe.length_of[string]('abc'))": 0
	}
	calls := cases.keys()
	cold := compile_generic_panic_fixture(root, environment, compiler_flags, 'cold', 'import probe

fn main() {
	println(probe.ok())
	${calls[0]}
}
')
	// The warm cases share one binary. Run it separately for each panic.
	mut branches := []string{cap: calls.len - 1}
	for i in 1 .. calls.len {
		branches << "\t\t'${i}' { ${calls[i]} }"
	}
	warm := compile_generic_panic_fixture(root, environment, compiler_flags, 'warm', "import probe

fn main() {
	println(probe.ok())
	match arguments()[1] {
${branches.join('\n')}
		else { panic('unknown test case') }
	}
}
")
	for i, call in calls {
		args := if i == 0 { [cold] } else { [warm, i.str()] }
		result := cmdexec.run_in_merged_with_env(args[0], args[1..], '', environment)
		line := cases[call]
		if line == 0 {
			assert result.exit_code == 0, result.output
			continue
		}
		assert result.exit_code == 1, result.output
		assert result.output.contains('     at: ${module_path}:${line} in probe.fail'), result.output
	}
	// A declaration after a mapped one must not report the mapped one's file.
	source_path := os.join_path(root, 'main_error.v')
	os.write_file(source_path, 'import probe\n\nfn main() {\n\tprintln(probe.length_of[int](3))\n}\n') or {
		panic(err)
	}
	compilation := cmdexec.run_in_merged_with_env(vexe, [...compiler_flags, '-o',
		os.join_path(root, 'main_error'), source_path], '', environment)
	assert compilation.exit_code != 0, compilation.output
	assert compilation.output.contains('has no property `len`'), compilation.output
	assert !compilation.output.contains('a.v:'), compilation.output
}

fn compile_generic_panic_fixture(root string, environment map[string]string, compiler_flags []string, name string, source string) string {
	source_path := os.join_path(root, '${name}.v')
	exe_path := os.join_path(root, '${name}${exe_suffix()}')
	os.write_file(source_path, source) or { panic(err) }
	mut args := compiler_flags.clone()
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-memory-clang', 'sanitize-address-clang-without-gc'] {
			// These fixtures check the panic site reported before the backtrace.
			args << ['-d', 'no_backtrace']
		}
	}
	args << ['-o', exe_path, source_path]
	compilation := cmdexec.run_in_merged_with_env(vexe, args, '', environment)
	assert compilation.exit_code == 0, 'compilation failed: ${compilation.output}'
	return exe_path
}

fn compile_and_run_panic_program(name string, flags []string) (string, string) {
	source_path := os.join_path(vtmp_folder, '${name}.v')
	exe_path := os.join_path(vtmp_folder, '${name}${exe_suffix()}')
	os.write_file(source_path, panic_program) or { panic(err) }
	compilation := cmdexec.run_in_merged_with_env(vexe, [...flags, '-o', exe_path, source_path], '', panic_probe_env)
	assert compilation.exit_code == 0, 'compilation failed: ${compilation.output}'
	result := cmdexec.run_in_merged_with_env(exe_path, [], '', panic_probe_env)
	assert result.exit_code == 1, result.output
	return source_path, result.output
}

fn exe_suffix() string {
	return if os.user_os() == 'windows' { '.exe' } else { '' }
}
