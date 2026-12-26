import os
import v.tempname

// The ownership checker is only compiled into the `-d ownership` compiler, and a test that
// imports `v.types` under `-d ownership` would have the compiler sources checked as well.
// Observe the checker's decisions in the code that `-autofree` generates instead.
const autofree_temporary_struct_copy_source = 'module main

struct Name {
	s string
}

struct Insert {
	name Name
}

fn (insert Insert) run() int {
	return insert.name.s.len
}

fn make() Name {
	return Name{ s: "x" }
}

fn create(with_data bool) int {
	name := make()
	mut total := name.s.len
	if with_data {
		total += Insert{ name: name }.run()
	}
	return total
}

fn main() {
	_ = create(false)
}
'

fn test_autofree_temporary_struct_copy_keeps_source_in_return_drop_snapshot() {
	root := os.join_path(os.vtmp_dir(), 'autofree_temporary_struct_copy_${tempname.unique_token()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_temporary_struct_copy_source)!
	for mode in [[]string{}, ['-no-parallel']] {
		result := os.exec([@VEXE, '-nocache', '-autofree', '-gc', 'none', '-no-retry-compilation',
			...mode, '-printfn', 'main__create', '-o', os.join_path(root, 'main.c'), source])
		assert result.exit_code == 0, '${mode}: ${result.output}'
		body := result.output.all_after('main__create(')
		assert body.len < result.output.len, '${mode}: ${result.output}'
		branch := body.all_after('if (with_data) {').all_before('\treturn ')
		// Like the same literal as an argument, the temporary receiver borrows `name`, so
		// nothing is copied and `name` is not consumed.
		assert !branch.contains('string__clone('), '${mode}: ${body}'
		assert branch.contains('.name = name}'), '${mode}: ${body}'
		// `name` stays owned, so the return releases it even when the branch is skipped.
		tail := body.all_after_last('if (with_data) {').all_before('\treturn ')
		assert tail.contains('string__free(&((name).s));'), '${mode}: ${body}'
	}
}

fn script_fixture_host_compiler_args() []string {
	mut args := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-d', 'glibc']
		}
	}
	return args
}

fn test_implicit_main_script_with_imported_module() {
	root := os.join_path(os.vtmp_dir(), 'v_implicit_main_script_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'values'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'script_example' }\n")!
	os.write_file(os.join_path(root, 'values', 'values.v'), 'module values\npub fn answer() int { return 42 }\n')!
	script := os.join_path(root, 'main.v')
	os.write_file(script, 'import values\nprintln(values.answer())\n')!
	host_compiler := script_fixture_host_compiler_args()
	for flags in [[]string{}, ['-no-parallel', '-nocache']] {
		result := os.exec([...host_compiler, ...flags, 'run', script])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space().ends_with('42'), result.output
	}
	os.write_file(script, 'module example\nimport values\nfn main() { println(values.answer()) }\n')!
	non_main := os.exec([...host_compiler, '-check', script])
	assert non_main.exit_code != 0, non_main.output
	assert non_main.output.contains('project must include a `main` module'), non_main.output
}

fn test_script_statements_after_import_semicolons_are_checked() {
	root := os.join_path(os.vtmp_dir(), 'v_script_import_semicolons_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'values'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'script_semicolons' }\n")!
	os.write_file(os.join_path(root, 'values', 'values.v'), 'module values\npub fn answer() f64 { return 1.25 }\n')!
	script := os.join_path(root, 'main.v')
	sources := [
		'import values; println(values.answer())\n',
		'import values /* comment ; import values */; println(values.answer())\n',
		'import values; /* comment ; import values */ println(values.answer())\n',
		'import values; /* outer /* nested ; import values */ */ println(values.answer())\n',
		'import values;\n/*\nimport values */ println(values.answer())\n',
		'import values // comment ; import values\nprintln(values.answer())\n',
		'import values as v; println(v.answer())\n',
		'import values { answer }; println(answer())\n',
		'import values; value := values.answer(); println(value)\n',
		'import values; marker := "quoted ; import values"; assert marker.len > 0; println(values.answer())\n',
		'import values; marker := r"quoted ; import values"; assert marker.len > 0; println(values.answer())\n',
	]
	host_compiler := script_fixture_host_compiler_args()
	mut verified_c := map[string]bool{}
	binary := os.join_path(root, 'import_script')
	for index, source in sources {
		os.write_file(script, source)!
		if index == 0 {
			// Keep the ordinary `v run` path, including normal cache selection.
			result := os.exec([...host_compiler, '-no-retry-compilation', '-gc', 'none', 'run',
				script])
			assert result.exit_code == 0, result.output
			assert result.output.trim_space() == '1.25', result.output
		}
		check_import_script_output(script, binary, true, mut verified_c)!
		if index > 0 {
			check_import_script_output(script, binary, false, mut verified_c)!
		}
	}
	os.write_file(script, 'import values; value := values.answer(); println(value.missing())\n')!
	invalid := os.exec([...host_compiler, '-no-retry-compilation', '-check', script])
	assert invalid.exit_code != 0, invalid.output
	assert invalid.output.contains('missing'), invalid.output
	os.write_file(script, 'import values values\n')!
	malformed_import := os.exec([...host_compiler, '-no-retry-compilation', '-check', script])
	assert malformed_import.exit_code != 0, malformed_import.output
	assert malformed_import.output.contains('cannot import multiple modules at a time'), malformed_import.output
	assert !malformed_import.output.contains('unknown ident'), malformed_import.output
}

fn check_import_script_output(script string, binary string, serial bool, mut verified_c map[string]bool) ! {
	mut args := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none', '-b', 'c']
	if serial {
		args << '-no-parallel'
	}
	// Use the host libc in both native and C-only invocations.
	$if linux && glibc ? {
		args << '-glibc'
	} $else $if linux && musl ? {
		args << '-musl'
	}
	c_file := '${binary}.c'
	generated := os.exec([...args, '-o', c_file, script])
	assert generated.exit_code == 0, generated.output
	// Compare C-only output with C-only output. Native builds can write different support code.
	c_source := os.read_file(c_file)!
	if c_source in verified_c {
		return
	}
	result := os.exec([...args, '-o', binary, 'run', script])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == '1.25', result.output
	verified_c[c_source] = true
}

fn test_main_module_requirement_counts_only_the_programs_own_exports() {
	root := os.join_path(os.vtmp_dir(), 'v_main_module_exports_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	script := os.join_path(root, 'lib.v')
	// With `-d musl`, builtin exports `backtrace` and `data_start`; stbi exports an
	// allocator. Neither makes a module without `main` a library.
	os.write_file(script, 'module example\n\npub fn helper() {}\n')!
	musl_compiler := [@VEXE, '-d', 'musl']
	musl := os.exec([...musl_compiler, '-check', script])
	assert musl.exit_code != 0, musl.output
	assert musl.output.contains('project must include a `main` module'), musl.output
	os.write_file(script, 'module example\n\nimport stbi\n\npub fn helper() stbi.Image {\n\treturn stbi.Image{}\n}\n')!
	host_compiler := script_fixture_host_compiler_args()
	stbi := os.exec([...host_compiler, '-check', script])
	assert stbi.exit_code != 0, stbi.output
	assert stbi.output.contains('project must include a `main` module'), stbi.output
	// A module that exports functions itself is a library for C code.
	os.write_file(script, "module example\n\n@[export: 'example_answer']\nfn answer() int {\n\treturn 42\n}\n")!
	for compiler in [host_compiler, musl_compiler] {
		exported := os.exec([...compiler, '-check', script])
		assert exported.exit_code == 0, exported.output
	}
}
