module driver

import os
import time
import v.cmdexec

fn batched_inputs_root() !string {
	root := os.join_path(os.vtmp_dir(), 'v_test_file_inputs_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	return root
}

fn batched_inputs_build_args(binary string) []string {
	mut args := ['-skip-running', '-o', binary]
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	return args
}

fn test_only_distinct_test_files_of_one_directory_share_a_compilation() ! {
	root := batched_inputs_root()!
	defer {
		os.rmdir_all(root) or {}
	}
	other := os.join_path(root, 'other')
	os.mkdir_all(other)!
	first := os.join_path(root, 'first_test.v')
	second := os.join_path(root, 'second_test.v')
	elsewhere := os.join_path(other, 'third_test.v')
	plain := os.join_path(root, 'util.v')
	for path in [first, second, elsewhere, plain] {
		os.write_file(path, 'module util\n')!
	}
	assert v_test_batch_input_allowed(first, [], second)
	assert !v_test_batch_input_allowed(first, [second], second)
	assert !v_test_batch_input_allowed(first, [], first)
	assert !v_test_batch_input_allowed(first, [], elsewhere)
	assert !v_test_batch_input_allowed(first, [], plain)
	assert !v_test_batch_input_allowed(plain, [], first)
	assert !v_test_batch_input_allowed(first, [], os.join_path(root, 'missing_test.v'))
}

fn test_internal_tests_of_one_module_build_into_one_binary() ! {
	root := batched_inputs_root()!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'util.v'), 'module util\n\npub fn twice(x int) int {\n\treturn 2 * x\n}\n')!
	first := os.join_path(root, 'first_test.v')
	second := os.join_path(root, 'second_test.v')
	failing := os.join_path(root, 'failing_test.v')
	os.write_file(first, 'module util\n\nfn test_first() {\n\tassert twice(1) == 2\n\tprintln("first internal test ran")\n}\n')!
	os.write_file(second, 'module util\n\nfn test_second() {\n\tassert twice(2) == 4\n\tprintln("second internal test ran")\n}\n')!
	os.write_file(failing, 'module util

import os

fn test_failing() {
	if os.getenv("VTEST_BATCH_FAIL") == "1" {
		assert twice(3) == 7
	}
}
')!
	env := {
		'VFLAGS':        ''
		'VTEST_ONLY_FN': ''
	}
	binary := os.join_path(root, 'batch')
	built := cmdexec.run_in_merged_with_env(@VEXE, [
		...batched_inputs_build_args(binary),
		first,
		second,
		failing,
	], root, env)
	assert built.exit_code == 0, built.output
	passed := cmdexec.run_in_merged_with_env(binary, [], root, {
		'VTEST_BATCH_FAIL': ''
	})
	assert passed.exit_code == 0, passed.output
	assert passed.output.contains('first internal test ran'), passed.output
	assert passed.output.contains('second internal test ran'), passed.output
	// Run the same batch with the last file's assertion enabled.
	failed := cmdexec.run_in_merged_with_env(binary, [], root, {
		'VTEST_BATCH_FAIL': '1'
	})
	assert failed.exit_code != 0, failed.output
	assert failed.output.contains('failing_test.v'), failed.output
	for inputs in [[first, first], [first, os.join_path(root, 'util.v')]] {
		mut args := ['-skip-running', '-o', binary]
		args << inputs
		rejected := cmdexec.run_in_merged_with_env(@VEXE, args, root, env)
		assert rejected.exit_code != 0
		assert rejected.output.contains('multiple input paths are not supported'), rejected.output
	}
}

const batched_main_inputs_root = os.join_path(os.vtmp_dir(),
	'v_batched_main_inputs_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(batched_main_inputs_root) or {}
}

fn run_batched_main_inputs() !os.Result {
	root := batched_main_inputs_root
	binary := os.join_path(root, if os.user_os() == 'windows' { 'batch.exe' } else { 'batch' })
	if !os.is_executable(binary) {
		os.mkdir_all(root)!
		hooks := 'fn testsuite_begin() {\n\tprintln("NAME begin")\n}\n\nfn testsuite_end() {\n\tprintln("NAME end")\n}\n\n'
		first := os.join_path(root, 'first_test.v')
		second := os.join_path(root, 'second_test.v')
		third := os.join_path(root, 'third_test.v')
		// One file names its module, the other files do not: all are main.
		os.write_file(first, 'module main

' + hooks.replace('NAME', 'first') + '
struct Foo {
	a int
}

fn (f Foo) twice() int { return 2 * f.a }

fn test_main() { println("first main ran") }
fn test_one() { println("first one") }
fn test_two() { println("first two") }
fn test_first() {
	f := Foo{a: 2}
	assert f.twice() == 4
	assert "\${f}" == "Foo{\\n    a: 2\\n}"
	println("first Foo assertions ran")
}
')!
		os.write_file(second, '
struct Foo {
	b string
}

fn (f Foo) twice() string { return f.b + f.b }

type Value = Foo | int

fn test_main() {
	println("second main ran")
	assert 1 + 1 == 2
}
fn test_one() { println("second one") }
fn test_second() {
	f := Foo{b: "x"}
	assert f.twice() == "xx"
	assert typeof(f).name == "Foo"
	value := Value(f)
	assert value.type_name() == "Foo"
	assert "\${[f]}" == "[Foo{\\n    b: \'x\'\\n}]"
	println("second Foo assertions ran")
}
')!
		os.write_file(third, hooks.replace('NAME', 'third') +
			'fn test_one() { println("third one") }\n')!
		built := cmdexec.run_in_merged_with_env(@VEXE, [
			...batched_inputs_build_args(binary),
			first,
			second,
			third,
		], root, {
			'VFLAGS':        ''
			'VTEST_ONLY_FN': ''
		})
		assert built.exit_code == 0, built.output
	}
	run := cmdexec.run(binary, [])
	assert run.exit_code == 0, run.output
	return run
}

fn test_test_functions_of_one_name_in_several_files_all_run() ! {
	run := run_batched_main_inputs()!
	assert run.output.contains('first main ran'), run.output
	assert run.output.contains('second main ran'), run.output
}

// The suite hooks of each file still run around its tests when files share a binary.
fn test_suite_hooks_of_each_file_run_around_its_tests() ! {
	run := run_batched_main_inputs()!
	lines := run.output.split_into_lines().filter(it.ends_with(' begin') || it.ends_with(' end')
		|| it.ends_with(' one') || it.ends_with(' two'))
	assert lines == ['first begin', 'first one', 'first two', 'first end', 'second one', 'third begin',
		'third one', 'third end'], run.output
}

// The shared binary executes both fixtures' assertions about their own Foo type.
fn test_test_files_of_a_batch_may_declare_types_of_one_name() ! {
	run := run_batched_main_inputs()!
	assert run.output.contains('first Foo assertions ran'), run.output
	assert run.output.contains('second Foo assertions ran'), run.output
}
