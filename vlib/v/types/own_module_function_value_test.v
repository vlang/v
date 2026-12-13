module main

import os

fn function_value_fixture_compiler_args() []string {
	mut args := [@VEXE, '-b', 'c']
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	return args
}

fn test_own_module_function_values_work_in_assignments_arguments_and_closures() {
	directory := os.join_path(os.vtmp_dir(), 'own_module_function_values_${os.getpid()}')
	os.mkdir_all(os.join_path(directory, 'local'))!
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'local', 'local.v'), 'module local
pub const answer = 42
pub fn answer() int { return 43 }
pub fn double(value int) int { return value * 2 }
fn offset(value int) int { return value + 100 }
fn apply(callback fn (int) int, value int) int { return callback(value) }
struct Holder { @[required] double fn (int) int }
pub fn assigned() int {
    callback := local.double
    return callback(3)
}
pub fn argument() int { return apply(local.double, 4) }
pub fn immediate() int {
    return (fn () int { return apply(local.double, 5) })()
}
pub fn private_value() int {
    callback := local.offset
    return callback(6)
}
pub fn field_value() int {
    holder := Holder{double: offset}
    return holder.double(7)
}
pub fn constant_value() int { return local.answer }
pub fn function_call() int { return local.answer() }
')!
	for parent in ['acme', 'other'] {
		os.mkdir_all(os.join_path(directory, parent, 'local'))!
		os.write_file(os.join_path(directory, parent, 'local', 'local.v'), 'module local
pub fn double(value int) int { return value * 2 }
fn apply(callback fn (int) int, value int) int { return callback(value) }
pub fn result() int {
    callback := local.double
    return callback(7) + apply(local.double, 8)
}
')!
	}
	os.write_file(os.join_path(directory, 'assignments.v'), 'module main
import local as imported
fn consume(callback fn (int) int) int { return callback(8) }
fn check_assignments() {
    assert imported.assigned() == 6
    assert imported.argument() == 8
    assert imported.immediate() == 10
    assert imported.private_value() == 106
    assert imported.field_value() == 107
    assert imported.constant_value() == 42
    assert imported.function_call() == 43
    callback := imported.double
    assert callback(9) == 18
    assert consume(imported.double) == 16
}
')!
	// Keep the unaliased import in its own file so it has the original lookup scope.
	os.write_file(os.join_path(directory, 'canonical.v'), 'module main
import acme.local
import other.local as another
fn check_canonical() {
    assert local.result() == 30
    assert another.result() == 30
}
')!
	os.write_file(os.join_path(directory, 'main.v'), 'module main
fn double(value int) int { return value * 2 }
fn main() {
    callback := main.double
    assert callback(7) == 14
    check_assignments()
    check_canonical()
}
')!
	program := os.join_path(directory, 'program' + $if windows { '.exe' } $else { '' })
	compiler := function_value_fixture_compiler_args()
	checked := os.exec([...compiler, '-check', directory])
	assert checked.exit_code == 0, checked.output
	built := os.exec([...compiler, '-o', program, directory])
	assert built.exit_code == 0, built.output
	result := os.exec([program])
	assert result.exit_code == 0, result.output
}

fn test_qualified_function_values_keep_unknown_namespace_and_builtin_diagnostics() {
	directory := os.join_path(os.vtmp_dir(), 'unknown_module_function_values_${os.getpid()}')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'absent.v'), 'module main
fn helper() {}
fn check_absent() { callback := absent.helper
callback()
}
')!
	os.write_file(os.join_path(directory, 'builtin.v'), 'module main
fn check_builtin() { callback := main.println
callback("unexpected builtin")
}
')!
	os.write_file(os.join_path(directory, 'main.v'), 'module main\nfn main() { check_absent(); check_builtin() }\n')!
	program := os.join_path(directory, 'program' + $if windows { '.exe' } $else { '' })
	compiler := function_value_fixture_compiler_args()
	for flags in [[]string{}, ['-check']] {
		result := os.exec([...compiler, ...flags, '-o', program, directory])
		assert result.exit_code != 0, result.output
		errors := result.output.split_into_lines().filter(it.contains(': error: '))
		assert errors.any(it.contains('absent.v:3:') && it.all_after(': error: ').contains('absent')), result.output
		assert errors.any(it.contains('builtin.v:2:') && it.all_after(': error: ').contains('println')), result.output
	}
}

fn test_own_module_global_precedes_function_value() {
	directory := os.join_path(os.vtmp_dir(), 'own_module_global_values_${os.getpid()}')
	os.mkdir_all(os.join_path(directory, 'local'))!
	defer { os.rmdir_all(directory) or {} }
	main_file := os.join_path(directory, 'main.v')
	os.write_file(main_file, 'module main\nimport local\nfn main() { assert local.result() == 17 }\n')!
	compiler := function_value_fixture_compiler_args()
	for declaration in ['__global callback int = 17', '@[c_extern]\n__global callback int'] {
		os.write_file(os.join_path(directory, 'local', 'local.v'), 'module local
${declaration}
pub fn callback(value int) int { return value * 2 }
pub fn result() int {
    value := local.callback
    return value
}
')!
		result := os.exec([...compiler, '-enable-globals', '-check', main_file])
		assert result.exit_code == 0, result.output
	}
}
