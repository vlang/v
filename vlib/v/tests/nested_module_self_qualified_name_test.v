import os
import v.cmdexec

// A project module whose short name collides with a standard module (`runtime`)
// gets its dotted path as identity, both when imported and when its own test
// file is compiled directly. Its files must still name it by its short name.
const module_source = 'module runtime

pub const offset = 2

pub struct Thing {
pub:
	x int
}

pub fn load(x int) !runtime.Thing {
	return runtime.Thing{
		x: x + runtime.offset
	}
}

pub fn load_twice(x int) !Thing {
	first := runtime.load(x)!
	return runtime.load(first.x)!
}

// A receiver and a local named like the module hide it.
pub fn (runtime Thing) value() int {
	return runtime.x
}

pub fn shadowed() int {
	runtime := Thing{
		x: 9
	}
	return runtime.x + runtime.value()
}
'

// An explicit import of the colliding standard module replaces the short name.
const stdlib_import_source = 'module runtime

import runtime

pub fn jobs() int {
	return runtime.nr_jobs()
}
'

const test_source = 'module runtime

fn test_self_qualified_names() {
	thing := runtime.load(1)!
	assert thing.x == 3
	assert runtime.Thing{
		x: 4
	}.value() == 4
	assert runtime.load_twice(1)!.value() == 5
	assert runtime.offset == 2
	assert shadowed() == 18
	assert jobs() > 0
}
'

const main_source = 'module main

import repro.engine.runtime

fn main() {
	println(runtime.load_twice(1)!.value())
	println(runtime.shadowed())
	println(runtime.jobs() > 0)
}
'

fn test_nested_module_names_itself_by_its_short_name() ! {
	root := os.join_path(os.vtmp_dir(), 'nested_module_self_qualified_' + os.getpid().str())
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	project := os.join_path(root, 'repro')
	module_dir := os.join_path(project, 'engine', 'runtime')
	os.mkdir_all(module_dir)!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'repro' }\n")!
	os.write_file(os.join_path(module_dir, 'runtime.v'), module_source)!
	os.write_file(os.join_path(module_dir, 'jobs.v'), stdlib_import_source)!
	test_file := os.join_path(module_dir, 'runtime_test.v')
	os.write_file(test_file, test_source)!
	main_file := os.join_path(project, 'main.v')
	os.write_file(main_file, main_source)!
	for source in [main_file, test_file] {
		suffix := $if windows { '.exe' } $else { '' }
		program := os.join_path(root, os.file_name(source).all_before_last('.') + suffix)
		compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-o', program, source], root, {
			'VFLAGS': ''
		})
		assert compiled.exit_code == 0, source + ': ' + compiled.output
		result := cmdexec.run_with_timeout(program, [], 30_000)
		assert result.exit_code == 0, source + ': ' + result.output
		if source == main_file {
			assert result.output.trim_space().split_into_lines() == ['5', '18', 'true']
		}
	}
}
