import os
import v.cmdexec

fn fastc_write_stamp_module(dir string, name string, stamp string) ! {
	os.mkdir_all(dir)!
	os.write_file(os.join_path(dir, '${name}.v'), 'module ${name}\npub fn stamp() string {\n\treturn "${stamp}"\n}\n')!
}

fn fastc_build_and_run(root string, args []string) string {
	program := os.join_path(root, 'program')
	mut build_args := ['-b', 'fastc', '-nocache']
	build_args << args
	build_args << ['-o', program, os.join_path(root, 'project')]
	build := cmdexec.run_in_merged_with_env(@VEXE, build_args, '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

// Explicit `-path` search roots keep their order, also over a project module.
fn test_explicit_search_path_module_is_kept_over_project_module() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_project_module_search_path_${os.getpid()}')
	project := os.join_path(root, 'project')
	defer { os.rmdir_all(root) or {} }
	fastc_write_stamp_module(os.join_path(project, 'clipboard'), 'clipboard', 'project')!
	fastc_write_stamp_module(os.join_path(root, 'deps', 'clipboard'), 'clipboard', 'search path')!
	os.mkdir_all(os.join_path(project, 'events'))!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }")!
	os.write_file(os.join_path(project, 'events', 'events.v'), 'module events\nimport clipboard\npub fn stamp() string {\n\treturn clipboard.stamp()\n}\n')!
	os.write_file(os.join_path(project, 'main.v'), 'module main\nimport events\nfn main() {\n\tprintln(events.stamp())\n}\n')!
	assert fastc_build_and_run(root, ['-path', '${os.join_path(root, 'deps')}|@vlib']) == 'search path'
}

// A dependency outside the project keeps its own sibling module, even when the project
// holds a module of the same name (one program cannot load both).
fn test_dependency_keeps_its_own_sibling_module() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_project_module_dependency_${os.getpid()}')
	project := os.join_path(root, 'project')
	defer { os.rmdir_all(root) or {} }
	fastc_write_stamp_module(os.join_path(project, 'helper'), 'helper', 'project')!
	fastc_write_stamp_module(os.join_path(root, 'dep', 'helper'), 'helper', 'dependency')!
	os.write_file(os.join_path(root, 'dep', 'dep.v'), 'module dep\nimport helper\npub fn stamp() string {\n\treturn helper.stamp()\n}\n')!
	os.write_file(os.join_path(project, 'v.mod'), "Module { name: 'project' }")!
	os.write_file(os.join_path(project, 'main.v'), 'module main\nimport dep\nfn main() {\n\tprintln(dep.stamp())\n}\n')!
	assert fastc_build_and_run(root, []) == 'dependency'
}

fn test_fastc_selfhost_enum_context_and_imported_flag_receiver() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_flag_receiver_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'features')) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "flag_receiver" }') or { panic(err) }
	os.write_file(os.join_path(root, 'features', 'features.v'), r'module features

@[flag]
pub enum Flags {
	read
	write
}

pub struct Counter {
pub mut:
	value int
}

pub fn select(mut calls Counter) Flags {
	calls.value++
	return .read
}

pub fn accepts(flag Flags) bool {
	return flag == .read
}

pub fn has_read(flag Flags) ?bool {
	return flag.has(.read)
}

pub fn assign(mut flag Flags) {
	mut count := 0
	count, flag = 1, .read
	assert count == 1
}
') or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), r'module main

import features

fn main() {
	mut calls := features.Counter{}
	required := features.Flags.read
	excluded := features.Flags.write
	assert features.select(mut calls).has(required)
	assert features.select(mut calls).has(.read)
	assert !features.select(mut calls).has(excluded)
	assert calls.value == 3
	mut flag := features.Flags.write
	assert flag.has(excluded)
	mut count := 0
	count, flag = 7, .read
	assert count == 7
	assert flag == .read
	calls.value, flag = 8, .write
	assert calls.value == 8
	assert flag == .write
	flag, calls.value = .read, 9
	assert calls.value == 9
	assert flag == .read
	flag = .write
	features.assign(mut flag)
	assert flag == .read
	assert features.accepts(if count == 7 { .read } else { .write })
	assert !features.accepts(if count == 8 { .read } else { .write })
	assert features.has_read(required) or { false }
	assert !(features.has_read(excluded) or { true })
	println("flag receivers work")
}
') or { panic(err) }
	for backend in ['c', 'fastc'] {
		executable := os.join_path(root, 'program_${backend}')
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', backend, '-building-v', '-nocache',
			'-gc', 'none', '-o', executable, root], '', {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
		assert build.exit_code == 0, '${backend}: ${build.output}'
		run := cmdexec.run(executable, [])
		assert run.exit_code == 0, '${backend}: ${run.output}'
		assert run.output.trim_space() == 'flag receivers work', '${backend}: ${run.output}'
	}
}
