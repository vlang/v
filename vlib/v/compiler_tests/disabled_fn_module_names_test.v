import os
import v.tempname

const flag_sets = [[]string{}, ['-no-parallel']]

fn write_project(root string, files map[string]string) {
	for rel, text in files {
		path := os.join_path(root, rel)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, text) or { panic(err) }
	}
}

fn restore_env(name string, old ?string) {
	if value := old {
		os.setenv(name, value, true)
	} else {
		os.unsetenv(name)
	}
}

fn run_project(name string, files map[string]string, flags []string) os.Result {
	root := os.join_path(os.vtmp_dir(), 'v_disabled_fn_${name}_${tempname.unique_token()}')
	defer { os.rmdir_all(root) or {} }
	write_project(root, files)
	mut args := [@VEXE]
	args << flags
	args << ['run', root]
	return os.exec(args)
}

const disabled_fn_root = os.join_path(os.vtmp_dir(), 'v_disabled_fn_shared_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(disabled_fn_root) or {}
}

// Compile once per flag set, keeping the cases in separate files and processes.
fn run_disabled_fn_case(name string, mode int) os.Result {
	flags := flag_sets[mode]
	root := os.join_path(disabled_fn_root, 'mode_${mode}')
	bin := os.join_path(root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		write_project(root, disabled_fn_files)
		compile := os.exec([@VEXE, ...flags, '-o', bin, root])
		assert compile.exit_code == 0, '${flags}: ${compile.output}'
		assert compile.output.trim_space() == '', '${flags}: ${compile.output}'
	}
	return os.exec([bin, name])
}

const disabled_fn_util = "module util

@[if disabled_fn_flag ?]
pub fn dbg(n int) {
	println('dbg must not run')
}

fn arg() int {
	println('arg must not run')
	return 1
}

pub fn use() {
	dbg(arg())
}
"

const disabled_fn_files = {
	'v.mod':           "Module { name: 'proj' }\n"
	'first/first.v':   "module first

@[if disabled_fn_flag ?]
pub fn cb() {
	println('first.cb must not run')
}

@[if disabled_fn_flag ?]
fn log(s string) {
	println(s)
}

pub fn use() {
	cb()
	log('first.log must not run')
}
"
	'second/second.v': "module second

@[export: 'second_cb']
pub fn cb() i64 {
	return 2
}
"
	'same_name.v':     "module main

import first
import second

fn C.second_cb() i64

fn log(s string) {
	println(s)
}

fn same_name() {
	first.use()
	log('main.log runs')
	println(second.cb())
	println(C.second_cb())
}
"
	'a/util/util.v':   disabled_fn_util
	'b/util/util.v':   disabled_fn_util
	// Only here is `dbg` a function that runs.
	'c/util/util.v':   "module util

pub fn dbg(n int) {
	println('c dbg \${n}')
}

pub fn use() {
	dbg(1)
}
"
	'last_name.v':     'module main

import a.util as a_util
import b.util as b_util
import c.util as c_util

fn last_name() {
	a_util.use()
	b_util.use()
	c_util.use()
	a_util.dbg(2)
	b_util.dbg(3)
	c_util.dbg(4)
}
'
	'a/tools/tools.v': 'module tools
@[if disabled_fn_flag ?]
pub fn trace() {}
'
	'b/tools/tools.v': "module tools
@[export: 'b_tools_trace']
pub fn trace() i64 { return 2 }
"
	'same_export.v':   'module main
import a.tools as a_tools
import b.tools as b_tools
fn C.b_tools_trace() i64
fn same_name_export() {
	a_tools.trace()
	println(b_tools.trace())
	println(C.b_tools_trace())
}
'
	'comptime_for.v':  "module main

struct Point {
	x int
	y int
}

@[if disabled_fn_flag ?]
fn dbg_point(s string) {
	println('dbg must not run')
}

fn arg(s string) string {
	println('arg must not run')
	return s
}

fn comptime_for() {
	\$for f in Point.fields {
		dbg_point(arg(f.name))
	}
	println('end')
}
"
	'main.v':          'module main

fn main() {
	match arguments()[1] {
		"same_name" { same_name() }
		"last_name" { last_name() }
		"same_name_export" { same_name_export() }
		"comptime_for" { comptime_for() }
		else { panic("unknown disabled function case") }
	}
}
'
}

fn test_disabled_fn_does_not_affect_the_same_name_in_other_modules() {
	for mode, flags in flag_sets {
		res := run_disabled_fn_case('same_name', mode)
		assert res.exit_code == 0, '${flags}: ${res.output}'
		assert res.output.trim_space().split_into_lines() == ['main.log runs', '2', '2'], '${flags}: ${res.output}'
	}
}

fn test_disabled_fn_of_modules_sharing_a_last_name() {
	for mode, flags in flag_sets {
		res := run_disabled_fn_case('last_name', mode)
		assert res.exit_code == 0, '${flags}: ${res.output}'
		assert res.output.trim_space().split_into_lines() == ['c dbg 1', 'c dbg 4'], '${flags}: ${res.output}'
	}
}

fn test_disabled_fn_of_a_cached_module() {
	files := {
		'v.mod':                  "Module { name: 'proj' }\n"
		'mods/util/util.v':       "module util

@[if disabled_fn_flag ?]
pub fn dbg(n int) {
	println('util.dbg must not run')
}
"
		'mods/other/util/util.v': "module util

pub fn dbg(n int) {
	println('other.util.dbg \${n}')
}
"
		'main.v':                 'module main

import util
import other.util as other_util

fn main() {
	util.dbg(1)
	other_util.dbg(2)
}
'
	}
	root := os.join_path(os.vtmp_dir(), 'v_disabled_fn_cached_${tempname.unique_token()}')
	old_modules := os.getenv_opt('VMODULES')
	old_cache := os.getenv_opt('VCACHE')
	defer {
		restore_env('VMODULES', old_modules)
		restore_env('VCACHE', old_cache)
		os.rmdir_all(root) or {}
	}
	write_project(root, files)
	os.setenv('VMODULES', os.join_path(root, 'mods'), true)
	os.setenv('VCACHE', os.join_path(root, 'cache'), true)
	// The second build of the changed program reads the modules from the cache.
	for i in 0 .. 2 {
		os.write_file(os.join_path(root, 'main.v'), files['main.v'] + '// ${i}\n')!
		res := os.exec([@VEXE, 'run', root])
		assert res.exit_code == 0, 'build ${i}: ${res.output}'
		assert res.output.trim_space() == 'other.util.dbg 2', 'build ${i}: ${res.output}'
	}
}

fn test_disabled_fn_called_in_a_comptime_for() {
	for mode, flags in flag_sets {
		res := run_disabled_fn_case('comptime_for', mode)
		assert res.exit_code == 0, '${flags}: ${res.output}'
		assert res.output.trim_space() == 'end', '${flags}: ${res.output}'
	}
}

fn test_disabled_fn_does_not_affect_a_local_value_with_its_name() {
	files := {
		'v.mod':       "Module { name: 'proj' }\n"
		'util/util.v': 'module util

pub fn run(cb fn ()) {
	cb()
}

pub fn ret(calc fn (int) int) int {
	return calc(20) + 1
}
'
		'main.v':      "module main

import util

@[if disabled_fn_flag ?]
fn cb() {
	println('cb must not run')
}

@[if disabled_fn_flag ?]
fn calc(n int) {
	println('calc must not run')
}

fn main() {
	cb()
	util.run(fn () {
		println('callback')
	})
	println(util.ret(fn (n int) int {
		return n * 2
	}))
	calc := fn () {
		println('local')
	}
	calc()
}
"
	}
	for flags in flag_sets {
		res := run_project('local_value', files, flags)
		assert res.exit_code == 0, '${flags}: ${res.output}'
		// A notice about the shadowed `calc` comes first.
		assert res.output.trim_space().ends_with('\ncallback\n41\nlocal'), '${flags}: ${res.output}'
	}
}

fn test_disabled_fn_preserves_export_in_another_module_with_the_same_last_name() {
	for mode, flags in flag_sets {
		res := run_disabled_fn_case('same_name_export', mode)
		assert res.exit_code == 0, '${flags}: ${res.output}'
		assert res.output.trim_space().split_into_lines() == ['2', '2'], '${flags}: ${res.output}'
	}
}
