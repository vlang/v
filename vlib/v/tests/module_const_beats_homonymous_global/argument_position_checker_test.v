module main

import os
import v.cmdexec

fn write_file(path string, content string) {
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, content) or { panic(err) }
}

fn test_const_and_foreign_global_diagnostics() {
	workspace := os.join_path(os.vtmp_dir(), 'const_global_checker_${os.getpid()}')
	os.rmdir_all(workspace) or {}
	defer { os.rmdir_all(workspace) or {} }
	write_file(os.join_path(workspace, 'v.mod'), "Module {\n\tname: 'const_global_checker'\n}\n")
	write_file(os.join_path(workspace, 'api', 'api.v'), '@[has_globals]
module api

pub struct GlobalType {
pub:
	n      int
	secret int
}

pub struct ConstType {
pub:
	n int
}

pub fn (g &GlobalType) shared() int {
	return g.n
}

pub fn (c &ConstType) shared() int {
	return c.n
}

pub fn (g &GlobalType) only_global() int {
	return g.secret
}

__global default_logger &GlobalType

fn init() {
	default_logger = &GlobalType{
		n:      7
		secret: 777
	}
}
')
	write_file(os.join_path(workspace, 'consumer', 'bare_argument.v'), 'module consumer

import api

pub const default_logger = &api.ConstType{
	n: 99
}

fn read_global(logger &api.GlobalType) int {
	return logger.secret
}

pub fn through_argument() int {
	return read_global(default_logger)
}
')
	write_file(os.join_path(workspace, 'consumer', 'qualified_argument.v'), 'module consumer

import api

fn want_global(logger &api.GlobalType) int {
	return logger.n
}

pub fn through_qualified_argument() int {
	return want_global(consumer.default_logger)
}
')
	write_file(os.join_path(workspace, 'consumer', 'only_global_method.v'), 'module consumer

pub fn shared() int {
	return default_logger.shared()
}

pub fn only_global() int {
	return default_logger.only_global()
}
')
	write_file(os.join_path(workspace, 'consumer', 'shadow_bindings.v'), 'module consumer

pub fn param_wins(default_logger int) int {
	return default_logger
}

pub fn local_wins() int {
	default_logger := 5
	return default_logger
}
')
	write_file(os.join_path(workspace, 'main.v'), 'import consumer

fn main() {
	_ = consumer.through_argument()
	_ = consumer.through_qualified_argument()
	_ = consumer.shared()
	_ = consumer.only_global()
	_ = consumer.param_wins(3)
	_ = consumer.local_wins()
}
')
	// The checker probe only needs the fixture's own modules and primitive types.
	mut flags := ['-no-builtin', '-enable-globals']
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			// The Ubuntu shard uses glibc.
			flags << ['-d', 'glibc']
		}
	}
	res := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-check', workspace], '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code != 0, res.output
	diagnostics := res.output.split_into_lines().filter(it.contains(': error: '))
	argument_error := 'cannot use `&api.ConstType` as `&api.GlobalType` in argument 1'
	for file in ['bare_argument.v:', 'qualified_argument.v:'] {
		assert diagnostics.any(it.contains(file) && it.contains(argument_error)), res.output
	}
	assert diagnostics.any(it.contains('only_global_method.v:')
		&& it.contains('unknown method or field: `ConstType.only_global`')), res.output
	assert !res.output.contains('api__GlobalType__only_global('), res.output
	// The shadow error must leave the parameter and local bound to their own type.
	shadows := diagnostics.filter(it.contains('shadow_bindings.v:'))
	assert shadows.any(it.contains('variable `default_logger` shadows a global variable')), res.output
	assert shadows.all(!it.contains('ConstType') && !it.contains('cannot use')), res.output
}
