module main

import os
import v.cmdexec

fn write_file(path string, content string) {
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, content) or { panic(err) }
}

fn setup_qualified_fixture(helper string, probe string) string {
	workspace := os.join_path(os.vtmp_dir(), 'qualified_name_const_${os.getpid()}')
	os.rmdir_all(workspace) or {}
	write_file(os.join_path(workspace, 'v.mod'), "Module {\n\tname: 'qualified_name_const'\n}\n")
	write_file(os.join_path(workspace, 'api', 'api.v'), '@[has_globals]
module api

pub struct GlobalType {
pub:
	n int
}

pub struct ConstType {
pub:
	n int
}

__global default_logger &GlobalType

fn init() {
	default_logger = &GlobalType{
		n: 7
	}
}
')
	write_file(os.join_path(workspace, 'consumer', 'consumer.v'), 'module consumer

import api

pub const default_logger = &api.ConstType{
	n: 99
}

${helper}

pub fn probe() int {
	return ${probe}
}
')
	write_file(os.join_path(workspace, 'main.v'), 'import consumer

fn main() {
	println(consumer.probe())
}
')
	return workspace
}

fn test_qualified_name_resolves_to_const() {
	workspace := setup_qualified_fixture('fn want_const(logger &api.ConstType) int {
	return logger.n
}', 'want_const(consumer.default_logger)')
	defer {
		os.rmdir_all(workspace) or {}
	}
	mut flags := ['-enable-globals']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		asan := job == 'sanitize-address-clang-without-gc'
		asan_glibc := $if glibc ? { asan } $else { false }
		if job == 'sanitize-memory-clang' || asan {
			flags << ['-gc', 'none']
		}
		if job == 'sanitize-memory-clang' || asan_glibc {
			// Reuse the Ubuntu shard's libc selection.
			flags << '-glibc'
		}
	}
	res := cmdexec.run_in_merged_with_env(@VEXE, [...flags, 'run', workspace], '', {
		'VCOLORS': 'never'
	})
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '99', res.output
}
