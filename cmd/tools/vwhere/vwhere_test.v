module main

import os

const test_dir = os.join_path(os.dir(vexe), 'cmd', 'tools', 'vwhere', 'test')

fn test_create_finder() {
	mut fdr := Finder{}

	fdr.configure_from_arguments(['some'])
	assert fdr.symbol == .fn
	assert fdr.name == 'some'
	assert fdr.visib == .all
	assert fdr.mutab == .any

	fdr.configure_from_arguments(['fn', 'some', '-vis', 'pub'])
	assert fdr.symbol == .fn
	assert fdr.name == 'some'
	assert fdr.visib == .pub

	fdr.configure_from_arguments(['method', 'Some.some', '-vis', 'pri'])
	assert fdr.symbol == .method
	assert fdr.receiver == 'Some'
	assert fdr.name == 'some'
	assert fdr.visib == .pri

	fdr.configure_from_arguments(['struct', 'Some', '-mod', 'foo'])
	assert fdr.symbol == .struct
	assert fdr.name == 'Some'
	assert fdr.modul == 'foo'

	fdr.configure_from_arguments(['interface', 'Some', '-mod', 'foo', '-dir', 'bar'])
	assert fdr.symbol == .interface
	assert fdr.name == 'Some'
	assert fdr.modul == 'foo'
	assert fdr.dirs == ['bar']

	fdr.configure_from_arguments(['enum', 'Some', '-dir', 'bar', '-dir', 'baz'])
	assert fdr.symbol == .enum
	assert fdr.name == 'Some'
	assert fdr.dirs == ['bar', 'baz']

	fdr.configure_from_arguments(['const', 'some'])
	assert fdr.symbol == .const
	assert fdr.name == 'some'

	fdr.configure_from_arguments(['var', 'some', '-mut', 'yes'])
	assert fdr.symbol == .var
	assert fdr.name == 'some'
	assert fdr.mutab == .yes

	fdr.configure_from_arguments(['var', 'some', '-mut', 'not'])
	assert fdr.symbol == .var
	assert fdr.name == 'some'
	assert fdr.mutab == .not

	fdr.configure_from_arguments(['regexp', '.*some.*'])
	assert fdr.symbol == .regexp
	assert fdr.name == '.*some.*'
}

fn test_find_mut_var() {
	args := ['var', 'p_2', '-mut', 'yes', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_one.v')
			line: 7
			text: "mut p_2 := Programmer{'Programmer', 'Mutable'}"
		},
	]
}

fn test_find_non_mut_var() {
	args := ['var', 'p_1', '-mut', 'not', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_one.v')
			line: 6
			text: "p_1 := Programmer{'Programmer', 'Inmutable'}"
		},
	]
}

fn test_find_method() {
	args := ['method', 'Programmer.drink', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_one.v')
			line: 15
			text: 'fn (p Programmer) drink(cups int) string'
		},
	]
}

fn test_find_pub_method() {
	args := ['method', 'Brogrammer.drink', '-vis', 'pub', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_one.v')
			line: 24
			text: 'pub fn (p Brogrammer) drink(glasses int) string'
		},
	]
}

fn test_find_pri_const() {
	args := ['const', 'y', '-vis', 'pri', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_two.v')
			line: 4
			text: 'const y = 100'
		},
	]
}

fn test_find_pub_enum() {
	args := ['enum', 'Public', '-vis', 'pub', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_two.v')
			line: 7
			text: 'pub enum Public'
		},
	]
}

fn test_find_pri_enum() {
	args := ['enum', 'Private', '-vis', 'pri', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_two.v')
			line: 12
			text: 'enum Private'
		},
	]
}

fn test_find_fn() {
	args := ['fn', 'some_function_name', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'file_two.v')
			line: 25
			text: 'fn some_function_name(foo string, bar int) string'
		},
	]
}

fn test_find_pub_const_with_mod() {
	args := ['const', 'b', '-vis', 'pub', '-mod', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	assert fdr.matches == [
		Match{
			path: os.join_path(test_dir, 'nested_mod', 'nested_file.v')
			line: 4
			text: 'pub const b = 60'
		},
	]
}

fn test_find_in_dir_recursive() {
	args := ['const', 'common', '-dir', test_dir]
	mut fdr := Finder{}
	fdr.configure_from_arguments(args)
	fdr.search_for_matches()
	// the order of matches is not guaranteed.
	// sorting by line number makes the result more deterministic.
	fdr.matches.sort(a.line < b.line)
	dump(fdr.matches)

	assert fdr.matches == [
		Match{
			path: os.join_path_single(test_dir, 'file_common.v')
			line: 3
			text: "const common = 'abcdef'"
		},
		Match{
			path: os.join_path_single(test_dir, 'nested_mod/nested_file.v')
			line: 6
			text: 'pub const common = 42'
		},
	]
}

fn vw_tree() !string {
	root := os.join_path(os.vtmp_dir(), 'vwhere_probe_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

fn test_collect_v_files_rejects_empty_and_missing_paths() {
	if res := collect_v_files('', true) {
		assert false, 'expected an error, got ${res}'
	} else {
		assert err.msg().contains('does not exist or is not a directory'), err.msg()
	}
	if res := collect_v_files(os.join_path(os.vtmp_dir(), 'vwhere_absent_${os.getpid()}'), true) {
		assert false, 'expected an error, got ${res}'
	} else {
		assert err.msg().contains('does not exist or is not a directory'), err.msg()
	}
}

fn test_collect_v_files_keeps_only_v_and_vsh() {
	root := vw_tree()!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'a.v'), 'module a')!
	os.write_file(os.join_path(root, 'b.vsh'), 'x')!
	os.write_file(os.join_path(root, 'notes.md'), 'x')!
	os.write_file(os.join_path(root, 'Makefile'), 'x')!
	mut got := collect_v_files(root, true)!.map(os.file_name(it))
	got.sort()
	assert got == ['a.v', 'b.vsh']
}

fn test_collect_v_files_skips_git_and_tests_directories() {
	root := vw_tree()!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'a.v'), 'module a')!
	os.mkdir_all(os.join_path(root, '.git'))!
	os.write_file(os.join_path(root, '.git', 'hidden.v'), 'module hidden')!
	os.mkdir_all(os.join_path(root, 'tests'))!
	os.write_file(os.join_path(root, 'tests', 'a_test.v'), 'module tests')!
	os.mkdir_all(os.join_path(root, 'nested', 'tests'))!
	os.write_file(os.join_path(root, 'nested', 'tests', 'b_test.v'), 'module tests')!
	os.write_file(os.join_path(root, 'nested', 'c.v'), 'module c')!
	mut got := collect_v_files(root, true)!.map(os.file_name(it))
	got.sort()
	assert got == ['a.v', 'c.v']
}

fn test_collect_v_files_non_recursive_stops_at_the_first_level() {
	root := vw_tree()!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'a.v'), 'module a')!
	os.mkdir_all(os.join_path(root, 'sub'))!
	os.write_file(os.join_path(root, 'sub', 'b.v'), 'module b')!
	got := collect_v_files(root, false)!.map(os.file_name(it))
	assert got == ['a.v']
}

fn test_collect_v_files_returns_absolute_input_paths() {
	root := vw_tree()!
	defer {
		os.rmdir_all(root) or {}
	}
	os.write_file(os.join_path(root, 'a.v'), 'module a')!
	got := collect_v_files(root, true)!
	assert got.len == 1
	assert os.is_abs_path(got[0])
	assert got[0] == os.join_path_single(root, 'a.v')
}

// Use a synthetic module name so resolution does not depend on installed modules.
fn test_resolve_module_rejects_an_unknown_name() {
	name := 'vwhere_probe_absent_${os.getpid()}'
	if res := resolve_module(name) {
		assert false, 'expected an error, got ${res}'
	} else {
		assert err.msg() == 'Path: ${name} not found'
	}
}
