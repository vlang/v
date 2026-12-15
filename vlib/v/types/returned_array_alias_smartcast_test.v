module types

import os
import v.flat

fn check_returned_array_alias_smartcast(input string) os.Result {
	mut args := [@VEXE]
	$if linux && glibc ? {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			args << ['-d', 'glibc']
		} else if job == 'sanitize-address-clang-without-gc' {
			args << '-glibc'
		}
	}
	return os.exec([...args, '-check', input])
}

fn test_return_alias_assertion_smartcast_stays_in_its_block() {
	mut a := flat.FlatAst.new()
	helper := a.add_val(.ident, 'helper')
	condition_start := a.begin_children()
	a.add_child(helper)
	condition := a.add_node(flat.Node{
		kind:           .is_expr
		value:          'int'
		children_start: condition_start
		children_count: 1
	})
	assert_start := a.begin_children()
	a.add_child(condition)
	assertion := a.add_node(flat.Node{
		kind:           .assert_stmt
		children_start: assert_start
		children_count: 1
	})
	block_start := a.begin_children()
	a.add_child(assertion)
	block := a.add_node(flat.Node{
		kind:           .block
		children_start: block_start
		children_count: 1
	})
	mut tc := TypeChecker.new(&a)
	tc.cur_scope.insert_id(flat.source_type_id('helper'), 'helper', Type(int_))
	tc.smartcasts['outer'] = Type(string_)
	mut visiting := map[int]bool{}
	mut sources := []flat.NodeId{}
	tc.collect_returned_alias_sources_in_scope(block, map[string]flat.NodeId{}, mut visiting,
		mut sources)
	assert 'helper' !in tc.smartcasts
	assert tc.smartcasts['outer'] or { panic('missing outer smartcast') } == Type(string_)
}

fn test_flow_smartcast_callables_preserve_returned_aliases() {
	root := os.join_path(os.vtmp_dir(), 'v3_return_alias_flow_${os.getpid()}')
	module_dir := os.join_path(root, 'nested', 'foo')
	os.mkdir_all(module_dir)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'alias_scope' }")!
	os.write_file(os.join_path(module_dir, 'foo.v'), 'module foo
struct Passthrough {}
pub fn borrow(values []int) []int { return values.clone() }
fn (receiver Passthrough) borrow(values []int) []int { return values }
pub fn nested(values []int) []int { foo := Passthrough{}; return foo.borrow(values) }
')!
	os.write_file(os.join_path(root, 'case_module_receiver.v'), 'import nested.foo
fn check_module_receiver() { original := [1, 2]; mut alias := foo.nested(original); alias[0] = 9 }
')!
	groups := {
		'direct':      [
			'assert helper is MapperA; return helper(values)',
			'for helper is MapperA { return helper(values) }; return values.clone()',
			'match helper { MapperA, MapperB { return helper(values) } else {} }; return values.clone()',
		]
		'named_guard': [
			'is_mapper := helper is MapperA; if is_mapper { return helper(values) }; return values.clone()',
			'is_mapper := helper is MapperA; assert is_mapper; return helper(values)',
			'is_mapper, unused := helper is MapperA, 1; _ = unused; for is_mapper { return helper(values) }; return values.clone()',
		]
	}
	mut calls := ['check_module_receiver()']
	for group, bodies in groups {
		for i, body in bodies {
			name := '${group}_${i}'
			os.write_file(os.join_path(root, 'case_${name}.v'), 'fn nested_${name}(values []int, helper MapperOrInt) []int { ${body} }
fn check_${name}() { original := [1, 2]; mut alias := nested_${name}(original, MapperOrInt(MapperA(passthrough))); alias[0] = 9 }
')!
			calls << 'check_${name}()'
		}
	}
	os.write_file(os.join_path(root, 'main.v'), 'type MapperA = fn ([]int) []int
type MapperB = fn ([]int) []int
type MapperOrInt = MapperA | MapperB | int
fn helper(values []int) []int { return values.clone() }
fn passthrough(values []int) []int { return values }
fn main() { ${calls.join("; ")} }
')!
	result := check_returned_array_alias_smartcast(root)
	assert result.exit_code != 0, result.output
	diagnostics := result.output.split_into_lines().filter(it.contains(': error: ')
		&& it.all_after(': error: ').contains('immutable'))
	assert diagnostics.any(it.contains('case_module_receiver.v:')), result.output
	for group, bodies in groups {
		for i, body in bodies {
			assert diagnostics.any(it.contains('case_${group}_${i}.v:')), '${body}: ${result.output}'
		}
	}
}

fn test_for_in_header_handler_sees_outer_function() {
	path := os.join_path(os.vtmp_dir(), 'v3_return_alias_loop_header_${os.getpid()}.v')
	os.write_file(path, 'type Mapper = fn ([]int) []int
fn helper(values []int) []int { return values.clone() }
fn make_helpers() ![]Mapper { return error("no helpers") }
fn nested(values []int) []int {
	for helper in make_helpers() or { return helper(values) } { _ = helper }
	return values.clone()
}
fn main() { original := [1, 2]; mut fresh := nested(original); fresh[0] = 9 }
')!
	defer { os.rm(path) or {} }
	result := check_returned_array_alias_smartcast(path)
	assert result.exit_code == 0, result.output
}
