module types

import os
import time
import v.flat

fn check_returned_array_alias_scope(input string, flags ...string) os.Result {
	mut args := [@VEXE]
	$if linux && glibc ? {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			args << ['-d', 'glibc']
		} else if job == 'sanitize-address-clang-without-gc' {
			args << '-glibc'
		}
	}
	return os.exec([...args, ...flags, '-check', input])
}

const returned_array_alias_support = '
type Mapper = fn ([]int) []int
type MapperOrInt = Mapper | int
fn helper(values []int) []int { return values.clone() }
fn passthrough(values []int) []int { return values }
fn maybe_helper() ?Mapper { return passthrough }
'

const returned_array_alias_error_cases = {
	'borrowed_argument':           'fn borrowed(values []int) []int { return values }
fn nested_borrowed_argument(values []int) []int { return borrowed(values) }
fn check_borrowed_argument() { original := [1, 2]; mut alias := nested_borrowed_argument(original); alias[0] = 9 }
'
	'caller_smartcast':            'type Source = []int | string
fn borrowed_reverse(values []int) []int { return values.reverse() }
fn check_caller_smartcast() { values := Source("text"); if values is string { original := [1]; mut alias := borrowed_reverse(original); alias[0] = 9 } }
'
	'callee_local_receiver':       'struct Passthrough {}
fn (p Passthrough) borrow(values []int) []int { return values }
fn nested_callee_local_receiver(values []int) []int { helper := Passthrough{}; return helper.borrow(values) }
fn check_callee_local_receiver() { original := [1, 2]; mut alias := nested_callee_local_receiver(original); alias[0] = 9 }
'
	'local_function_value':        'fn nested_local_function_value(values []int) []int { helper := fn (input []int) []int { return input }; return helper(values) }
fn check_local_function_value() { original := [1, 2]; mut alias := nested_local_function_value(original); alias[0] = 9 }
'
	'loop_function_value':         'fn nested_loop_function_value(values []int, helpers []fn ([]int) []int) []int { for helper in helpers { return helper(values) }; return values.clone() }
fn check_loop_function_value() { original := [1, 2]; mut alias := nested_loop_function_value(original, [passthrough]); alias[0] = 9 }
'
	'select_function_value':       'fn nested_select_function_value(values []int, helpers chan Mapper) []int { select { helper := <-helpers { return helper(values) } }; return values.clone() }
fn check_select_function_value() { helpers := chan Mapper{cap: 1}; helpers <- passthrough; original := [1, 2]; mut alias := nested_select_function_value(original, helpers); alias[0] = 9 }
'
	'multi_return_function_value': 'fn make_helpers() (int, fn ([]int) []int) { return 0, passthrough }
fn nested_multi_return_function_value(values []int) []int { _, helper := make_helpers(); return helper(values) }
fn check_multi_return_function_value() { original := [1, 2]; mut alias := nested_multi_return_function_value(original); alias[0] = 9 }
'
	'guard_function_value':        'fn nested_guard_function_value(values []int) []int { if helper := maybe_helper() { return helper(values) }; return values.clone() }
fn check_guard_function_value() { original := [1, 2]; mut alias := nested_guard_function_value(original); alias[0] = 9 }
'
	'if_smartcast':                'fn nested_if_smartcast(values []int, helper MapperOrInt) []int { if helper is Mapper { return helper(values) }; return values.clone() }
fn check_if_smartcast() { original := [1, 2]; mut alias := nested_if_smartcast(original, MapperOrInt(passthrough)); alias[0] = 9 }
'
	'post_if_smartcast':           'fn nested_post_if_smartcast(values []int, helper MapperOrInt) []int { if helper is Mapper {} else { return values.clone() }; return helper(values) }
fn check_post_if_smartcast() { original := [1, 2]; mut alias := nested_post_if_smartcast(original, MapperOrInt(Mapper(passthrough))); alias[0] = 9 }
'
	'match_smartcast':             'fn nested_match_smartcast(values []int, helper MapperOrInt) []int { match helper { Mapper { return helper(values) } else {} }; return values.clone() }
fn check_match_smartcast() { original := [1, 2]; mut alias := nested_match_smartcast(original, MapperOrInt(passthrough)); alias[0] = 9 }
'
}

const returned_array_alias_batch_root = os.join_path(os.vtmp_dir(),
	'v3_return_alias_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(returned_array_alias_batch_root) or {}
}

fn assert_returned_array_alias_error(name string) ! {
	root := returned_array_alias_batch_root
	diagnostics_path := os.join_path(root, 'diagnostics.txt')
	if !os.is_file(diagnostics_path) {
		os.mkdir_all(root)!
		mut calls := []string{cap: returned_array_alias_error_cases.len}
		// Keep each probe in the main module and its error in a separate file.
		for case, source in returned_array_alias_error_cases {
			os.write_file(os.join_path(root, 'case_${case}.v'), source)!
			calls << 'check_${case}()'
		}
		os.write_file(os.join_path(root, 'main.v'), '${returned_array_alias_support}
fn main() { ${calls.join('; ')} }
')!
		result := check_returned_array_alias_scope(root, '-message-limit', '10000')
		assert result.exit_code != 0, result.output
		os.write_file(diagnostics_path, result.output)!
	}
	diagnostics := os.read_lines(diagnostics_path)!
	assert diagnostics.any(it.contains('case_${name}.v:')
		&& it.contains(': error: ') && it.all_after(': error: ').contains('immutable')), '${name}: ${diagnostics.join('\n')}'
}

fn test_cached_guard_binding_does_not_escape_alias_analysis_scope() {
	mut a := flat.FlatAst.new()
	lhs := a.add_val(.ident, 'helper')
	rhs := a.add_val(.ident, 'optional_helper')
	guard_start := a.begin_children()
	a.add_child(lhs)
	a.add_child(rhs)
	guard := a.add_node(flat.Node{
		kind:           .decl_assign
		children_start: guard_start
		children_count: 2
	})
	body := a.add_node(flat.Node{ kind: .block })
	if_start := a.begin_children()
	a.add_child(guard)
	a.add_child(body)
	if_expr := a.add_node(flat.Node{
		kind:           .if_expr
		children_start: if_start
		children_count: 2
	})
	mut tc := TypeChecker.new(&a)
	outer_type := Type(tc.fn_type([]Type{}, &Type(string_), []bool{}))
	guard_type := Type(tc.fn_type([]Type{}, &Type(int_), []bool{}))
	tc.cur_scope.insert_id(flat.source_type_id('helper'), 'helper', outer_type)
	tc.register_synth_type(lhs, guard_type)
	tc.register_synth_type(rhs, Type(OptionType{ base_type: unsafe { &Type(guard_type) } }))
	mut visiting := map[int]bool{}
	mut sources := []flat.NodeId{}
	tc.collect_returned_alias_sources_in_scope(if_expr, map[string]flat.NodeId{}, mut visiting,
		mut sources)
	assert tc.cur_scope.lookup_id(flat.source_type_id('helper')) or { panic('missing outer helper') } == outer_type
}

fn test_returned_array_still_borrows_immutable_argument() {
	assert_returned_array_alias_error('borrowed_argument')!
}

fn test_caller_smartcast_does_not_change_callee_return_alias() {
	assert_returned_array_alias_error('caller_smartcast')!
}

fn test_returned_array_alias_through_callee_local_receiver() {
	assert_returned_array_alias_error('callee_local_receiver')!
}

fn test_fresh_array_returns_remain_mutable_across_scopes() {
	path := os.join_path(os.vtmp_dir(), 'v3_fresh_return_scopes_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	mut source := returned_array_alias_support + '
struct Copier {}
fn (c Copier) copy(values []int) []int { return values.clone() }
fn nested_receiver(values []int) []int { helper := Copier{}; return helper.copy(values) }
fn nested_function(values []int) []int {
	if true { helper := fn (input []int) []int { return input }; _ = helper }
	return helper(values)
}
'
	for i, body in [
		'if helper := maybe_helper() { _ = helper }; return helper(values)',
		'if helper := maybe_helper() { _ = helper } else { return helper(values) }; return helper(values)',
	] {
		source += 'fn nested_guard_${i}(values []int) []int { ${body} }\n'
	}
	mut calls := []string{}
	for name in ['receiver', 'function', 'guard_0', 'guard_1'] {
		source += 'fn check_${name}() {
	original := [1, 2]
	mut fresh := nested_${name}(original)
	fresh[0] = 9
}
'
		calls << 'check_${name}()'
	}
	source += 'fn main() { ${calls.join('; ')} }\n'
	os.write_file(path, source)!
	result := check_returned_array_alias_scope(path)
	assert result.exit_code == 0, result.output
}

fn test_local_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('local_function_value')!
}

fn test_for_in_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('loop_function_value')!
}

fn test_select_receive_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('select_function_value')!
}

fn test_multi_return_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('multi_return_function_value')!
}

fn test_if_guard_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('guard_function_value')!
}

fn test_if_smartcast_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('if_smartcast')!
}

fn test_post_if_smartcast_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('post_if_smartcast')!
}

fn test_match_smartcast_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('match_smartcast')!
}
