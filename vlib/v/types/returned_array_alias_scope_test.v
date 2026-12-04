module types

import os
import time
import v.flat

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
		result := os.exec([@VEXE, '-message-limit', '10000', '-check', root])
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
	tc.cur_scope.insert('helper', outer_type)
	tc.register_synth_type(lhs, guard_type)
	tc.register_synth_type(rhs, Type(OptionType{ base_type: &Type(guard_type) }))
	mut visiting := map[int]bool{}
	mut sources := []flat.NodeId{}
	tc.collect_returned_alias_sources_in_scope(if_expr, map[string]flat.NodeId{}, mut visiting,
		mut sources)
	assert tc.cur_scope.lookup('helper') or { panic('missing outer helper') } == outer_type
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

fn test_fresh_array_return_through_callee_local_receiver() {
	path := os.join_path(os.vtmp_dir(), 'v3_fresh_return_local_receiver_${os.getpid()}.v')
	os.write_file(path, 'struct Copier {}
fn (c Copier) copy(values []int) []int { return values.clone() }
fn nested(values []int) []int { helper := Copier{}; return helper.copy(values) }
fn main() { original := [1, 2]; mut fresh := nested(original); fresh[0] = 9 }
')!
	defer { os.rm(path) or {} }
	result := os.exec([@VEXE, '-check', path])
	assert result.exit_code == 0, result.output
}

fn test_local_function_value_shadows_fresh_top_level_helper() {
	assert_returned_array_alias_error('local_function_value')!
}

fn test_nested_function_value_does_not_shadow_later_top_level_helper() {
	path := os.join_path(os.vtmp_dir(), 'v3_return_alias_nested_local_fn_${os.getpid()}.v')
	os.write_file(path, 'fn helper(values []int) []int { return values.clone() }\nfn nested(values []int) []int { if true { helper := fn (input []int) []int { return input }; _ = helper }; return helper(values) }\nfn main() { original := [1, 2]; mut fresh := nested(original); fresh[0] = 9 }\n')!
	defer { os.rm(path) or {} }
	result := os.exec([@VEXE, '-check', path])
	assert result.exit_code == 0, result.output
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

fn test_if_guard_function_value_does_not_shadow_outer_helper() {
	for index, body in [
		'if helper := maybe_helper() { _ = helper }; return helper(values)',
		'if helper := maybe_helper() { _ = helper } else { return helper(values) }; return helper(values)',
	] {
		path := os.join_path(os.vtmp_dir(), 'v3_return_alias_guard_scope_${os.getpid()}_${index}.v')
		os.write_file(path, 'type Mapper = fn ([]int) []int\nfn helper(values []int) []int { return values.clone() }\nfn passthrough(values []int) []int { return values }\nfn maybe_helper() ?Mapper { return passthrough }\nfn nested(values []int) []int { ${body} }\nfn main() { original := [1, 2]; mut fresh := nested(original); fresh[0] = 9 }\n')!
		defer { os.rm(path) or {} }
		result := os.exec([@VEXE, '-check', path])
		assert result.exit_code == 0, result.output
	}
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
