module types

import os
import v.flat
import v.parser
import v.pref

fn lexical_parent_cache_children(mut a flat.FlatAst, kind flat.NodeKind, children []flat.NodeId) flat.NodeId {
	start := a.begin_children()
	for child in children {
		a.add_child(child)
	}
	return a.add_node(flat.Node{
		kind:           kind
		children_start: start
		children_count: children.len
	})
}

fn lexical_parent_cache_condition(mut a flat.FlatAst, name string, pattern string) flat.NodeId {
	subject := a.add_val(.ident, name)
	start := a.begin_children()
	a.add_child(subject)
	return a.add_node(flat.Node{
		kind:           .is_expr
		value:          pattern
		children_start: start
		children_count: 1
	})
}

fn test_lexical_parent_cache_preserves_empty_checker_and_invalid_id_handling() {
	mut tc := TypeChecker{}
	tc.expr_type_set = [true]
	tc.invalidate_checked_expr_type(-1)
	assert tc.expr_type_set[0]
	tc.invalidate_checked_expr_type(0)
	assert !tc.expr_type_set[0]
	parent, child, depth := tc.lexical_parent_link(flat.empty_node)
	assert parent == flat.empty_node
	assert child == flat.empty_node
	assert depth == 1
	assert isnil(tc.lexical_parent_memo)
}

fn test_lexical_parent_cache_preserves_if_else_and_for_branch_children() {
	mut a := flat.FlatAst.new()
	then_value := a.add_val(.ident, 'value')
	else_value := a.add_val(.ident, 'value')
	loop_value := a.add_val(.ident, 'value')
	negated_else_value := a.add_val(.ident, 'value')
	mut nested := then_value
	// If narrowing is not subject to the match walk's 64-parent limit.
	for _ in 0 .. 80 {
		nested = lexical_parent_cache_children(mut a, .paren, [nested])
	}
	then_body := lexical_parent_cache_children(mut a, .block, [nested])
	else_body := lexical_parent_cache_children(mut a, .block, [else_value])
	cond := lexical_parent_cache_condition(mut a, 'value', 'int')
	if_node := lexical_parent_cache_children(mut a, .if_expr, [cond, then_body, else_body])
	loop_condition := lexical_parent_cache_condition(mut a, 'value', 'string')
	init := a.add(.empty)
	post := a.add(.empty)
	loop_body := lexical_parent_cache_children(mut a, .block, [loop_value])
	loop := lexical_parent_cache_children(mut a, .for_stmt, [init, loop_condition, post, loop_body])
	negated_condition := lexical_parent_cache_condition(mut a, 'value', 'int')
	negation := lexical_parent_cache_children(mut a, .prefix, [negated_condition])
	a.nodes[int(negation)].op = .not
	negated_then := a.add(.block)
	negated_else := lexical_parent_cache_children(mut a, .block, [negated_else_value])
	negated_if := lexical_parent_cache_children(mut a, .if_expr, [negation, negated_then, negated_else])
	outer_body := lexical_parent_cache_children(mut a, .block, [if_node, loop, negated_if])
	lexical_parent_cache_children(mut a, .fn_decl, [outer_body])
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	for cached in [true, true, false, true] {
		tc.cache_lexical_parents = cached
		assert tc.lexical_smartcast_type_in_parents(then_value, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(else_value, 'value', false) == none
		assert tc.lexical_smartcast_type_in_parents(negated_else_value, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(loop_value, 'value', false)? == Type(String{})
		assert tc.lexical_smartcast_type_in_parents(then_value, 'value', true) == none
	}
	parent, child, depth := tc.lexical_parent_link(then_value)
	assert parent == if_node
	assert child == then_body
	assert depth == 82
}

fn test_lexical_parent_cache_rechecks_condition_and_preceding_writes() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	lhs := a.add_val(.ident, 'value')
	rhs := a.add_val(.int_literal, '1')
	write := lexical_parent_cache_children(mut a, .block, [lhs, rhs])
	body := lexical_parent_cache_children(mut a, .block, [write, value])
	cond := lexical_parent_cache_condition(mut a, 'value', 'int')
	if_node := lexical_parent_cache_children(mut a, .if_expr, [cond, body])
	lexical_parent_cache_children(mut a, .fn_decl, [if_node])
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false)? == Type(int_)
	// Neither the type result nor write analysis is stored in the topology memo.
	a.nodes[int(cond)].value = 'string'
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false)? == Type(String{})
	a.nodes[int(write)].kind = .assign
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false) == none
	tc.cache_lexical_parents = false
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false) == none
	// Rewriting an ordinary ancestor into a function boundary invalidates links,
	// even when no body-local resolve memo was armed.
	a.nodes[int(write)].kind = .block
	tc.cache_lexical_parents = true
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false)? == Type(String{})
	a.nodes[int(body)].kind = .fn_literal
	tc.invalidate_checked_expr_type(int(body))
	assert tc.lexical_smartcast_type_in_parents(value, 'value', false) == none
}

fn test_lexical_parent_cache_forks_own_slots_and_phase_resets_drop_storage() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	parent := lexical_parent_cache_children(mut a, .fn_literal, [value])
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	linked, _, _ := tc.lexical_parent_link(value)
	assert linked == parent
	mut forked := tc.fork_program_view(&a, map[int][]SymbolId{})
	assert isnil(forked.lexical_parent_memo)
	fork_parent, _, _ := forked.lexical_parent_link(value)
	assert fork_parent == parent
	assert voidptr(forked.lexical_parent_memo) != voidptr(tc.lexical_parent_memo)
	fork_generation := forked.lexical_parent_memo.generation
	tc.invalidate_lexical_parent_memo()
	assert forked.lexical_parent_memo.generation == fork_generation
	tc.set_fresh_type_cache(true)
	assert isnil(tc.lexical_parent_memo)
	tc.lexical_parent_link(value)
	tc.reset_body_resolve_memo()
	assert isnil(tc.lexical_parent_memo)
	forked.set_fresh_type_cache_based_on(&tc, true)
	assert isnil(forked.lexical_parent_memo)
}

fn test_loop_narrowing_resolves_assignment_rhs_before_its_write() {
	mut a := flat.FlatAst.new()
	before := a.add_val(.ident, 'value')
	lhs := a.add_val(.ident, 'value')
	rhs_value := a.add_val(.ident, 'value')
	one := a.add_val(.int_literal, '1')
	rhs := lexical_parent_cache_children(mut a, .infix, [rhs_value, one])
	a.nodes[int(rhs)].op = .plus
	write := lexical_parent_cache_children(mut a, .assign, [lhs, rhs])
	a.nodes[int(write)].op = .assign
	after_int := a.add_val(.ident, 'value')
	other_lhs := a.add_val(.ident, 'value')
	other_rhs := a.add_val(.string_literal, 'changed')
	other_write := lexical_parent_cache_children(mut a, .assign, [other_lhs, other_rhs])
	a.nodes[int(other_write)].op = .assign
	after_string := a.add_val(.ident, 'value')
	nested := lexical_parent_cache_children(mut a, .block, [other_write, after_string])
	cond := lexical_parent_cache_condition(mut a, 'value', 'int')
	init := a.add(.empty)
	post := a.add(.empty)
	loop := lexical_parent_cache_children(mut a, .for_stmt, [init, cond, post, before, write,
		after_int, nested])
	lexical_parent_cache_children(mut a, .fn_decl, [loop])
	for cached in [false, true] {
		mut tc := TypeChecker.new(&a)
		tc.cache_lexical_parents = cached
		tc.build_node_indexes(&a)
		tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
		sum := Type(SumType{ name_id: flat.source_type_id('Value') })
		tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', sum)
		tc.remember_expr_type(lhs, sum)
		tc.remember_expr_type(other_lhs, sum)
		assert tc.lexical_smartcast_type_in_parents(before, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(rhs_value, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(after_int, 'value', false)? == Type(int_)
		assert tc.lexical_smartcast_type_in_parents(after_string, 'value', false) == none
	}
}

fn test_lexical_parent_cache_matches_uncached_reachability_and_diagnostics() {
	path := os.join_path(os.vtmp_dir(), 'v3_lexical_parent_differential_${os.getpid()}.v')
	os.write_file(path, 'module main
struct First { value int }
struct Second { value string }
type Value = First | Second
fn (item First) leaf() int { return item.value }
fn inspect(value Value) int {
 if value is First {
  if true { return value.leaf() }
 } else { return 0 }
 return 1
}
fn loop(value Value) {
 for value is First { _ := value.leaf(); break }
}
fn main() {
 value := Value(First{})
 _ := inspect(value)
 loop(value)
 unknown_symbol()
}
')!
	defer { os.rm(path) or {} }
	mut expected_names := []string{}
	mut expected_errors := []TypeError{}
	for cached in [false, true, true] {
		mut p := parser.Parser.new(pref.new_preferences())
		mut a := p.parse_file(path)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := TypeChecker.new(a)
		tc.cache_lexical_parents = cached
		tc.diagnose_unknown_calls = true
		tc.diagnostic_files[path] = true
		tc.collect(a)
		tc.collect_selected_file_called_fns()
		mut actual_names := tc.selected_file_called_fns.keys()
		actual_names.sort()
		assert actual_names.len >= 3, actual_names.str()
		tc.check_semantics_opt(false)
		assert tc.errors.any(it.msg.contains('unknown function') && it.msg.contains('unknown_symbol')), tc.errors.str()
		if !cached {
			expected_names = actual_names.clone()
			expected_errors = tc.errors.clone()
		} else {
			assert actual_names == expected_names
			assert tc.errors == expected_errors
			assert !isnil(tc.lexical_parent_memo)
		}
	}
}

fn lexical_smartcast_cache_worker(tc &TypeChecker, start chan bool, idx int) {
	_ := <-start
	for _ in 0 .. 10000 {
		tc.remember_lexical_smartcast_miss(idx)
		assert tc.has_lexical_smartcast_miss(idx)
		_ = tc.has_lexical_smartcast_miss(1 - idx)
	}
}

fn test_lexical_smartcast_misses_support_concurrent_checker_views() {
	tc := &TypeChecker{
		lexical_smartcast_misses: []bool{len: 2}
	}
	assert !tc.has_lexical_smartcast_miss(0)
	assert !tc.has_lexical_smartcast_miss(2)
	start := chan bool{cap: 4}
	mut workers := []thread{}
	for i in 0 .. 4 {
		workers << spawn lexical_smartcast_cache_worker(tc, start, i % 2)
	}
	for _ in 0 .. 4 { start <- true }
	workers.wait()
	assert tc.has_lexical_smartcast_miss(0)
	assert tc.has_lexical_smartcast_miss(1)
}

fn check_contextual_enum_branch_exit(name string, body string) TypeChecker {
	path := os.join_path(os.vtmp_dir(), 'contextual_enum_branch_exit_${name}_${os.getpid()}.v')
	os.write_file(path, 'enum Choice { never auto always }
struct Args { mut: choice Choice }
fn choose(value string, mut args Args) ! {
${body}
}
fn main() {}
') or { panic(err) }
	defer { os.rm(path) or {} }
	mut p := parser.Parser.new(pref.new_preferences())
	a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := TypeChecker.new(a)
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	return tc
}

fn test_contextual_enum_match_skips_returning_branches() {
	for i, exit in ['return', 'return error("unrecognized")'] {
		tc := check_contextual_enum_branch_exit('match_${i}', 'args.choice = match value {
			"never" { .never }
			"always" { .always }
			else { ${exit} }
		}')
		assert tc.errors.len == 0, tc.errors.str()
	}
}

fn test_contextual_enum_if_skips_returning_branches() {
	for i, body in [
		'args.choice = if value == "never" { .never } else { return error("unrecognized") }',
		'args.choice = if value == "never" { return } else { .always }',
	] {
		tc := check_contextual_enum_branch_exit('if_${i}', body)
		assert tc.errors.len == 0, tc.errors.str()
	}
}

fn test_contextual_enum_loop_match_skips_break_and_continue() {
	for i, exit in ['break', 'continue'] {
		tc := check_contextual_enum_branch_exit('loop_${i}', 'for value.len > 0 {
			args.choice = match value {
				"always" { .always }
				else { ${exit} }
			}
			break
		}')
		assert tc.errors.len == 0, tc.errors.str()
	}
}

fn test_contextual_enum_match_still_checks_value_tails() {
	for i, tail in ['.missing', '"invalid"'] {
		tc := check_contextual_enum_branch_exit('invalid_${i}', 'args.choice = match value {
			"never" { .never }
			"always" { ${tail} }
			else { return }
		}')
		assert tc.errors.len > 0, 'case ${i}: ${tc.errors}'
		if i == 0 {
			assert tc.errors.any(it.msg.contains('unknown enum field')), tc.errors.str()
		}
	}
}

fn test_contextual_enum_match_still_checks_return_payloads() {
	tc := check_contextual_enum_branch_exit('invalid_return', 'args.choice = match value {
		"never" { .never }
		else { return "invalid" }
	}')
	assert tc.errors.any(it.kind == .return_mismatch), tc.errors.str()
}

fn match_parent_cache_wrap(mut a flat.FlatAst, kind flat.NodeKind, child flat.NodeId) flat.NodeId {
	start := a.begin_children()
	a.add_child(child)
	return a.add_node(flat.Node{
		kind:           kind
		children_start: start
		children_count: 1
	})
}

fn match_parent_cache_match(mut a flat.FlatAst, subject string, pattern string, body flat.NodeId) flat.NodeId {
	pattern_id := a.add_val(.ident, pattern)
	branch_start := a.begin_children()
	a.add_child(pattern_id)
	a.add_child(body)
	branch := a.add_node(flat.Node{
		kind:           .match_branch
		value:          '1'
		children_start: branch_start
		children_count: 2
	})
	subject_id := a.add_val(.ident, subject)
	start := a.begin_children()
	a.add_child(subject_id)
	a.add_child(branch)
	return a.add_node(flat.Node{
		kind:           .match_stmt
		children_start: start
		children_count: 2
	})
}

fn test_match_parent_cache_keeps_outer_matches_and_function_boundaries() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	inner_body := match_parent_cache_wrap(mut a, .block, value)
	inner := match_parent_cache_match(mut a, 'other', 'string', inner_body)
	closure_value := a.add_val(.ident, 'value')
	closure := match_parent_cache_wrap(mut a, .fn_literal, closure_value)
	body_start := a.begin_children()
	a.add_child(inner)
	a.add_child(closure)
	body := a.add_node(flat.Node{
		kind:           .block
		children_start: body_start
		children_count: 2
	})
	outer := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, outer)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.cur_scope.insert_id(flat.source_type_id('other'), 'other', Type(SumType{ name_id: flat.source_type_id('Value') }))
	for _ in 0 .. 3 {
		tc.arm_body_resolve_memo(0, a.nodes.len - 1)
		assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		assert tc.lexical_match_smartcast_type(closure_value) == none
		// Parent links work even outside a checked body, as in reachability
		// analysis. Disable only the topology memo for the reference walk.
		assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		tc.disarm_body_resolve_memo()
		tc.cache_lexical_parents = false
		assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		assert tc.lexical_match_smartcast_type(closure_value) == none
		tc.cache_lexical_parents = true
	}
}

fn test_match_parent_cache_resolves_types_after_a_cached_topology_miss() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	body := match_parent_cache_wrap(mut a, .block, value)
	match_node := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, match_node)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	assert tc.lexical_match_smartcast_type(value) == none
	// A miss in type resolution is not cached: declaration metadata can acquire
	// a variant while the parsed parent links remain unchanged.
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.type_cache.sum_variant_pattern_entries.clear()
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
}

fn test_match_parent_cache_preserves_the_64_parent_limit_for_shorter_suffixes() {
	for wrappers in [0, 60, 61, 62, 80] {
		mut a := flat.FlatAst.new()
		value := a.add_val(.ident, 'value')
		mut current := value
		mut suffix := value
		for i in 0 .. wrappers {
			current = match_parent_cache_wrap(mut a, .paren, current)
			if i == 19 {
				suffix = current
			}
		}
		body := match_parent_cache_wrap(mut a, .block, current)
		match_node := match_parent_cache_match(mut a, 'value', 'int', body)
		match_parent_cache_wrap(mut a, .fn_decl, match_node)
		mut tc := TypeChecker.new(&a)
		tc.build_node_indexes(&a)
		tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
		tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
		tc.arm_body_resolve_memo(0, a.nodes.len - 1)
		if wrappers <= 61 {
			assert tc.lexical_match_smartcast_type(value)? == Type(int_)
		} else {
			assert tc.lexical_match_smartcast_type(value) == none
		}
		// A long query must preserve the exact distance for its shorter suffixes.
		assert tc.lexical_smartcast_type_in_parents(suffix, 'value', true)? == Type(int_)
		tc.disarm_body_resolve_memo()
		tc.cache_lexical_parents = false
		assert tc.lexical_smartcast_type_in_parents(suffix, 'value', true)? == Type(int_)
	}
}

fn test_match_parent_cache_revalidates_slot_collisions_and_parent_generations() {
	mut a := flat.FlatAst.new()
	first := a.add_val(.ident, 'value')
	first_parent := match_parent_cache_wrap(mut a, .fn_literal, first)
	for a.nodes.len < 2048 {
		a.add(.int_literal)
	}
	second := a.add_val(.ident, 'value')
	second_parent := match_parent_cache_wrap(mut a, .match_branch, second)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	for _ in 0 .. 3 {
		parent, child, depth := tc.lexical_parent_link(first)
		assert child == first
		assert parent == first_parent
		assert depth == 1
		other_parent, other_child, other_depth := tc.lexical_parent_link(second)
		assert other_child == second
		assert other_parent == second_parent
		assert other_depth == 1
	}
	a.nodes[int(first_parent)].kind = .paren
	new_parent := match_parent_cache_wrap(mut a, .fn_literal, first_parent)
	tc.build_node_indexes(&a)
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	parent, child, depth := tc.lexical_parent_link(first)
	assert child == first_parent
	assert parent == new_parent
	assert depth == 2
	// Reusing a long-lived checker after generation rollover must also discard
	// entries left by the first generation of the bounded cache.
	tc.lexical_parent_memo.generations[int(first) & 2047] = 1
	tc.lexical_parent_memo.parents[int(first) & 2047] = first_parent
	tc.lexical_parent_memo.generation = u32(0xffff_ffff)
	tc.invalidate_lexical_parent_memo()
	rolled_parent, rolled_child, rolled_depth := tc.lexical_parent_link(first)
	assert rolled_child == first_parent
	assert rolled_parent == new_parent
	assert rolled_depth == 2
}

fn test_match_parent_cache_refreshes_rewritten_ancestors_without_a_new_body() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	body := match_parent_cache_wrap(mut a, .block, value)
	match_node := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, match_node)
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
	mut memo := tc.body_resolve_memo
	call_generation := memo.call_generation
	call_slot := int(value) & 2047
	memo.call_ids[call_slot] = int(value)
	memo.call_generations[call_slot] = call_generation
	memo.call_infos[call_slot] = CallInfo{ name: 'kept.call' }
	// Keep the same node ids and active body, but turn the intervening block
	// into a function boundary. Refreshing parent metadata invalidates all links.
	a.nodes[int(body)].kind = .fn_literal
	tc.refresh_node_indexes(&a)
	assert memo.call_generation == call_generation
	assert tc.lexical_match_smartcast_type(value) == none
	a.nodes[int(body)].kind = .block
	tc.invalidate_checked_expr_type(int(body))
	assert memo.call_generation == call_generation
	assert memo.call_generations[call_slot] == call_generation
	assert memo.call_infos[call_slot].name == 'kept.call'
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
	tc.disarm_body_resolve_memo()
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
}

fn test_match_parent_cache_rechecks_parents_added_by_prepared_collect() {
	mut a := flat.FlatAst.new()
	value := a.add_val(.ident, 'value')
	mut tc := TypeChecker.new(&a)
	tc.build_node_indexes(&a)
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	tc.cur_scope.insert_id(flat.source_type_id('value'), 'value', Type(SumType{ name_id: flat.source_type_id('Value') }))
	tc.arm_body_resolve_memo(0, a.nodes.len - 1)
	assert tc.lexical_match_smartcast_type(value) == none
	start := a.nodes.len
	body := match_parent_cache_wrap(mut a, .block, value)
	match_node := match_parent_cache_match(mut a, 'value', 'int', body)
	match_parent_cache_wrap(mut a, .fn_decl, match_node)
	// The appended tree assigns a previously parentless node its first parent.
	// Keep the original body generation active, as a prepared client can do.
	tc.extend_node_indexes(&a, start)
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
	tc.disarm_body_resolve_memo()
	assert tc.lexical_match_smartcast_type(value)? == Type(int_)
}

fn test_sum_pattern_cache_keeps_file_imports_and_negative_results_separate() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.sum_types.set(flat.source_type_id('one.Choice'), ['one.Item'])
	tc.sum_types.set(flat.source_type_id('two.Choice'), ['two.Item'])
	tc.cur_module = 'main'
	tc.cur_file = 'one.v'
	tc.register_file_import('dep', 'one')
	tc.cur_file = 'two.v'
	tc.register_file_import('dep', 'two')
	sum_id := flat.source_type_id('dep.Choice')
	one_id := flat.source_type_id('one.Item')
	two_id := flat.source_type_id('two.Item')
	for _ in 0 .. 3 {
		tc.cur_file = 'one.v'
		assert tc.sum_variant_type_for_pattern(sum_id, one_id)? == one_id
		assert tc.sum_variant_type_for_pattern(sum_id, two_id) == none
		tc.cur_file = 'two.v'
		assert tc.sum_variant_type_for_pattern(sum_id, one_id) == none
		assert tc.sum_variant_type_for_pattern(sum_id, two_id)? == two_id
	}
}

fn test_sum_pattern_cache_keeps_module_resolution_separate_in_one_file() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.sum_types.set(flat.source_type_id('one.Choice'), ['one.Item'])
	tc.sum_types.set(flat.source_type_id('two.Choice'), ['two.Item'])
	tc.cur_file = 'shared.v'
	sum_id := flat.source_type_id('Choice')
	pattern_id := flat.source_type_id('Item')
	one_id := flat.source_type_id('one.Item')
	two_id := flat.source_type_id('two.Item')
	for _ in 0 .. 3 {
		tc.cur_module = 'one'
		assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == one_id
		tc.cur_module = 'two'
		assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == two_id
	}
}

fn test_sum_pattern_cache_reuses_many_file_and_module_contexts() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	tc.structs[flat.source_type_id('one.Item')] = []StructField{}
	tc.structs[flat.source_type_id('two.Item')] = []StructField{}
	tc.sum_types.set(flat.source_type_id('one.Choice'), ['one.Item'])
	tc.sum_types.set(flat.source_type_id('two.Choice'), ['two.Item'])
	sum_id := flat.source_type_id('Choice')
	pattern_id := flat.source_type_id('dep.Item')
	one_id := flat.source_type_id('one.Item')
	two_id := flat.source_type_id('two.Item')
	for i in 0 .. 128 {
		tc.cur_file = 'part_${i}.v'
		tc.register_file_import('dep', if i % 2 == 0 { 'one' } else { 'two' })
	}
	// The same source pair resolves differently in every file/module combination.
	// Revisit contexts in reverse order, including cached negative results.
	for _ in 0 .. 3 {
		for i := 127; i >= 0; i-- {
			tc.cur_file = 'part_${i}.v'
			for module_name in ['one', 'two'] {
				tc.cur_module = module_name
				if i % 2 == 0 && module_name == 'one' {
					assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == one_id
				} else if i % 2 == 1 && module_name == 'two' {
					assert tc.sum_variant_type_for_pattern(sum_id, pattern_id)? == two_id
				} else {
					assert tc.sum_variant_type_for_pattern(sum_id, pattern_id) == none
				}
			}
		}
	}
	// Resolution contexts are hashed, rather than accumulating in one pair's scan bucket.
	assert tc.type_cache.sum_variant_pattern_entries.len == 128
	for _, file_entries in tc.type_cache.sum_variant_pattern_entries {
		assert file_entries.modules.len == 2
		for _, module_entries in file_entries.modules {
			assert module_entries.values.len == 1
		}
	}
}

fn test_pointer_walk_continues_after_a_recursive_struct_field() {
	a := flat.FlatAst.new()
	mut tc := TypeChecker.new(&a)
	cycle := Type(Struct{ name_id: flat.source_type_id('Cycle') })
	tc.structs[flat.source_type_id('Cycle')] = [
		StructField{ name: 'next', typ: cycle },
		StructField{ name: 'value', typ: Type(Pointer{ base_type: Type(int_) }) },
	]
	mut visited := map[u32]bool{}
	assert tc.type_contains_pointer(cycle, mut visited)
	tc.structs[flat.source_type_id('Cycle')] = [StructField{ name: 'next', typ: cycle }]
	visited.clear()
	assert !tc.type_contains_pointer(cycle, mut visited)
}

// Code being written is completed where it does not parse yet, as V1 parsed it
// in its VLS mode, and only there: each line keeps what it had before what the
// completion writes, so that the questions about it keep their positions.
fn test_a_dot_without_a_name_gets_one() {
	source := 'module main

import os
import strings

fn main() {
	p := Point{}
	println(p.)
	q := os.
	k := 1
	p.
	mut s := 0
	os.
	strings.new_builder(0)
	x := p.
}
'
	assert vls_complete_source(source) == 'module main

import os
import strings

fn main() {
	p := Point{}
	println(p.vlsmember)
	q := os.vlsmember
	k := 1
	p.vlsmember
	mut s := 0
	os.vlsmember
	strings.new_builder(0)
	x := p.vlsmember
}
'
}

fn test_a_call_left_open_is_closed_before_the_next_statement() {
	source := 'module main

fn main() {
	x := s.all_before_last(
	y := s.all_after(os.
	z := 1
	f(a,
}
'
	assert vls_complete_source(source) == 'module main

fn main() {
	x := s.all_before_last()
	y := s.all_after(os.vlsmember)
	z := 1
	f(a,)
}
'
}

fn test_code_that_parses_is_left_as_it_is() {
	source := 'module main

import math as m

fn main() {
	a := m.
		pi
	b := [1
		2]
	c := f(1,
		2)
	d := strings.
		repeat(`x`, 2)
	e := xs.filter(it > 0).
		map(it * 2)
	g := h(
		mut x
		y: 1
	)
	println(if v := m[k] { v } else { 0 })
	asm amd64 {
		mov rax, [rbx
	}
}
'
	assert vls_complete_source(source) == source
}
