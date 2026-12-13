module transform

import v.flat
import v.token
import v.types

fn test_local_decl_type_before_pos_uses_indexed_same_file_function() {
	mut a := flat.FlatAst.new()
	first_lhs := a.add_node(flat.Node{
		kind:  .ident
		value: 'value'
		typ:   flat.source_type_int
	})
	first_rhs := a.add_node(flat.Node{
		kind:  .int_literal
		value: '1'
		typ:   flat.source_type_int
	})
	first_children := a.children.len
	a.children << first_lhs
	a.children << first_rhs
	a.add_node(flat.Node{
		kind:           .decl_assign
		typ:            flat.source_type_int
		pos:            token.new_pos(1, 20)
		children_start: first_children
		children_count: 2
	})
	a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'first'
		pos:   token.new_pos(1, 10)
	})
	other_lhs := a.add_node(flat.Node{
		kind:  .ident
		value: 'value'
		typ:   flat.source_type_string
	})
	other_rhs := a.add_node(flat.Node{
		kind:  .string_literal
		value: 'other'
		typ:   flat.source_type_string
	})
	other_children := a.children.len
	a.children << other_lhs
	a.children << other_rhs
	a.add_node(flat.Node{
		kind:           .decl_assign
		typ:            flat.source_type_string
		pos:            token.new_pos(2, 80)
		children_start: other_children
		children_count: 2
	})
	a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'other'
		pos:   token.new_pos(2, 10)
	})
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.build_source_parent_index()

	assert t.fn_decl_offsets_by_file[1] == [10]
	assert t.fn_decl_offsets_by_file[2] == [10]
	assert t.local_decl_type_before_pos('value', flat.Node{
		pos: token.new_pos(1, 90)
	})? == flat.source_type_int
}

fn test_comptime_option_unwrap_uses_indexed_alias_and_if_body() {
	mut a := flat.FlatAst.new()
	alias_lhs := a.add_node(flat.Node{
		kind:  .ident
		value: 'value'
	})
	alias_rhs := a.add_node(flat.Node{
		kind:  .ident
		value: 'original'
	})
	alias_children := a.children.len
	a.children << alias_lhs
	a.children << alias_rhs
	a.add_node(flat.Node{
		kind:           .decl_assign
		pos:            token.new_pos(1, 40)
		children_start: alias_children
		children_count: 2
	})
	condition_left := a.add_node(flat.Node{
		kind:  .ident
		value: 'original'
	})
	condition_right := a.add_node(flat.Node{
		kind: .none_expr
	})
	condition_children := a.children.len
	a.children << condition_left
	a.children << condition_right
	condition := a.add_node(flat.Node{
		kind:           .infix
		op:             .ne
		children_start: condition_children
		children_count: 2
	})
	body := a.add_node(flat.Node{
		kind: .block
		pos:  token.new_span(1, 100, 200)
	})
	if_children := a.children.len
	a.children << condition
	a.children << body
	a.add_node(flat.Node{
		kind:           .if_expr
		children_start: if_children
		children_count: 2
	})
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.build_source_parent_index()

	assert t.if_expr_nodes_by_file[1].len == 1
	assert t.comptime_option_unwrapped_local_type('value', flat.Node{
		pos: token.new_pos(1, 150)
	}, FieldMeta{
		is_option:    true
		comptime_typ: flat.source_type_id('?int')
	})? == flat.source_type_int
}

fn test_monomorph_job_limit_keeps_eight_workers_for_large_programs() {
	$if !v3_no_parallel ? {
		assert monomorph_job_limit(12, 500_000, 0) == 8
	}
}

fn test_source_work_matches_transform_scans() {
	mut a := flat.FlatAst.new()
	a.add_val(.module_decl, 'main')
	a.add(.fn_literal)
	a.add(.const_decl)
	a.add_val(.fn_decl, 'plain')
	a.add(.sql_expr)
	a.add(.lambda_expr)
	lhs := a.add_val(.ident, 'local')
	rhs := a.add(.int_literal)
	start := a.begin_children()
	a.add_child(lhs)
	a.add_child(rhs)
	a.add_node(flat.Node{ kind: .decl_assign, children_start: start, children_count: 2 })
	a.add_node(flat.Node{ kind: .if_expr, children_start: start, children_count: 2 })
	a.add_node(flat.Node{ kind: .fn_decl, value: 'nested', pos: token.new_pos(1, 20) })
	mut tc := types.TypeChecker.new(&a)
	tc.building_v_fast = true
	tc.refresh_node_indexes(&a)
	work := tc.source_work(&a) or { panic('missing source work') }
	mut indexed := new_transformer(mut a, tc, map[string]bool{})
	indexed.source_work = &work
	indexed.build_source_parent_index()
	indexed.collect_exclusive_closure_return_fns()
	mut scanned := new_transformer(mut a, tc, map[string]bool{})
	scanned.build_source_parent_index()
	scanned.collect_exclusive_closure_return_fns()
	assert indexed.source_parent_ids == scanned.source_parent_ids
	assert indexed.local_decl_nodes_by_name == scanned.local_decl_nodes_by_name
	assert indexed.fn_decl_offsets_by_file == scanned.fn_decl_offsets_by_file
	assert indexed.if_expr_nodes_by_file == scanned.if_expr_nodes_by_file
	assert indexed.literal_fn_decls == [10]
	assert indexed.literal_fn_decls == scanned.literal_fn_decls
	assert !indexed.sql_tracking_disabled
	for cost in work.functions {
		assert cost.transform == scanned.fn_scan_costs[cost.id]
	}
}
