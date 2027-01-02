module transform

import v.flat
import v.token
import v.types

fn test_optional_platform_integer_conversion_uses_target_width() {
	original_bits := types.platform_int_bits()
	original_portable := types.platform_int_c_spelling() == types.portable_int_c_type
	defer {
		types.set_platform_int_bits(original_bits)
		if original_portable {
			types.set_portable_platform_int()
		}
	}
	for bits in [32, 64] {
		types.set_platform_int_bits(bits)
		assert optional_integer_conversion_needed('?int', '?i32') == (bits != 32)
		assert optional_integer_conversion_needed('?i32', '?int') == (bits != 32)
		assert optional_integer_conversion_needed('?int', '?i64') == (bits != 64)
		assert optional_integer_conversion_needed('?i64', '?int') == (bits != 64)
		assert optional_integer_conversion_needed('?int', '?u32')
		assert optional_integer_conversion_needed('!int', '!u64')
		types.set_portable_platform_int()
		assert optional_integer_conversion_needed('?int', '?i32')
		assert optional_integer_conversion_needed('!int', '!i64')
	}
}

fn optional_integer_conversion_needed(source string, target string) bool {
	mut a := flat.FlatAst.new()
	value := a.add_node(flat.Node{ kind: .ident, value: 'value', typ: flat.source_type_id(source) })
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	if _, _ := t.option_payload_conversion_types(value, flat.source_type_id(source), flat.source_type_id(target)) {
		return true
	}
	return false
}

fn test_scoped_transform_batches_use_source_cost_for_ordinary_programs() {
	$if !v3_no_parallel ? {
		assert scoped_transform_batch_count(0, 0, 16, false) == 0
		assert scoped_transform_batch_count(1, 1, 16, false) == 1
		assert scoped_transform_batch_count(128, 512, 16, false) == 1
		assert scoped_transform_batch_count(128, 4096, 16, false) == 2
		assert scoped_transform_batch_count(128, 262144, 16, false) == 16
		assert scoped_transform_batch_count(128, 512, 16, true) == 16
		assert scoped_transform_batch_count(3, 512, 16, true) == 3
		assert scoped_transform_batch_count(128, 512, 4, true) == 4
		small := []FnWorkItem{len: 128, init: FnWorkItem{ cost: 3 }}
		assert shared_helper_batch_count(small, false) == 1
		assert shared_helper_batch_count(small, true) == 16
		large := []FnWorkItem{len: 128, init: FnWorkItem{ cost: 2047 }}
		assert shared_helper_batch_count(large, false) == 64
		assert shared_helper_batch_count(large, true) == 64
	}
}

fn test_monomorph_job_count_does_not_start_empty_workers() {
	$if !v3_no_parallel ? {
		assert monomorph_job_count(16, 1) == 1
		assert monomorph_job_count(16, 3) == 3
		assert monomorph_job_count(2, 8) == 2
	}
}

fn test_monomorph_job_limit_caps_large_programs() {
	$if !v3_no_parallel ? {
		assert monomorph_job_limit(12, 499_999, 0) == 8
		assert monomorph_job_limit(12, 500_000, 0) == 8
		assert monomorph_job_limit(1, 500_000, 0) == 1
		assert monomorph_job_limit(12, 500_000, 6) == 6
		assert monomorph_job_limit(4, 500_000, 8) == 4
	}
}

fn test_generated_calls_publish_exact_resolution_except_cgen_intrinsics() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	call_id := t.make_call('main.helper', []flat.NodeId{})
	assert tc.resolved_call_name(call_id)? == 'main.helper'
	intrinsic_id := t.make_call('__v_clone_owned_ierror', []flat.NodeId{})
	assert tc.resolved_call_name(intrinsic_id) == none
}

fn test_forwarded_optional_conversion_propagates_borrowed_clone() {
	payload := types.Type(types.string_)
	option := types.Type(types.OptionType{ base_type: types.new_type_reference(payload) })
	result := types.Type(types.ResultType{ base_type: types.new_type_reference(payload) })
	option_clones := ['string__clone']
	result_clones := ['__v_clone_owned_ierror', 'string__clone']
	assert forwarded_wrapper_clone_calls(option, true) == option_clones
	assert forwarded_wrapper_clone_calls(result, true) == result_clones
	assert forwarded_wrapper_clone_calls(option, false) == []string{}
	assert forwarded_wrapper_clone_calls(result, false) == []string{}
}

fn forwarded_wrapper_clone_calls(wrapper types.Type, clone_borrowed bool) []string {
	mut a := flat.FlatAst.new()
	source := a.add_node(flat.Node{
		kind:  .ident
		value: 'source'
		typ:   wrapper.source_type_id()
	})
	mut tc := types.TypeChecker.new(&a)
	tc.interface_names[flat.source_type_id('IError')] = true
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('source', wrapper.source_type_id())
	payload := types.Type(types.string_)
	result := t.convert_forwarded_optional_result(source, wrapper, payload,
		wrapper, wrapper, payload, clone_borrowed)
	assert result != source
	assert t.pending_stmts.len >= 2
	for statement in t.pending_stmts[..t.pending_stmts.len - 1] {
		assert forwarded_wrapper_node_calls(&a, statement) == []string{}
		assert forwarded_wrapper_error_reads(&a, statement) == 0
	}
	branch := a.nodes[int(t.pending_stmts.last())]
	assert branch.kind == .if_expr
	assert branch.children_count == 3
	condition := a.child_node(&branch, 0)
	assert condition.kind == .selector
	assert condition.value == 'ok'
	then_id := a.child(&branch, 1)
	else_id := a.child(&branch, 2)
	then_calls := forwarded_wrapper_node_calls(&a, then_id)
	else_calls := forwarded_wrapper_node_calls(&a, else_id)
	assert then_calls == if clone_borrowed { ['string__clone'] } else { []string{} }
	assert forwarded_wrapper_error_reads(&a, then_id) == 0
	if wrapper is types.ResultType {
		assert forwarded_wrapper_error_reads(&a, else_id) == 1
		assert else_calls == if clone_borrowed {
			['__v_clone_owned_ierror']
		} else {
			[]string{}
		}
	} else {
		assert forwarded_wrapper_error_reads(&a, else_id) == 0
		assert else_calls == []string{}
	}
	mut calls := then_calls.clone()
	calls << else_calls
	calls.sort()
	return calls
}

fn forwarded_wrapper_node_calls(a &flat.FlatAst, id flat.NodeId) []string {
	node := a.nodes[int(id)]
	mut calls := []string{}
	if node.kind == .call && node.children_count > 0 {
		callee := a.child_node(&node, 0)
		if callee.kind == .ident {
			calls << callee.value
		}
	}
	for i in 0 .. int(node.children_count) {
		calls << forwarded_wrapper_node_calls(a, a.child(&node, i))
	}
	return calls
}

fn forwarded_wrapper_error_reads(a &flat.FlatAst, id flat.NodeId) int {
	node := a.nodes[int(id)]
	mut reads := if node.kind == .selector && node.value == 'err' { 1 } else { 0 }
	for i in 0 .. int(node.children_count) {
		reads += forwarded_wrapper_error_reads(a, a.child(&node, i))
	}
	return reads
}

fn test_optional_conversions_guard_error_reads() {
	targets := ['?&string', '!&string', '?Value', '!Value']
	for target in targets {
		check_optional_conversion(target)?
	}
}

fn check_optional_conversion(target string) ? {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.interface_names[flat.source_type_id('IError')] = true
	tc.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.sum_types.set(flat.source_type_id('Value'), ['int', 'string'])
	source_type := target[..1] + 'string'
	t.set_var_type('source', flat.source_type_id(source_type))
	source := t.make_ident('source')
	converted := if target.contains('&') {
		t.transform_optional_value_to_pointer(source, flat.source_type_id(source_type), flat.source_type_id(target), false)?
	} else {
		t.transform_optional_value_to_sum(source, flat.source_type_id(source_type), flat.source_type_id(target))?
	}
	branch_id := if a.nodes[int(converted)].kind == .if_expr {
		converted
	} else {
		t.pending_stmts.last()
	}
	for statement in t.pending_stmts {
		if statement == branch_id {
			continue
		}
		assert forwarded_wrapper_error_reads(&a, statement) == 0
		assert forwarded_wrapper_node_calls(&a, statement) == []string{}
	}
	branch := a.nodes[int(branch_id)]
	assert branch.kind == .if_expr
	assert flat.source_type_name(t.node_type(converted)) == target
	condition := a.child_node(&branch, 0)
	assert condition.kind == .selector
	assert condition.value == 'ok'
	success := a.child(&branch, 1)
	failure := a.child(&branch, 2)
	assert forwarded_wrapper_error_reads(&a, success) == 0
	assert forwarded_wrapper_error_reads(&a, failure) == int(target.starts_with('!'))
	assert forwarded_wrapper_node_calls(&a, failure) == []string{}
}

fn test_optional_conversion_keeps_payload_statements_in_success_branch() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.interface_names[flat.source_type_id('IError')] = true
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('source', flat.source_type_id('!string'))
	source := t.make_ident('source')
	before := t.make_expr_stmt(t.make_call_typed('before', [], flat.source_type_void))
	convert := t.make_expr_stmt(t.make_call_typed('convert', [], flat.source_type_void))
	t.pending_stmts << before
	t.pending_stmts << convert
	value := t.make_selector(source, 'value', flat.source_type_string)
	converted := t.make_optional_conversion(source, value, flat.source_type_id('!string'), 1)
	assert t.pending_stmts == [before]
	branch := a.nodes[int(converted)]
	success := a.child(&branch, 1)
	failure := a.child(&branch, 2)
	assert forwarded_wrapper_node_calls(&a, success) == ['convert']
	assert forwarded_wrapper_node_calls(&a, failure) == []string{}
	assert forwarded_wrapper_error_reads(&a, success) == 0
	assert forwarded_wrapper_error_reads(&a, failure) == 1
}

fn test_collection_const_lookup_ignores_shadowing_local() {
	mut a := flat.FlatAst.new()
	const_id := a.add_node(flat.Node{
		kind: .map_init
	})
	param := a.add_node(flat.Node{
		kind:  .param
		value: 'lookup'
		typ:   flat.source_type_id('map[string]int')
	})
	ident := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	block_start := a.children.len
	a.children << ident
	block := a.add_node(flat.Node{
		kind:           .block
		children_start: block_start
		children_count: 1
	})
	fn_start := a.children.len
	a.children << param
	a.children << block
	a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'shadowed'
		children_start: fn_start
		children_count: 2
	})
	mut tc := types.TypeChecker.new(&a)
	tc.const_exprs['lookup'] = const_id
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.build_source_parent_index()
	assert t.collection_const_expr_for_ident(ident) == none
}

fn test_collection_const_lookup_ignores_stale_transformer_local() {
	mut a := flat.FlatAst.new()
	const_id := a.add_node(flat.Node{
		kind: .map_init
	})
	ident := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	block_start := a.children.len
	a.children << ident
	block := a.add_node(flat.Node{
		kind:           .block
		children_start: block_start
		children_count: 1
	})
	fn_start := a.children.len
	a.children << block
	a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'uses_const'
		children_start: fn_start
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	tc.const_exprs['lookup'] = const_id
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.build_source_parent_index()
	t.set_var_type('lookup', flat.source_type_id('map[string]int'))
	assert t.collection_const_expr_for_ident(ident)? == const_id
}

fn test_collection_const_lookup_recognizes_for_in_bindings_only_in_body() {
	mut a := flat.FlatAst.new()
	const_id := a.add_node(flat.Node{
		kind: .map_init
	})
	empty := a.add_node(flat.Node{
		kind: .empty
	})
	binding := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	container := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	body_ident := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	loop_start := a.children.len
	a.children << empty
	a.children << binding
	a.children << container
	a.children << body_ident
	loop := a.add_node(flat.Node{
		kind:           .for_in_stmt
		value:          '3'
		children_start: loop_start
		children_count: 4
	})
	fn_start := a.children.len
	a.children << loop
	a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'shadowed_in_loop'
		children_start: fn_start
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	tc.const_exprs['lookup'] = const_id
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.build_source_parent_index()

	assert t.collection_const_expr_for_ident(container)? == const_id
	assert t.collection_const_expr_for_ident(body_ident) == none
}

fn test_collection_const_lookup_keeps_if_guard_shadow_out_of_else_branch() {
	mut a := flat.FlatAst.new()
	const_id := a.add_node(flat.Node{
		kind: .map_init
	})
	guard_lhs := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	guard_rhs := a.add_node(flat.Node{
		kind: .call
	})
	guard_start := a.children.len
	a.children << guard_lhs
	a.children << guard_rhs
	guard := a.add_node(flat.Node{
		kind:           .decl_assign
		children_start: guard_start
		children_count: 2
	})
	then_ident := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	then_start := a.children.len
	a.children << then_ident
	then_block := a.add_node(flat.Node{
		kind:           .block
		children_start: then_start
		children_count: 1
	})
	else_ident := a.add_node(flat.Node{
		kind:  .ident
		value: 'lookup'
	})
	else_start := a.children.len
	a.children << else_ident
	else_block := a.add_node(flat.Node{
		kind:           .block
		children_start: else_start
		children_count: 1
	})
	if_start := a.children.len
	a.children << guard
	a.children << then_block
	a.children << else_block
	if_expr := a.add_node(flat.Node{
		kind:           .if_expr
		children_start: if_start
		children_count: 3
	})
	fn_start := a.children.len
	a.children << if_expr
	a.add_node(flat.Node{
		kind:           .fn_decl
		value:          'guarded_lookup'
		children_start: fn_start
		children_count: 1
	})
	mut tc := types.TypeChecker.new(&a)
	tc.const_exprs['lookup'] = const_id
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.build_source_parent_index()

	assert t.collection_const_expr_for_ident(then_ident) == none
	assert t.collection_const_expr_for_ident(else_ident)? == const_id
}

fn test_deferred_worker_node_clone_preserves_skip_ownership_drops() {
	$if !v3_no_parallel ? {
		mut t := Transformer{
			deferred_base_writes:  [
				DeferredBaseWrite{
					idx:  7
					kind: 2
					node: flat.Node{
						kind:  .for_stmt
						flags: flat.node_flag_skip_ownership_drops
					}
				},
			]
			scoped_promoted_texts: map[string]string{}
		}
		t.clone_deferred_worker_writes_from(0)
		cloned := t.deferred_base_writes[0].node
		assert cloned.kind == .for_stmt
		assert cloned.skip_ownership_drops()
	}
}

fn test_merge_worker_shifts_private_specialization_metadata() {
	mut a := flat.FlatAst.new()
	base_id := a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'base_specialization'
	})
	a.specialized_fn_nodes[int(base_id)] = true
	a.specialized_fn_modules[int(base_id)] = 'base_module'
	a.specialized_fn_files[int(base_id)] = 'base.v'
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	base_nodes := master.a.nodes.len
	base_children := master.a.children.len

	mut worker_ast := master.clone_ast_base(base_nodes, base_children)
	mut worker_tc := tc.fork_for_parallel_transform(worker_ast)
	mut worker := master.fork_worker(worker_ast, worker_tc)
	assert worker.a.specialized_fn_modules[int(base_id)] == 'base_module'
	worker_id := worker_ast.add_node(flat.Node{
		kind:  .fn_decl
		value: 'worker_specialization'
	})
	worker_ast.specialized_fn_nodes[int(worker_id)] = true
	worker_ast.specialized_fn_modules[int(worker_id)] = 'worker_module'
	worker_ast.specialized_fn_files[int(worker_id)] = 'worker.v'
	assert int(worker_id) == base_nodes
	assert int(worker_id) !in master.a.specialized_fn_nodes

	master.a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'earlier_master_append'
	})
	shifted_id := master.a.nodes.len
	master.merge_worker(worker, []FnWorkItem{}, base_nodes, base_children, false)

	assert master.a.nodes[shifted_id].value == 'worker_specialization'
	assert master.a.specialized_fn_nodes[shifted_id]
	assert master.a.specialized_fn_modules[shifted_id] == 'worker_module'
	assert master.a.specialized_fn_files[shifted_id] == 'worker.v'
	assert int(worker_id) !in master.a.specialized_fn_nodes
	assert master.a.specialized_fn_modules[int(base_id)] == 'base_module'
	assert master.a.specialized_fn_files[int(base_id)] == 'base.v'
}

fn test_merge_worker_signatures_updates_checker_method_suffix_index() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})

	mut worker_ast := master.clone_ast_base(master.a.nodes.len, master.a.children.len)
	mut worker_tc := tc.fork_for_parallel_transform(worker_ast)
	worker_tc.ensure_private_transform_signatures()
	worker_tc.fn_ret_types['widgets.Box.open'] = types.Type(types.bool_)
	params := [types.Type(types.int_)]
	worker_tc.register_generated_fn_param_types('widgets.Box.open', params)
	worker := master.fork_worker(worker_ast, worker_tc)

	assert 'widgets.Box.open' !in master.tc.fn_ret_types
	assert 'widgets.Box.open' !in master.tc.fn_param_types
	assert !master.tc.has_receiver_method_suffix('Box.open')
	assert (worker.tc.receiver_method_suffix('Box.open') or { '' }) == 'widgets.Box.open'
	master.merge_worker_signatures(worker)

	assert master.tc.fn_param_types_for_name('widgets.Box.open') == params
	assert (master.tc.receiver_method_suffix('Box.open') or { '' }) == 'widgets.Box.open'
	assert master.tc.fn_param_types_for_name('Box.open') == params
	assert master.tc.fn_param_types_for_name('open') == params
}

fn test_parallel_master_detaches_metadata_maps_before_writing() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	master.fn_ret_types.set_id('main.base', flat.source_type_int)
	tc.fn_param_types['main.base'] = [types.Type(types.int_)]
	master.structs[flat.source_type_id('main.Base')] = StructInfo{
		name: flat.source_type_id('main.Base')
	}
	tc.structs[flat.source_type_id('main.Base')] = []types.StructField{}

	mut worker_ast := master.clone_ast_base(master.a.nodes.len, master.a.children.len)
	worker_tc := tc.fork_for_parallel_transform(worker_ast)
	worker := master.fork_worker(worker_ast, worker_tc)
	master.mark_parallel_worker_maps_shared()

	master.set_fn_ret_type('main.master_generated', flat.source_type_bool)
	mut master_tc := unsafe { &types.TypeChecker(voidptr(master.tc)) }
	master_tc.ensure_private_transform_signatures()
	master_tc.register_generated_fn_param_types('main.master_generated', [
		types.Type(types.bool_),
	])

	assert master.fn_ret_types.value_id('main.master_generated') == flat.source_type_bool
	assert !worker.fn_ret_types.contains('main.master_generated')
	assert 'main.master_generated' in master.tc.fn_param_types
	assert 'main.master_generated' !in worker.tc.fn_param_types

	master.add_fn_literal_capture_context('CaptureContext', 'main', []string{}, map[string]u32{})
	assert flat.source_type_id('CaptureContext') in master.structs
	assert flat.source_type_id('CaptureContext') !in worker.structs
	assert flat.source_type_id('CaptureContext') in master.tc.structs
	assert flat.source_type_id('CaptureContext') !in worker.tc.structs
}

fn test_transform_ast_clone_preserves_template_metadata() {
	mut a := flat.FlatAst.new()
	a.template_call_sites[7] = token.new_pos(3, 11)
	a.template_actions[7] = 'render_page'
	mut tc := types.TypeChecker.new(&a)
	master := new_transformer(mut a, &tc, map[string]bool{})
	worker_ast := master.clone_ast_base(master.a.nodes.len, master.a.children.len)
	assert worker_ast.template_call_sites[7] == master.a.template_call_sites[7]
	assert worker_ast.template_actions[7] == 'render_page'
}

fn test_transform_worker_records_struct_operators_in_private_map() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	master.used_struct_operator_fns['main.Box.+'] = true

	mut worker_ast := master.clone_ast_base(master.a.nodes.len, master.a.children.len)
	mut worker_tc := tc.fork_for_parallel_transform(worker_ast)
	mut worker := master.fork_worker(worker_ast, worker_tc)
	worker.mark_struct_operator_used_name('main.Point.==')

	assert 'main.Point.==' !in master.used_struct_operator_fns
	master.merge_worker_used_fns(worker)
	assert master.used_struct_operator_fns['main.Box.+']
	assert master.used_struct_operator_fns['main.Point.==']
}

fn test_transform_worker_reads_immutable_used_fn_snapshot() {
	$if !v3_no_parallel ? {
		mut a := flat.FlatAst.new()
		mut tc := types.TypeChecker.new(&a)
		mut master := new_transformer(mut a, &tc, {
			'main': true
		})
		master.retain_worker_results = true
		shared_used_fns := master.used_fns.clone()
		master.used_fns_helper_snapshot = unsafe { &shared_used_fns }

		worker_tc := tc.fork_for_parallel_transform(&a)
		mut worker := master.fork_worker(&a, worker_tc)
		assert worker.used_fn_contains_name('main')
		assert voidptr(worker.used_fns_parent) == voidptr(master.used_fns_helper_snapshot)
		assert isnil(worker.used_fns_root)
		// Inserting into the master's live map must not touch the helper's view.
		master.mark_used_fn_key('master_only')
		assert !worker.used_fn_contains_name('master_only')
		worker.mark_used_fn_key('worker_only')
		assert !master.used_fn_contains_name('worker_only')

		master.merge_worker_used_fns(worker)
		assert master.used_fn_contains_name('worker_only')
	}
}

fn test_skipped_literal_decl_does_not_hide_later_closure() {
	mut a := flat.FlatAst.new()
	a.add_node(flat.Node{
		kind: .fn_literal
	})
	a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'dead'
	})
	a.add_node(flat.Node{
		kind: .fn_literal
	})
	main_idx := int(a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'main'
	}))
	helper_idx := int(a.add_node(flat.Node{
		kind:  .fn_decl
		value: 'helper'
	}))
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, {
		'main':   true
		'helper': true
	})
	t.skip_generics = true
	t.transformed_fns = []bool{len: t.a.nodes.len}

	literal_decls := t.collect_literal_fn_decls(t.a.nodes.len)
	assert literal_decls == [1, main_idx]
	pure := t.transform_serial_then_collect_pure(literal_decls)
	assert t.transformed_fns[main_idx]
	assert !t.transformed_fns[helper_idx]
	assert pure.len == 1
	assert pure[0].fn_idx == helper_idx
}

fn test_parallel_escape_precheck_preserves_candidate_across_local_type_decl() {
	$if !v3_no_parallel ? {
		mut a := flat.FlatAst.new()
		a.nodes = []flat.Node{len: 65536}
		a.nodes[1] = flat.Node{
			kind: .prefix
			op:   .amp
		}
		a.nodes[2] = flat.Node{
			kind:  .struct_decl
			value: 'Local@local@first'
		}
		a.nodes[3] = flat.Node{
			kind:  .fn_decl
			value: 'first'
		}
		a.nodes[4] = flat.Node{
			kind: .prefix
			op:   .amp
		}
		a.nodes[5] = flat.Node{
			kind:  .struct_decl
			value: 'TopLevel'
		}
		a.nodes[6] = flat.Node{
			kind:  .fn_decl
			value: 'second'
		}
		a.ensure_workers(2)
		defer {
			a.close_workers()
		}
		mut tc := types.TypeChecker.new(&a)
		tc.top_level_idx = [i32(0), 2, 3, 5, 6]
		tc.top_level_idx_nodes_len = a.nodes.len
		tc.synthetic_top_level_type_ids = [2]
		mut t := new_transformer(mut a, &tc, map[string]bool{})

		t.collect_literal_fn_decls(t.a.nodes.len)

		assert t.fn_escape_scan_flags[3] == 3
		assert t.fn_escape_scan_flags[6] == 1
	}
}

fn test_parallel_item_range_extends_past_synthetic_type_decls_only() {
	// Cover both the checker's top-level index and the one rebuilt without it.
	for use_checker_index in [true, false] {
		mut a := flat.FlatAst.new()
		a.add_node(flat.Node{ kind: .file, value: 'main.v' })
		first_body := int(a.add_node(flat.Node{ kind: .ident, value: 'before_local' }))
		local_decl := int(a.add_node(flat.Node{ kind: .struct_decl, value: 'Local@local@first' }))
		a.add_node(flat.Node{ kind: .ident, value: 'before_anon' })
		anon_decl := int(a.add_node(flat.Node{ kind: .struct_decl, value: 'AnonStruct_1' }))
		first_fn := int(a.add_node(flat.Node{ kind: .fn_decl, value: 'first' }))
		top_level_decl := int(a.add_node(flat.Node{ kind: .struct_decl, value: 'TopLevel' }))
		second_body := int(a.add_node(flat.Node{ kind: .ident, value: 'after_top_level' }))
		second_fn := int(a.add_node(flat.Node{ kind: .fn_decl, value: 'second' }))
		mut tc := types.TypeChecker.new(&a)
		if use_checker_index {
			tc.top_level_idx = [i32(0), local_decl, anon_decl, first_fn, top_level_decl, second_fn]
			tc.top_level_idx_nodes_len = a.nodes.len
			tc.synthetic_top_level_type_ids = [local_decl, anon_decl]
		}
		mut t := new_transformer(mut a, &tc, {
			'first':  true
			'second': true
		})
		t.transformed_fns = []bool{len: t.a.nodes.len}

		pure := t.transform_serial_then_collect_pure([]int{})

		assert pure.len == 2
		assert pure[0].fn_idx == first_fn
		assert pure[0].range_lo == first_body, 'use_checker_index: ${use_checker_index}'
		assert pure[1].fn_idx == second_fn
		assert pure[1].range_lo == second_body, 'use_checker_index: ${use_checker_index}'
	}
}

fn test_struct_lookup_name_prefers_selected_struct_over_imported_enum_short_name() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('shapes.Lang')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('shapes.Lang')] = 'shapes'
	tc.selective_import_files['main.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('Lang'): [flat.source_type_id('shapes.Lang')]
		}
	}
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.cur_file = 'main.v'
	t.structs[flat.source_type_id('shapes.Lang')] = StructInfo{
		name:   flat.source_type_id('Lang')
		module: 'shapes'
	}
	t.enum_types[flat.source_type_id('Lang')] = ['en']
	t.enum_types[flat.source_type_id('other.Lang')] = ['en']

	assert flat.source_type_name(t.struct_lookup_name(flat.source_type_id('Lang'))) == 'shapes.Lang'
	t.cur_file = 'without_selective_import.v'
	assert flat.source_type_name(t.struct_lookup_name(flat.source_type_id('Lang'))) == ''
}

fn test_struct_lookup_name_resolves_alias_before_imported_enum_short_name() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.type_aliases.set_id(flat.source_type_id('Lang'), flat.source_type_id('Record'))
	tc.type_aliases.set_id(flat.source_type_id('Count'), flat.source_type_id('other.Count'))
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'main'
	t.structs[flat.source_type_id('Record')] = StructInfo{
		name: flat.source_type_id('Record')
	}
	t.enum_types[flat.source_type_id('Lang')] = ['en']
	t.enum_types[flat.source_type_id('other.Lang')] = ['en']
	t.enum_types[flat.source_type_id('Count')] = ['one']
	t.enum_types[flat.source_type_id('other.Count')] = ['one']

	assert flat.source_type_name(t.struct_lookup_name(flat.source_type_id('Lang'))) == 'Record'
	assert flat.source_type_name(t.struct_lookup_name(flat.source_type_id('Count'))) == ''
}

fn test_struct_lookup_name_preserves_builtin_struct_over_imported_enum_short_name() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	tc.structs[flat.source_type_id('SliceIndex')] = []types.StructField{}
	tc.struct_modules[flat.source_type_id('SliceIndex')] = 'builtin'
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.cur_module = 'sample'
	t.cur_file = 'sample.v'
	t.structs[flat.source_type_id('SliceIndex')] = StructInfo{
		name:   flat.source_type_id('SliceIndex')
		module: 'builtin'
	}
	t.enum_types[flat.source_type_id('SliceIndex')] = ['value']
	t.enum_types[flat.source_type_id('other.SliceIndex')] = ['value']

	assert flat.source_type_name(t.struct_lookup_name(flat.source_type_id('SliceIndex'))) == 'SliceIndex'
	t.enum_types[flat.source_type_id('sample.SliceIndex')] = ['local']
	assert flat.source_type_name(t.struct_lookup_name(flat.source_type_id('SliceIndex'))) == ''
	t.enum_types.delete(flat.source_type_id('sample.SliceIndex'))
	tc.selective_import_files['sample.v'] = &types.FileImportInfo{
		selective_imports: {
			flat.source_type_id('SliceIndex'): [flat.source_type_id('other.SliceIndex')]
		}
	}
	assert flat.source_type_name(t.struct_lookup_name(flat.source_type_id('SliceIndex'))) == ''
}

fn test_merge_worker_relocates_allocation_warnings() {
	mut a := flat.FlatAst.new()
	base_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'source_local'
	})
	mut tc := types.TypeChecker.new(&a)
	tc.warn_about_allocs = true
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	base_nodes := master.a.nodes.len
	base_children := master.a.children.len

	mut worker_ast := master.clone_ast_base(base_nodes, base_children)
	mut worker_tc := tc.fork_for_parallel_transform(worker_ast)
	mut worker := master.fork_worker(worker_ast, worker_tc)
	// A local a comptime `$for` expansion made inside the worker, and one of
	// the source's.
	worker_id := worker_ast.add_node(flat.Node{
		kind:  .ident
		value: 'expanded_local'
	})
	decl := flat.Node{
		kind: .decl_assign
	}
	freed_decl := flat.Node{
		kind:  .decl_assign
		flags: flat.node_flag_freed_assignment
	}
	worker.warn_alloc(decl, worker_id, token.Pos{}, 'local of a `@[heap]` struct')
	worker.warn_alloc(freed_decl, worker_id, token.Pos{}, 'local of a `@[heap]` struct')
	worker.warn_alloc(decl, base_id, token.Pos{}, 'local moved to the heap: its address escapes')
	assert worker.alloc_warnings.len == 2

	master.a.add_node(flat.Node{
		kind:  .ident
		value: 'earlier_master_append'
	})
	shifted_id := master.a.nodes.len
	master.merge_worker(worker, []FnWorkItem{}, base_nodes, base_children, false)

	assert master.alloc_warnings.len == 2
	assert int(master.alloc_warnings[0].node) == shifted_id
	assert master.a.nodes[int(master.alloc_warnings[0].node)].value == 'expanded_local'
	assert master.alloc_warnings[1].node == base_id
}

// test_merge_worker_adopts_worker_checker_errors verifies that an error the checker of a worker
// records reaches the master's checker once, at the merged node.
fn test_merge_worker_adopts_worker_checker_errors() {
	mut a := flat.FlatAst.new()
	base_id := a.add_node(flat.Node{
		kind:  .ident
		value: 'source_local'
	})
	mut tc := types.TypeChecker.new(&a)
	tc.record_transform_error(base_id, token.Pos{ offset: 1 }, 'reported by the master')
	mut master := new_transformer(mut a, &tc, map[string]bool{})
	base_nodes := master.a.nodes.len
	base_children := master.a.children.len

	mut worker_ast := master.clone_ast_base(base_nodes, base_children)
	mut worker_tc := tc.fork_for_parallel_transform(worker_ast)
	mut worker := master.fork_worker(worker_ast, worker_tc)
	worker_id := worker_ast.add_node(flat.Node{
		kind:  .ident
		value: 'expanded_local'
	})
	worker_tc.record_transform_error(worker_id, token.Pos{ offset: 2 }, 'reported by the worker')
	worker_tc.record_transform_error(base_id, token.Pos{ offset: 3 }, 'reported by the worker on a source node')
	worker_tc.record_transform_error(base_id, token.Pos{ offset: 1 }, 'reported by the master')

	master.a.add_node(flat.Node{
		kind:  .ident
		value: 'earlier_master_append'
	})
	shifted_id := master.a.nodes.len
	master.merge_worker(worker, []FnWorkItem{}, base_nodes, base_children, false)

	assert tc.errors.map(it.msg) == ['reported by the master', 'reported by the worker',
		'reported by the worker on a source node']
	assert int(tc.errors[1].node) == shifted_id
	assert master.a.nodes[int(tc.errors[1].node)].value == 'expanded_local'
	assert tc.errors[2].node == base_id
}

fn test_deferred_worker_type_write_keeps_identity_through_clone_and_flush() {
	$if !v3_no_parallel ? {
		mut a := flat.FlatAst.new()
		node_id := a.add_node(flat.Node{
			kind:  .ident
			value: 'value'
			typ:   flat.source_type_int
		})
		type_id := flat.source_type_id('[]pkg.Item[T]')
		mut t := Transformer{
			a:                    &a
			deferred_base_writes: [DeferredBaseWrite{
				idx:  int(node_id)
				kind: 0
				typ:  type_id
			}]
		}
		t.clone_deferred_worker_writes_from(0)
		t.flush_deferred_base_writes()
		assert a.nodes[int(node_id)].typ == type_id
		assert a.nodes[int(node_id)].typ_text() == '[]pkg.Item[T]'
		assert t.deferred_base_writes.len == 0
	}
}
