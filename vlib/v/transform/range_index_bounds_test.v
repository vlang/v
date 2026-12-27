module transform

import v.flat

// range_bounds_test_node appends a node with the given children to a hand-built AST.
fn range_bounds_test_node(mut a flat.FlatAst, kind flat.NodeKind, value string, children []flat.NodeId) flat.NodeId {
	return range_bounds_test_op_node(mut a, kind, .none, value, children)
}

fn range_bounds_test_op_node(mut a flat.FlatAst, kind flat.NodeKind, op flat.Op, value string, children []flat.NodeId) flat.NodeId {
	start := a.children.len
	a.children << children
	return a.add_node(flat.Node{
		kind:           kind
		op:             op
		value:          value
		children_start: i32(start)
		children_count: flat.child_count(children.len)
	})
}

fn test_range_index_name_path_follows_parens_and_fields() {
	mut a := flat.FlatAst.new()
	t := Transformer{
		a: &a
	}
	arr := range_bounds_test_node(mut a, .ident, 'arr', [])
	idx := range_bounds_test_node(mut a, .ident, 'i', [])
	other := range_bounds_test_node(mut a, .ident, 'other', [])
	paren := range_bounds_test_node(mut a, .paren, '', [arr])
	field := range_bounds_test_node(mut a, .selector, 'len', [paren])
	indexed := range_bounds_test_node(mut a, .index, '', [arr, idx])
	assert t.range_index_is_name(arr, 'arr', 'i')
	assert t.range_index_is_name(idx, 'arr', 'i')
	assert !t.range_index_is_name(other, 'arr', 'i')
	assert t.range_index_is_name(paren, 'arr', 'i')
	assert !t.range_index_is_name(field, 'arr', 'i')
	assert t.range_index_is_name_or_field(field, 'arr', 'i')
	assert !t.range_index_is_name(indexed, 'arr', 'i')
	assert !t.range_index_is_name(flat.empty_node, 'arr', 'i')
}

fn test_range_index_root_is_follows_lvalue_wrappers() {
	mut a := flat.FlatAst.new()
	t := Transformer{
		a: &a
	}
	arr := range_bounds_test_node(mut a, .ident, 'arr', [])
	other := range_bounds_test_node(mut a, .ident, 'other', [])
	idx := range_bounds_test_node(mut a, .ident, 'i', [])
	empty_selector := range_bounds_test_node(mut a, .selector, 'field', [])
	sel := range_bounds_test_node(mut a, .selector, 'field', [arr])
	indexed := range_bounds_test_node(mut a, .index, '', [arr, idx])
	paren := range_bounds_test_node(mut a, .paren, '', [arr])
	amp := range_bounds_test_op_node(mut a, .prefix, .amp, '', [arr])
	post := range_bounds_test_op_node(mut a, .postfix, .inc, '', [arr])
	cast := range_bounds_test_node(mut a, .cast_expr, '', [arr])
	as_node := range_bounds_test_node(mut a, .as_expr, '', [arr])
	literal := range_bounds_test_node(mut a, .int_literal, '0', [])
	for id in [arr, sel, indexed, paren, amp, post, cast, as_node] {
		assert t.range_index_root_is(id, 'arr', 'i'), 'node ${id}'
	}
	for id in [other, empty_selector, literal, flat.empty_node] {
		assert !t.range_index_root_is(id, 'arr', 'i'), 'node ${id}'
	}
}

fn test_range_index_body_keeps_bounds_accepts_plain_code() {
	mut a := flat.FlatAst.new()
	t := Transformer{
		a: &a
	}
	literal := range_bounds_test_node(mut a, .int_literal, '1', [])
	other := range_bounds_test_node(mut a, .ident, 'other', [])
	assert t.range_index_body_keeps_bounds(flat.empty_node, 'arr', 'i')
	assert t.range_index_body_keeps_bounds(literal, 'arr', 'i')
	assert t.range_index_body_keeps_bounds(other, 'arr', 'i')
}

fn test_range_index_body_keeps_bounds_rejects_late_or_aliasing_code() {
	mut a := flat.FlatAst.new()
	t := Transformer{
		a: &a
	}
	arr := range_bounds_test_node(mut a, .ident, 'arr', [])
	loop := range_bounds_test_node(mut a, .ident, 'i', [])
	other := range_bounds_test_node(mut a, .ident, 'other', [])
	literal := range_bounds_test_node(mut a, .int_literal, '1', [])
	for kind in [flat.NodeKind.defer_stmt, flat.NodeKind.goto_stmt, flat.NodeKind.label_stmt,
		flat.NodeKind.asm_stmt] {
		late := range_bounds_test_node(mut a, kind, '', [])
		assert !t.range_index_body_keeps_bounds(late, 'arr', 'i'), '${kind}'
	}
	for name in ['arr', 'i'] {
		binding := range_bounds_test_node(mut a, .ident, name, [])
		a.set_node_is_mut(binding, true)
		assert !t.range_index_body_keeps_bounds(binding, 'arr', 'i'), name
	}
	plain := range_bounds_test_node(mut a, .ident, 'arr', [])
	assert t.range_index_body_keeps_bounds(plain, 'arr', 'i')
	amp := range_bounds_test_op_node(mut a, .prefix, .amp, '', [arr])
	amp_other := range_bounds_test_op_node(mut a, .prefix, .amp, '', [other])
	inc := range_bounds_test_op_node(mut a, .postfix, .inc, '', [arr])
	inc_other := range_bounds_test_op_node(mut a, .postfix, .inc, '', [other])
	append := range_bounds_test_op_node(mut a, .infix, .left_shift, '', [arr, literal])
	append_other := range_bounds_test_op_node(mut a, .infix, .left_shift, '', [other, literal])
	assign := range_bounds_test_node(mut a, .assign, '', [arr, literal])
	assign_other := range_bounds_test_node(mut a, .assign, '', [other, literal])
	decl := range_bounds_test_node(mut a, .decl_assign, '', [arr, literal])
	selector_assign := range_bounds_test_node(mut a, .selector_assign, '', [arr, literal])
	index_assign := range_bounds_test_node(mut a, .index_assign, '', [arr, other, literal])
	for id in [amp, inc, append, assign, decl, selector_assign, index_assign] {
		assert !t.range_index_body_keeps_bounds(id, 'arr', 'i'), 'node ${id}'
	}
	for id in [amp_other, inc_other, append_other, assign_other] {
		assert t.range_index_body_keeps_bounds(id, 'arr', 'i'), 'node ${id}'
	}
	for_in := range_bounds_test_node(mut a, .for_in_stmt, '', [arr, other])
	for_in_other := range_bounds_test_node(mut a, .for_in_stmt, '', [other, arr])
	assert !t.range_index_body_keeps_bounds(for_in, 'arr', 'i')
	assert !t.range_index_body_keeps_bounds(for_in_other, 'arr', 'i')
	param := range_bounds_test_node(mut a, .param, 'arr', [])
	param_other := range_bounds_test_node(mut a, .param, 'other', [])
	assert !t.range_index_body_keeps_bounds(param, 'arr', 'i')
	assert t.range_index_body_keeps_bounds(param_other, 'arr', 'i')
	lambda := range_bounds_test_node(mut a, .lambda_expr, '', [arr, literal])
	lambda_other := range_bounds_test_node(mut a, .lambda_expr, '', [other, literal])
	assert !t.range_index_body_keeps_bounds(lambda, 'arr', 'i')
	assert t.range_index_body_keeps_bounds(lambda_other, 'arr', 'i')
	defer_stmt := range_bounds_test_node(mut a, .defer_stmt, '', [])
	nested := range_bounds_test_node(mut a, .block, '', [literal, defer_stmt])
	assert !t.range_index_body_keeps_bounds(nested, 'arr', 'i')
	loop_read := range_bounds_test_node(mut a, .index, '', [arr, loop])
	assert t.range_index_body_keeps_bounds(loop_read, 'arr', 'i')
}

fn test_mark_in_range_indexes_flags_only_plain_element_reads() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	arr := t.make_ident('arr')
	i := t.make_ident('i')
	j := t.make_ident('j')
	plain := range_bounds_test_node(mut a, .index, '', [arr, i])
	range := range_bounds_test_node(mut a, .index, 'range', [arr, i])
	gated := range_bounds_test_op_node(mut a, .index, .gated_index, '', [arr, i])
	wrong_base := range_bounds_test_node(mut a, .index, '', [j, i])
	wrong_index := range_bounds_test_node(mut a, .index, '', [arr, j])
	wide := range_bounds_test_node(mut a, .index, '', [arr, i, j])
	t.mark_in_range_indexes(plain, 'arr', 'i')
	assert a.nodes[int(plain)].is_in_range_index()
	for id in [range, gated, wrong_base, wrong_index, wide] {
		t.mark_in_range_indexes(id, 'arr', 'i')
		assert !a.nodes[int(id)].is_in_range_index(), 'node ${id}'
	}
	inner := range_bounds_test_node(mut a, .index, '', [arr, i])
	literal := range_bounds_test_node(mut a, .fn_literal, '', [inner])
	t.mark_in_range_indexes(literal, 'arr', 'i')
	assert !a.nodes[int(inner)].is_in_range_index()
}

fn test_range_index_name_is_global_checks_module_qualified_names() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	assert !t.range_index_name_is_global('arr')
	t.globals.set_id('arr', flat.source_type_int)
	assert t.range_index_name_is_global('arr')
	t.cur_module = 'main'
	t.globals.set_id('main.other', flat.source_type_int)
	assert t.range_index_name_is_global('other')
	assert !t.range_index_name_is_global('local')
}

fn test_range_for_in_len_target_proves_bounds() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('arr', flat.source_type_id('[]int'))
	t.set_var_immutable('arr', true)
	low := t.make_int_literal(0)
	arr := t.make_ident('arr')
	len_selector := t.make_selector(arr, 'len', flat.source_type_int)
	assert (t.range_for_in_len_target(low, len_selector, 'i', [], false) or { '' }) == 'arr'
	assert t.range_for_in_len_target(low, len_selector, 'arr', [], false) == none
	start := t.make_ident('i')
	assert t.range_for_in_len_target(start, len_selector, 'i', [], false) == none
	negative := t.make_int_literal(-1)
	assert t.range_for_in_len_target(negative, len_selector, 'i', [], false) == none
	assert t.range_for_in_len_target(low, arr, 'i', [], false) == none
	t.set_var_immutable('arr', false)
	// A mutable binding without calls in the body is now proven as well.
	assert (t.range_for_in_len_target(low, len_selector, 'i', [], false) or { '' }) == 'arr'
	t.set_var_immutable('arr', true)
	write := range_bounds_test_node(mut a, .assign, '', [t.make_ident('arr'), t.make_int_literal(1)])
	assert t.range_for_in_len_target(low, len_selector, 'i', [write], false) == none
	t.set_var_type('num', flat.source_type_int)
	t.set_var_immutable('num', true)
	num := t.make_ident('num')
	num_len := t.make_selector(num, 'len', flat.source_type_int)
	assert t.range_for_in_len_target(low, num_len, 'i', [], false) == none
	t.set_var_type('arr', flat.source_type_id('[]int'))
	t.cur_fn_is_generic = true
	assert t.range_for_in_len_target(low, len_selector, 'i', [], false) == none
}

fn test_range_for_in_len_target_proves_mutable_bindings() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	t.set_var_type('arr', flat.source_type_id('[]int'))
	t.set_var_immutable('arr', false)
	low := t.make_int_literal(0)
	arr := t.make_ident('arr')
	len_selector := t.make_selector(arr, 'len', flat.source_type_int)
	// No calls in the body: the mutable binding cannot change under the loop.
	assert (t.range_for_in_len_target(low, len_selector, 'i', [], false) or { '' }) == 'arr'
	// Any call could reach the array through an alias taken before the loop.
	call := range_bounds_test_node(mut a, .call, 'f', [arr])
	assert t.range_for_in_len_target(low, len_selector, 'i', [call], false) == none
	spawn_node := range_bounds_test_node(mut a, .spawn_expr, '', [arr])
	assert t.range_for_in_len_target(low, len_selector, 'i', [spawn_node], false) == none
	// A store to another index keeps the read proof off unless stores are allowed.
	index := range_bounds_test_node(mut a, .index, '', [arr, t.make_ident('j')])
	index_store := range_bounds_test_node(mut a, .index_assign, '', [index, t.make_int_literal(1)])
	assert t.range_for_in_len_target(low, len_selector, 'i', [index_store], false) == none
	assert t.range_for_in_len_target(low, len_selector, 'i', [index_store], true) == none
	// A store to exactly `arr[i]` is accepted only by the store pass.
	loop_index := range_bounds_test_node(mut a, .index, '', [arr, t.make_ident('i')])
	loop_store := range_bounds_test_node(mut a, .index_assign, '', [loop_index, t.make_int_literal(1)])
	assert t.range_for_in_len_target(low, len_selector, 'i', [loop_store], false) == none
	assert (t.range_for_in_len_target(low, len_selector, 'i', [loop_store], true) or { '' }) == 'arr'
	// Appending still rejects both passes.
	append := range_bounds_test_op_node(mut a, .infix, .left_shift, '', [arr, t.make_int_literal(1)])
	assert t.range_for_in_len_target(low, len_selector, 'i', [append], true) == none
	// A compound store with a call in the value expression rejects the store pass.
	call_index := range_bounds_test_node(mut a, .index, '', [arr, t.make_ident('i')])
	call_value := range_bounds_test_node(mut a, .call, 'f', [])
	call_store := range_bounds_test_node(mut a, .index_assign, '', [call_index, call_value])
	assert t.range_for_in_len_target(low, len_selector, 'i', [call_store], true) == none
	// Bindings unknown to the transformer are rejected in both passes.
	unknown_arr := t.make_ident('mystery')
	unknown_len := t.make_selector(unknown_arr, 'len', flat.source_type_int)
	assert t.range_for_in_len_target(low, unknown_len, 'i', [], false) == none
	assert t.range_for_in_len_target(low, unknown_len, 'i', [], true) == none
}

fn test_range_index_body_keeps_bounds_mut_rejects_calls() {
	mut a := flat.FlatAst.new()
	mut tc := types.TypeChecker.new(&a)
	mut t := new_transformer(mut a, &tc, map[string]bool{})
	arr := range_bounds_test_node(mut a, .ident, 'arr', [])
	call := range_bounds_test_node(mut a, .call, 'f', [arr])
	assert !t.range_index_body_keeps_bounds_mut(call, 'arr', 'i', false)
	assert !t.range_index_body_keeps_bounds_mut(call, 'arr', 'i', true)
	spawn_node := range_bounds_test_node(mut a, .spawn_expr, '', [arr])
	assert !t.range_index_body_keeps_bounds_mut(spawn_node, 'arr', 'i', false)
}
