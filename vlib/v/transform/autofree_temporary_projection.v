module transform

import v.flat { NodeId, Node }
import v.types

// Find the owner of the whole projection before lowering any intermediate field.
// In particular, `make_row().name.len` only copies the length, not the string.
fn (mut t Transformer) autofree_temporary_projection_root(id flat.NodeId) ?flat.NodeId {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.in_spawn_expr {
		return none
	}
	root := t.tc.ownership_temporary_projection_root(id, t.autofree_generic_return_spec(id, true)) or { return none }
	value := types.unalias_type(t.tc.resolve_type(id))
	if t.tc.ownership_type_requires_destruction(value)
		&& !t.compiler_default_clone_type_needs_work(value.source_type_id()) {
		return none
	}
	return root
}

fn (mut t Transformer) replace_autofree_projection_root(id NodeId, root NodeId, owner NodeId) NodeId {
	if id == root { return owner }
	node := t.node_value(id)
	child := t.replace_autofree_projection_root(t.first_child(node), root, owner)
	return t.copy_node_with_children(node, [child])
}

fn (mut t Transformer) lower_autofree_temporary_projection(id NodeId) ?NodeId {
	root := t.autofree_temporary_projection_root(id) or { return none }
	owner_type := t.tc.resolve_type(root).source_type_id()
	value_type := t.tc.resolve_type(id).source_type_id()
	owned := t.tc.ownership_type_requires_destruction(t.tc.parse_type(value_type))
	if owned && !t.tc.ownership_expr_is_borrowed_projection(id) {
		// A transient field is borrowed by its enclosing comparison or call. Only
		// a checked storage boundary can acquire the independent field clone.
		return none
	}
	mut drops := []NodeId{}
	owner := t.materialize_autofree_temporary(t.transform_expr(root), owner_type, mut drops)
	projection := t.replace_autofree_projection_root(id, root, owner)
	mut value := t.transform_expr(projection)
	if owned {
		// The selected storage must survive destruction of the complete temporary.
		value = t.make_compiler_default_borrowed_clone_value(value, value_type, true)
	}
	result := t.finish_autofree_call_args(value, value_type, drops)
	return if owned { t.mark_owned_array_storage_value(result, value_type) } else { result }
}

// Keep a temporary alive through a borrowing operation, including an early exit
// while a later operand is being evaluated. The normal path disables the defer.
fn (mut t Transformer) materialize_autofree_temporary(value NodeId, typ u32, mut drops []NodeId) NodeId {
	owner := t.materialize_autofree_call_arg(value, typ, mut drops)
	// A `defer` body cannot contain another `defer`: it would run outside the scope of the
	// temporary. An early exit from an operand there leaks the temporary instead.
	if t.in_defer_body { return owner }
	live := t.new_temp('autofree_live')
	t.pending_stmts << t.make_decl_assign_typed(live, t.make_bool_literal(true), flat.source_type_bool)
	drop := t.make_call_stmt('drop_owned', [owner])
	guard := t.make_if_with_skip_ownership_drops(t.make_ident(live), t.make_block([drop]), t.make_empty())
	body := t.make_block([guard])
	t.pending_stmts << t.add_unary(body, Node{ kind: .defer_stmt })
	drops << t.make_assign(t.make_ident(live), t.make_bool_literal(false))
	return owner
}

fn (mut t Transformer) materialize_autofree_projection_borrow(id NodeId, mut drops []NodeId) ?NodeId {
	root := t.autofree_temporary_projection_root(id) or { return none }
	typ := t.tc.resolve_type(root).source_type_id()
	owner := t.materialize_autofree_temporary(t.transform_expr(root), typ, mut drops)
	return t.transform_expr(t.replace_autofree_projection_root(id, root, owner))
}

fn (mut t Transformer) lower_autofree_projection_comparison(id NodeId, node Node) ?NodeId {
	if node.children_count != 2 || node.op !in [.eq, .ne, .lt, .gt, .le, .ge] { return none }
	left, right := t.operands(node)
	for operand in [left, right] {
		match t.tc.resolve_type(operand) {
			types.String, types.Primitive, types.Char, types.Rune, types.ISize, types.USize {}
			else { return none }
		}
	}
	if t.autofree_temporary_projection_root(left) == none
		&& t.autofree_temporary_projection_root(right) == none {
		return none
	}
	// Only builtin comparisons borrow here. An overloaded operator may retain
	// its operands, including operators reached by aggregate equality helpers.
	mut drops := []NodeId{}
	mut lhs := t.materialize_autofree_projection_borrow(left, mut drops) or { t.transform_expr(left) }
	lhs = t.snapshot_transformed_expr_for_reuse(lhs, t.node_type(left), 'autofree_compare_left')
	rhs := t.materialize_autofree_projection_borrow(right, mut drops) or { t.transform_expr(right) }
	comparison := t.copy_node_with_children(node, [lhs, rhs])
	return t.finish_autofree_call_args(t.transform_expr(comparison), t.node_type(id), drops)
}

// lower_autofree_struct_operator frees the temporary operands of a struct operator, such as
// `a * b` in `a * b + c`. The operator must be proven to only read both operands.
fn (mut t Transformer) lower_autofree_struct_operator(id NodeId, node Node) ?NodeId {
	if t.cur_fn_manualfree || t.in_spawn_expr || node.children_count != 2 { return none }
	left, right := t.operands(node)
	// A failed assert prints both operands, so they must stay valid after the comparison.
	if t.assert_watch.active && t.assert_watch.ids == [int(left), int(right)]! { return none }
	typ := t.tc.resolve_type(left)
	if typ !is types.Struct || !t.tc.ownership_type_requires_destruction(typ)
		|| t.tc.resolve_type(right).source_type_id() != typ.source_type_id() {
		return none
	}
	free_left := t.autofree_struct_operand_is_fresh(left)
	free_right := t.autofree_struct_operand_is_fresh(right)
	if !free_left && !free_right { return none }
	info := t.struct_operator_call_info_for_operand(typ.source_type_id(), node.op, false) or { return none }
	params := t.tc.fn_param_types[info.name] or { return none }
	if params.len != 2 { return none }
	for i, param in params {
		if param.source_type_id() != typ.source_type_id()
			|| !t.tc.ownership_parameter_borrows_temporary(info.name, i, param, flat.empty_node) {
			return none
		}
	}
	mut drops := []NodeId{}
	mut lhs := t.transform_expr(left)
	if free_left {
		lhs = t.materialize_autofree_temporary(lhs, typ.source_type_id(), mut drops)
	} else if free_right {
		// The left operand is evaluated first.
		lhs = t.snapshot_transformed_expr_for_reuse(lhs, typ.source_type_id(), 'autofree_op_left')
	}
	mut rhs := t.transform_expr(right)
	if free_right {
		rhs = t.materialize_autofree_temporary(rhs, typ.source_type_id(), mut drops)
	}
	operation := t.copy_node_with_children(node, [lhs, rhs])
	return t.finish_autofree_call_args(t.transform_expr(operation), t.node_type(id), drops)
}

fn (mut t Transformer) autofree_struct_operand_is_fresh(id NodeId) bool {
	return t.tc.ownership_fresh_operator_result(id)
		|| (t.node_value(t.unwrap_parens(id)).kind == .call
			&& t.tc.ownership_temporary_call_is_fresh(id, t.autofree_generic_return_spec(id, false)))
}
