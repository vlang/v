module transform

import v.flat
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

fn (mut t Transformer) replace_autofree_projection_root(id flat.NodeId, root flat.NodeId, owner flat.NodeId) flat.NodeId {
	if id == root { return owner }
	node := t.a.nodes[int(id)]
	child := t.replace_autofree_projection_root(t.a.child(&node, 0), root, owner)
	return t.copy_node_with_children(node, [child])
}

fn (mut t Transformer) lower_autofree_temporary_projection(id flat.NodeId) ?flat.NodeId {
	root := t.autofree_temporary_projection_root(id) or { return none }
	owner_type := t.tc.resolve_type(root).source_type_id()
	value_type := t.tc.resolve_type(id).source_type_id()
	owned := t.tc.ownership_type_requires_destruction(t.tc.parse_type(value_type))
	if owned && !t.tc.ownership_expr_is_borrowed_projection(id) {
		// A transient field is borrowed by its enclosing comparison or call. Only
		// a checked storage boundary can acquire the independent field clone.
		return none
	}
	mut drops := []flat.NodeId{}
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
fn (mut t Transformer) materialize_autofree_temporary(value flat.NodeId, typ u32, mut drops []flat.NodeId) flat.NodeId {
	owner := t.materialize_autofree_call_arg(value, typ, mut drops)
	live := t.new_temp('autofree_live')
	t.pending_stmts << t.make_decl_assign_typed(live, t.make_bool_literal(true), flat.source_type_bool)
	drop := t.make_expr_stmt(t.make_call_typed('drop_owned', [owner], flat.source_type_void))
	guard := t.make_if_with_skip_ownership_drops(t.make_ident(live), t.make_block([drop]), t.make_empty())
	body := t.make_block([guard])
	start := t.a.children.len
	t.a.children << body
	t.pending_stmts << t.a.add_node(flat.Node{
		kind:           .defer_stmt
		children_start: start
		children_count: 1
	})
	drops << t.make_assign(t.make_ident(live), t.make_bool_literal(false))
	return owner
}

fn (mut t Transformer) materialize_autofree_projection_borrow(id flat.NodeId, mut drops []flat.NodeId) ?flat.NodeId {
	root := t.autofree_temporary_projection_root(id) or { return none }
	typ := t.tc.resolve_type(root).source_type_id()
	owner := t.materialize_autofree_temporary(t.transform_expr(root), typ, mut drops)
	return t.transform_expr(t.replace_autofree_projection_root(id, root, owner))
}

fn (mut t Transformer) lower_autofree_projection_comparison(id flat.NodeId, node flat.Node) ?flat.NodeId {
	if node.children_count != 2 || node.op !in [.eq, .ne, .lt, .gt, .le, .ge] {
		return none
	}
	left := t.a.child(&node, 0)
	right := t.a.child(&node, 1)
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
	mut drops := []flat.NodeId{}
	mut lhs := t.materialize_autofree_projection_borrow(left, mut drops) or { t.transform_expr(left) }
	lhs = t.snapshot_transformed_expr_for_reuse(lhs, t.node_type(left), 'autofree_compare_left')
	rhs := t.materialize_autofree_projection_borrow(right, mut drops) or { t.transform_expr(right) }
	comparison := t.copy_node_with_children(node, [lhs, rhs])
	return t.finish_autofree_call_args(t.transform_expr(comparison), t.node_type(id), drops)
}
