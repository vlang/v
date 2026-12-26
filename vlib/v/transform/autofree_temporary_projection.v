module transform

import v.flat { NodeId, Node }
import v.types

// Find the owner of the whole projection before lowering any intermediate field.
// In particular, `make_row().name.len` only copies the length, not the string.
fn (mut t Transformer) autofree_temporary_projection_root(id flat.NodeId) ?flat.NodeId {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.in_spawn_expr {
		return none
	}
	// Reading the length of a freshly allocated interpolation only copies a scalar.
	// A single borrowed string interpolation must not be freed here.
	node := t.node_value(id)
	if node.kind == .selector && node.value == 'len' && node.children_count == 1 {
		base := t.unwrap_parens(t.first_child(node))
		if t.node_value(base).kind == .string_interp && t.tc.ownership_string_interp_allocates(base) {
			return base
		}
		// A string slice is a new string too.
		if t.is_range_index_expr(base)
			&& t.tc.resolve_type(t.first_child(t.node_value(base))) is types.String {
			return base
		}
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
	mut children := [t.replace_autofree_projection_root(t.first_child(node), root, owner)]
	// The other child of `f()[i]` is the index.
	for i in 1 .. node.children_count {
		children << t.child(node, i)
	}
	return t.copy_node_with_children(node, children)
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

// autofree_operand_is_fresh reports a string, array or map operand that nothing else owns,
// such as `f()` in `f() == s`. The operation only reads it, so it can be freed after that.
fn (mut t Transformer) autofree_operand_is_fresh(id NodeId) bool {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.in_spawn_expr {
		return false
	}
	typ := types.unalias_type(t.tc.resolve_type(id))
	if typ !is types.String && typ !is types.Array && typ !is types.Map { return false }
	spec := t.autofree_generic_return_spec(id, false)
	if t.autofree_call_is_unresolved(id) {
		// Only the `.str()` of a number is known here. Resolving another call again
		// reports the loop variable that `xs.any(...)` makes for `it` as undefined.
		return t.tc.ownership_fresh_argument(id, spec)
			|| (typ is types.String && t.autofree_call_makes_string(t.unwrap_parens(id)))
	}
	if t.tc.ownership_temporary_call_is_fresh(id, spec) { return true }
	return t.tc.ownership_call_result_source_args(id).len == 0
		&& (t.tc.ownership_fresh_argument(id, spec) || t.autofree_receiver_is_fresh(id))
}

fn (t &Transformer) autofree_call_is_unresolved(id NodeId) bool {
	mut call := t.unwrap_parens(id)
	for t.node_value(call).kind == .or_expr && t.node_value(call).children_count > 0 {
		call = t.unwrap_parens(t.first_child(t.node_value(call)))
	}
	return t.node_value(call).kind == .call && t.tc.resolved_call_name(call) == none
}

// Lowering an operand can change its nodes, so the caller finds out if it is fresh first.
fn (mut t Transformer) materialize_autofree_operand(id NodeId, fresh bool, mut drops []NodeId) ?NodeId {
	if !fresh {
		return t.materialize_autofree_projection_borrow(id, mut drops)
	}
	typ := t.tc.resolve_type(id).source_type_id()
	return t.materialize_autofree_temporary(t.transform_expr(id), typ, mut drops)
}

// lower_autofree_membership frees the temporary operands of `in` and `!in`. Only builtin
// comparisons of the elements borrow, as in lower_autofree_projection_comparison.
fn (mut t Transformer) lower_autofree_membership(id NodeId, node Node) ?NodeId {
	left := t.child(node, 0)
	right := t.child(node, 1)
	if t.node_value(right).kind == .range { return none }
	container := types.unalias_type(t.tc.resolve_type(right))
	element := match container {
		types.Array { *container.elem_type }
		types.Map { *container.key_type }
		else { return none }
	}
	if element !is types.String && !autofree_receiver_builtin_scalar(element) { return none }
	free_left := t.tc.resolve_type(left) is types.String && t.autofree_operand_is_fresh(left)
	free_right := t.node_value(right).kind != .array_literal && t.autofree_operand_is_fresh(right)
	if !free_left && !free_right { return none }
	mut drops := []NodeId{}
	mut lhs := left
	if free_left {
		lhs = t.materialize_autofree_operand(left, true, mut drops) or { return none }
	} else if t.node_value(left).kind != .string_literal {
		// The needle is evaluated before the container.
		lhs = t.snapshot_transformed_expr_for_reuse(t.transform_expr_for_type(left, element.source_type_id()), element.source_type_id(), 'autofree_in_left')
	}
	mut rhs := right
	if free_right {
		rhs = t.materialize_autofree_operand(right, true, mut drops) or { return none }
	}
	membership := t.copy_node_with_children(node, [lhs, rhs])
	return t.finish_autofree_call_args(t.transform_in_expr(membership, t.node_value(membership)), flat.source_type_bool, drops)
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
	fresh_left := t.autofree_operand_is_fresh(left)
	fresh_right := t.autofree_operand_is_fresh(right)
	if !fresh_left && !fresh_right && t.autofree_temporary_projection_root(left) == none
		&& t.autofree_temporary_projection_root(right) == none {
		return none
	}
	// A failed assert prints both operands, so they are freed after the assert.
	reported := t.assert_watch.active && t.assert_watch.ids == [int(left), int(right)]!
	// Only builtin comparisons borrow here. An overloaded operator may retain
	// its operands, including operators reached by aggregate equality helpers.
	mut drops := []NodeId{}
	mut lhs := t.materialize_autofree_operand(left, fresh_left, mut drops) or { t.transform_expr(left) }
	if !fresh_left && t.node_value(left).kind != .string_literal {
		lhs = t.snapshot_transformed_expr_for_reuse(lhs, t.node_type(left), 'autofree_compare_left')
	}
	rhs := t.materialize_autofree_operand(right, fresh_right, mut drops) or { t.transform_expr(right) }
	comparison := t.copy_node_with_children(node, [lhs, rhs])
	if reported {
		t.assert_drops << drops
		return t.transform_expr(comparison)
	}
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

// autofree_call_makes_string reports a call of a declared function whose every result is a new
// string or a literal. The body of `xs.any(...)` is a copy that the checker has not resolved, so
// the name comes from the declarations. A local function value with the same name proves nothing.
fn (t &Transformer) autofree_call_makes_string(id NodeId) bool {
	return t.autofree_string_call_name(id) != ''
}

// autofree_string_call_name returns the name of the function for autofree_call_makes_string, or ''.
fn (t &Transformer) autofree_string_call_name(id NodeId) string {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree { return '' }
	node := t.node_value(id)
	if node.kind != .call || node.children_count == 0 { return '' }
	callee := t.first_child_node(node)
	if callee.kind == .ident && t.var_type(callee.value) != 0 { return '' }
	name := t.call_name_for_node(id, node)
	if name != '' && (t.tc.ownership_fn_returns_fresh_string(name)
		|| t.tc.ownership_builtin_returns_fresh_string(name)) {
		return name
	}
	return ''
}

// record_string_operand_call records that the lowered operand `value` calls `name` if the
// checker did not record a function, as in the copied body of `xs.any(...)`. The C backend needs
// it to know that the operand is a new string, which it frees after the concatenation.
// `name` is the autofree_string_call_name of the operand before it was lowered.
fn (mut t Transformer) record_string_operand_call(value NodeId, name string) {
	if name != '' && t.node_value(value).kind == .call && t.tc.resolved_call_name(value) == none {
		t.set_generated_resolved_call(value, name)
	}
}

// name_fresh_string_operand names the temporary `value` of the string operand `source_id` so that
// the C backend frees it after the concatenation, as it frees a new string that is an inline operand.
fn (mut t Transformer) name_fresh_string_operand(source_id NodeId, value NodeId) NodeId {
	if value == source_id || isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree
		|| t.node_value(t.unwrap_parens(value)).kind != .ident
		|| t.normalize_type_alias(t.node_type(value)) != flat.source_type_string {
		return value
	}
	// Do not resolve the operand again: that reports a loop variable in it as undefined.
	source := t.unwrap_parens(source_id)
	node := t.node_value(source)
	fresh := match node.kind {
		.call { t.autofree_call_makes_string(source) }
		.infix { node.op == .plus }
		.string_interp { t.tc.ownership_string_interp_allocates(source) }
		.index { t.is_range_index_expr(source) }
		else { t.string_interp_part_is_fresh_or_value(source_id) }
	}
	if !fresh { return value }
	name := t.new_temp('interp_owned')
	t.pending_stmts << t.make_decl_assign_typed(name, value, flat.source_type_string)
	return t.make_ident_typed(name, flat.source_type_string)
}

// lower_autofree_string_slice frees the string that `f()[1..]` slices, because the slice is a
// copy. The slice itself belongs to the expression that reads it.
fn (mut t Transformer) lower_autofree_string_slice(id NodeId, node Node) ?NodeId {
	if !t.is_range_index_expr(id) { return none }
	base := t.first_child(node)
	if t.tc.resolve_type(base) !is types.String || !t.autofree_operand_is_fresh(base) {
		return none
	}
	mut drops := []NodeId{}
	owner := t.materialize_autofree_operand(base, true, mut drops) or { return none }
	mut children := [owner]
	for i in 1 .. node.children_count {
		children << t.child(node, i)
	}
	slice := t.copy_node_with_children(node, children)
	return t.finish_autofree_call_args(t.transform_index_storage(slice, t.node_value(slice)), flat.source_type_string, drops)
}

// autofree_loop_container_root returns the call of `for x in f()!.items`. The loop reads one field
// of its result, and all fields are freed after the loop.
fn (mut t Transformer) autofree_loop_container_root(container_id NodeId) ?NodeId {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree { return none }
	return t.tc.ownership_temporary_projection_root(container_id, t.autofree_generic_return_spec(container_id, true))
}
