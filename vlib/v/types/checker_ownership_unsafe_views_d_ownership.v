module types

import v.flat

// ownership_prescan_unsafe_view_returns records the functions with a `return` that gives an
// `unsafe` view of a parameter, such as `return unsafe { u.name }`, or a struct literal with
// such a view in a field. For a plain string, also record which returns are direct views.
// When every other return gives a fresh string the body copies each direct view so its
// caller always receives storage it can release. Pure view returns keep their aliasing.
fn (mut tc TypeChecker) ownership_prescan_unsafe_view_returns(items []OwnershipFnScanItem) {
	if !tc.autofree_mode {
		return
	}
	mut st := tc.ownership_state()
	for item in items {
		node := tc.a.nodes[item.idx]
		if node.typ == 0 || node.typ == flat.source_type_void {
			continue
		}
		mut params := []string{}
		for i in 0 .. node.children_count {
			param := tc.a.child_node(&node, i)
			if param.kind == .param && param.value.len > 0 {
				params << param.value
			}
		}
		if params.len == 0 {
			continue
		}
		tc.cur_file = item.file
		tc.cur_module = item.module
		declared := unalias_type(tc.parse_type(node.typ))
		ret := unalias_type(contextual_payload_type(declared) or { declared })
		if ret !is String && ret !is Struct {
			continue
		}
		for i in 0 .. node.children_count {
			tc.ownership_collect_unsafe_views(tc.a.child(&node, i), item.name, ret, params)
		}
	}
}

fn (st &OwnershipState) returns_borrowed_view(name string) bool {
	return st.unsafe_view_returns[name] && !st.fresh_string_returns[name]
}

fn (mut tc TypeChecker) ownership_collect_unsafe_views(id flat.NodeId, name string, ret Type, params []string) {
	if !tc.valid_node_id(id) {
		return
	}
	node := tc.a.node(id)
	if node.kind in [.param, .fn_decl, .fn_literal, .lambda_expr, .defer_stmt] {
		return
	}
	if node.kind == .return_stmt && node.children_count == 1 {
		expr := tc.a.child(node, 0)
		is_view := if ret is String {
			tc.ownership_record_string_view_branches(expr, params)
		} else {
			tc.ownership_value_is_unsafe_view(expr, ret, params)
		}
		if is_view {
			tc.ownership_state().unsafe_view_returns[name] = true
		}
	}
	for i in 0 .. node.children_count {
		tc.ownership_collect_unsafe_views(tc.a.child(node, i), name, ret, params)
	}
}

// Keep the unsafe block itself as the operand. branch_tail_expr_id ordinarily
// unwraps such a block to the last field or call, losing its view annotation.
fn (tc &TypeChecker) ownership_view_branch_tail(id flat.NodeId) flat.NodeId {
	if !tc.valid_node_id(id) { return flat.empty_node }
	node := tc.a.node(id)
	if node.kind in [.block, .match_branch] && node.children_count > 0 {
		last := tc.a.child(node, node.children_count - 1)
		if tc.a.node(last).kind == .block && tc.a.node(last).value == 'unsafe' {
			return last
		}
	}
	return tc.branch_tail_expr_id(id)
}

// Mark the return and every conditional arm that contributes a borrowed string.
// Only leaf expressions need copying when a sibling branch yields a new string.
fn (mut tc TypeChecker) ownership_record_string_view_branches(expr flat.NodeId, params []string) bool {
	id := tc.ownership_unwrap_expr(expr)
	if !tc.valid_node_id(id) { return false }
	node := tc.a.node(id)
	if node.kind == .block && node.value == 'unsafe'
		&& tc.ownership_reads_param_storage(tc.branch_tail_expr_id(id), params) {
		tc.ownership_state().unsafe_string_views[int(expr)] = true
		return true
	}
	if node.kind !in [.if_expr, .match_stmt] { return false }
	mut found := false
	for i in 1 .. node.children_count {
		tail := tc.ownership_view_branch_tail(tc.a.child(node, i))
		if tc.ownership_record_string_view_branches(tail, params) {
			found = true
		}
	}
	if found { tc.ownership_state().unsafe_string_views[int(expr)] = false }
	return found
}

// A pure view conditional remains borrowed. If it also returns a fresh string,
// each borrowed arm must produce a copy before the caller can own the result.
fn (mut tc TypeChecker) ownership_prescan_view_branches(fn_node flat.Node, expr flat.NodeId, local_types map[string]Type) (bool, bool) {
	id := tc.ownership_unwrap_expr(expr)
	if !tc.valid_node_id(id) { return false, false }
	if direct := tc.ownership.unsafe_string_views[int(expr)] {
		// An instance of a generic function returns the view itself.
		if direct { return false, !tc.ownership_decl_is_generic(fn_node) }
		node := tc.a.node(id)
		mut fresh := false
		for i in 1 .. node.children_count {
			tail := tc.ownership_view_branch_tail(tc.a.child(node, i))
			allocates, known := tc.ownership_prescan_view_branches(fn_node, tail, local_types)
			if !known { return false, false }
			fresh = fresh || allocates
		}
		return fresh, true
	}
	if tc.ownership_prescan_return_carries_no_string(id) { return false, true }
	known := tc.ownership_prescan_expr_makes_string(fn_node, id, local_types)
		|| tc.ownership_fresh_string_conditional(id)
		|| tc.ownership_returns_new_string_local(fn_node, id, local_types)
	return known, known
}

fn (mut tc TypeChecker) ownership_copy_returned_view_branches(expr flat.NodeId) {
	direct := tc.ownership.unsafe_string_views[int(expr)] or { return }
	id := tc.ownership_unwrap_expr(expr)
	if direct {
		mut st := tc.ownership_state()
		st.borrowed_projection_actions[int(expr)] = .clone_value
		st.borrowed_projection_actions[int(id)] = .clone_value
		return
	}
	node := tc.a.node(id)
	for i in 1 .. node.children_count {
		tc.ownership_copy_returned_view_branches(tc.ownership_view_branch_tail(tc.a.child(node, i)))
	}
}

// ownership_value_is_unsafe_view reports a value of the type `typ` that is an `unsafe` view of
// one of `params`, that can be one, or that is a struct literal with one in a field.
fn (tc &TypeChecker) ownership_value_is_unsafe_view(value_id flat.NodeId, typ Type, params []string) bool {
	id := tc.ownership_unwrap_expr(value_id)
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	match node.kind {
		.block {
			return node.value == 'unsafe'
				&& tc.ownership_reads_param_storage(tc.branch_tail_expr_id(id), params)
		}
		.if_expr, .match_stmt {
			for i in 1 .. node.children_count {
				tail_id := tc.ownership_view_branch_tail(tc.a.child(node, i))
				if tail_id != id && tc.ownership_value_is_unsafe_view(tail_id, typ, params) {
					return true
				}
			}
			return false
		}
		.struct_init {
			if typ !is Struct {
				return false
			}
			fields := tc.struct_fields_for_type(typ.source_type_id())
			for i in 0 .. node.children_count {
				init := tc.a.child_node(node, i)
				if init.kind != .field_init || init.children_count == 0 {
					continue
				}
				for idx, field in fields {
					if field.name != init.value && (init.value.len > 0 || idx != i) {
						continue
					}
					field_type := unalias_type(field.typ)
					if tc.ownership_type_requires_destruction(field_type)
						&& tc.ownership_value_is_unsafe_view(tc.a.child(init, 0), field_type, params) {
						return true
					}
				}
			}
			return false
		}
		else {
			return false
		}
	}
}

// ownership_reads_param_storage reports a value that shares the storage of one of `params`: the
// parameter, its field, element or dereference, or a string that `tos` makes over its bytes.
fn (tc &TypeChecker) ownership_reads_param_storage(value_id flat.NodeId, params []string) bool {
	mut id := tc.ownership_unwrap_expr(value_id)
	for tc.valid_node_id(id) {
		node := tc.a.node(id)
		if node.kind == .ident {
			return node.value in params
		}
		if node.children_count == 0 {
			return false
		}
		if node.kind == .call {
			callee := tc.a.child_node(node, 0)
			if node.children_count != 3 || callee.kind != .ident || callee.value != 'tos' {
				return false
			}
			id = tc.ownership_unwrap_expr(tc.a.child(node, 1))
			// `tos(s.str + start, len)` starts inside of the same bytes.
			if tc.valid_node_id(id) && tc.a.node(id).kind == .infix
				&& tc.a.node(id).children_count > 0 {
				id = tc.ownership_unwrap_expr(tc.a.child(tc.a.node(id), 0))
			}
			continue
		}
		// A range makes a new string or array.
		if node.kind != .selector && !(node.kind == .index && node.value != 'range')
			&& !(node.kind == .prefix && node.op == .mul) {
			return false
		}
		id = tc.ownership_unwrap_expr(tc.a.child(node, 0))
	}
	return false
}

// ownership_call_returns_unsafe_view reports a call of a function that can return an `unsafe`
// view of an argument (see ownership_prescan_unsafe_view_returns).
fn (tc &TypeChecker) ownership_call_returns_unsafe_view(id flat.NodeId) bool {
	return tc.autofree_mode && tc.ownership.unsafe_view_returns.len > 0
		&& tc.ownership.returns_borrowed_view(tc.ownership_call_name(id))
}

// ownership_fn_value_call_may_return_view reports a call of a function value, such as a
// callback parameter, that can be a function which returns an `unsafe` view: one with the same
// parameters and the same result.
fn (tc &TypeChecker) ownership_fn_value_call_may_return_view(id flat.NodeId) bool {
	if !tc.autofree_mode || tc.ownership.unsafe_view_returns.len == 0 || !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind != .call || node.children_count == 0 || tc.resolved_call_name(id) != none {
		return false
	}
	// `return get(u)` passes the string on, and its caller does not free it either.
	parent := tc.direct_parent_id(id)
	if tc.valid_node_id(parent) && tc.a.node(parent).kind == .return_stmt {
		return false
	}
	callee := tc.ownership_unwrap_expr(tc.a.child(node, 0))
	if !tc.valid_node_id(callee) || tc.a.node(callee).kind !in [.ident, .selector, .index] {
		return false
	}
	typ := unalias_type(tc.resolve_type(callee))
	if typ !is FnType {
		return false
	}
	for name, returns_view in tc.ownership.unsafe_view_returns {
		if !returns_view || !tc.ownership.returns_borrowed_view(name) {
			continue
		}
		result := tc.fn_ret_types[name] or { continue }
		params := tc.fn_param_types[name] or { continue }
		if params.len == typ.params.len && result.source_type_id() == typ.return_type.source_type_id()
			&& ownership_same_param_types(params, typ.params) {
			return true
		}
	}
	return false
}

fn ownership_same_param_types(a []Type, b []FnParam) bool {
	for i, typ in a {
		if typ.source_type_id() != b[i].typ.source_type_id() { return false }
	}
	return true
}

// ownership_prescan_local_copies_unsafe_view reports a returned local `name` that the function
// being prescanned declares from a call that returns an `unsafe` view. The body check gives
// such a local a copy, which the caller of the function then owns.
fn (mut tc TypeChecker) ownership_prescan_local_copies_unsafe_view(name string, local_types map[string]Type) bool {
	if !tc.autofree_mode || tc.ownership.unsafe_view_returns.len == 0 {
		return false
	}
	mut pending := [flat.NodeId(tc.ownership.return_prescan_decl)]
	for pending.len > 0 {
		id := pending.pop()
		if !tc.valid_node_id(id) {
			continue
		}
		node := tc.a.node(id)
		if node.kind == .decl_assign && node.children_count == 2
			&& tc.a.child_node(node, 0).kind == .ident && tc.a.child_node(node, 0).value == name {
			call := tc.a.node(tc.ownership_unwrap_expr(tc.a.child(node, 1)))
			if call.kind != .call {
				return false
			}
			info := tc.ownership_prescan_call_info(*call, local_types) or { return false }
			return tc.ownership.returns_borrowed_view(info.name)
				&& tc.ownership_default_clone_missing_method(info.return_type) == none
		}
		for i in 0 .. node.children_count {
			pending << tc.a.child(node, i)
		}
	}
	return false
}
