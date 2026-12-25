module types

import v.flat

// ownership_prescan_unsafe_view_returns records the functions with a `return` that gives an
// `unsafe` view of a parameter, such as `return unsafe { u.name }`, or a struct literal with
// such a view in a field. An `unsafe` value is not copied, so the caller can't free the result,
// also if another `return` gives a new value. The new value then leaks, but nothing is freed
// twice. The result does not depend on other functions, so one pass is sufficient.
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
			if tc.ownership_returns_unsafe_view(tc.a.child(&node, i), ret, params) {
				st.unsafe_view_returns[item.name] = true
				break
			}
		}
	}
}

// ownership_returns_unsafe_view reports a `return` under `id` that gives an `unsafe` view of
// one of `params`.
fn (tc &TypeChecker) ownership_returns_unsafe_view(id flat.NodeId, ret Type, params []string) bool {
	if !tc.valid_node_id(id) {
		return false
	}
	node := tc.a.node(id)
	if node.kind in [.param, .fn_decl, .fn_literal, .lambda_expr, .defer_stmt] {
		return false
	}
	if node.kind == .return_stmt && node.children_count == 1
		&& tc.ownership_value_is_unsafe_view(tc.a.child(node, 0), ret, params) {
		return true
	}
	for i in 0 .. node.children_count {
		if tc.ownership_returns_unsafe_view(tc.a.child(node, i), ret, params) {
			return true
		}
	}
	return false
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
				tail_id := tc.branch_tail_expr_id(tc.a.child(node, i))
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
		&& tc.ownership.unsafe_view_returns[tc.ownership_call_name(id)]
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
			return tc.ownership.unsafe_view_returns[info.name]
				&& tc.ownership_default_clone_missing_method(info.return_type) == none
		}
		for i in 0 .. node.children_count {
			pending << tc.a.child(node, i)
		}
	}
	return false
}
