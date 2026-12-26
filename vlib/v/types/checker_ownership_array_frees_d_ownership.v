module types

import v.flat

// ownership_prepare_array_free records `rows.free()` of a local array when it can drop the
// elements also if `rows` was sliced before. A slice marks the buffer as shared for good, and
// `free()` then keeps the elements, because a value that was read from the array can still share
// one. This accepts only a function where each use of `rows` is one of a few known forms that
// cannot share an element. With any other use the elements leak, but nothing uses freed memory.
fn (mut tc TypeChecker) ownership_prepare_array_free(id flat.NodeId, node flat.Node) {
	if node.children_count != 1 { return }
	callee_id := tc.a.child(&node, 0)
	callee := tc.a.node(callee_id)
	if callee.kind != .selector || callee.value != 'free' || callee.children_count != 1 { return }
	base_id := tc.ownership_unwrap_expr(tc.a.child(callee, 0))
	base := tc.a.node(base_id)
	if base.kind != .ident { return }
	typ := tc.cached_expr_type(base_id) or { return }
	// A handwritten clone() method can share the storage that it should copy.
	if typ !is Array || !tc.ownership_copy_can_be_dropped((typ as Array).elem_type) { return }
	mut fn_id := tc.direct_parent_id(id)
	for tc.valid_node_id(fn_id) && tc.a.node(fn_id).kind != .fn_decl {
		fn_id = tc.direct_parent_id(fn_id)
	}
	// The checker sees only `T` in a generic body, so it does not mark the reads that need a copy.
	if tc.valid_node_id(fn_id) && tc.infer_decl_generic_param_ids(*tc.a.node(fn_id)).len == 0
		&& tc.ownership_array_uses_share_nothing(fn_id, base.value, false) {
		tc.ownership.sliced_array_frees[int(callee_id)] = true
	}
}

// ownership_array_free_drops_sliced_elements reports whether `callee_id`, the `rows.free` of a
// call, drops the elements also when `rows` was sliced before.
pub fn (tc &TypeChecker) ownership_array_free_drops_sliced_elements(callee_id flat.NodeId) bool {
	return tc.ownership != unsafe { nil } && tc.ownership.sliced_array_frees[int(callee_id)]
}

// ownership_array_uses_share_nothing checks all uses in `fn_id` of a local array, or of a local
// slice of it (`is_alias`). It does not depend on the order of the statements.
fn (mut tc TypeChecker) ownership_array_uses_share_nothing(fn_id flat.NodeId, name string, is_alias bool) bool {
	mut decls := 0
	return tc.ownership_array_use_shares_nothing(fn_id, fn_id, name, is_alias, mut decls)
		&& decls == 1
}

// ownership_array_use_shares_nothing checks each mention of `name` in `id`: an array, a slice of
// it or an element that a loop reads. `decls` counts the declarations of `name`.
fn (mut tc TypeChecker) ownership_array_use_shares_nothing(id flat.NodeId, fn_id flat.NodeId, name string, is_alias bool, mut decls int) bool {
	if !tc.ownership_expr_mentions_name(id, name) { return true }
	node := tc.a.nodes[int(id)]
	match node.kind {
		.fn_decl, .block, .expr_stmt, .paren, .defer_stmt, .for_stmt, .if_expr, .match_stmt,
		.match_branch, .assert_stmt, .postfix, .cast_expr, .struct_init, .field_init,
		.string_interp, .range {
		}
		.selector, .index {
			return tc.ownership_array_read_is_scalar(id, fn_id, name)
		}
		.prefix {
			if node.op == .amp { return false }
		}
		.return_stmt {
			if node.children_count == 1
				&& tc.ownership_array_read_is_copied(tc.a.child(&node, 0), fn_id, name) {
				return true
			}
		}
		.decl_assign, .assign {
			if node.children_count != 2 { return false }
			target := tc.a.child(&node, 0)
			value := tc.a.child(&node, 1)
			if tc.ownership_expr_names_local(target, name) {
				if node.kind == .decl_assign {
					decls++
					// A static local keeps its value for the next call.
					if node.value != '' { return false }
					if is_alias { return !tc.ownership_expr_mentions_name(value, name) }
				} else if is_alias || node.op != .assign {
					return false
				}
				return tc.ownership_array_gets_own_value(value, name)
			}
			// The guard of an `if` shares the element that it reads.
			parent := tc.direct_parent_id(id)
			if tc.a.node(target).kind == .ident && tc.valid_node_id(parent)
				&& tc.a.node(parent).kind != .if_expr {
				if tc.ownership_array_read_is_copied(value, fn_id, name) { return true }
				if node.kind == .decl_assign && node.value == '' && !is_alias
					&& tc.ownership_array_slice_base(value, fn_id, name) {
					return tc.ownership_array_uses_share_nothing(fn_id, tc.a.node(target).value,
						true)
				}
			}
		}
		.infix {
			if node.op == .left_shift && node.children_count == 2 {
				target := tc.a.child(&node, 0)
				value := tc.a.child(&node, 1)
				if tc.ownership_expr_names_local(target, name) {
					return !is_alias && tc.ownership_array_gets_own_value(value, name)
				}
				if tc.ownership_array_read_is_copied(value, fn_id, name) {
					return tc.ownership_array_use_shares_nothing(target, fn_id, name, is_alias, mut
						decls)
				}
			}
		}
		.call {
			callee := tc.a.child_node(&node, 0)
			if node.children_count == 1 && callee.kind == .selector && callee.children_count == 1 {
				base := tc.a.child(callee, 0)
				if tc.resolve_type(base) is Array {
					if callee.value == 'free' && tc.ownership_expr_names_local(base, name) {
						return true
					}
					if callee.value == 'clone' && tc.ownership_array_slice_base(base, fn_id, name) {
						return true
					}
				}
			}
		}
		.for_in_stmt {
			if node.value == '3' && node.children_count > 2
				&& tc.ownership_array_slice_base(tc.a.child(&node, 2), fn_id, name) {
				if node.op == .amp { return false }
				value_index := if tc.a.child_node(&node, 1).kind == .empty { 0 } else { 1 }
				element := tc.a.child_node(&node, value_index)
				if element.kind != .ident || element.value == name { return false }
				for i in 3 .. node.children_count {
					stmt := tc.a.child(&node, i)
					mut element_decls := 0
					if !tc.ownership_array_use_shares_nothing(stmt, fn_id, name, is_alias, mut decls)
						|| !tc.ownership_array_use_shares_nothing(stmt, fn_id, element.value, true, mut
							element_decls) {
						return false
					}
				}
				return true
			}
		}
		else {
			return false
		}
	}
	for i in 0 .. node.children_count {
		if !tc.ownership_array_use_shares_nothing(tc.a.child(&node, i), fn_id, name, is_alias, mut
			decls) {
			return false
		}
	}
	return true
}

// ownership_array_gets_own_value reports that `value`, which the array `name` gets as its new
// value or as an element, shares nothing with another value.
fn (mut tc TypeChecker) ownership_array_gets_own_value(value flat.NodeId, name string) bool {
	return !tc.ownership_expr_mentions_name(value, name)
		&& tc.ownership_value_has_independent_storage(value, tc.resolve_type(value).source_type_id(), []flat.NodeId{}, 0)
}

// ownership_array_slice_base reports `name`, `name[a..b]` or a slice of such a slice.
fn (mut tc TypeChecker) ownership_array_slice_base(id flat.NodeId, fn_id flat.NodeId, name string) bool {
	clean_id := tc.ownership_unwrap_expr(id)
	node := tc.a.nodes[int(clean_id)]
	if node.kind == .ident { return node.value == name }
	return node.kind == .index && node.value == 'range' && node.op != .gated_index
		&& tc.resolve_type(clean_id) is Array && tc.ownership_array_read_path(clean_id, fn_id, name)
}

// ownership_array_read_path reports a chain of fields, elements and slices that starts at `name`,
// such as `name[1..][i].tags[0]`. The indexes must not share an element either.
fn (mut tc TypeChecker) ownership_array_read_path(id flat.NodeId, fn_id flat.NodeId, name string) bool {
	node := tc.a.nodes[int(id)]
	match node.kind {
		.ident {
			return node.value == name
		}
		.paren, .selector {
			return node.children_count == 1
				&& tc.ownership_array_read_path(tc.a.child(&node, 0), fn_id, name)
		}
		.index {
			// An index of any other type can be a call of an index method.
			base := tc.a.child(&node, 0)
			if unalias_type(tc.resolve_type(base)) !is Array || node.op == .gated_index {
				return false
			}
			mut decls := 0
			for i in 1 .. node.children_count {
				if !tc.ownership_array_use_shares_nothing(tc.a.child(&node, i), fn_id, name, true, mut
					decls) {
					return false
				}
			}
			return tc.ownership_array_read_path(base, fn_id, name)
		}
		else {
			return false
		}
	}
}

// ownership_array_read_is_scalar reports a read or a write of a number, bool or enum below `name`,
// such as `name.len` or `name[i].tags[0].len`, that keeps no reference to it.
fn (mut tc TypeChecker) ownership_array_read_is_scalar(id flat.NodeId, fn_id flat.NodeId, name string) bool {
	typ := unalias_type(tc.resolve_type(id))
	if typ !is Primitive && typ !is Char && typ !is Rune && typ !is Enum { return false }
	return (tc.ownership_projection_is_container_length(id)
		|| tc.ownership_index_projection_is_copy(id))
		&& tc.ownership_array_read_path(id, fn_id, name)
}

// ownership_array_read_is_copied reports a read of a value below `name`, also with an `or` block,
// that ownership analysis marked for a copy.
fn (mut tc TypeChecker) ownership_array_read_is_copied(id flat.NodeId, fn_id flat.NodeId, name string) bool {
	mut value := tc.ownership_unwrap_expr(id)
	node := tc.a.nodes[int(value)]
	if node.kind == .or_expr && node.children_count == 2 {
		if tc.ownership_expr_mentions_name(tc.a.child(&node, 1), name) { return false }
		value = tc.ownership_unwrap_expr(tc.a.child(&node, 0))
		if tc.a.node(value).kind != .index { return false }
	}
	return tc.ownership_expr_is_borrowed_projection(value)
		&& tc.ownership_array_read_path(value, fn_id, name)
		&& tc.ownership_copy_can_be_dropped(tc.resolve_type(value))
}
