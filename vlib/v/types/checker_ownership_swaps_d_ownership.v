module types

import v.flat

// ownership_prepare_swaps records in owned_swaps the assignments that only permute locals, such
// as `a, b = b, a`, when each local owns its value there. Lowering moves such values instead of
// copying them. The same pass prepares the calls of `free()` on arrays. It reads the source bodies
// and the summaries of the functions that they call, so it runs after
// ownership_prepare_temporaries has made these, and before lowering.
fn (mut tc TypeChecker) ownership_prepare_swaps() {
	tc.ownership.owned_swaps = map[int]bool{}
	tc.ownership.sliced_array_frees = map[int]bool{}
	for i, node in tc.a.nodes {
		// Folded from ownership_prepare_temporaries: collect concrete return
		// types of generic calls while the source bodies are intact. This runs
		// unconditionally (not only under -autofree), as before.
		if node.kind == .call {
			id := flat.NodeId(i)
			if name := tc.resolved_call_name(id) {
				if tc.fn_generic_params[name].len > 0 {
					if decl := tc.visible_mutation_fn_decl(name, '') {
						if result := tc.cached_expr_type(id) {
							typ := result.source_type_id()
							if typ != 0 && !tc.type_text_has_generic_placeholder(typ)
								&& tc.ownership_type_requires_destruction(result) {
								mut skip := false
								if summary := tc.ownership.temporary_summaries[decl.idx] {
									if summary.result_type == typ { skip = true }
								}
								if !skip {
									key := ownership_temporary_generic_result_key(flat.NodeId(decl.idx), typ)
									if key !in tc.ownership.temporary_generic_results {
										independent, _ := tc.ownership_return_storage(flat.NodeId(decl.idx), typ, []flat.NodeId{})
										tc.ownership.temporary_generic_results[key] = independent
									}
								}
							}
						}
					}
				}
			}
		}
		if !tc.autofree_mode { continue }
		if node.kind == .call {
			tc.ownership_prepare_array_free(flat.NodeId(i), node)
			continue
		}
		if node.kind != .assign || node.children_count < 4 { continue }
		names := tc.ownership_swapped_names(node)
		if names.len == 0 { continue }
		target := tc.a.child(&node, 0)
		typ := tc.cached_expr_type(target) or { continue }
		if unalias_type(typ) !is String && unalias_type(typ) !is Array
			&& unalias_type(typ) !is Struct {
			continue
		}
		mut fn_id := tc.direct_parent_id(flat.NodeId(i))
		for tc.valid_node_id(fn_id) && tc.a.node(fn_id).kind != .fn_decl {
			fn_id = tc.direct_parent_id(fn_id)
		}
		if tc.valid_node_id(fn_id) && tc.ownership_swapped_locals_own_values(fn_id, names, typ) {
			tc.ownership.owned_swaps[int(target)] = true
		}
	}
}

// ownership_swap_moves_values reports whether the multiple assignment with the first target
// `target` only moves the values of locals that own them, so it needs no copy and no drop.
pub fn (tc &TypeChecker) ownership_swap_moves_values(target flat.NodeId) bool {
	return tc.ownership != unsafe { nil } && tc.ownership.owned_swaps[int(target)]
}

// ownership_swapped_names returns the targets of an assignment whose values are the same
// distinct names in another order, or an empty array for any other statement.
fn (tc &TypeChecker) ownership_swapped_names(node flat.Node) []string {
	if node.kind != .assign || node.op != .assign || node.children_count < 4 { return []string{} }
	count := tc.multi_assign_lhs_count(node)
	if tc.multi_assign_rhs_count(node) != count { return []string{} }
	mut names := []string{cap: count}
	for i in 0 .. count {
		target := tc.a.node(tc.multi_assign_lhs_id(node, i))
		if target.kind != .ident || target.value in ['', '_'] || target.value in names {
			return []string{}
		}
		names << target.value
	}
	mut values := []string{cap: count}
	for i in 0 .. count {
		value := tc.a.node(tc.ownership_unwrap_expr(tc.multi_assign_rhs_id(node, i)))
		if value.kind != .ident || value.value !in names || value.value in values {
			return []string{}
		}
		values << value.value
	}
	return names
}

// ownership_swapped_locals_own_values reports whether each of `names` is a local of `fn_id` that
// owns its value, and is the only name of that storage, wherever the function reads it. This does
// not depend on the order of the statements, so it also holds for a later iteration of a loop.
fn (mut tc TypeChecker) ownership_swapped_locals_own_values(fn_id flat.NodeId, names []string, typ Type) bool {
	decl := tc.a.node(fn_id)
	if decl.skip_ownership_drops() || tc.infer_decl_generic_param_ids(*decl).len > 0 {
		return false
	}
	for name in names {
		mut decls := 0
		for i in 0 .. decl.children_count {
			if !tc.ownership_swapped_local_uses_are_safe(tc.a.child(decl, i), name, names, typ, mut decls) {
				return false
			}
		}
		if decls != 1 { return false }
	}
	return true
}

// ownership_swapped_local_uses_are_safe checks each mention of the local `name` in the statement
// `id`. It accepts a new value for the local, a permutation of `names`, `return name`, and
// reads that cannot keep a part of its storage. `decls` counts the declarations of `name`.
fn (mut tc TypeChecker) ownership_swapped_local_uses_are_safe(id flat.NodeId, name string, names []string, typ Type, mut decls int) bool {
	if !tc.ownership_expr_mentions_name(id, name) { return true }
	node := tc.a.nodes[int(id)]
	mut body_start := 0
	match node.kind {
		.block, .expr_stmt, .for_stmt, .if_expr, .match_stmt, .match_branch {}
		.for_in_stmt {
			// The loop reads its container until it ends, so the body must not replace it.
			// The bounds of a range are read once.
			body_start = int_min(node.value.int(), int(node.children_count))
			for i in 0 .. body_start {
				child := tc.a.child(&node, i)
				if !tc.ownership_expr_mentions_name(child, name) { continue }
				if i < 2 || tc.resolve_type(child) !is Primitive {
					return tc.ownership_param_does_not_escape(id, name, typ, OwnershipBorrowWalk{})
				}
				if !tc.ownership_param_does_not_escape(child, name, typ, OwnershipBorrowWalk{}) {
					return false
				}
			}
		}
		.decl_assign, .assign {
			swapped := tc.ownership_swapped_names(node)
			if swapped.len > 0 { return swapped.all(it in names) }
			if node.children_count == 2 && tc.ownership_expr_names_local(tc.a.child(&node, 0), name) {
				if node.kind == .decl_assign {
					decls++
					// A static local keeps its value for the next call.
					if node.value != '' { return false }
				} else if node.op != .assign {
					return false
				}
				value := tc.a.child(&node, 1)
				value_type := tc.field_drop_type(value)
				return value_type.source_type_id() == typ.source_type_id()
					&& !tc.ownership_expr_mentions_name(value, name)
					&& tc.ownership_value_has_independent_storage(value, typ.source_type_id(), []flat.NodeId{}, 0)
			}
			return tc.ownership_param_does_not_escape(id, name, typ, OwnershipBorrowWalk{})
		}
		.return_stmt {
			return (node.children_count == 1
				&& tc.ownership_expr_names_local(tc.a.child(&node, 0), name))
				|| tc.ownership_param_does_not_escape(id, name, typ, OwnershipBorrowWalk{})
		}
		else {
			return tc.ownership_param_does_not_escape(id, name, typ, OwnershipBorrowWalk{})
		}
	}
	for i in body_start .. node.children_count {
		if !tc.ownership_swapped_local_uses_are_safe(tc.a.child(&node, i), name, names, typ, mut decls) {
			return false
		}
	}
	return true
}
