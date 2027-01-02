module types

import v.flat

// ownership_prepare_swaps records in owned_swaps the assignments that only permute locals, such
// as `a, b = b, a`, when each local owns its value there. Lowering moves such values instead of
// copying them. It also records those that only permute elements or fields, such as
// `list[i], list[j] = list[j], list[i]`. The same pass prepares the calls of `free()` on arrays.
// It reads the source bodies and the summaries of the functions that they call, so it runs after
// ownership_prepare_temporaries has made these, and before lowering.
fn (mut tc TypeChecker) ownership_prepare_swaps(candidates []int) {
	tc.ownership.owned_swaps = map[int]bool{}
	tc.ownership.sliced_array_frees = map[int]bool{}
	for i in candidates {
		node := tc.a.nodes[i]
		if node.kind == .call {
			tc.ownership_prepare_array_free(flat.NodeId(i), node)
			continue
		}
		if node.kind != .assign || node.children_count < 4 { continue }
		target := tc.a.child(&node, 0)
		if tc.ownership_swaps_places(node) {
			tc.ownership.owned_swaps[int(target)] = true
			continue
		}
		names := tc.ownership_swapped_names(node)
		if names.len == 0 { continue }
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

// OwnershipPlace is an element or a field, such as `rows[i].name`. `key` is its text. Two places
// with the same `shape` have the same variable, and the same number of steps from it. So they are
// one place or two separate places, but never a place and a part of it. `parent` is the text of
// the place without its last step, if this step is a field or a number. Two places with the same
// `parent` and different keys are always separate. Otherwise `parent` is empty.
struct OwnershipPlace {
	root   string
	key    string
	shape  string
	parent string
}

// ownership_swaps_places reports an assignment whose values are its own targets in another order,
// if the targets are elements or fields of one variable. Each value then still has one owner.
// Two targets can be the same place, because then both values are the same too. With more targets,
// such as `list[i], list[j], list[k]`, a value would be lost and another one would get two owners.
fn (mut tc TypeChecker) ownership_swaps_places(node flat.Node) bool {
	if node.op != .assign { return false }
	count := tc.multi_assign_lhs_count(node)
	if tc.multi_assign_rhs_count(node) != count { return false }
	mut targets := []string{cap: count}
	mut first := OwnershipPlace{}
	for i in 0 .. count {
		place := tc.ownership_place(tc.multi_assign_lhs_id(node, i)) or { return false }
		if i == 0 { first = place }
		if place.shape.len == 0 || place.root != first.root
			|| place.shape != first.shape || place.key in targets {
			return false
		}
		if count > 2 && (place.parent.len == 0 || place.parent != first.parent) { return false }
		targets << place.key
	}
	mut values := []string{cap: count}
	for i in 0 .. count {
		place := tc.ownership_place(tc.multi_assign_rhs_id(node, i)) or { return false }
		if place.key !in targets || place.key in values { return false }
		values << place.key
	}
	return true
}

// ownership_place describes the element or field `id`. A map is excluded, because a missing key
// has no place. The shape of a variable itself is empty. Only this variable can be a pointer: with
// another one on the way, a place could be inside of another, or change with the first store.
fn (mut tc TypeChecker) ownership_place(id flat.NodeId) ?OwnershipPlace {
	if !tc.valid_node_id(id) { return none }
	node := tc.a.nodes[int(id)]
	if node.kind == .ident && node.value !in ['', '_'] {
		return OwnershipPlace{ root: node.value, key: node.value }
	}
	if node.kind == .paren && node.children_count == 1 {
		return tc.ownership_place(tc.a.child(&node, 0))
	}
	if node.kind !in [.index, .selector] || node.children_count == 0 { return none }
	base_id := tc.a.child(&node, 0)
	base := tc.ownership_place(base_id)?
	base_type := tc.ownership_place_type(base_id, base)?
	if node.kind == .selector {
		if base_type !is Struct || base_type.source_type_id() in tc.unions || node.value.len == 0 {
			return none
		}
		return OwnershipPlace{
			root:   base.root
			key:    '${base.key}.${node.value}'
			shape:  '${base.shape}.'
			parent: base.key
		}
	}
	if (base_type !is Array && base_type !is ArrayFixed) || node.children_count != 2 || node.value != '' {
		return none
	}
	index := tc.ownership_index_key(tc.a.child(&node, 1), base.root)?
	return OwnershipPlace{
		root:   base.root
		key:    '${base.key}[${index}]'
		shape:  '${base.shape}[]'
		parent: if index[0].is_digit() { base.key } else { '' }
	}
}

// ownership_place_type returns the type of the value in `place`, which the expression `id` names.
// It returns none for a pointer, unless the place is a variable.
fn (mut tc TypeChecker) ownership_place_type(id flat.NodeId, place OwnershipPlace) ?Type {
	typ := unalias_type(tc.resolve_type(id))
	if typ is Pointer && place.shape.len > 0 { return none }
	return unalias_and_unwrap_pointer_type(typ)
}

// ownership_index_key returns the text of an index that a swap in the variable `root` cannot
// change: a number, a variable, the length of an array or a string in `root` that is not in an
// element, or an operation on them. The index of `rows[rows[0].next]` can change after the first of
// the new values is stored. So can the length of another variable, because it can be a pointer to
// an element. A variable that is used as an index is never a pointer. Only the text of a number
// starts with a digit.
fn (mut tc TypeChecker) ownership_index_key(id flat.NodeId, root string) ?string {
	if !tc.valid_node_id(id) { return none }
	node := tc.a.nodes[int(id)]
	match node.kind {
		.int_literal {
			// `0` and `0x0` are the same index.
			return v_uint_literal_value(node.value)?.str()
		}
		.paren {
			return tc.ownership_index_key(tc.a.child(&node, 0), root)
		}
		.infix {
			if node.children_count != 2 || node.op !in [.plus, .minus, .mul, .div, .mod] {
				return none
			}
			left := tc.ownership_index_key(tc.a.child(&node, 0), root)?
			right := tc.ownership_index_key(tc.a.child(&node, 1), root)?
			return '(${left} ${node.op} ${right})'
		}
		.selector {
			if node.value != 'len' || node.children_count == 0 { return none }
			base_id := tc.a.child(&node, 0)
			base := tc.ownership_place(base_id)?
			base_type := tc.ownership_place_type(base_id, base)?
			if base.root != root || base.shape.contains('[]')
				|| (base_type !is Array && base_type !is ArrayFixed && base_type !is String) {
				return none
			}
			return '${base.key}.len'
		}
		.ident {
			return node.value
		}
		else {
			return none
		}
	}
}

// ownership_swap_moves_values reports whether the multiple assignment with the first target
// `target` only moves the values of locals that own them, or the values of elements or fields.
// Then it needs no copy and no drop.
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
