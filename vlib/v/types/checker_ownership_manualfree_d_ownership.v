module types

import v.flat

// OwnershipManualfreeLocal is a local of a `@[manualfree]` body, with every place that takes
// its value or a part of it.
struct OwnershipManualfreeLocal {
	loop_depth    int
	closure_depth int
mut:
	has_clone  bool // holds a value that the body cloned out of a container
	is_element bool // names an element that its container keeps, as a `for x in xs` variable
	reassigned bool
	sources    []int // other locals that this one takes a value from
	stores     []OwnershipManualfreeStore
}

struct OwnershipManualfreeStore {
	id         flat.NodeId
	path       string
	loop_depth int
	// return_id is the `return` that takes the value, or flat.empty_node.
	return_id flat.NodeId
	// can_clone is false for a use that keeps or frees the storage itself, as `s.free()`.
	can_clone bool
}

struct OwnershipManualfreeScan {
mut:
	locals        []OwnershipManualfreeLocal
	visible       map[string]int
	loop_depth    int
	closure_depth int
	return_id     flat.NodeId = flat.empty_node
}

// ownership_clone_manualfree_stores gives each store of a value that a `@[manualfree]` body
// cloned out of a container its own copy. Such a body gets no implicit cleanup, but the
// structs, arrays and maps that the value is stored in free it, so two stores must not share
// it. The last store takes the clone itself when nothing can use the value after it.
fn (mut tc TypeChecker) ownership_clone_manualfree_stores() {
	if !tc.autofree_mode || !tc.ownership_cur_fn_is_manualfree() { return }
	mut scan := OwnershipManualfreeScan{}
	fn_node := tc.a.node(flat.NodeId(tc.cur_fn_node_id))
	for i in 0 .. fn_node.children_count {
		tc.ownership_scan_manualfree(tc.a.child(fn_node, i), false, mut scan)
	}
	for changed := true; changed; {
		changed = false
		for mut local in scan.locals {
			if !local.has_clone && local.sources.any(scan.locals[it].has_clone) {
				local.has_clone = true
				changed = true
			}
		}
	}
	mut st := tc.ownership_state()
	for local in scan.locals {
		if !local.has_clone { continue }
		for i, store in local.stores {
			if !store.can_clone || !local.store_needs_clone(i)
				|| st.borrowed_projection_actions[int(store.id)] == .reject_copy
				|| !tc.ownership_manualfree_value_can_clone(store.id) {
				continue
			}
			st.borrowed_projection_actions[int(store.id)] = .clone_value
		}
	}
}

fn (tc &TypeChecker) ownership_manualfree_value_can_clone(id flat.NodeId) bool {
	typ := tc.resolve_type(id)
	return tc.ownership_type_requires_destruction(typ)
		&& !tc.ownership_autofree_index_read_moves(typ)
		&& tc.ownership_borrowed_copy_missing_clone(id, typ) == none
}

// store_needs_clone reports whether something else can use the value that store `idx` takes.
fn (local &OwnershipManualfreeLocal) store_needs_clone(idx int) bool {
	store := local.stores[idx]
	if local.is_element { return true }
	is_return := store.return_id != flat.empty_node
	if !is_return && (store.loop_depth > local.loop_depth
		|| (local.reassigned && store.loop_depth > 0)) {
		return true
	}
	for i, other in local.stores {
		if i == idx || !ownership_storage_keys_overlap(store.path, other.path) { continue }
		// A `return` ends the body, so only a later part of the same `return` can use the value.
		if !is_return || !other.can_clone || (i > idx && other.return_id == store.return_id) {
			return true
		}
	}
	return false
}

// ownership_scan_manualfree records the locals that `id` declares, and the stores of their
// values. `stored` tells whether the value of `id` itself is stored.
fn (tc &TypeChecker) ownership_scan_manualfree(id flat.NodeId, stored bool, mut scan OwnershipManualfreeScan) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	match node.kind {
		.ident, .selector, .index {
			tc.ownership_scan_manualfree_path(id, stored, mut scan)
		}
		.paren, .expr_stmt, .cast_expr, .as_expr, .dump_expr, .postfix {
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), stored, mut scan)
			}
		}
		.struct_init, .assoc, .field_init, .array_literal, .array_init {
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), true, mut scan)
			}
		}
		.map_init {
			// A map copies its keys.
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), i % 2 == 1, mut scan)
			}
		}
		.if_expr, .match_stmt, .or_expr {
			mut visible := scan.visible.clone()
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), stored && (i > 0
					|| node.kind == .or_expr), mut scan)
			}
			scan.visible = visible.move()
		}
		.block, .match_branch, .select_branch {
			mut visible := scan.visible.clone()
			// An `unsafe` value is shared as written.
			tail_stored := stored && !(node.kind == .block && node.value == 'unsafe')
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), tail_stored
					&& i == node.children_count - 1, mut scan)
			}
			if stored && !tail_stored && node.children_count > 0 {
				tc.ownership_note_manualfree_use(tc.a.child(node, node.children_count - 1), mut scan)
			}
			scan.visible = visible.move()
		}
		.for_stmt, .for_in_stmt {
			mut visible := scan.visible.clone()
			tc.ownership_scan_manualfree_loop(node, mut scan)
			scan.visible = visible.move()
		}
		.fn_literal, .lambda_expr {
			tc.ownership_scan_manualfree_closure(node, mut scan)
		}
		.decl_assign, .assign, .selector_assign, .index_assign {
			tc.ownership_scan_manualfree_assign(node, mut scan)
		}
		.infix {
			is_append := node.op == .left_shift && node.children_count == 2
				&& unalias_type(unwrap_pointer(tc.resolve_type(tc.a.child(node, 0)))) is Array
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), is_append && i == 1, mut scan)
			}
			if is_append {
				tc.ownership_note_manualfree_target(tc.a.child(node, 0), tc.a.child(node, 1), mut scan)
			}
		}
		.return_stmt {
			outer := scan.return_id
			scan.return_id = id
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), true, mut scan)
			}
			scan.return_id = outer
		}
		.call {
			tc.ownership_scan_manualfree_call(id, node, mut scan)
		}
		else {
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), false, mut scan)
			}
		}
	}
}

// ownership_scan_manualfree_path scans a variable, or a field or an element of a value.
fn (tc &TypeChecker) ownership_scan_manualfree_path(id flat.NodeId, stored bool, mut scan OwnershipManualfreeScan) {
	mut cur := id
	mut is_range := false
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind !in [.selector, .index, .paren] || node.children_count == 0 { break }
		for i in 1 .. node.children_count {
			tc.ownership_scan_manualfree(tc.a.child(node, i), false, mut scan)
		}
		is_range = is_range || (node.kind == .index && node.value == 'range')
		cur = tc.a.child(node, 0)
	}
	if !tc.valid_node_id(cur) { return }
	if tc.a.node(cur).kind != .ident {
		if cur != id { tc.ownership_scan_manualfree(cur, false, mut scan) }
		return
	}
	// A range is a new allocation.
	if stored && !is_range { tc.ownership_note_manualfree_store(id, true, mut scan) }
}

fn (tc &TypeChecker) ownership_note_manualfree_store(id flat.NodeId, can_clone bool, mut scan OwnershipManualfreeScan) {
	idx := tc.ownership_manualfree_local(id, scan) or { return }
	// The whole local stands for a part whose name is not known, as `x[f()]`.
	name := tc.ownership_expr_ident_name(id)
	path := if name == '' { tc.ownership_manualfree_root(id) } else { name }
	scan.locals[idx].stores << OwnershipManualfreeStore{
		id:         id
		path:       path
		loop_depth: scan.loop_depth
		return_id:  if scan.closure_depth == scan.locals[idx].closure_depth {
			scan.return_id
		} else {
			flat.empty_node
		}
		can_clone:  can_clone
	}
}

// ownership_note_manualfree_use records that `id` frees its value, or shares it on purpose.
fn (tc &TypeChecker) ownership_note_manualfree_use(id flat.NodeId, mut scan OwnershipManualfreeScan) {
	tc.ownership_note_manualfree_store(tc.ownership_unwrap_expr(id), false, mut scan)
}

// ownership_manualfree_root returns the variable that the path `id` starts at.
fn (tc &TypeChecker) ownership_manualfree_root(id flat.NodeId) string {
	mut cur := id
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind == .ident { return node.value }
		if node.kind !in [.selector, .index, .paren, .expr_stmt] || node.children_count == 0 {
			break
		}
		cur = tc.a.child(node, 0)
	}
	return ''
}

fn (tc &TypeChecker) ownership_manualfree_local(id flat.NodeId, scan &OwnershipManualfreeScan) ?int {
	return scan.visible[tc.ownership_manualfree_root(id)] or { return none }
}

fn (tc &TypeChecker) ownership_scan_manualfree_loop(node &flat.Node, mut scan OwnershipManualfreeScan) {
	// The init statement of a `for` and the container of a `for in` run once.
	once := if node.kind == .for_stmt { 0 } else { 2 }
	if node.children_count > once {
		tc.ownership_scan_manualfree(tc.a.child(node, once), false, mut scan)
	}
	scan.loop_depth++
	if node.kind == .for_in_stmt && node.children_count > 2 {
		for i in 0 .. 2 {
			tc.ownership_declare_manualfree(tc.a.child(node, i), tc.a.child(node, 2), true, mut scan)
		}
	}
	for i in once + 1 .. node.children_count {
		tc.ownership_scan_manualfree(tc.a.child(node, i), false, mut scan)
	}
	scan.loop_depth--
}

// ownership_scan_manualfree_closure scans a function literal, which can run more than once and
// after the body returned.
fn (tc &TypeChecker) ownership_scan_manualfree_closure(node &flat.Node, mut scan OwnershipManualfreeScan) {
	mut visible := scan.visible.clone()
	return_id := scan.return_id
	scan.return_id = flat.empty_node
	scan.loop_depth++
	scan.closure_depth++
	for i in 0 .. node.children_count {
		child_id := tc.a.child(node, i)
		child := tc.a.node(child_id)
		if child.kind == .param {
			scan.visible.delete(child.value)
		} else if child.kind == .ident && node.kind == .fn_literal {
			tc.ownership_note_manualfree_use(child_id, mut scan)
		} else {
			tc.ownership_scan_manualfree(child_id, false, mut scan)
		}
	}
	scan.closure_depth--
	scan.loop_depth--
	scan.return_id = return_id
	scan.visible = visible.move()
}

fn (tc &TypeChecker) ownership_scan_manualfree_assign(node &flat.Node, mut scan OwnershipManualfreeScan) {
	if node.children_count == 0 { return }
	is_decl := node.kind == .decl_assign
	// `a, b := f()` lists the call after the first variable.
	is_multi := node.children_count > 2
		&& tc.resolve_type(tc.a.child(node, 1)) is MultiReturn
	for i := 1; i < node.children_count; i += 2 {
		lhs := tc.a.child_node(node, i - 1)
		stored := (is_decl || node.op == .assign) && !(lhs.kind == .ident && lhs.value == '_')
		tc.ownership_scan_manualfree(tc.a.child(node, i), stored, mut scan)
		if is_multi { break }
	}
	for i := 0; i < node.children_count; i++ {
		if (is_multi && i == 1) || (!is_multi && i % 2 == 1) { continue }
		lhs := tc.a.child(node, i)
		rhs := if is_multi {
			tc.a.child(node, 1)
		} else if i + 1 < node.children_count {
			tc.a.child(node, i + 1)
		} else {
			flat.empty_node
		}
		if is_decl {
			tc.ownership_declare_manualfree(lhs, rhs, false, mut scan)
		} else {
			tc.ownership_scan_manualfree(lhs, false, mut scan)
			tc.ownership_note_manualfree_target(lhs, rhs, mut scan)
		}
	}
}

fn (tc &TypeChecker) ownership_declare_manualfree(lhs flat.NodeId, value flat.NodeId, is_element bool, mut scan OwnershipManualfreeScan) {
	if !tc.valid_node_id(lhs) { return }
	name := tc.a.node(lhs)
	if name.kind != .ident || name.value in ['', '_'] { return }
	mut local := OwnershipManualfreeLocal{
		loop_depth:    scan.loop_depth
		closure_depth: scan.closure_depth
		is_element:    is_element
	}
	tc.ownership_collect_manualfree_sources(value, mut local, scan)
	scan.visible[name.value] = scan.locals.len
	scan.locals << local
}

// ownership_note_manualfree_target records that the local which `target` names, or is a part
// of, takes `value`.
fn (tc &TypeChecker) ownership_note_manualfree_target(target flat.NodeId, value flat.NodeId, mut scan OwnershipManualfreeScan) {
	idx := tc.ownership_manualfree_local(target, scan) or { return }
	mut local := scan.locals[idx]
	tc.ownership_collect_manualfree_sources(value, mut local, scan)
	local.reassigned = true
	scan.locals[idx] = local
}

// ownership_collect_manualfree_sources records where the value `id` of `local` comes from.
fn (tc &TypeChecker) ownership_collect_manualfree_sources(id flat.NodeId, mut local OwnershipManualfreeLocal, scan &OwnershipManualfreeScan) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	match node.kind {
		.ident, .selector, .index {
			if node.kind == .index && node.value != 'range' {
				if action := tc.ownership.borrowed_projection_actions[int(id)] {
					local.has_clone = local.has_clone || action == .clone_value
				}
			}
			if idx := tc.ownership_manualfree_local(id, scan) { local.sources << idx }
		}
		.paren, .expr_stmt, .cast_expr, .as_expr, .dump_expr, .postfix, .struct_init, .assoc,
		.field_init, .array_literal, .array_init, .map_init, .or_expr {
			for i in 0 .. node.children_count {
				tc.ownership_collect_manualfree_sources(tc.a.child(node, i), mut local, scan)
			}
		}
		.if_expr, .match_stmt {
			for i in 1 .. node.children_count {
				tc.ownership_collect_manualfree_sources(tc.a.child(node, i), mut local, scan)
			}
		}
		.block, .match_branch {
			if node.children_count > 0 {
				tc.ownership_collect_manualfree_sources(tc.a.child(node, node.children_count - 1), mut
					local, scan)
			}
		}
		else {}
	}
}

fn (tc &TypeChecker) ownership_scan_manualfree_call(id flat.NodeId, node &flat.Node, mut scan OwnershipManualfreeScan) {
	if node.children_count == 0 { return }
	callee_id := tc.a.child(node, 0)
	callee := tc.a.node(callee_id)
	name := tc.resolved_call_name(id) or { '' }
	if callee.kind == .selector && callee.value == 'free' && callee.children_count > 0 {
		tc.ownership_note_manualfree_use(tc.a.child(callee, 0), mut scan)
	} else if callee.kind == .ident && callee.value == 'free' && node.children_count == 2 {
		// `free(s.str)` frees `s`.
		arg := tc.a.child_node(node, 1)
		if arg.kind == .selector && arg.children_count > 0 {
			tc.ownership_note_manualfree_use(tc.a.child(arg, 0), mut scan)
		}
	}
	for i in 0 .. node.children_count {
		stored := (name == 'array.insert' && i == 2) || (name == 'array.prepend' && i == 1)
		tc.ownership_scan_manualfree(tc.a.child(node, i), stored, mut scan)
	}
}
