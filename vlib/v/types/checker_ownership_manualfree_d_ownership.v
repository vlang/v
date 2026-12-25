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
	// deferred is true for a store in a `defer` block, which runs after a `return` took its value.
	deferred bool
}

struct OwnershipManualfreeScan {
mut:
	locals        []OwnershipManualfreeLocal
	visible       map[string]int
	loop_depth    int
	closure_depth int
	deferred      bool
	return_id     flat.NodeId = flat.empty_node
}

// ownership_clone_manualfree_stores gives each store of a value that a `@[manualfree]` body
// cloned out of a container its own copy. Such a body gets no implicit cleanup, but the
// structs, arrays and maps that the value is stored in free it, so two stores must not share
// it. The last store takes the clone itself when nothing can use the value after it. Each use
// that is not known to only read the value counts as a store: a needless copy leaks, but a
// missed store frees the value twice.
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
		// Only a later part of the same `return` or a `defer` block runs after a `return`.
		if !is_return || !other.can_clone || other.deferred || (i > idx && other.return_id == store.return_id) {
			return true
		}
	}
	return false
}

// ownership_scan_manualfree records the locals that `id` declares, and the stores of their
// values. `stored` is false only when the code around `id` just reads the value of `id`.
fn (tc &TypeChecker) ownership_scan_manualfree(id flat.NodeId, stored bool, mut scan OwnershipManualfreeScan) {
	if !tc.valid_node_id(id) { return }
	node := tc.a.node(id)
	match node.kind {
		.ident, .selector, .index {
			tc.ownership_scan_manualfree_path(id, stored, mut scan)
		}
		.dump_expr, .cast_expr {
			value := tc.a.child(node, 0)
			// `dump(s)` and `Name(s)` give out `s` itself, so their result gets the copy. A sum
			// type or an interface copies the value that it holds.
			is_same_value := node.kind == .dump_expr
				|| unalias_type(tc.resolve_type(id)) !in [SumType, Interface]
			if stored && is_same_value && tc.ownership_type_requires_destruction(tc.resolve_type(id))
				&& tc.a.node(tc.ownership_unwrap_expr(value)).kind in [.ident, .selector, .index] {
				tc.ownership_scan_manualfree(value, false, mut scan)
				tc.ownership_note_manualfree_store(id, true, mut scan)
			} else {
				for i in 0 .. node.children_count {
					tc.ownership_scan_manualfree(tc.a.child(node, i), stored, mut scan)
				}
			}
		}
		.paren, .expr_stmt, .as_expr, .postfix {
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), stored, mut scan)
			}
		}
		.string_interp, .directive, .range, .in_expr, .is_expr, .assert_stmt, .sizeof_expr,
		.typeof_expr, .offsetof_expr, .select_stmt {
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), false, mut scan)
			}
		}
		.prefix {
			tc.ownership_scan_manualfree_prefix(id, node, stored, mut scan)
		}
		.array_init {
			for i in 0 .. node.children_count {
				child := tc.a.child_node(node, i)
				if child.kind == .field_init && child.value == 'init' {
					// `init:` runs once for each element.
					return_id := scan.return_id
					scan.return_id = flat.empty_node
					scan.loop_depth++
					tc.ownership_scan_manualfree(tc.a.child(node, i), true, mut scan)
					scan.loop_depth--
					scan.return_id = return_id
				} else {
					tc.ownership_scan_manualfree(tc.a.child(node, i), true, mut scan)
				}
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
		.comptime_if {
			mut visible := scan.visible.clone()
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), stored, mut scan)
			}
			scan.visible = visible.move()
		}
		.comptime_for {
			mut visible := scan.visible.clone()
			scan.loop_depth++
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), false, mut scan)
			}
			scan.loop_depth--
			scan.visible = visible.move()
		}
		.defer_stmt {
			deferred := scan.deferred
			scan.deferred = true
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), false, mut scan)
			}
			scan.deferred = deferred
		}
		.block, .match_branch, .select_branch, .lock_expr {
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
			is_store := is_append || node.op == .arrow
			for i in 0 .. node.children_count {
				part := tc.a.child(node, i)
				part_stored := if is_store {
					i == 1
				} else {
					// The operator of another type is a method, which can keep its operands.
					!tc.ownership_is_plain_value(part) && !tc.ownership_is_builtin_container(part)
				}
				tc.ownership_scan_manualfree(part, part_stored, mut scan)
			}
			if is_store {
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
			tc.ownership_scan_manualfree_call(id, node, false, mut scan)
		}
		.spawn_expr {
			for i in 0 .. node.children_count {
				child_id := tc.a.child(node, i)
				child := tc.a.node(child_id)
				if child.kind == .call {
					// The thread can use its arguments after the body returned.
					tc.ownership_scan_manualfree_call(child_id, child, true, mut scan)
				} else {
					tc.ownership_scan_manualfree(child_id, true, mut scan)
				}
			}
		}
		else {
			for i in 0 .. node.children_count {
				tc.ownership_scan_manualfree(tc.a.child(node, i), true, mut scan)
			}
		}
	}
}

fn (tc &TypeChecker) ownership_scan_manualfree_prefix(id flat.NodeId, node &flat.Node, stored bool, mut scan OwnershipManualfreeScan) {
	if node.children_count == 0 { return }
	value := tc.a.child(node, 0)
	match node.op {
		.mul {
			tc.ownership_scan_manualfree_path(id, stored, mut scan)
		}
		.amp {
			clean := tc.a.node(tc.ownership_unwrap_expr(value))
			if clean.kind in [.ident, .selector, .index] {
				// The address shares the storage of the value on purpose.
				tc.ownership_scan_manualfree(value, false, mut scan)
				if stored { tc.ownership_note_manualfree_use(value, mut scan) }
			} else {
				tc.ownership_scan_manualfree(value, stored, mut scan)
			}
		}
		.arrow {
			tc.ownership_scan_manualfree(value, false, mut scan)
		}
		else {
			// `...values` passes the array itself, and another operator can be a method.
			tc.ownership_scan_manualfree(value, stored || (node.op != .none
				&& !tc.ownership_is_plain_value(value)), mut scan)
		}
	}
}

// ownership_scan_manualfree_path scans a variable, or a field or an element of a value.
fn (tc &TypeChecker) ownership_scan_manualfree_path(id flat.NodeId, stored bool, mut scan OwnershipManualfreeScan) {
	mut cur := id
	mut is_range := false
	for tc.valid_node_id(cur) {
		node := tc.a.node(cur)
		if node.kind !in [.selector, .index, .paren] && !(node.kind == .prefix && node.op == .mul) {
			break
		}
		if node.children_count == 0 { break }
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
	if !stored || is_range { return }
	typ := tc.resolve_type(id)
	if typ is Pointer {
		// `s.str` and `list.data` share the storage of the value.
		node := tc.a.node(id)
		if node.kind == .selector && node.children_count > 0
			&& tc.ownership_is_builtin_container(tc.a.child(node, 0)) {
			tc.ownership_note_manualfree_use(tc.a.child(node, 0), mut scan)
		}
		return
	}
	// A copy of a value that owns nothing shares nothing.
	if typ !is Unknown && typ !is Void && !tc.ownership_type_requires_destruction(typ) { return }
	tc.ownership_note_manualfree_store(id, true, mut scan)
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
		deferred:   scan.deferred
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
		if node.kind !in [.selector, .index, .paren, .expr_stmt, .dump_expr, .cast_expr]
			&& !(node.kind == .prefix && node.op == .mul) {
			break
		}
		if node.children_count == 0 { break }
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
			// The body of a lambda is the value that each call returns.
			is_result := node.kind == .lambda_expr && i == node.children_count - 1
			tc.ownership_scan_manualfree(child_id, is_result, mut scan)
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
		// `s += t` only reads a string `t`, but the operator of another type is a method.
		stored := (is_decl || node.op == .assign
			|| !tc.ownership_is_plain_value(tc.a.child(node, i)))
			&& !(lhs.kind == .ident && lhs.value == '_')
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
		.paren, .expr_stmt, .cast_expr, .as_expr, .dump_expr, .prefix, .postfix, .struct_init,
		.assoc, .field_init, .array_literal, .array_init, .map_init, .or_expr, .call,
		.fn_literal, .lambda_expr {
			// A call can give out its arguments, and a closure what it captures.
			for i in 0 .. node.children_count {
				tc.ownership_collect_manualfree_sources(tc.a.child(node, i), mut local, scan)
			}
		}
		.if_expr, .match_stmt {
			for i in 1 .. node.children_count {
				tc.ownership_collect_manualfree_sources(tc.a.child(node, i), mut local, scan)
			}
		}
		.comptime_if {
			for i in 0 .. node.children_count {
				tc.ownership_collect_manualfree_sources(tc.a.child(node, i), mut local, scan)
			}
		}
		.block, .match_branch, .lock_expr {
			if node.children_count > 0 {
				tc.ownership_collect_manualfree_sources(tc.a.child(node, node.children_count - 1), mut
					local, scan)
			}
		}
		else {}
	}
}

// ownership_scan_manualfree_call scans a call. `kept` tells that the call can keep all its
// arguments, whatever the function does with them.
fn (tc &TypeChecker) ownership_scan_manualfree_call(id flat.NodeId, node &flat.Node, kept bool, mut scan OwnershipManualfreeScan) {
	if node.children_count == 0 { return }
	callee_id := tc.a.child(node, 0)
	callee := tc.a.node(callee_id)
	is_method := tc.ownership_manualfree_call_has_receiver(callee, scan)
	name := tc.resolved_call_name(id) or { '' }
	params := tc.fn_param_types[name] or { []Type{} }
	if is_method && callee.value == 'free' {
		tc.ownership_note_manualfree_use(tc.a.child(callee, 0), mut scan)
	} else if callee.kind == .ident && callee.value == 'free' && node.children_count == 2 {
		// `free(s.str)` frees `s`.
		arg := tc.a.child_node(node, 1)
		if arg.kind == .selector && arg.children_count > 0 {
			tc.ownership_note_manualfree_use(tc.a.child(arg, 0), mut scan)
		}
	}
	if is_method {
		receiver := tc.a.child(callee, 0)
		stored := kept || !tc.ownership_manualfree_call_reads(id, node, name, is_method, 0)
		tc.ownership_scan_manualfree_arg(receiver, stored, params.len > 0
			&& unalias_type(params[0]) is Pointer, mut scan)
	} else {
		tc.ownership_scan_manualfree(callee_id, false, mut scan)
	}
	offset := if is_method { 0 } else { 1 }
	for i in 1 .. node.children_count {
		stored := kept || !tc.ownership_manualfree_call_reads(id, node, name, is_method, i)
		index := i - offset
		// `a.insert(i, x)` takes the value `x`, though the builtin declares a `voidptr`.
		is_insert := is_method && callee.value in ['insert', 'prepend', 'try_insert', 'try_push']
			&& tc.ownership_is_builtin_container(tc.a.child(callee, 0))
		arg := tc.a.child(node, i)
		tc.ownership_scan_manualfree_arg(arg, stored, !is_insert && index < params.len
			&& unalias_type(params[index]) is Pointer, mut scan)
		if !stored { continue }
		// The receiver or a `mut` argument can keep the value.
		if is_method {
			tc.ownership_note_manualfree_target(tc.a.child(callee, 0), arg, mut scan)
		}
		for j in 1 .. node.children_count {
			if j != i && tc.a.child_node(node, j).is_mut {
				tc.ownership_note_manualfree_target(tc.a.child(node, j), arg, mut scan)
			}
		}
	}
}

// ownership_manualfree_call_has_receiver tells `value.f()` from `f()`, `mod.f()` and `C.f()`.
fn (tc &TypeChecker) ownership_manualfree_call_has_receiver(callee &flat.Node, scan &OwnershipManualfreeScan) bool {
	if callee.kind != .selector || callee.children_count == 0 { return false }
	base := tc.a.child_node(callee, 0)
	return base.kind != .ident || base.value in scan.visible
		|| (base.value != 'C' && tc.resolve_import_alias(base.value) == none)
}

// ownership_scan_manualfree_arg scans an argument. A copy cannot replace a value that the
// function gets by reference, so a function that can keep it shares it with the caller.
fn (tc &TypeChecker) ownership_scan_manualfree_arg(id flat.NodeId, stored bool, by_reference bool, mut scan OwnershipManualfreeScan) {
	if stored && (by_reference || tc.a.node(id).is_mut) {
		tc.ownership_scan_manualfree(id, false, mut scan)
		tc.ownership_note_manualfree_use(id, mut scan)
		return
	}
	tc.ownership_scan_manualfree(id, stored, mut scan)
}

// ownership_manualfree_call_reads reports whether the function `name` surely keeps no part of
// child `child` of the call `id`, where 0 is the receiver of a method. The body of an ordinary
// function copies a parameter that it stores. A `@[manualfree]` body stores it as it is.
fn (tc &TypeChecker) ownership_manualfree_call_reads(id flat.NodeId, node &flat.Node, name string, is_method bool, child int) bool {
	callee := tc.a.child_node(node, 0)
	method := if is_method { callee.value } else { name.all_after_last('.') }
	is_container_method := is_method && tc.ownership_is_builtin_container(tc.a.child(callee, 0))
	if (is_container_method && (name == '' || tc.ownership_fn_declared_in_builtin(name)
		|| name.starts_with('array.') || name.starts_with('map.')))
		|| (!is_method && name != '' && tc.ownership_fn_declared_in_builtin(name)) {
		if method in ['error', 'error_with_code'] { return false }
		if child > 0 {
			return !is_container_method || method !in ['insert', 'prepend', 'try_insert', 'try_push',
				'push', 'push_many', 'set']
		}
		if method == 'clone' || unalias_type(tc.resolve_type(tc.a.child(callee, 0))) is String {
			return true
		}
		// `list.first()` can give out a part of the list.
		result := tc.resolve_type(id)
		return result is Void
			|| (result !is Unknown && !tc.ownership_type_requires_destruction(result))
	}
	if name == '' || name.starts_with('C.') { return false }
	params := tc.fn_param_types[name] or { return false }
	index := if is_method { child } else { child - 1 }
	if index < params.len && tc.ownership_standard_arg_is_borrowed(name, index, params[index]) {
		return true
	}
	if tc.fn_generic_params[name].len > 0 { return false }
	decl := tc.visible_mutation_fn_decl(name, '') or { return false }
	decl_id := flat.NodeId(decl.idx)
	decl_node := tc.a.node(decl_id)
	return decl_node.kind == .fn_decl && !decl_node.skip_ownership_drops()
		&& !tc.declaration_has_attribute(decl_id, 'manualfree')
}
