module transform

import v.flat { NodeId }
import v.types { unalias_type }

// Bounds checks of `a[i]` in `for i in low .. a.len { ... }`.
//
// When `low` is a non-negative literal, `a` is an immutable local array or string
// and the loop body cannot write `a` or `i`, every `a[i]` evaluated by the body
// has `low <= i < a.len`: the condition `i < a.len` is checked before each
// iteration, and nothing can change `a.len` or `i` until the next one. Such reads
// are marked with node_flag_in_range_index, and cgen omits their bounds check.

// range_for_in_len_target returns `a` for a loop `for i in low .. a.len` whose
// reads `a[i]` cannot be out of range, or none when that cannot be shown. With
// allow_element_stores, stores whose target is exactly `a[loop_name]` are
// accepted as well, and the reads and stores are marked the same way.
fn (t &Transformer) range_for_in_len_target(low_id NodeId, high_id NodeId, loop_name string, body_ids []NodeId, allow_element_stores bool) ?string {
	if t.cur_fn_is_generic || isnil(t.tc) || low_id < 0 || high_id < 0 { return none }
	low := *t.a.node(low_id)
	if low.kind != .int_literal || low.value.len == 0 || !low.value.bytes().all(it.is_digit()) {
		return none
	}
	high := *t.a.node(high_id)
	if high.kind != .selector || high.value != 'len' || high.children_count != 1 { return none }
	base := t.first_child_node(high)
	name := base.value
	if base.kind != .ident || name.len == 0 || name == '_' || name == loop_name {
		return none
	}
	// Globals can be changed by any call, and from other threads. Bindings the
	// transformer does not know have unknown mutability.
	if t.range_index_name_is_global(name) || t.var_type_index(name) < 0 { return none }
	mut is_immutable := t.var_is_immutable(name)
	mut base_type := unalias_type(t.tc.parse_type(t.var_type(name)))
	if base_type is types.Pointer {
		// Mutable array parameters are recorded as references to the array.
		base_type = unalias_type(base_type.base_type)
	}
	if base_type !is types.Array && base_type !is types.String { return none }
	for id in body_ids {
		if is_immutable {
			if !t.range_index_body_keeps_bounds(id, name, loop_name) { return none }
		} else {
			// A mutable binding can be changed through an alias taken before the
			// loop, but such an alias can only act while the loop runs if the
			// body runs code that the transformer does not see: any call, spawn
			// or function literal. With none of those in the body, nothing can
			// change `name` between the loop condition and a read or a store.
			if !t.range_index_body_keeps_bounds_mut(id, name, loop_name, allow_element_stores) {
				return none
			}
		}
	}
	return name
}

fn (t &Transformer) range_index_name_is_global(name string) bool {
	if _ := t.globals.type_id(name) { return true }
	if t.cur_module.len > 0 {
		if _ := t.globals.type_id('${t.cur_module}.${name}') {
			return true
		}
	}
	return false
}

// range_index_body_keeps_bounds reports whether the source statement `id` leaves
// the array `name` and the loop variable `loop_name` unchanged, does not bind
// either name again, and cannot run after the loop condition stops holding.
fn (t &Transformer) range_index_body_keeps_bounds(id NodeId, name string, loop_name string) bool {
	return t.range_index_body_keeps_bounds_tiered(id, name, loop_name, false, false)
}

// range_index_body_keeps_bounds_mut is the mutable-binding variant: no call,
// spawn or function literal may appear, since such code could reach `name`
// through an alias taken before the loop. With allow_stores, stores whose
// target is exactly `name[loop_name]` are accepted: they change no length,
// and the loop condition checked `loop_name < name.len` right before the
// iteration began.
fn (t &Transformer) range_index_body_keeps_bounds_mut(id NodeId, name string, loop_name string, allow_stores bool) bool {
	return t.range_index_body_keeps_bounds_tiered(id, name, loop_name, true, allow_stores)
}

fn (t &Transformer) range_index_body_keeps_bounds_tiered(id NodeId, name string, loop_name string, mut_only bool, allow_stores bool) bool {
	if !t.valid_node_id(id) { return true }
	node := *t.a.node(id)
	match node.kind {
		// A deferred block runs after the loop, and a label can be entered by `goto`
		// without checking the loop condition. Inline assembly can write anything.
		.defer_stmt, .goto_stmt, .label_stmt, .asm_stmt {
			return false
		}
		.call, .spawn_expr {
			if mut_only {
				// The array may be reachable through an alias the body does not
				// name; a call could resize it.
				return false
			}
		}
		.lock_expr, .select_stmt {
			if mut_only { return false }
		}
		.ident {
			if node.is_mut && (node.value == name || node.value == loop_name) { return false }
		}
		.prefix {
			// `&a`, `&i` or `&a.len`. The address of an element, `&a[i]`, cannot
			// change either.
			if node.op == .amp && node.children_count > 0
				&& t.range_index_is_name_or_field(t.first_child(node), name, loop_name) {
				return false
			}
		}
		.postfix {
			if (node.op == .inc || node.op == .dec) && node.children_count > 0
				&& t.range_index_root_is(t.first_child(node), name, loop_name) {
				return false
			}
		}
		.infix {
			// `a << x` appends; `a[i] << 2` is a shift of an element.
			if node.op == .left_shift && node.children_count > 0
				&& t.range_index_is_name(t.first_child(node), name, loop_name) {
				return false
			}
		}
		.assign, .decl_assign {
			for i in 0 .. t.multi_assign_lhs_count(node) {
				if t.range_index_root_is(t.multi_assign_lhs_id(node, i), name, loop_name) {
					return false
				}
			}
		}
		.selector_assign, .index_assign {
			mut element_store := false
			if mut_only && allow_stores && node.kind == .index_assign && node.children_count == 2 {
				lhs := t.first_child_node(node)
				if lhs.kind == .index && lhs.op != .gated_index && lhs.children_count == 2 {
					lbase := t.first_child_node(lhs)
					lindex := t.a.child_node(lhs, 1)
					if lbase.kind == .ident && lbase.value == name
						&& lindex.kind == .ident && lindex.value == loop_name {
						element_store = true
					}
				}
			}
			if !element_store && node.children_count > 0
				&& t.range_index_root_is(t.first_child(node), name, loop_name) {
				return false
			}
		}
		.for_in_stmt {
			// The key and value bindings of a nested loop.
			for i in 0 .. 2 {
				if i < node.children_count
					&& t.range_index_root_is(t.child(node, i), name, loop_name) {
					return false
				}
			}
		}
		.param {
			value := node.value_text()
			if value == name || value == loop_name { return false }
		}
		.lambda_expr {
			// Lambda parameters are identifiers, not `.param` nodes. Array
			// map/filter lowering keeps their names but removes the lambda scope.
			for i := 0; i + 1 < node.children_count; i++ {
				if t.range_index_is_name(t.child(node, i), name, loop_name) { return false }
			}
		}
		else {}
	}
	for i in 0 .. node.children_count {
		if !t.range_index_body_keeps_bounds_tiered(t.child(node, i), name, loop_name, mut_only,
			allow_stores) {
			return false
		}
	}
	return true
}

// range_index_is_name reports whether `id` is `name` or `loop_name`, possibly in parentheses.
fn (t &Transformer) range_index_is_name(id NodeId, name string, loop_name string) bool {
	return t.range_index_name_path(id, name, loop_name, false)
}

// range_index_is_name_or_field also accepts a field of either name, such as `a.len`.
fn (t &Transformer) range_index_is_name_or_field(id NodeId, name string, loop_name string) bool {
	return t.range_index_name_path(id, name, loop_name, true)
}

fn (t &Transformer) range_index_name_path(id NodeId, name string, loop_name string, fields bool) bool {
	mut cur := id
	for t.valid_node_id(cur) {
		node := *t.a.node(cur)
		if node.kind == .ident { return node.value == name || node.value == loop_name }
		if !(node.kind == .paren || (fields && node.kind == .selector)) || node.children_count == 0 {
			return false
		}
		cur = t.first_child(node)
	}
	return false
}

// range_index_root_is reports whether the lvalue `id` is rooted at `name` or `loop_name`.
fn (t &Transformer) range_index_root_is(id NodeId, name string, loop_name string) bool {
	mut cur := id
	for t.valid_node_id(cur) {
		node := *t.a.node(cur)
		match node.kind {
			.ident {
				return node.value == name || node.value == loop_name
			}
			.selector, .index, .paren, .prefix, .postfix, .cast_expr, .as_expr {
				if node.children_count == 0 { return false }
				cur = t.first_child(node)
			}
			else {
				return false
			}
		}
	}
	return false
}

// mark_in_range_indexes flags the reads `name[loop_name]` in the lowered loop body.
// Function literals are skipped: they can run after the loop.
fn (mut t Transformer) mark_in_range_indexes(id NodeId, name string, loop_name string) {
	if !t.valid_node_id(id) { return }
	node := *t.a.node(id)
	if node.kind in [.fn_literal, .lambda_expr] { return }
	if node.kind == .index && node.children_count == 2 && node.op != .gated_index
		&& node.value != 'range' && !node.is_in_range_index() {
		base := t.first_child_node(node)
		index := t.a.child_node(node, 1)
		if base.kind == .ident && base.value == name && index.kind == .ident
			&& index.value == loop_name {
			mut marked := node
			marked.flags |= flat.node_flag_in_range_index
			t.set_node(int(id), marked)
		}
	}
	for i in 0 .. node.children_count {
		t.mark_in_range_indexes(t.child(node, i), name, loop_name)
	}
}
