module transform

import v.flat { NodeId, Node, source_type_id, source_type_shape }
import v.types

const if_guard_temp_prefix = 'Ig'
const if_val_temp_prefix = 'Iv'

fn (mut t Transformer) if_guard_optional_type_name(rhs_id NodeId) u32 {
	mut rhs_type := t.optional_result_expr_type_name(rhs_id)
	if !t.is_optional_type_name(rhs_type) {
		rhs_type = t.raw_expr_type_without_smartcast(rhs_id)
	}
	return rhs_type
}

fn (mut t Transformer) transform_if_guard_wrapper_source(rhs_id NodeId, rhs_type_id u32) (NodeId, NodeId) {
	if !isnil(t.tc) && t.tc.ownership_guard_read_moves_value(rhs_id) {
		mut source_id := rhs_id
		for t.a.nodes[source_id].kind == .paren
			&& t.a.nodes[source_id].children_count == 1 {
			source_id = t.child(&t.a.nodes[source_id], 0)
		}
		if t.selector_chain_has_sum_shared_field(source_id) {
			wrapper := t.transform_optional_wrapper_expr(rhs_id)
			clear := t.make_assign_without_ownership_drop(source_id, t.make_optional_none(rhs_type_id))
			return wrapper, clear
		}
		if t.expr_can_take_address(rhs_id) {
			source := t.stabilize_transformed_lvalue_for_reuse(t.transform_lvalue_without_smartcast(rhs_id))
			t.mark_optional_wrapper_expr(source, rhs_type_id)
			return source, t.make_assign_without_ownership_drop(source, t.make_optional_none(rhs_type_id))
		}
	}
	wrapper := t.transform_optional_wrapper_expr(rhs_id)
	return t.clone_borrowed_projection(rhs_id, wrapper, rhs_type_id), flat.empty_node
}

fn (mut t Transformer) if_guard_source_clear_stmts(clear_id NodeId) []NodeId {
	if clear_id == flat.empty_node {
		return []NodeId{}
	}
	clear := t.node_value(clear_id)
	if clear.kind == .selector_assign && clear.children_count == 2
		&& t.selector_chain_has_sum_shared_field(t.first_child(clear)) {
		return t.transform_stmt(clear_id)
	}
	return [clear_id]
}

// make_guard_value_decls gives an escaping generated binding the same storage as a source local.
fn (mut t Transformer) make_guard_value_decls(name string, value NodeId, value_type_id u32) []NodeId {
	t.clear_heaped_local_binding(name)
	if t.guard_value_needs_heap_storage(name, value_type_id) {
		return t.heap_escaping_value_decl(name, value_type_id, value_type_id, value, false)
	}
	return [t.make_decl_assign_typed(name, value, value_type_id)]
}

// append_guard_slot_decls binds the named slots of the multi-value payload in the guard
// temporary `tmp_name`. Under -autofree, owned slots bound to `_` are dropped, and named
// slots that can share storage with them are bound to copies (see the checker's
// ownership_note_guard_call_slots).
fn (mut t Transformer) append_guard_slot_decls(cond_id NodeId, rhs_id NodeId, lhs_ids []NodeId, tmp_name string, value_type_source_id u32, mut value_decls []NodeId, mut binding_names []string, mut blank_drops []NodeId) {
	rhs_types := t.multi_return_types_for_expr(rhs_id, lhs_ids.len) or { return }
	guard_slots := !isnil(t.tc) && !t.cur_fn_manualfree
	for i, lhs_item_id in lhs_ids {
		lhs_item := t.node_value(lhs_item_id)
		is_blank := lhs_item.kind != .ident || lhs_item.value == '_'
		drops_slot := is_blank && guard_slots && t.tc.ownership_guard_drops_blank_slot(cond_id, i)
		if is_blank && !drops_slot { continue }
		field_type := rhs_types[i].source_type_id()
		payload := t.make_named_selector(tmp_name, 'value', value_type_source_id)
		mut field := t.make_selector(payload, 'arg${i}', field_type)
		if drops_slot {
			// Nothing else frees an owned payload slot that is bound to `_`.
			t.append_owned_lvalue_drop_before_assign(field, field_type, mut blank_drops)
			continue
		}
		if guard_slots && t.tc.ownership_guard_clones_slot(cond_id, i) {
			field = t.make_compiler_default_borrowed_clone_value(field, field_type, true)
			t.drain_pending(mut value_decls)
		}
		value_decls << t.make_guard_value_decls(lhs_item.value, field, field_type)
		binding_names << lhs_item.value
	}
}

fn (mut t Transformer) preserve_guard_binding_mutability(guard Node, decls []NodeId) {
	cond := t.child_value(guard, 0)
	lhs_ids := t.multi_assign_lhs_ids(cond)
	for decl_id in decls {
		decl := t.node_value(decl_id)
		if decl.kind != .decl_assign || decl.children_count == 0 { continue }
		decl_lhs_id := t.first_child(decl)
		decl_lhs := t.node_value(decl_lhs_id)
		for source_lhs_id in lhs_ids {
			source_lhs := t.node_value(source_lhs_id)
			if source_lhs.value == decl_lhs.value {
				// Generic method lowering annotates the generated binding again.
				t.a.set_node_is_mut(decl_lhs_id, source_lhs.is_mut || cond.is_mut)
				break
			}
		}
	}
}

// finish_guard_binding completes the declarations `decls` of the variables of an `if` guard.
fn (mut t Transformer) finish_guard_binding(if_node Node, mut decls []NodeId) {
	t.preserve_guard_binding_mutability(if_node, decls)
	if isnil(t.tc) { return }
	t.append_guard_part_clones(t.child(if_node, 0), mut decls)
}

// append_guard_part_clones gives the variable of a guard its own copy of the parts that the block
// replaces and frees after `id`, the guard or a statement of the block. Something else still has
// these parts (see ownership_copy_changed_guard).
fn (mut t Transformer) append_guard_part_clones(id NodeId, mut stmts []NodeId) {
	for part in t.tc.ownership_guard_copied_parts(id) {
		names := part.split('.')
		mut selector := t.make_ident(names[0])
		for field in names[1..] {
			typ := t.lookup_struct_field_type(t.trim_pointer_type(t.node_type(selector)), field) or {
				u32(0)
			}
			selector = t.make_selector(selector, field, typ)
		}
		outer_pending := t.take_pending()
		target := t.transform_expr(selector)
		cloned := t.make_compiler_default_borrowed_clone_value(target, t.node_type(target), true)
		t.drain_pending(mut stmts)
		t.pending_stmts = outer_pending
		stmts << t.make_assign_without_ownership_drop(target, cloned)
	}
}

// mut_optional_param_payload_ref returns `a.value` when `rhs_id` is a `mut a ?T` parameter
// whose body reads it as `?T` (mut_optional_view_param): the reference to the caller's
// payload. A `mut` guard binding of it refers to the caller's payload, as in V 0.5.2, where
// the parameter is `?&T`: `if mut v := a { v << 1 }` changes the caller's array, not a copy.
// That holds while `a` is smartcast to its payload too (a generic body can guard it inside
// `if a != none`): the reference is read from the parameter's option, not through `a`.
fn (mut t Transformer) mut_optional_param_payload_ref(rhs_id NodeId, payload_type_id u32) ?NodeId {
	mut source_id := rhs_id
	for t.a.nodes[source_id].kind == .paren && t.a.nodes[source_id].children_count == 1 {
		source_id = t.child(&t.a.nodes[source_id], 0)
	}
	source := t.node_value(source_id)
	if source.kind != .ident { return none }
	if !is_nonvoid_type(payload_type_id)
		|| is_pointer_type(payload_type_id) {
		return none
	}
	view_param := t.mut_optional_view_param(source.value) or { return none }
	return t.mut_optional_view_payload_ref(view_param)
}

// make_payload_ref_binding declares `name` as a pointer to an option payload. Like a
// `for mut x in a` element, the binding keeps its value type in the source, and its reads
// and writes go through the pointer.
fn (mut t Transformer) make_payload_ref_binding(name string, payload_ref NodeId, payload_type_id u32) NodeId {
	t.clear_heaped_local_binding(name)
	decl := t.make_decl_assign_typed(name, payload_ref, pointer_to(payload_type_id))
	t.pointer_value_lvalues[name] = true
	t.pointer_value_rvalues[name] = true
	return decl
}

fn (t &Transformer) guard_value_needs_heap_storage(name string, value_type_id u32) bool {
	clean_type := t.comptime_normalize_type_alias_chain(value_type_id)
	clean_type_shape := source_type_shape(clean_type)
	is_fixed_array := t.is_fixed_array_type(clean_type)
	needs_escape_storage := name in t.escaping_amp_sources
		&& (t.heapable_value_type(clean_type) || is_fixed_array)
	needs_fixed_view_storage := name in t.escaping_fixed_array_view_sources
		&& !clean_type_shape.has(.pointer)
		&& (t.heapable_value_type(clean_type) || is_fixed_array)
	needs_capture_storage := name in t.mut_fixed_array_capture_sources && is_fixed_array
	return name != '_' && (needs_escape_storage || needs_fixed_view_storage || needs_capture_storage
		|| t.heap_attr_struct_type(value_type_id))
}

// try_expand_if_guard detects an if-guard pattern where the condition is a
// decl_assign whose RHS is a call returning an optional (?T) or result (!T).
// When detected it expands:
//   if val := maybe_call() { body }
// into:
//   __or_tmp_N := maybe_call()
//   if !__or_tmp_N.is_error { val := __or_tmp_N.data; body... }
//
@[direct_array_access]
fn (mut t Transformer) try_expand_if_guard(_id NodeId, node Node) ?[]NodeId {
	return t.try_expand_if_guard_with_tail(node, GuardReturnTail{})
}

// GuardReturnTail describes the return or multi-assignment supplied by a guarded `if`.
// A guard expansion lowers each branch tail after introducing the unwrapped bindings.
struct GuardReturnTail {
	active            bool
	ret_typ           u32
	extra_return_vals []NodeId
	source_return_id  NodeId
	assign_lhs_ids    []NodeId
	value_target_name string
	value_target_type u32
	// Staged assignments retain branch-specific moves of the original destinations.
	assign_original_lhs_ids []NodeId
	assign_move_flags       []string
	assign_shadowed_names   []string
}

struct GuardSmartcastState {
	stack       []SmartcastContext
	invalidated map[string]bool
}

fn (t &Transformer) save_guard_smartcasts() GuardSmartcastState {
	return GuardSmartcastState{
		stack:       t.smartcast_stack.clone()
		invalidated: t.invalidated_smartcasts.clone()
	}
}

// Restore the incoming narrowing before lowering a sibling branch.
fn (mut t Transformer) reset_guard_smartcasts(state GuardSmartcastState) map[string]bool {
	invalidated := t.invalidated_smartcasts.clone()
	t.clear_node_type_memo()
	t.smartcast_stack = state.stack.clone()
	t.clear_node_type_memo()
	t.invalidated_smartcasts = state.invalidated.clone()
	return invalidated
}

// A write in either branch invalidates the narrowing after the guard.
fn (mut t Transformer) merge_guard_smartcasts(state GuardSmartcastState, then_invalidated map[string]bool) {
	mut invalidated := then_invalidated.clone()
	for key, value in t.invalidated_smartcasts {
		if value {
			invalidated[key] = true
		}
	}
	t.clear_node_type_memo()
	t.invalidated_smartcasts = invalidated.move()
	t.clear_node_type_memo()
	t.smartcast_stack = t.non_invalidated_smartcasts(state.stack)
}

struct GuardAssignStaging {
	tail  GuardReturnTail
	decls []NodeId
}

// Keep assignment destinations outside the lexical scopes of generated bindings.
fn (mut t Transformer) stage_guard_assignments(tail GuardReturnTail, has_binding_scope bool) GuardAssignStaging {
	if !has_binding_scope || tail.assign_lhs_ids.len == 0 || tail.assign_original_lhs_ids.len > 0 {
		return GuardAssignStaging{ tail: tail }
	}
	mut decls := []NodeId{}
	mut targets := []NodeId{cap: tail.assign_lhs_ids.len}
	mut move_flags := []string{len: tail.assign_lhs_ids.len}
	for i, lhs_id in tail.assign_lhs_ids {
		lhs := t.node_value(lhs_id)
		if lhs.kind == .ident && lhs.value == '_' {
			targets << lhs_id
			continue
		}
		mut typ := t.lvalue_type(lhs_id)
		if typ == 0 {
			typ = t.original_expr_type(lhs_id)
		}
		if lhs.kind == .ident && t.heaped_amp_locals[lhs.value] && is_pointer_type(typ) {
			typ = t.trim_pointer_type(typ)
		}
		name := t.new_temp('guard_assign')
		decls << t.make_staging_value_decl(name, typ)
		targets << t.make_ident(name)
		if !isnil(t.tc) && t.tc.ownership_type_requires_destruction(t.tc.parse_type(typ)) {
			move_flags[i] = t.new_temp('guard_moved')
			decls << t.make_decl_assign_typed(move_flags[i], t.make_bool_literal(false), flat.source_type_bool)
		}
	}
	return GuardAssignStaging{
		tail:  GuardReturnTail{
			...tail
			assign_lhs_ids:          targets
			assign_original_lhs_ids: tail.assign_lhs_ids
			assign_move_flags:       move_flags
		}
		decls: decls
	}
}

fn guard_assignment_tail(tail GuardReturnTail, names []string) GuardReturnTail {
	if tail.assign_lhs_ids.len == 0 { return tail }
	mut shadowed := tail.assign_shadowed_names.clone()
	for name in names {
		if name.len > 0 && name != '_' && name !in shadowed {
			shadowed << name
		}
	}
	return GuardReturnTail{
		...tail
		assign_shadowed_names: shadowed
	}
}

fn (t &Transformer) multi_if_assign_target_was_moved(tail GuardReturnTail, index int, values []NodeId) bool {
	if isnil(t.tc) { return false }
	lhs_id := if tail.assign_original_lhs_ids.len > 0 {
		tail.assign_original_lhs_ids[index]
	} else {
		tail.assign_lhs_ids[index]
	}
	if t.tc.ownership_assignment_reinitializes_moved_value(lhs_id) { return true }
	if tail.assign_original_lhs_ids.len > 0
		&& t.expr_root_ident_name(lhs_id) in tail.assign_shadowed_names {
		// A read of a generated binding does not move the shadowed destination.
		return false
	}
	for value_id in values {
		if t.tc.ownership_expr_moves_storage(value_id, lhs_id) { return true }
	}
	return false
}

fn (mut t Transformer) append_multi_if_assign_move_flag(tail GuardReturnTail, index int, moved bool, mut stmts []NodeId) {
	if moved && index < tail.assign_move_flags.len && tail.assign_move_flags[index].len > 0 {
		stmts << t.make_assign(t.make_ident(tail.assign_move_flags[index]), t.make_bool_literal(true))
	}
}

// Call after restoring the outer bindings, keeping the lowered scope's cleanup markers.
fn (mut t Transformer) finish_guard_assignments(scope NodeId, tail GuardReturnTail, staging GuardAssignStaging) NodeId {
	if staging.decls.len == 0 { return scope }
	mut stmts := staging.decls.clone()
	stmts << scope
	for i, lhs_id in tail.assign_lhs_ids {
		lhs := t.node_value(lhs_id)
		if lhs.kind == .ident && lhs.value == '_' { continue }
		mut lvalue := if lhs.kind == .ident && t.heaped_amp_locals[lhs.value] {
			t.make_prefix(.mul, t.make_ident(lhs.value))
		} else {
			t.transform_lvalue(lhs_id)
		}
		t.drain_pending(mut stmts)
		move_flag := staging.tail.assign_move_flags[i]
		if move_flag.len > 0 {
			lvalue = t.stabilize_transformed_lvalue_for_reuse(lvalue)
			t.drain_pending(mut stmts)
			mut drops := []NodeId{}
			t.append_owned_lvalue_drop_before_assign(lvalue,
				t.lvalue_type(staging.tail.assign_lhs_ids[i]), mut drops)
			stmts << t.make_if_with_skip_ownership_drops(t.make_prefix(.not,
				t.make_ident(move_flag)), t.make_block_skip_scope_drops(drops), t.make_empty())
		}
		stmts << t.make_assign_after_owned_drop(lvalue, staging.tail.assign_lhs_ids[i])
		t.invalidate_smartcast_for_lvalue(lhs_id)
	}
	return t.make_block_skip_scope_drops(stmts)
}

// guard_branch_stmts lowers the body of a guard branch.
fn (mut t Transformer) guard_branch_stmts(branch_id NodeId, tail GuardReturnTail) []NodeId {
	if tail.value_target_name.len > 0 {
		block_id := t.if_value_branch_block(branch_id, tail.value_target_name, tail.value_target_type)
		return t.a.children_of(&t.a.nodes[block_id]).clone()
	}
	if tail.assign_lhs_ids.len > 0 {
		block_id := t.multi_if_assign_block(branch_id, tail)
		return t.a.children_of(&t.a.nodes[block_id]).clone()
	}
	if tail.active {
		block_id := t.return_block_from_branch(branch_id, tail.ret_typ, tail.extra_return_vals,
			tail.source_return_id)
		return t.a.children_of(&t.a.nodes[block_id]).clone()
	}
	branch := t.node_value(branch_id)
	if branch.kind == .block { return t.transform_stmts(t.a.children_of(&branch)) }
	return t.transform_stmt(branch_id)
}

// guard_else_stmts lowers the `else` of a guard, which may continue an else-if chain.
fn (mut t Transformer) guard_else_stmts(else_id NodeId, tail GuardReturnTail) []NodeId {
	else_node := t.node_value(else_id)
	if else_node.kind == .if_expr {
		if tail.value_target_name.len > 0 {
			return t.build_if_value_chain(else_id, tail.value_target_name, tail.value_target_type)
		}
		if tail.assign_lhs_ids.len > 0 { return t.lower_multi_if_assign(else_node, tail) }
		if tail.active {
			return [
				t.build_return_if_chain(else_id, tail.ret_typ, tail.extra_return_vals,
					tail.source_return_id),
			]
		}
		return [t.transform_else_if_expr(else_id, else_node)]
	}
	return t.guard_branch_stmts(else_id, tail)
}

// try_expand_if_guard_with_tail expands a guard as try_expand_if_guard does. With an active
// tail the guard is the value of a `return`, so its binding gets the same storage as in the
// statement form and the branches end in that return.
@[direct_array_access]
fn (mut t Transformer) try_expand_if_guard_with_tail(node Node, tail GuardReturnTail) ?[]NodeId {
	if node.kind != .if_expr || node.children_count < 2 { return none }
	cond_id := t.first_child(node)
	cond := t.node_value(cond_id)
	if cond.kind != .decl_assign || cond.children_count < 2 { return none }
	lhs_id, rhs_id := t.operands(cond)
	lhs := t.node_value(lhs_id)
	if lhs.kind != .ident || lhs.value.len == 0 { return none }
	lhs_ids := t.multi_assign_lhs_ids(cond)
	if lhs_ids.len == 1 {
		if info := t.map_index_info(rhs_id) {
			if tail.active {
				// build_return_map_index_if_guard_chain lowers returned map guards.
				return none
			}
			return t.expand_map_index_if_guard(node, lhs.value, info, tail)
		}
		if info := t.array_index_info(rhs_id) {
			return t.expand_array_index_if_guard(node, lhs.value, info, tail)
		}
		if info := t.array_get_call_info(rhs_id) {
			return t.expand_array_index_if_guard(node, lhs.value, info, tail)
		}
		if info := t.channel_receive_info(rhs_id) {
			return t.expand_channel_receive_if_guard(node, lhs.value, info, tail)
		}
	}
	mut rhs_type := t.if_guard_optional_type_name(rhs_id)
	if !t.is_optional_type_name(rhs_type) { return none }
	rhs_type = t.qualify_optional_type(rhs_type)
	value_type := t.optional_base_type(rhs_type)

	tmp_name := t.new_temp(if_guard_temp_prefix)
	fresh_error := t.call_error_is_fresh(rhs_id)
	mut rhs_expr, source_clear := t.transform_if_guard_wrapper_source(rhs_id, rhs_type)
	if !t.is_optional_type_name(t.node_type(rhs_expr)) {
		rhs_node := t.node_value(rhs_expr)
		if is_selector(rhs_node) {
			rhs_expr = t.make_selector_op(t.first_child(rhs_node), rhs_node.value, rhs_type, rhs_node.op)
		} else {
			t.annotate(rhs_expr, rhs_type)
		}
	}
	mut prelude := []NodeId{}
	t.drain_pending(mut prelude)
	tmp_decl := t.make_decl_assign_typed(tmp_name, rhs_expr, rhs_type)
	ok_cond := t.make_named_selector(tmp_name, 'ok', flat.source_type_bool)
	source_clear_stmts := t.if_guard_source_clear_stmts(source_clear)
	saved_var_types := t.var_types.clone()
	heaped_state := t.save_heaped_local_state()
	smartcasts := t.save_guard_smartcasts()
	defer {
		t.restore_var_types(saved_var_types)
		t.restore_heaped_local_state(heaped_state)
	}
	mut value_decls := []NodeId{}
	mut binding_names := []string{}
	mut blank_drops := []NodeId{}
	if lhs_ids.len > 1 {
		t.append_guard_slot_decls(cond_id, rhs_id, lhs_ids, tmp_name, value_type, mut
			value_decls, mut binding_names, mut blank_drops)
	}
	if lhs_ids.len == 1 && lhs.value == '_' {
		// `if _ := f()` has no variable that frees the value of the call.
		if drop := t.discarded_or_value_drop(rhs_id, tmp_name) { blank_drops << drop }
	}
	if value_decls.len == 0 && lhs.is_mut && lhs_ids.len == 1 && lhs.value != '_' {
		if payload_ref := t.mut_optional_param_payload_ref(rhs_id, value_type) {
			value_decls << t.make_payload_ref_binding(lhs.value, payload_ref, value_type)
			binding_names << lhs.value
		}
	}
	if value_decls.len == 0 && lhs.value != '_' && value_type != flat.source_type_void {
		value_decls << t.make_guard_value_decls(lhs.value, t.make_named_selector(tmp_name, 'value', value_type), value_type)
		binding_names << lhs.value
	}

	then_id := t.child(node, 1)
	mut then_children := []NodeId{}
	t.finish_guard_binding(node, mut value_decls)
	then_children << value_decls
	then_children << blank_drops
	then_children << t.guard_branch_stmts(then_id, guard_assignment_tail(tail, binding_names))
	then_block := t.make_block_prefix_scope_drops(then_children)
	then_invalidated := t.reset_guard_smartcasts(smartcasts)
	mut else_block := flat.empty_node
	if node.children_count >= 3 {
		// The `else` branch changes the restored bindings in place (its `err`),
		// so preserve the saved array for the final restore on return.
		t.restore_var_types(saved_var_types.clone())
		t.restore_heaped_local_state(heaped_state)
		else_id := t.child(node, 2)
		else_block = t.transform_if_guard_else_block(else_id, tmp_name, false, tail, fresh_error)
	} else if fresh_error {
		else_block = t.make_guard_error_drop(tmp_name, [])
	}
	t.merge_guard_smartcasts(smartcasts, then_invalidated)
	mut expanded := []NodeId{cap: prelude.len + 3}
	expanded << prelude
	expanded << tmp_decl
	expanded << source_clear_stmts
	expanded << t.make_if(ok_cond, then_block, else_block)
	return expanded
}

fn (mut t Transformer) expand_channel_receive_if_guard(node Node, lhs_name string, info ChannelReceiveInfo, tail GuardReturnTail) ?[]NodeId {
	val_name := t.new_temp('chan_val')
	ok_name := t.new_temp('chan_ok')
	channel_name := t.new_temp('chan_src')
	outer_pending := t.take_pending()
	channel_expr := t.transform_expr(info.channel_id)
	mut prelude := []NodeId{}
	t.drain_pending(mut prelude)
	prelude << t.make_decl_assign_typed(val_name, t.zero_value_for_type(info.value_type), info.value_type)
	mut channel_source := channel_expr
	if info.needs_deref {
		channel_source = t.make_prefix(.mul, channel_source)
	}
	channel_cast := t.make_cast(source_type_id('&sync.Channel'), channel_source, source_type_id('&sync.Channel'))
	prelude << t.make_decl_assign_typed(channel_name, channel_cast, source_type_id('&sync.Channel'))
	t.mark_fn_used('sync__Channel__pop')
	pop_call := t.make_call_typed('sync__Channel__pop', [t.make_ident(channel_name),
		t.make_prefix(.amp, t.make_ident(val_name))], flat.source_type_bool)
	prelude << t.make_decl_assign_typed(ok_name, pop_call, flat.source_type_bool)

	then_id := t.child(node, 1)
	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	smartcasts := t.save_guard_smartcasts()
	mut then_children := []NodeId{}
	if lhs_name != '_' {
		then_children << t.make_guard_value_decls(lhs_name, t.make_ident(val_name), info.value_type)
	}
	t.finish_guard_binding(node, mut then_children)
	then_children << t.guard_branch_stmts(then_id, guard_assignment_tail(tail, [lhs_name]))
	then_invalidated := t.reset_guard_smartcasts(smartcasts)
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)
	then_block := t.make_block(then_children)

	mut else_block := flat.empty_node
	if node.children_count >= 3 {
		else_block = t.transform_if_guard_else_block(t.child(node, 2), channel_name, true, tail, false)
	}
	t.merge_guard_smartcasts(smartcasts, then_invalidated)
	t.pending_stmts = outer_pending
	mut expanded := []NodeId{cap: prelude.len + 1}
	expanded << prelude
	expanded << t.make_if(t.make_ident(ok_name), then_block, else_block)
	return expanded
}

// optional_result_expr_type_name supports optional result expr type name handling for Transformer.
fn (mut t Transformer) optional_result_expr_type_name(id NodeId) u32 {
	if id < 0 { return 0 }
	if !isnil(t.tc) {
		node := t.node_value(id)
		if node.kind == .call {
			if decode_ret_id := t.json_decode_or_expr_type(id, node) {
				return decode_ret_id
			}
			if specialized_ret_id := t.specialized_interface_method_call_return_type(id, node) {
				if t.is_optional_type_name(specialized_ret_id) {
					return specialized_ret_id
				}
			}
			concrete_ret_id := t.concrete_generic_call_return_type(id, node)
			if t.is_optional_type_name(concrete_ret_id) { return concrete_ret_id }
			if name := t.tc.resolved_call_name(id) {
				if ret := t.tc.fn_ret_types[name] {
					if ret_name_id := t.optional_type_name_from_type(ret) {
						return ret_name_id
					}
				}
			}
			ret_name_id := t.get_call_return_type(id, node)

			if t.is_optional_type_name(ret_name_id) { return ret_name_id }
		}
		if typ := t.tc.expr_type(id) {
			if typ_name_id := t.optional_type_name_from_type(typ) {
				return typ_name_id
			}
		}
	}
	return t.node_type(id)
}

fn (t &Transformer) optional_type_name_from_type(typ types.Type) ?u32 {
	if typ is types.OptionType {
		base_id := t.value_type_name(typ.base_type)
		return flat.source_type_composition_one(.option, if typ.base_type is types.Void || base_id == transform_identity_option_payload {
			flat.source_type_void
		} else {
			base_id
		})
	}
	if typ is types.ResultType {
		base_id := t.value_type_name(typ.base_type)
		return flat.source_type_composition_one(.result, if typ.base_type is types.Void || base_id == transform_identity_option_payload {
			flat.source_type_void
		} else {
			base_id
		})
	}
	typ_name := typ.source_type_id()
	if t.is_optional_type_name(typ_name) { return typ_name }
	return none
}

// make_guard_error_drop frees the error of a failed guard whose `else` has no `err`, and then
// runs `stmts`. The source has no scope for this block.
fn (mut t Transformer) make_guard_error_drop(tmp_name string, stmts []NodeId) NodeId {
	err_expr := t.result_error_expr(t.make_ident(tmp_name))
	if err_expr < 0 { return if stmts.len == 0 { flat.empty_node } else { t.make_block(stmts) } }
	mut children := [t.make_call_stmt('drop_owned', [err_expr])]
	children << stmts
	return t.make_block_skip_scope_drops(children)
}

// transform_if_guard_else_block transforms transform if guard else block data for transform.
// `fresh_error` tells that nothing else frees the error of the guard.
fn (mut t Transformer) transform_if_guard_else_block(else_id NodeId, err_source string, channel_receive bool, tail GuardReturnTail, fresh_error bool) NodeId {
	if t.a.nodes[else_id].kind == .if_expr {
		else_block := t.guard_else_block(else_id, tail)
		if !fresh_error { return else_block }
		return t.make_guard_error_drop(err_source, [else_block])
	}
	drop_err := fresh_error && t.or_err_reads_only(else_id, false)
	heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(heaped_state)
	}
	mut children := []NodeId{}
	err_expr := if channel_receive {
		t.mark_fn_used('sync__Channel__closed_error')
		t.make_call_typed('sync__Channel__closed_error', [t.make_ident(err_source)],
			source_type_id('IError'))
	} else {
		t.result_error_expr(t.make_ident(err_source))
	}
	error_tail := if err_expr >= 0 { guard_assignment_tail(tail, ['err']) } else { tail }
	staging := t.stage_guard_assignments(error_tail, err_expr >= 0)
	err_scope := t.enter_implicit_err_scope(err_expr >= 0)
	t.append_implicit_err_decl(mut children, err_expr)
	if drop_err && err_expr >= 0 { children << t.make_err_drop_defer() }
	children << t.guard_else_stmts(else_id, staging.tail)
	t.leave_implicit_err_scope(err_scope)
	return t.finish_guard_assignments(t.make_block(children), tail, staging)
}

// guard_else_block lowers the `else` of a guard that binds no error.
fn (mut t Transformer) guard_else_block(else_id NodeId, tail GuardReturnTail) NodeId {
	heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(heaped_state)
	}
	stmts := t.guard_else_stmts(else_id, tail)
	if stmts.len == 1 && t.a.nodes[else_id].kind == .if_expr && !tail.active {
		return stmts[0]
	}
	return t.make_block(stmts)
}

// transform_else_if_expr transforms transform else if expr data for transform.
fn (mut t Transformer) transform_else_if_expr(else_id NodeId, else_node Node) NodeId {
	if expanded := t.try_expand_if_guard(else_id, else_node) {
		// The checker has no scope for this wrapper, only for the branches of the
		// guard, so it must not consume a cleanup slot. Otherwise every later scope
		// of the function gets the cleanup of the scope before it.
		return t.make_block_skip_scope_drops(expanded)
	}
	outer_pending := t.take_pending()
	new_if := t.transform_if_branches_with_smartcast(else_id, else_node)
	mut local_pending := t.pending_stmts.clone()
	t.pending_stmts = outer_pending
	if local_pending.len == 0 { return new_if }
	local_pending << new_if
	// The wrapper holds lowered condition statements, not a source lexical scope.
	// Its nested branches still consume their own checker cleanup slots.
	return t.make_block_skip_scope_drops(local_pending)
}

// expand_map_index_if_guard builds expand map index if guard data for transform.
fn (mut t Transformer) expand_map_index_if_guard(node Node, lhs_name string, info MapIndexInfo, tail GuardReturnTail) ?[]NodeId {
	outer_pending := t.take_pending()
	map_expr := t.stable_expr_for_reuse(info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	ptr_name := t.new_temp(map_ptr_temp_prefix)
	key_expr := t.transform_expr_for_type(info.key_id, info.key_type)
	mut prelude := []NodeId{}
	t.drain_pending(mut prelude)
	prelude << t.make_decl_assign_typed(key_name, key_expr, info.key_storage_type)
	prelude << t.make_decl_assign_typed(ptr_name, t.make_map_get_check_expr(map_expr, info.base_type, key_name), flat.source_type_voidptr)
	t.append_owned_map_lookup_key_drop(info, key_name, mut prelude)

	ptr_found := t.make_infix(.ne, t.make_ident(ptr_name), t.a.add(.nil_literal))
	value_is_optional := t.is_optional_type_name(info.value_type)
	mut guard_value_type := info.value_type
	ptr_value := t.make_prefix(.mul, t.make_cast(pointer_to(info.value_type), t.make_ident(ptr_name),
		pointer_to(info.value_type)))
	mut value_expr := ptr_value
	mut found_cond := ptr_found
	if value_is_optional {
		guard_value_type = t.qualified_optional_base(info.value_type)
		found_cond = t.make_infix(.logical_and, ptr_found,
			t.make_selector(ptr_value, 'ok', flat.source_type_bool))
		value_expr = t.make_selector(ptr_value, 'value', guard_value_type)
	}

	then_id := t.child(node, 1)
	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	smartcasts := t.save_guard_smartcasts()
	mut then_children := []NodeId{}
	// A discarded binding (`if _ := m[k]`) only tests key presence; the value is
	// never read, so skip the value dereference. If the value type is unresolved, the
	// dereference would emit an invalid `void __discard = *(void*)ptr`.
	if lhs_name != '_' {
		value := t.clone_map_guard_value(node, value_expr, guard_value_type, mut then_children)
		then_children << t.make_guard_value_decls(lhs_name, value, guard_value_type)
	}
	t.finish_guard_binding(node, mut then_children)
	then_children << t.guard_branch_stmts(then_id, guard_assignment_tail(tail, [lhs_name]))
	then_block := t.make_block_prefix_scope_drops(then_children)
	then_invalidated := t.reset_guard_smartcasts(smartcasts)
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)

	mut else_block := flat.empty_node
	if node.children_count >= 3 {
		else_id := t.child(node, 2)
		else_block = t.transform_map_index_if_guard_else_block(else_id, ptr_name,
			info.value_type, tail)
	}
	t.merge_guard_smartcasts(smartcasts, then_invalidated)
	t.pending_stmts = outer_pending
	mut expanded := []NodeId{cap: prelude.len + 1}
	expanded << prelude
	expanded << t.make_if(found_cond, then_block, else_block)
	return expanded
}

// clone_map_guard_value copies the value that the guard `if mut v := m[k] {` reads if its block
// changes `v` (see ownership_copy_changed_guard). The map still owns the original value.
fn (mut t Transformer) clone_map_guard_value(if_node Node, value NodeId, typ u32, mut result []NodeId) NodeId {
	guard := t.child_value(if_node, 0)
	if guard.kind != .decl_assign || guard.children_count != 2 {
		return value
	}
	source_id := t.child(guard, 1)
	if !t.borrowed_projection_clone_required(source_id, typ) {
		return value
	}
	cloned := t.make_borrowed_read_clone(source_id, value, typ)
	t.drain_pending(mut result)
	return cloned
}

fn (mut t Transformer) transform_map_index_if_guard_else_block(else_id NodeId, ptr_name string, value_type_id u32, tail GuardReturnTail) NodeId {
	if t.a.nodes[else_id].kind == .if_expr { return t.guard_else_block(else_id, tail) }
	heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(heaped_state)
	}
	is_result := has_shape(t.normalize_type_alias(value_type_id), .result_type)
	error_tail := if is_result { guard_assignment_tail(tail, ['err']) } else { tail }
	staging := t.stage_guard_assignments(error_tail, is_result)
	err_scope := t.enter_implicit_err_scope(is_result)
	mut children := []NodeId{}
	if is_result && t.has_ierror_interface() {
		zero := t.make_struct_init(source_type_id('IError'))
		t.append_implicit_err_decl(mut children, zero)
		pointer := t.make_ident(ptr_name)
		found := t.make_infix(.ne, pointer, t.a.add(.nil_literal))
		pointer_type := pointer_to(value_type_id)
		cast := t.cast_to(pointer_type, pointer)
		stored := t.make_selector(t.make_prefix(.mul, cast), 'err', source_type_id('IError'))
		missing := t.make_call_typed('error', [
			t.make_string_literal('map key does not exist'),
		], source_type_id('IError'))
		err_target := if t.heaped_amp_locals['err'] {
			t.make_prefix(.mul, t.make_ident('err'))
		} else {
			t.make_ident('err')
		}
		present_branch := t.make_block([t.make_assign(err_target, stored)])
		missing_branch := t.make_block([t.make_assign(err_target, missing)])
		children << t.make_if(found, present_branch, missing_branch)
	}
	children << t.guard_else_stmts(else_id, staging.tail)
	t.leave_implicit_err_scope(err_scope)
	return t.finish_guard_assignments(t.make_block(children), tail, staging)
}

// expand_array_index_if_guard builds expand array index if guard data for transform.
fn (mut t Transformer) expand_array_index_if_guard(node Node, lhs_name string, info ArrayIndexInfo, tail GuardReturnTail) ?[]NodeId {
	outer_pending := t.take_pending()
	array_expr := t.stable_expr_for_reuse(info.base_id)
	index_name := t.new_temp('arr_idx')
	index_expr := t.transform_expr(info.index_id)
	mut prelude := []NodeId{}
	t.drain_pending(mut prelude)
	prelude << t.make_decl_assign_typed(index_name, index_expr, flat.source_type_int)

	lower_ok := t.make_infix(.ge, t.make_ident(index_name), t.make_int_literal(0))
	upper_ok := t.make_infix(.lt, t.make_ident(index_name), t.array_index_len_expr(info, array_expr))
	found_cond := t.make_infix(.logical_and, lower_ok, upper_ok)

	then_id := t.child(node, 1)
	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	smartcasts := t.save_guard_smartcasts()
	mut then_children := []NodeId{}
	mut guard_value_type := info.value_type
	mut value_expr := t.make_index(array_expr, t.make_ident(index_name), info.value_type)
	if t.is_optional_type_name(info.value_type) {
		guard_value_type = t.qualified_optional_base(info.value_type)
		opt_name := t.new_temp('arr_opt')
		value_expr = t.make_named_selector(opt_name, 'value', guard_value_type)
		then_children << t.make_decl_assign_typed(opt_name, t.make_index(array_expr, t.make_ident(index_name), info.value_type), info.value_type)
	}
	source_id := t.child(t.child_value(node, 0), 1)
	value_expr = t.clone_found_value(source_id, value_expr, guard_value_type, mut then_children)
	then_children << t.make_guard_value_decls(lhs_name, value_expr, guard_value_type)
	t.finish_guard_binding(node, mut then_children)
	then_children << t.guard_branch_stmts(then_id, guard_assignment_tail(tail, [lhs_name]))
	then_invalidated := t.reset_guard_smartcasts(smartcasts)
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)
	then_block := t.make_block_prefix_scope_drops(then_children)

	mut else_block := flat.empty_node
	if node.children_count >= 3 {
		else_block = t.guard_else_block(t.child(node, 2), tail)
	}
	t.merge_guard_smartcasts(smartcasts, then_invalidated)
	mut selected_block := then_block
	if t.is_optional_type_name(info.value_type) && then_children.len > 0 {
		opt_decl := then_children[0]
		opt_name := t.a.nodes[int(t.child(&t.a.nodes[opt_decl], 0))].value
		ok_cond := t.make_named_selector(opt_name, 'ok', flat.source_type_bool)
		mut inner_children := []NodeId{}
		for i in 1 .. then_children.len {
			inner_children << then_children[i]
		}
		inner_if := t.make_if(ok_cond, t.make_block_prefix_scope_drops(inner_children), else_block)
		selected_block = t.make_block([opt_decl, inner_if])
	}
	t.pending_stmts = outer_pending
	mut expanded := []NodeId{cap: prelude.len + 1}
	expanded << prelude
	expanded << t.make_if(found_cond, selected_block, else_block)
	return expanded
}

// try_expand_if_expr_value detects an if-expression used as a value and
// lowers it to a mutable temporary so that the C backend sees a simple
// variable instead of a gcc statement-expression.
//
//   x := if cond { a } else { b }
// becomes:
//   mut __if_tmp_N := zero_value
//   if cond { __if_tmp_N = a } else { __if_tmp_N = b }
//   x := __if_tmp_N
fn (mut t Transformer) try_expand_if_expr_value(id NodeId, node Node) ?NodeId {
	if node.kind != .if_expr { return none }
	// An if-expression used as a value must have both then and else branches.
	if node.children_count < 3 { return none }
	mut result_type := t.if_expr_result_type(id, node)
	if guard_result_type := t.if_expr_guard_result_type(node) {
		result_type = guard_result_type
	}
	if !is_nonvoid_type(result_type) { return none }
	return t.try_expand_if_expr_value_for_type(id, node, result_type)
}

fn (mut t Transformer) if_expr_guard_result_type(node Node) ?u32 {
	if node.kind != .if_expr || node.children_count < 3 { return none }
	cond := t.child_value(node, 0)
	if cond.kind != .decl_assign || cond.children_count < 2 { return none }
	lhs_id, rhs_id := t.operands(cond)
	lhs := t.node_value(lhs_id)
	if lhs.kind != .ident || lhs.value.len == 0 { return none }
	mut rhs_type := t.if_guard_optional_type_name(rhs_id)
	if !t.is_optional_type_name(rhs_type) { return none }
	rhs_type = t.qualify_optional_type(rhs_type)
	value_type := t.optional_base_type(rhs_type)

	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	if lhs.value != '_' && value_type != flat.source_type_void {
		t.clear_heaped_local_binding(lhs.value)
		t.set_var_type(lhs.value, value_type)
	}
	then_type := t.stmt_value_type(t.child(node, 1))

	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)

	err_scope := t.enter_implicit_err_scope(has_shape(rhs_type, .result_type))
	else_id := t.child(node, 2)
	else_node := t.node_value(else_id)
	else_type := if else_node.kind == .if_expr {
		if nested_id := t.if_expr_guard_result_type(else_node) {
			nested_id
		} else {
			t.if_expr_result_type(else_id, else_node)
		}
	} else {
		t.stmt_value_type(else_id)
	}
	t.leave_implicit_err_scope(err_scope)

	mut result := u32(0)
	if then_type != 0 {
		result = t.merge_if_expr_types(result, t.normalize_type_alias(then_type))
	}
	if else_type != 0 {
		result = t.merge_if_expr_types(result, t.normalize_type_alias(else_type))
	}
	if !is_nonvoid_type(result) || result == flat.source_type_unknown {
		return none
	}
	return result
}

// try_expand_if_expr_value_for_type
// supports helper handling in transform.
fn (mut t Transformer) try_expand_if_expr_value_for_type(id NodeId, node Node, result_type_id u32) ?NodeId {
	if node.kind != .if_expr || node.children_count < 3 || result_type_id == u32(0)
		|| result_type_id == flat.source_type_void {
		return none
	}
	mut actual_result_type := result_type_id
	branch_type := t.if_expr_branch_result_type(node)
	borrowed_result := is_pointer_type(result_type_id)
		&& t.normalize_type_alias(raw_base(result_type_id)) == t.normalize_type_alias(branch_type)
	if borrowed_result || t.if_expr_branch_overrides_sum_target(branch_type, result_type_id) {
		actual_result_type = branch_type
	} else if actual_result_type == flat.source_type_int && branch_type != u32(0) && branch_type != flat.source_type_int
		&& branch_type != flat.source_type_unknown && branch_type != flat.source_type_void {
		// In declaration contexts the target type defaults to int before the
		// branch values are inspected. A default int target does not reflect a
		// non-int merged branch type (e.g. an if-expression whose branches are
		// generic f64 calls like math.min), so use the branch type itself.
		actual_result_type = branch_type
	}
	if has_shape(branch_type, .option_type)
		&& !t.is_optional_type_name(actual_result_type) {
		// Branches of explicit option casts (`?T(x)`, `?T(none)`) are option
		// values. A payload-typed temporary cannot hold their assignments
		// (incompatible C types), so keep the option type itself, as the
		// assignment form already does.
		actual_result_type = branch_type
	}
	if !borrowed_result {
		if select_type := t.scalar_select_type(node, actual_result_type) {
			return t.lower_scalar_select(node, select_type)
		}
	}
	tmp_name := t.new_temp(if_val_temp_prefix)
	outer_pending := t.take_pending()

	mut prelude := []NodeId{}
	prelude << t.make_staging_value_decl(tmp_name, actual_result_type)
	for stmt in t.build_if_value_chain(id, tmp_name, actual_result_type) {
		prelude << stmt
	}

	t.pending_stmts = outer_pending
	t.pending_stmts << prelude
	tmp := t.make_ident_typed(tmp_name, actual_result_type)
	if borrowed_result { return t.coerce_transformed_expr_to_type(tmp, id, result_type_id) }
	return tmp
}

// scalar_select_type returns the result type of an if-expression value that is
// a plain select between two scalars: a scalar result, and a condition and one
// expression per branch built only from literals, names, field and array reads,
// casts and operators. When transforming those operands adds no statements, the
// if-expression can stay in place and the C backend emits a conditional cast to
// the V result type so that C's arithmetic conversions cannot widen it. Lowering
// it to a temporary assigned in an if statement computes the same value, but C
// compilers then do not vectorize loops that contain the select.
fn (t &Transformer) scalar_select_type(node Node, result_type_id u32) ?u32 {
	if node.kind != .if_expr || node.children_count != 3 { return none }
	mut select_type := t.normalize_type_alias(result_type_id)
	if select_type == transform_identity_int_literal {
		select_type = flat.source_type_int
	} else if select_type == transform_identity_float_literal {
		select_type = flat.source_type_f64
	}
	if !t.is_scalar_select_type(select_type) || !t.is_scalar_select_type(t.if_expr_branch_result_type(node)) {
		return none
	}
	if !t.is_plain_select_expr(t.first_child(node), 0) { return none }
	for i in 1 .. 3 {
		branch_id := t.child(node, i)
		if branch_id < 0 { return none }
		branch := t.node_value(branch_id)
		if branch.kind != .block || branch.children_count != 1 { return none }
		stmt_id := t.first_child(branch)
		if stmt_id < 0 { return none }
		stmt := t.node_value(stmt_id)
		if stmt.kind != .expr_stmt || stmt.children_count != 1 || !t.is_plain_select_expr(t.first_child(stmt), 0) {
			return none
		}
	}
	return select_type
}

// lower_scalar_select transforms the condition and branch values of a select
// found by scalar_select_type as expressions, as build_if_value_chain does, and
// keeps them in an if-expression cast to the result type; the C backend emits
// `(T)(cond ? a : b)`. Some accepted operands still lower to statements (for
// example a struct pointer equality that compares the values through a
// temporary). Those statements must only run with their branch, so when either
// branch value produces any, the select is assigned to a temporary in an if
// statement whose branches hold their own statements, as the general lowering does.
fn (mut t Transformer) lower_scalar_select(node Node, select_type u32) NodeId {
	cond := t.transform_and_chain_smartcasts(t.first_child(node))
	outer_pending := t.take_pending()
	mut values := []NodeId{cap: 2}
	mut branch_stmts := [][]NodeId{cap: 2}
	for i in 1 .. 3 {
		branch := t.a.child_node(node, i)
		stmt := t.first_child_node(branch)
		values << t.transform_if_branch_value(t.first_child(stmt), select_type)
		branch_stmts << t.pending_stmts.clone()
		t.pending_stmts.clear()
	}
	t.pending_stmts = outer_pending
	// The checker gave each branch block of the source if-expression a scope destructor slot,
	// which the C backend consumes only for blocks it emits as statements. A conditional
	// expression emits none, so the later scopes would take the wrong slots.
	keeps_scope_slots := !isnil(t.tc) && t.tc.records_scope_drops()
	if branch_stmts[0].len == 0 && branch_stmts[1].len == 0 && !keeps_scope_slots {
		// Conditional branches have no typed assignment to load pointer-backed
		// scalar bindings, such as mutable array iterators. Make that load explicit.
		for i, value in values {
			values[i] = t.coerce_transformed_expr_to_type(value, value, select_type)
		}
		choice := t.make_if(cond, t.make_block([t.make_expr_stmt(values[0])]),
			t.make_block([t.make_expr_stmt(values[1])]))
		t.annotate(choice, select_type)
		cast := t.cast_to(select_type, choice)
		t.annotate(cast, select_type)
		return cast
	}
	tmp_name := t.new_temp(if_val_temp_prefix)
	t.pending_stmts << t.make_staging_value_decl(tmp_name, select_type)
	mut blocks := []NodeId{cap: 2}
	for i, value in values {
		mut stmts := branch_stmts[i].clone()
		stmts << t.make_named_assign(tmp_name, value)
		blocks << t.make_block(stmts)
	}
	t.pending_stmts << t.make_if(cond, blocks[0], blocks[1])
	return t.make_ident_typed(tmp_name, select_type)
}

// is_scalar_select_type reports whether a value of the type is a C arithmetic
// scalar: a bool, number, rune or literal number.
fn (t &Transformer) is_scalar_select_type(type_id u32) bool {
	return t.normalize_type_alias(type_id) in [flat.source_type_bool, flat.source_type_int,
		flat.source_type_i8, flat.source_type_i16, flat.source_type_i32, flat.source_type_i64,
		flat.source_type_isize, flat.source_type_uint, flat.source_type_u8, flat.source_type_u16,
		flat.source_type_u32, flat.source_type_u64, flat.source_type_usize, flat.source_type_f32,
		flat.source_type_f64, flat.source_type_rune, transform_identity_int_literal,
		transform_identity_float_literal]
}

// is_plain_select_expr reports whether an expression is a number or bool
// literal, a name, a field read, an array element read, a cast, or a unary
// or binary operator over such expressions, each with a scalar or pointer
// value. lower_scalar_select handles operands that still lower to statements.
fn (t &Transformer) is_plain_select_expr(id NodeId, depth int) bool {
	if id < 0 || depth > 16 { return false }
	node := t.node_value(id)
	match node.kind {
		.int_literal, .float_literal, .bool_literal, .char_literal {
			return true
		}
		.ident {}
		.paren, .cast_expr {
			if node.children_count != 1 || !t.is_plain_select_expr(t.first_child(node), depth + 1) {
				return false
			}
		}
		.prefix {
			if node.op !in [.minus, .not, .bit_not] || node.children_count != 1
				|| !t.is_plain_select_expr(t.first_child(node), depth + 1) {
				return false
			}
		}
		.infix {
			if node.op !in [.plus, .minus, .mul, .div, .mod, .eq, .ne, .lt, .gt, .le, .ge, .amp,
				.pipe, .xor, .left_shift, .right_shift, .right_shift_unsigned, .logical_and,
				.logical_or]
				|| node.children_count != 2 || !t.is_plain_select_expr(t.first_child(node), depth + 1)
				|| !t.is_plain_select_expr(t.child(node, 1), depth + 1) {
				return false
			}
		}
		.selector {
			if node.children_count != 1 || !t.is_plain_select_operand(t.first_child(node), depth + 1) {
				return false
			}
		}
		.index {
			base_id := t.first_child(node)
			if node.children_count != 2 || !t.node_type_is_array(base_id)
				|| !t.is_plain_select_operand(base_id, depth + 1)
				|| !t.is_plain_select_expr(t.child(node, 1), depth + 1) {
				return false
			}
		}
		else {
			return false
		}
	}
	value_type := t.normalized_node_type(id)
	return t.is_scalar_select_type(value_type) || is_pointer_type(value_type)
		|| is_builtin_pointer(value_type)
}

// is_plain_select_operand reports whether the base of a field or element read
// is a name, or a field or element read of a name, of any type.
fn (t &Transformer) is_plain_select_operand(id NodeId, depth int) bool {
	if id < 0 || depth > 16 { return false }
	node := t.node_value(id)
	return match node.kind {
		.ident {
			true
		}
		.paren, .selector {
			node.children_count == 1 && t.is_plain_select_operand(t.first_child(node), depth + 1)
		}
		.index {
			node.children_count == 2 && t.node_type_is_array(t.first_child(node))
				&& t.is_plain_select_operand(t.first_child(node), depth + 1)
				&& t.is_plain_select_expr(t.child(node, 1), depth + 1)
		}
		else {
			false
		}
	}
}

// if_expr_branch_overrides_sum_target supports if_expr_branch_overrides_sum_target handling.
fn (t &Transformer) if_expr_branch_overrides_sum_target(branch_type_id u32, target_type_id u32) bool {
	if branch_type_id == 0 || target_type_id == 0 { return false }
	if is_array_type(branch_type_id) {
		branch_elem := raw_base(branch_type_id)
		if unqualified_type(target_type_id) == unqualified_type(branch_elem) {
			return true
		}
	}
	resolved_target := t.resolve_sum_name(target_type_id)
	if resolved_target == 0 || !t.sum_types.contains(resolved_target) { return false }
	clean_branch := t.trim_pointer_type(branch_type_id)
	if t.sum_target_accepts_variant_type(resolved_target, clean_branch) { return false }
	branch_sum := t.resolve_sum_name(clean_branch)
	variant_sum := t.resolve_sum_name(t.find_sum_type_for_variant(clean_branch))
	return branch_sum != resolved_target && variant_sum != resolved_target
}

// if_expr_result_type supports if expr result type handling for Transformer.
fn (t &Transformer) if_expr_result_type(id NodeId, node Node) u32 {
	mut node_typ := u32(0)
	if node.typ != 0 {
		typ_id := t.normalize_type_alias(node.typ)
		if typ_id !in [transform_source_type_array, transform_source_type_map] {
			node_typ = typ_id
		}
	}
	mut checked_typ := u32(0)
	if !isnil(t.tc) {
		if typ := t.tc.expr_type(id) {
			name_id := typ.source_type_id()
			if name_id != 0 {
				checked_typ = t.normalize_type_alias(name_id)
			}
		}
	}
	branch_typ := t.if_expr_branch_result_type(node)
	if branch_typ == flat.source_type_rune && !isnil(t.tc) {
		checked := t.tc.resolve_type(id).source_type_id()
		if t.normalize_type_alias(checked) == flat.source_type_u8 {
			// Preserve byte inference when a rune literal is the first branch.
			return checked
		}
	}
	if !isnil(t.tc) {
		if file := t.a.source_files[node.pos.id] {
			if t.tc.translated_files[file.name] {
				resolved_id := t.normalize_type_alias(t.tc.resolve_type(id).source_type_id())
				if t.translated_if_numeric_type(branch_typ)
					&& t.translated_if_numeric_type(resolved_id) {
					return resolved_id
				}
			}
		}
	}
	if branch_typ in [u32(0), flat.source_type_unknown] && checked_typ in [
		u32(0),
		flat.source_type_unknown,
	]
		&& node_typ in [u32(0), flat.source_type_unknown] && t.if_expr_has_c_macro_values(node) {
		return flat.source_type_int
	}
	if is_array_type(branch_typ) && t.is_fixed_array_type(checked_typ)
		&& fixed_array_elem_type(checked_typ) == t.array_elem_type(branch_typ) {
		return branch_typ
	}
	if is_array_type(branch_typ) && t.is_fixed_array_type(node_typ)
		&& fixed_array_elem_type(node_typ) == t.array_elem_type(branch_typ) {
		return branch_typ
	}
	if is_array_type(branch_typ) && !is_array_type(checked_typ) && !is_array_type(node_typ) {
		return branch_typ
	}
	if t.if_expr_branch_type_overrides(branch_typ, checked_typ) {
		return branch_typ
	}
	if t.if_expr_branch_type_overrides(branch_typ, node_typ) {
		return branch_typ
	}
	if checked_typ != 0 && checked_typ !in [expr_array_type_id, expr_map_type_id] {
		return checked_typ
	}
	if node_typ != 0 { return node_typ }
	if branch_typ != 0 { return branch_typ }
	return 0
}

fn (t &Transformer) if_expr_has_c_macro_values(node Node) bool {
	if node.kind != .if_expr || node.children_count < 3 { return false }
	return t.if_branch_is_c_macro_value(t.child(node, 1))
		&& t.if_branch_is_c_macro_value(t.child(node, 2))
}

fn (t &Transformer) if_branch_is_c_macro_value(id NodeId) bool {
	node := t.checked_node(id) or { return false }
	if node.kind == .if_expr { return t.if_expr_has_c_macro_values(node) }
	if node.kind in [.block, .expr_stmt, .paren] && node.children_count > 0 {
		return t.if_branch_is_c_macro_value(t.last_child(node))
	}
	if !is_selector(node) { return false }
	base := t.first_child_node(node)
	return base.kind == .ident && base.value == 'C'
}

// if_expr_branch_type_overrides supports if expr branch type overrides handling for Transformer.
fn (t &Transformer) if_expr_branch_type_overrides(branch_typ_id u32, stale_typ_id u32) bool {
	if branch_typ_id == 0 || stale_typ_id == 0 || branch_typ_id == stale_typ_id { return false }
	if stale_typ_id in [transform_source_type_array, transform_source_type_map,
		flat.source_type_unknown] {
		return true
	}
	if stale_typ_id == flat.source_type_int {
		local_branch := type_in_module(t.cur_module, branch_typ_id)
		if branch_typ_id in t.structs || local_branch in t.structs { return true }
	}
	if t.is_optional_type_name(stale_typ_id) && !t.is_optional_type_name(branch_typ_id) {
		return t.normalize_type_alias(t.optional_base_type(stale_typ_id)) == t.normalize_type_alias(branch_typ_id)
	}
	if stale_typ_id in t.enum_types && branch_typ_id == flat.source_type_int { return false }
	stale_shape := source_type_shape(stale_typ_id)
	branch_shape := source_type_shape(branch_typ_id)
	if stale_shape.has(.pointer) && branch_shape.has(.pointer) {
		stale_inner := raw_base(stale_typ_id)
		branch_inner := raw_base(branch_typ_id)
		if stale_inner in [flat.source_type_int, flat.source_type_void, flat.source_type_unknown]
			&& branch_inner !in [flat.source_type_int, flat.source_type_void, flat.source_type_unknown] {
			return true
		}
	}
	if stale_shape.has(.array_type) || t.is_fixed_array_type(stale_typ_id) {
		return !branch_shape.has(.array_type) && !t.is_fixed_array_type(branch_typ_id)
	}
	return stale_shape.has(.map_type) && !branch_shape.has(.map_type)
}

// if_expr_branch_result_type supports if expr branch result type handling for Transformer.
fn (t &Transformer) if_expr_branch_result_type(node Node) u32 {
	mut result := u32(0)
	if node.children_count >= 2 {
		mut then_smartcasts :=
			t.smartcast_contexts_from_is_exprs(t.extract_all_is_exprs(t.first_child(node)))
		// A guard binds a fresh variable even if an earlier scope used the same name.
		then_smartcasts << t.if_guard_binding_smartcasts(t.first_child(node))
		then_type := t.stmt_value_type_with_smartcasts(t.child(node, 1), then_smartcasts)

		if then_type != 0 {
			result = t.merge_translated_if_expr_types(node, result, t.normalize_type_alias(then_type))
		}
	}
	if node.children_count >= 3 {
		else_id := t.child(node, 2)
		else_node := t.node_value(else_id)
		else_type := if else_node.kind == .if_expr {
			t.if_expr_result_type(else_id, else_node)
		} else {
			mut contexts := t.smartcast_contexts_from_is_exprs(t.none_eq_chain_smartcasts(t.first_child(node)))
			// Do not reuse entry narrowing for a binding written before the tail.
			if else_node.kind == .block && else_node.children_count > 1 {
				for i := contexts.len - 1; i >= 0; i-- {
					name := contexts[i].expr_name
					if t.node_assigns_local(else_id, name)
						|| (name.contains('.') && t.operand_writes_storage(else_id)) {
						contexts.delete(i)
					}
				}
			}
			if contexts.len == 0 {
				t.stmt_value_type(else_id)
			} else {
				t.stmt_value_type_with_smartcasts(else_id, contexts)
			}
		}
		if else_type != 0 {
			result = t.merge_translated_if_expr_types(node, result, t.normalize_type_alias(else_type))
		}
	}
	return result
}

fn (t &Transformer) translated_if_numeric_type(name_id u32) bool {
	name_type := name_id
	return is_numeric_type_name(name_type) || name_id in [
		flat.source_type_i32,
		flat.source_type_char,
	] || name_type in t.enum_types
}

fn (t &Transformer) merge_translated_if_expr_types(node Node, current_id u32, next_id u32) u32 {
	if !isnil(t.tc) {
		if file := t.a.source_files[node.pos.id] {
			if t.tc.translated_files[file.name] {
				if current_id == flat.source_type_bool && t.translated_if_numeric_type(next_id) {
					return next_id
				}
				if next_id == flat.source_type_bool && t.translated_if_numeric_type(current_id) {
					return current_id
				}
			}
		}
	}
	return t.merge_if_expr_types(current_id, next_id)
}

// smartcast_contexts_from_is_exprs converts smartcast contexts from is exprs data for transform.
fn (t &Transformer) smartcast_contexts_from_is_exprs(infos []IsExprInfo) []SmartcastContext {
	mut result := []SmartcastContext{cap: infos.len}
	for info in infos {
		result << SmartcastContext{
			type_texts:    t.var_type_texts
			expr_name:     info.expr_name
			variant_name:  info.variant_name
			sum_type_name: info.sum_type_name
		}
	}
	return result
}

// if_guard_binding_smartcasts returns smartcast contexts that bind the variables of an
// if-guard condition (`if x := rhs`) to the payload type of `rhs` while the then-branch
// value is typed. The guard declares a fresh binding for its branch: without these
// contexts the branch would resolve the name through the transformer's function-wide
// bindings, where an earlier, out-of-scope variable with the same name (e.g. a
// `for`-body local) may still be recorded, and the if-expression value temporary would
// take that stale type instead of the guard's own type.
fn (t &Transformer) if_guard_binding_smartcasts(cond_id NodeId) []SmartcastContext {
	if cond_id < 0 {
		return []SmartcastContext{}
	}
	cond := t.node_value(cond_id)
	if cond.kind != .decl_assign || cond.children_count < 2 {
		return []SmartcastContext{}
	}
	lhs_ids := t.multi_assign_lhs_ids(cond)
	if lhs_ids.len == 0 {
		return []SmartcastContext{}
	}
	rhs_id := t.child(cond, 1)
	if lhs_ids.len == 1 {
		lhs := t.node_value(lhs_ids[0])
		if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
			return []SmartcastContext{}
		}
		payload := t.if_guard_rhs_payload_source_id(rhs_id) or { return []SmartcastContext{} }
		if payload == 0 || payload in [flat.source_type_void, flat.source_type_unknown] {
			return []SmartcastContext{}
		}
		return [
			SmartcastContext{
				type_texts:    t.var_type_texts
				expr_name:     lhs.value
				variant_name:  payload
				sum_type_name: t.var_type_text_id(option_unwrap_marker)
			},
		]
	}
	payloads := t.multi_return_types_for_expr(rhs_id, lhs_ids.len) or { return []SmartcastContext{} }
	mut result := []SmartcastContext{cap: lhs_ids.len}
	for i, lhs_id in lhs_ids {
		if i >= payloads.len {
			break
		}
		lhs := t.node_value(lhs_id)
		if lhs.kind != .ident || lhs.value.len == 0 || lhs.value == '_' {
			continue
		}
		payload := t.normalize_type_alias(payloads[i].source_type_id())
		if payload == 0 || payload in [flat.source_type_void, flat.source_type_unknown] {
			continue
		}
		result << SmartcastContext{
			type_texts:    t.var_type_texts
			expr_name:     lhs.value
			variant_name:  payload
			sum_type_name: t.var_type_text_id(option_unwrap_marker)
		}
	}
	return result
}

// if_guard_rhs_payload_source_id returns the value type bound by a single-variable
// if-guard `if x := rhs`: the option/result payload, or the map value, array element,
// or channel element type for index and receive guards. It mirrors the bindings the
// guard expansion declares (see try_expand_if_guard_with_tail).
fn (t &Transformer) if_guard_rhs_payload_source_id(rhs_id NodeId) ?u32 {
	if rhs_id < 0 {
		return none
	}
	if elem := t.if_guard_channel_receive_elem_type(rhs_id) {
		return elem
	}
	rhs_type := t.node_type(rhs_id)
	if rhs_type == 0 {
		return none
	}
	if t.is_optional_type_name(rhs_type) {
		base := t.optional_base_type(t.qualify_optional_type(rhs_type))
		if base == 0 || base == flat.source_type_void {
			return none
		}
		return base
	}
	if rhs_type in [flat.source_type_void, flat.source_type_unknown] {
		return none
	}
	return rhs_type
}

// if_guard_channel_receive_elem_type returns the element type bound by a channel
// receive guard `if x := <-ch`, resolved like channel_receive_info: expression
// wrappers are unwrapped and the element type comes from the checker's channel type.
fn (t &Transformer) if_guard_channel_receive_elem_type(rhs_id NodeId) ?u32 {
	if rhs_id < 0 {
		return none
	}
	rhs := t.node_value(rhs_id)
	if is_expr_wrapper(rhs) {
		return t.if_guard_channel_receive_elem_type(t.first_child(rhs))
	}
	if rhs.kind != .prefix || rhs.op != .arrow || rhs.children_count == 0 {
		return none
	}
	mut elem := u32(0)
	if !isnil(t.tc) {
		clean_type := types.unwrap_pointer(t.tc.resolve_type(t.first_child(rhs)))
		if clean_type is types.Channel {
			elem = t.normalize_type_alias(clean_type.elem_type.source_type_id())
		}
		if elem == 0 || elem in [flat.source_type_void, flat.source_type_unknown] {
			if recv_type := t.tc.expr_type(rhs_id) {
				elem = t.normalize_type_alias(recv_type.source_type_id())
			}
		}
	}
	if elem == 0 || elem in [flat.source_type_void, flat.source_type_unknown] {
		elem = t.normalize_type_alias(rhs.typ)
	}
	if elem == 0 || elem in [flat.source_type_void, flat.source_type_unknown] {
		return none
	}
	return elem
}

// stmt_value_type_with_smartcasts
// supports helper handling in transform.
fn (t &Transformer) stmt_value_type_with_smartcasts(id NodeId, contexts []SmartcastContext) u32 {
	if id < 0 { return 0 }
	node := t.node_value(id)
	match node.kind {
		.return_stmt {
			return 0
		}
		.expr_stmt {
			if node.children_count > 0 {
				return t.node_type_with_smartcasts(t.last_child(node), contexts)
			}
			return 0
		}
		.block {
			for i := node.children_count - 1; i >= 0; i-- {
				typ := t.stmt_value_type_with_smartcasts(t.child(node, i), contexts)

				if typ != 0 { return typ }
			}
			return 0
		}
		else {
			return t.node_type_with_smartcasts(id, contexts)
		}
	}
}

// narrowed_collection_clone_type returns the type of a built-in `.clone()` whose receiver is
// narrowed to an array, a map or a fixed array. Outside the branch the call is still typed as the
// sum type or the interface of the receiver (`call_type`). It returns 0 for any other call, also
// for an alias with a `clone` method of its own, which can return any type.
fn (t &Transformer) narrowed_collection_clone_type(raw_type u32, narrowed_type u32, call_type u32) u32 {
	if raw_type == 0 || narrowed_type == 0 || call_type != t.trim_pointer_type(raw_type) {
		return 0
	}
	narrowed := t.trim_pointer_type(narrowed_type)
	if narrowed == call_type { return 0 }
	collection := t.normalize_type_alias(narrowed)
	if !is_array_type(collection) && !source_type_shape(collection).has(.map_type)
		&& !t.is_fixed_array_type(collection) {
		return 0
	}
	if narrowed != collection {
		// The lookup also finds the method of another alias of the same collection.
		if method := t.resolve_alias_receiver_method(narrowed, 'clone') {
			if t.receiver_method_matches_type_name(method, narrowed) { return 0 }
		}
	}
	return narrowed
}

// node_type_with_smartcasts supports node type with smartcasts handling for Transformer.
fn (t &Transformer) node_type_with_smartcasts(id NodeId, contexts []SmartcastContext) u32 {
	if id < 0 { return 0 }
	node := t.node_value(id)
	match node.kind {
		.or_expr {
			if node.children_count > 0 {
				source_id := t.first_child(node)
				source_node := t.node_value(source_id)
				source_type := t.json_decode_or_expr_type(source_id, source_node) or {
					t.node_type_with_smartcasts(source_id, contexts)
				}

				if t.is_optional_type_name(source_type) {
					value_type := t.optional_base_type(source_type)

					if value_type != 0 && value_type !in [
						flat.source_type_unknown,
						flat.source_type_void,
					] {
						return value_type
					}
				}
			}
			return t.node_type(id)
		}
		.call {
			if node.children_count > 0 {
				callee := t.first_child_node(node)
				if callee.kind == .selector && callee.value == 'clone' && callee.children_count > 0 {
					base_id := t.first_child(callee)
					raw_base_type := t.node_type(base_id)

					narrowed_base_type := t.node_type_with_smartcasts(base_id, contexts)

					call_type := t.node_type(id)

					if t.is_optional_type_name(raw_base_type) && t.is_optional_type_name(call_type)
						&& !t.is_optional_type_name(narrowed_base_type)
						&& t.normalize_type_alias(t.optional_base_type(call_type)) == t.normalize_type_alias(narrowed_base_type) {
						return narrowed_base_type
					}
					narrowed_clone_type := t.narrowed_collection_clone_type(raw_base_type, narrowed_base_type, call_type)
					if narrowed_clone_type != 0 { return narrowed_clone_type }
				}
			}
			// `node_type` alone leaves a call's return type unresolved until the
			// checker/monomorphizer has seen it, which yields the default `int` for
			// a call to a generic function. Resolve the call's return type instead
			// so branch types (e.g. an if-expression whose branch is `math.min[T]`)
			// keep the called function's real type.
			mut call_ret := t.get_call_return_type(id, node)
			if call_ret == 0 || call_ret in [flat.source_type_unknown, flat.source_type_void]
				|| t.generic_arg_is_unresolved(call_ret) {
				call_ret = t.generic_call_declared_return_type(id, node) or { u32(0) }
			}
			if call_ret != 0 && call_ret !in [flat.source_type_unknown, flat.source_type_void] {
				return call_ret
			}
			return t.node_type(id)
		}
		.ident {
			if sc := t.find_smartcast_in_context(node.value, contexts) {
				return t.smartcast_target_type(sc)
			}
			// A `mut` param is a value in V even though it is stored as a pointer.
			return t.expr_value_type(id)
		}
		.selector {
			if node.children_count == 0 { return t.node_type(id) }
			full_key := t.expr_key(id)
			if full_key.len > 0 {
				if sc := t.find_smartcast_in_context(full_key, contexts) {
					return t.smartcast_target_type(sc)
				}
			}
			base_id := t.first_child(node)
			base_key := t.expr_key(base_id)
			if base_key.len > 0 {
				if sc := t.find_smartcast_in_context(base_key, contexts) {
					variant_type := t.qualify_variant(t.trim_pointer_type(sc.variant_name), sc.sum_type_name)

					if ftyp := t.lookup_struct_field_type(variant_type, node.value) {
						return ftyp
					}
					if ftyp := t.lookup_struct_field_type(t.trim_pointer_type(sc.variant_name), node.value) {
						return ftyp
					}
				}
			}
			base_type_id := t.node_type_with_smartcasts(base_id, contexts)
			if builtin_type := t.builtin_selector_type(base_type_id, node.value) {
				return builtin_type
			}
			if ftyp := t.lookup_struct_field_type(t.trim_pointer_type(base_type_id), node.value) {
				return ftyp
			}
			return t.node_type(id)
		}
		.prefix {
			if node.children_count == 0 { return t.node_type(id) }
			child_id := t.first_child(node)
			child_type := t.node_type_with_smartcasts(child_id, contexts)
			child := t.node_value(child_id)
			if node.op == .amp && child.kind == .ident && child.value in t.heaped_amp_locals
				&& is_pointer_type(child_type) {
				// A promoted value already names its heap address, including in an if branch.
				return child_type
			}
			if node.op == .amp && child_type != 0 {
				return pointer_to(child_type)
			}
			if node.op == .mul && is_pointer_type(child_type) {
				return raw_base(child_type)
			}
			if node.op == .not { return flat.source_type_bool }
			return t.node_type(id)
		}
		.paren, .dump_expr {
			if node.children_count > 0 {
				return t.node_type_with_smartcasts(t.first_child(node), contexts)
			}
			return t.node_type(id)
		}
		.array_literal {
			if node.typ != 0 {
				typ_id := t.normalize_type_alias(node.typ)
				if typ_id != source_type_id('array') { return typ_id }
			}
			if node.children_count > 0 {
				elem_type := t.node_type_with_smartcasts(t.first_child(node), contexts)
				if elem_type != 0 {
					return array_of(elem_type)
				}
			}
			return t.node_type(id)
		}
		.index {
			base_type := if node.children_count > 0 {
				t.node_type_with_smartcasts(t.first_child(node), contexts)
			} else {
				u32(0)
			}
			if node.value == 'range' && is_array_type(base_type) {
				return base_type
			}
			if is_array_type(base_type) {
				return raw_base(base_type)
			}
			return t.node_type(id)
		}
		.if_expr {
			return t.if_expr_result_type(id, node)
		}
		.match_stmt {
			return t.match_expr_type(node)
		}
		.infix {
			if typ := t.infix_type_with_context_bindings(node, contexts) {
				return typ
			}
			return t.node_type(id)
		}
		else {
			return t.node_type(id)
		}
	}
}

// infix_type_with_context_bindings types an arithmetic or bitwise infix whose operand
// is an identifier bound by `contexts` (e.g. an if-guard binding). The plain node type
// would resolve that identifier through the function-wide bindings, where a stale
// homonym from an earlier scope may still be recorded.
fn (t &Transformer) infix_type_with_context_bindings(node Node, contexts []SmartcastContext) ?u32 {
	if node.children_count < 2 || node.op !in [.plus, .minus, .mul, .div, .mod, .amp, .pipe, .xor,
		.left_shift, .right_shift, .right_shift_unsigned] {
		return none
	}
	left_id := t.first_child(node)
	right_id := t.child(node, 1)
	if !t.is_context_bound_ident(left_id, contexts) && !t.is_context_bound_ident(right_id, contexts) {
		return none
	}
	left_type := t.node_type_with_smartcasts(left_id, contexts)
	// Equal operands can still produce a different type, e.g. Time - Time returns Duration.
	if is_known_type(left_type) {
		result_type := t.infix_struct_operator_result_type(node, left_type)
		if result_type != 0 {
			return result_type
		}
	}
	if node.op in [.left_shift, .right_shift, .right_shift_unsigned] {
		if is_known_type(left_type) {
			return left_type
		}
		return none
	}
	right_type := t.node_type_with_smartcasts(right_id, contexts)
	if is_known_type(left_type)
		&& (left_type == right_type || t.is_untyped_number_literal_for(right_id, left_type)) {
		return left_type
	}
	if is_known_type(right_type) && t.is_untyped_number_literal_for(left_id, right_type) {
		return right_type
	}
	return none
}

// is_context_bound_ident reports whether `id` is an identifier bound by `contexts`.
fn (t &Transformer) is_context_bound_ident(id NodeId, contexts []SmartcastContext) bool {
	if id < 0 {
		return false
	}
	node := t.node_value(id)
	if node.kind != .ident {
		return false
	}
	for ctx in contexts {
		if ctx.expr_name == node.value {
			return true
		}
	}
	return false
}

// is_untyped_number_literal_for reports whether `id` is a number literal that takes
// the type `typ` of the other operand: an integer literal, or a float literal beside
// a float operand.
fn (t &Transformer) is_untyped_number_literal_for(id NodeId, typ u32) bool {
	if id < 0 {
		return false
	}
	kind := t.node_value(id).kind
	if kind == .int_literal {
		return true
	}
	return kind == .float_literal
		&& t.normalize_type_alias(typ) in [flat.source_type_f32, flat.source_type_f64]
}

// find_smartcast_in_context resolves find smartcast in context information for transform.
fn (t &Transformer) find_smartcast_in_context(expr_name string, contexts []SmartcastContext) ?SmartcastContext {
	mut i := contexts.len - 1
	for i >= 0 {
		if contexts[i].expr_name == expr_name { return contexts[i] }
		i--
	}
	return t.find_smartcast(expr_name)
}

// merge_if_expr_types supports merge if expr types handling for Transformer.
fn (t &Transformer) merge_if_expr_types(current_id u32, next_id u32) u32 {
	if !is_known_type(current_id) { return next_id }
	if !is_known_type(next_id) || current_id == next_id {
		return current_id
	}
	current_shape := source_type_shape(current_id)
	next_shape := source_type_shape(next_id)
	if current_id == transform_source_type_array && next_shape.has(.array_type) { return next_id }
	if next_id == transform_source_type_array && current_shape.has(.array_type) {
		return current_id
	}
	if current_shape.has(.array_type) && t.is_fixed_array_type(next_id)
		&& t.array_elem_type(current_id) == fixed_array_elem_type(next_id) {
		return current_id
	}
	if next_shape.has(.array_type) && t.is_fixed_array_type(current_id)
		&& t.array_elem_type(next_id) == fixed_array_elem_type(current_id) {
		return next_id
	}
	// In a recursive sum such as Value = []Value | string, the array is
	// itself a variant. Keep the common sum in either branch order.
	if current_shape.has(.array_type) && !next_shape.has(.array_type)
		&& raw_base(current_id) == next_id && !t.sum_target_accepts_variant_type(next_id, current_id) {
		return current_id
	}
	if next_shape.has(.array_type) && !current_shape.has(.array_type)
		&& raw_base(next_id) == current_id && !t.sum_target_accepts_variant_type(current_id, next_id) {
		return next_id
	}
	if t.is_optional_type_name(current_id) && !t.is_optional_type_name(next_id) {
		base := t.optional_base_type(current_id)
		if base in [flat.source_type_void, flat.source_type_unknown] {
			kind := if current_shape.has(.option_type) {
				flat.SourceTypeComposition.option
			} else {
				flat.SourceTypeComposition.result
			}
			return flat.source_type_composition_one(kind, next_id)
		}
		if t.normalize_type_alias(base) == t.normalize_type_alias(next_id) { return current_id }
	}
	if t.is_optional_type_name(next_id) && !t.is_optional_type_name(current_id) {
		base := t.optional_base_type(next_id)
		if base in [flat.source_type_void, flat.source_type_unknown] {
			kind := if next_shape.has(.option_type) {
				flat.SourceTypeComposition.option
			} else {
				flat.SourceTypeComposition.result
			}
			return flat.source_type_composition_one(kind, current_id)
		}
		if t.normalize_type_alias(base) == t.normalize_type_alias(current_id) { return next_id }
	}
	// A `none` branch (`?void`) takes the option type of the other branch, as in
	// `if p.len == 0 { none } else { prefix }` with a `?string` prefix.
	if current_shape.has(.option_type) && next_shape.has(.option_type) {
		if t.optional_base_type(current_id) in [flat.source_type_void, flat.source_type_unknown] {
			return next_id
		}
		if t.optional_base_type(next_id) in [flat.source_type_void, flat.source_type_unknown] {
			return current_id
		}
	}
	// `if x is []int { x.clone() } else { x }`: a branch with a variant and one with its sum type.
	if t.is_sum_type_name(next_id) && !t.is_sum_type_name(current_id)
		&& t.sum_target_accepts_variant_type(next_id, current_id) {
		return next_id
	}
	// A narrowed collection and its original interface also need a common result type.
	if current_shape.has(.array_type) || current_shape.has(.map_type) || t.is_fixed_array_type(current_id) {
		iface_id := t.resolve_interface_type_name(next_id)
		if iface_id != 0 && t.interface_impl_satisfies_target(current_id, iface_id) {
			return next_id
		}
	}
	return current_id
}

// build_if_value_chain builds if value chain data for transform.
fn (mut t Transformer) build_if_value_chain(if_id NodeId, target_name string, target_type_id u32) []NodeId {
	if_node := t.node_value(if_id)
	if if_node.kind != .if_expr || if_node.children_count < 2 {
		return []NodeId{}
	}
	if guard_chain := t.build_if_value_guard_chain(if_node, target_name, target_type_id) {
		return guard_chain
	}
	cond_id, then_id := t.operands(if_node)
	has_else := if_node.children_count >= 3

	all_is := t.extract_all_is_exprs(cond_id)
	else_smartcasts := t.extract_else_branch_smartcasts(cond_id)
	new_cond := t.transform_and_chain_smartcasts(cond_id)
	mut result := []NodeId{}
	t.drain_pending(mut result)

	for info in all_is {
		t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
	}
	then_block := t.if_value_branch_block(then_id, target_name, target_type_id)
	for _ in all_is {
		t.pop_smartcast()
	}

	mut else_block := flat.empty_node
	if has_else {
		for info in else_smartcasts {
			t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
		}
		else_id := t.child(if_node, 2)
		else_node := t.node_value(else_id)
		if else_node.kind == .if_expr {
			// The checker gives the nested chain's own branches their scope slots. This
			// wrapper only holds the chain's prelude, so it must not take another one.
			else_block = t.make_block_skip_scope_drops(t.build_if_value_chain(else_id,
				target_name, target_type_id))
		} else {
			else_block = t.if_value_branch_block(else_id, target_name, target_type_id)
		}
		for _ in else_smartcasts {
			t.pop_smartcast()
		}
	}
	result << t.make_if(new_cond, then_block, else_block)
	return result
}

// build_if_value_guard_chain builds if value guard chain data for transform.
fn (mut t Transformer) build_if_value_guard_chain(if_node Node, target_name string, target_type_id u32) ?[]NodeId {
	if if_node.children_count < 3 { return none }
	cond_id := t.first_child(if_node)
	cond := t.node_value(cond_id)
	if cond.kind != .decl_assign || cond.children_count < 2 { return none }
	lhs_id, rhs_id := t.operands(cond)
	lhs := t.node_value(lhs_id)
	if lhs.kind != .ident || lhs.value.len == 0 { return none }
	if info := t.map_index_info(rhs_id) {
		return t.build_map_index_if_value_guard_chain(if_node, lhs.value, info, target_name, target_type_id)
	}
	if info := t.array_index_info(rhs_id) {
		return t.build_array_index_if_value_guard_chain(if_node, lhs.value, info, target_name, target_type_id)
	}
	if info := t.channel_receive_info(rhs_id) {
		return t.expand_channel_receive_if_guard(if_node, lhs.value, info, GuardReturnTail{
			value_target_name: target_name
			value_target_type: target_type_id
		})
	}
	mut rhs_type := t.if_guard_optional_type_name(rhs_id)
	if !t.is_optional_type_name(rhs_type) { return none }
	rhs_type = t.qualify_optional_type(rhs_type)
	value_type := t.optional_base_type(rhs_type)

	tmp_name := t.new_temp(if_guard_temp_prefix)
	fresh_error := t.call_error_is_fresh(rhs_id)
	rhs_expr, source_clear := t.transform_if_guard_wrapper_source(rhs_id, rhs_type)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(tmp_name, rhs_expr, rhs_type)
	result << t.if_guard_source_clear_stmts(source_clear)
	ok_cond := t.make_named_selector(tmp_name, 'ok', flat.source_type_bool)
	// An if-guard condition stores the call at child 1 and any extra
	// destructured names after it: [lhs0, rhs, lhs1, lhs2, ...].
	mut lhs_ids := [lhs_id]
	for i in 2 .. cond.children_count {
		lhs_ids << t.child(cond, i)
	}
	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	mut value_decls := []NodeId{}
	mut blank_drops := []NodeId{}
	if lhs_ids.len > 1 {
		mut binding_names := []string{}
		t.append_guard_slot_decls(cond_id, rhs_id, lhs_ids, tmp_name, value_type, mut
			value_decls, mut binding_names, mut blank_drops)
	}
	if value_decls.len == 0 && lhs.is_mut && lhs_ids.len == 1 && lhs.value != '_' {
		// As in the statement form (try_expand_if_guard_with_tail).
		if payload_ref := t.mut_optional_param_payload_ref(rhs_id, value_type) {
			value_decls << t.make_payload_ref_binding(lhs.value, payload_ref, value_type)
		}
	}
	if value_decls.len == 0 && lhs.value != '_' && value_type != flat.source_type_void {
		value_decls << t.make_guard_value_decls(lhs.value, t.make_named_selector(tmp_name, 'value', value_type), value_type)
	}
	t.finish_guard_binding(if_node, mut value_decls)
	then_block0 := t.if_value_branch_block(t.child(if_node, 1), target_name, target_type_id)
	mut then_children := []NodeId{cap: int(t.a.nodes[then_block0].children_count) +
		value_decls.len + blank_drops.len}
	then_children << value_decls
	then_children << blank_drops
	then_children << t.a.children_of(&t.a.nodes[then_block0])
	then_block := t.make_block_prefix_scope_drops(then_children)
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)

	else_id := t.child(if_node, 2)
	else_node := t.node_value(else_id)
	mut err_decls := []NodeId{cap: 1}
	err_scope := t.enter_implicit_err_scope(has_shape(t.node_type(t.make_ident(tmp_name)), .result_type))
	err_expr := t.result_error_expr(t.make_ident(tmp_name))
	drop_err := fresh_error && err_expr >= 0 && t.or_err_reads_only(else_id, false)
	t.append_implicit_err_decl(mut err_decls, err_expr)
	if drop_err { err_decls << t.make_err_drop_defer() }
	else_block0 := if else_node.kind == .if_expr {
		t.make_block(t.build_if_value_chain(else_id, target_name, target_type_id))
	} else {
		t.if_value_branch_block(else_id, target_name, target_type_id)
	}
	t.leave_implicit_err_scope(err_scope)
	mut else_children := []NodeId{cap: int(t.a.nodes[else_block0].children_count) + 1}
	else_children << err_decls
	else_children << t.a.children_of(&t.a.nodes[else_block0])
	// An `else if` chain has no source block of its own; see build_if_value_chain.
	else_block := if else_node.kind == .if_expr {
		t.make_block_skip_scope_drops(else_children)
	} else {
		t.make_block(else_children)
	}
	result << t.make_if(ok_cond, then_block, else_block)
	return result
}

// build_map_index_if_value_guard_chain supports build_map_index_if_value_guard_chain handling.
fn (mut t Transformer) build_map_index_if_value_guard_chain(if_node Node, lhs_name string, info MapIndexInfo, target_name string, target_type_id u32) []NodeId {
	outer_pending := t.take_pending()
	map_expr := t.stable_expr_for_reuse(info.base_id)
	key_name := t.new_temp(map_key_temp_prefix)
	ptr_name := t.new_temp(map_ptr_temp_prefix)
	key_expr := t.transform_expr_for_type(info.key_id, info.key_type)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(key_name, key_expr, info.key_storage_type)
	result << t.make_decl_assign_typed(ptr_name, t.make_map_get_check_expr(map_expr, info.base_type, key_name), flat.source_type_voidptr)
	t.append_owned_map_lookup_key_drop(info, key_name, mut result)
	found_cond := t.make_infix(.ne, t.make_ident(ptr_name), t.a.add(.nil_literal))

	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	mut then_children := []NodeId{}
	if lhs_name != '_' {
		ptr_value := t.make_prefix(.mul, t.make_cast(pointer_to(info.value_type), t.make_ident(ptr_name), pointer_to(info.value_type)))
		value := t.clone_map_guard_value(if_node, ptr_value, info.value_type, mut then_children)
		then_children << t.make_guard_value_decls(lhs_name, value, info.value_type)
	}
	t.finish_guard_binding(if_node, mut then_children)
	then_block0 := t.if_value_branch_block(t.child(if_node, 1), target_name, target_type_id)
	then_children << t.a.children_of(&t.a.nodes[then_block0])
	then_block := t.make_block_prefix_scope_drops(then_children)
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)

	else_id := t.child(if_node, 2)
	else_node := t.node_value(else_id)
	else_block := if else_node.kind == .if_expr {
		t.make_block_skip_scope_drops(t.build_if_value_chain(else_id, target_name, target_type_id))
	} else {
		t.if_value_branch_block(else_id, target_name, target_type_id)
	}
	t.pending_stmts = outer_pending
	result << t.make_if(found_cond, then_block, else_block)
	return result
}

// build_array_index_if_value_guard_chain supports build_array_index_if_value_guard_chain handling.
fn (mut t Transformer) build_array_index_if_value_guard_chain(if_node Node, lhs_name string, info ArrayIndexInfo, target_name string, target_type_id u32) []NodeId {
	outer_pending := t.take_pending()
	array_expr := t.stable_expr_for_reuse(info.base_id)
	index_name := t.new_temp('arr_idx')
	index_expr := t.transform_expr(info.index_id)
	mut result := []NodeId{}
	t.drain_pending(mut result)
	result << t.make_decl_assign_typed(index_name, index_expr, flat.source_type_int)
	lower_ok := t.make_infix(.ge, t.make_ident(index_name), t.make_int_literal(0))
	upper_ok := t.make_infix(.lt, t.make_ident(index_name), t.array_index_len_expr(info, array_expr))
	found_cond := t.make_infix(.logical_and, lower_ok, upper_ok)

	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	mut then_children := []NodeId{}
	mut opt_decl := flat.empty_node
	mut opt_name := ''
	if lhs_name != '_' {
		mut value_type := info.value_type
		mut value := t.make_index(array_expr, t.make_ident(index_name), info.value_type)
		if t.is_optional_type_name(info.value_type) {
			value_type = t.qualified_optional_base(info.value_type)
			opt_name = t.new_temp('arr_opt')
			opt_decl = t.make_decl_assign_typed(opt_name, t.make_index(array_expr, t.make_ident(index_name), info.value_type), info.value_type)
			value = t.make_named_selector(opt_name, 'value', value_type)
		}
		source_id := t.child(t.child_value(if_node, 0), 1)
		value = t.clone_found_value(source_id, value, value_type, mut then_children)
		then_children << t.make_guard_value_decls(lhs_name, value, value_type)
	} else if t.is_optional_type_name(info.value_type) {
		opt_name = t.new_temp('arr_opt')
		opt_decl = t.make_decl_assign_typed(opt_name, t.make_index(array_expr, t.make_ident(index_name), info.value_type), info.value_type)
	}
	t.finish_guard_binding(if_node, mut then_children)
	then_block0 := t.if_value_branch_block(t.child(if_node, 1), target_name, target_type_id)
	then_children << t.a.children_of(&t.a.nodes[then_block0])
	then_block := t.make_block_prefix_scope_drops(then_children)
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)

	else_id := t.child(if_node, 2)
	else_node := t.node_value(else_id)
	else_block := if else_node.kind == .if_expr {
		t.make_block_skip_scope_drops(t.build_if_value_chain(else_id, target_name, target_type_id))
	} else {
		t.if_value_branch_block(else_id, target_name, target_type_id)
	}
	t.pending_stmts = outer_pending
	mut selected_block := then_block
	if t.is_optional_type_name(info.value_type) && opt_name.len > 0 {
		ok_cond := t.make_named_selector(opt_name, 'ok', flat.source_type_bool)
		inner_if := t.make_if(ok_cond, then_block, else_block)
		selected_block = t.make_block([opt_decl, inner_if])
	}
	result << t.make_if(found_cond, selected_block, else_block)
	return result
}

// if_value_branch_block supports if value branch block handling for Transformer.
fn (mut t Transformer) if_value_branch_block(branch_id NodeId, target_name string, target_type_id u32) NodeId {
	heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(heaped_state)
	}
	if branch_id < 0 {
		return t.make_block([]NodeId{})
	}
	branch := t.node_value(branch_id)
	if branch.kind == .if_expr {
		return t.make_block_skip_scope_drops(t.build_if_value_chain(branch_id, target_name,
			target_type_id))
	}
	if branch.kind != .block {
		mut result := []NodeId{}
		if t.if_value_branch_tail_has_no_value(branch_id) {
			value := t.transform_expr(branch_id)
			t.drain_pending(mut result)
			result << t.make_expr_stmt(value)
			return t.make_block(result)
		}
		value := t.transform_if_branch_value(branch_id, target_type_id)
		t.drain_pending(mut result)
		result << t.make_named_assign(target_name, value)
		return t.make_block(result)
	}
	if branch.children_count == 0 {
		return t.make_block([]NodeId{})
	}
	if target_type_id == flat.source_type_string {
		if nested_match := t.split_nested_match_string_interp_block_value(branch) {
			mut result := []NodeId{}
			t.drain_pending(mut result)
			result << t.make_named_assign(target_name, nested_match)
			return t.make_block(result)
		}
	}

	mut stmt_ids := []NodeId{cap: branch.children_count}
	for i in 0 .. branch.children_count {
		stmt_ids << t.child(branch, i)
	}
	mut result := []NodeId{}
	// transform_stmts drops the narrowing that an exiting guard or an assert adds when it
	// returns, so collect it before lowering and apply it to the branch value, unless the
	// branch assigns the variable.
	mut prefix_smartcasts := []IsExprInfo{}
	if stmt_ids.len > 1 {
		for id in stmt_ids[..stmt_ids.len - 1] {
			prefix_smartcasts << t.post_if_exit_smartcasts(id)
			prefix_smartcasts << t.post_assert_smartcasts(id)
		}
		event_start := t.smartcast_event_id
		for stmt in t.transform_stmts(stmt_ids[..stmt_ids.len - 1]) {
			result << stmt
		}
		if prefix_smartcasts.len > 0 {
			prefix_smartcasts = prefix_smartcasts.filter(t.smartcast_restore_state_since(event_start,
				it.expr_name) == .unchanged)
		}
	}
	tail_id := stmt_ids[stmt_ids.len - 1]
	tail := t.node_value(tail_id)
	// A branch yielding the original sum must keep its storage. Narrowing the
	// subject here would rebox its payload and break borrowed reference identity.
	if prefix_smartcasts.len > 0 && tail.kind == .expr_stmt && tail.children_count > 0 {
		target := t.trim_pointer_type(target_type_id)
		if t.is_sum_type_name(target) {
			key := t.expr_key(t.first_child(tail))
			prefix_smartcasts = prefix_smartcasts.filter(it.expr_name != key
				|| t.trim_pointer_type(it.sum_type_name) != target)
		}
	}
	mut base_smartcasts := []SmartcastContext{}
	if prefix_smartcasts.len > 0 {
		base_smartcasts = t.smartcast_stack.clone()
		for info in prefix_smartcasts {
			t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
		}
	}
	defer {
		if prefix_smartcasts.len > 0 {
			t.clear_node_type_memo()
			t.smartcast_stack = t.non_invalidated_smartcasts(base_smartcasts)
		}
	}

	if tail.kind == .return_stmt {
		tail_stmts := t.transform_stmt(tail_id)
		t.drain_pending(mut result)
		result << tail_stmts
		return t.make_block(result)
	}
	if tail.kind == .expr_stmt && tail.children_count > 0 {
		inner_id := t.first_child(tail)
		inner := t.node_value(inner_id)
		if inner.kind == .call && t.is_noreturn_call(inner_id) {
			tail_stmts := t.transform_stmt(tail_id)
			t.drain_pending(mut result)
			result << tail_stmts
			return t.make_block(result)
		}
		if t.node_type(inner_id) == flat.source_type_void {
			tail_stmts := t.transform_stmt(tail_id)
			t.drain_pending(mut result)
			result << tail_stmts
			return t.make_block(result)
		}
		if t.if_value_branch_tail_has_no_value(tail_id) {
			value := t.transform_expr(tail_id)
			t.drain_pending(mut result)
			result << t.make_expr_stmt(value)
			return t.make_block(result)
		}
		value := t.transform_if_branch_value(inner_id, target_type_id)
		t.drain_pending(mut result)
		result << t.make_named_assign(target_name, value)
		return t.make_block(result)
	}
	if tail.kind == .block && (t.stmt_value_type(tail_id)) != 0 {
		value := t.transform_if_branch_value(tail_id, target_type_id)
		t.drain_pending(mut result)
		result << t.make_named_assign(target_name, value)
		return t.make_block(result)
	}
	if tail.kind == .match_stmt {
		value := t.transform_if_branch_value(tail_id, target_type_id)
		t.drain_pending(mut result)
		result << t.make_named_assign(target_name, value)
		return t.make_block(result)
	}
	if tail.kind == .if_expr {
		value := t.transform_if_branch_value(tail_id, target_type_id)
		t.drain_pending(mut result)
		result << t.make_named_assign(target_name, value)
		return t.make_block(result)
	}
	if t.is_stmt_kind(tail.kind) {
		tail_stmts := t.transform_stmt(tail_id)
		t.drain_pending(mut result)
		result << tail_stmts
		return t.make_block(result)
	}
	if t.if_value_branch_tail_has_no_value(tail_id) {
		value := t.transform_expr(tail_id)
		t.drain_pending(mut result)
		result << t.make_expr_stmt(value)
		return t.make_block(result)
	}
	value := t.transform_if_branch_value(tail_id, target_type_id)
	t.drain_pending(mut result)
	result << t.make_named_assign(target_name, value)
	return t.make_block(result)
}

fn (mut t Transformer) split_nested_match_string_interp_block_value(branch Node) ?NodeId {
	if branch.kind != .block || branch.children_count != 3 { return none }
	first_id := t.single_expr_stmt_child(t.first_child(branch)) or { return none }
	then_id := t.single_expr_stmt_child(t.child(branch, 1)) or { return none }
	tail_id := t.single_expr_stmt_child(t.child(branch, 2)) or { return none }
	first := t.node_value(first_id)
	tail := t.node_value(tail_id)
	if first.kind != .string_literal || tail.kind != .string_interp || tail.children_count != 3 {
		return none
	}
	middle_id, else_id := t.operands(tail)
	last_id := t.child(tail, 2)
	middle := t.node_value(middle_id)
	last := t.node_value(last_id)
	if middle.kind != .string_literal || last.kind != .string_literal { return none }
	subject_text, label_text := nested_match_interp_prefix(first.value) or { return none }
	if !nested_match_has_else_separator(middle.value) || !trimmed_transform_text(last.value).ends_with('}}') {
		return none
	}
	subject, _ := t.simple_nested_interp_expr(subject_text) or { return none }
	label, _ := t.simple_nested_interp_expr(label_text) or { return none }
	cond := t.make_typed_infix(.eq, subject, label, flat.source_type_bool)
	return t.lower_nested_two_branch_string_expr(cond, then_id, else_id)
}

fn (t &Transformer) single_expr_stmt_child(id NodeId) ?NodeId {
	if id < 0 { return none }
	node := t.node_value(id)
	if node.kind != .expr_stmt || node.children_count != 1 { return none }
	return t.first_child(node)
}

fn (t &Transformer) if_value_branch_tail_has_no_value(id NodeId) bool {
	if id < 0 { return false }
	node := t.node_value(id)
	return (node.kind == .call && t.is_noreturn_call(id)) || t.node_type(id) == flat.source_type_void
}

// transform_if_branch_value transforms transform if branch value data for transform.
fn (mut t Transformer) transform_if_branch_value(id NodeId, target_type_id u32) NodeId {
	source_id := t.branch_value_clone_source(id, target_type_id)
	if t.is_sum_type_name(target_type_id) {
		return t.clone_borrowed_projection(source_id, t.wrap_sum_value_for_storage(id,
			target_type_id), target_type_id)
	}
	if converted := t.fixed_array_value_to_dynamic(id, target_type_id) { return converted }
	return t.clone_borrowed_storage_projection(source_id, t.transform_expr_for_type(id, target_type_id), target_type_id)
}

// branch_value_clone_source returns the node whose recorded ownership action applies to the
// branch value `id`. The checker looks through a tail `unsafe { value }` block and records the
// copy on `value`. A local that the block itself declares moves out of the block instead.
fn (t &Transformer) branch_value_clone_source(id NodeId, target_type_id u32) NodeId {
	mut cur := t.unwrap_parens(id)
	for t.valid_node_id(cur) {
		block := t.a.node(cur)
		if block.kind != .block || block.value != 'unsafe' || block.children_count == 0 {
			break
		}
		mut tail_id := t.last_child(block)
		if t.a.node(tail_id).kind == .expr_stmt && t.a.node(tail_id).children_count == 1 {
			tail_id = t.first_child(t.a.node(tail_id))
		}
		cur = t.unwrap_parens(tail_id)
		if !t.valid_node_id(cur) { return id }
		tail := t.a.node(cur)
		if tail.kind != .ident { continue }
		for i in 0 .. block.children_count - 1 {
			stmt := t.a.node(t.child(block, i))
			if stmt.kind != .decl_assign { continue }
			for j in 0 .. stmt.children_count {
				lhs := t.a.node(t.child(stmt, j))
				if lhs.kind == .ident && lhs.value == tail.value { return id }
			}
		}
	}
	return if t.borrowed_projection_clone_required(cur, target_type_id) { cur } else { id }
}

// transform_is_condition transforms an `x is Type` condition node into the
// common sum-type tag comparison used by all C emission paths.
fn (mut t Transformer) transform_is_condition(cond_id NodeId) NodeId {
	if cond_id < 0 { return cond_id }
	cond := t.node_value(cond_id)
	if cond.kind != .is_expr { return cond_id }
	// is_expr: child[0] is the expression being checked, value is the type name.
	if cond.children_count < 1 || cond.source_value_id() == 0 { return cond_id }
	return t.transform_is_expr(cond_id, cond)
}

// transform_boolean_condition loads a mutable capture's bool value in a condition.
// Unlike an assignment or argument, a condition has no expected-type load in cgen.
fn (mut t Transformer) transform_boolean_condition(id NodeId) NodeId {
	mut value_id := id
	for value_id >= 0 {
		node := t.node_value(value_id)
		if node.kind == .paren && node.children_count == 1
			&& node.value !in ['__v_comptime', '__v_comptime_value'] {
			value_id = t.first_child(node)
			continue
		}
		if node.kind == .ident && t.pointer_value_rvalues[node.value_text()] {
			if storage := t.pointer_storage_expr_for_value_target(value_id, flat.source_type_bool) {
				return t.make_prefix_typed(.mul, storage, flat.source_type_bool)
			}
		}
		break
	}
	return t.transform_expr_for_type(id, flat.source_type_bool)
}

// transform_and_chain_smartcasts lowers short-circuit operands under the
// narrowing implied by the left operand, true for && and false for ||.
fn (mut t Transformer) transform_and_chain_smartcasts(cond_id NodeId) NodeId {
	if cond_id < 0 { return cond_id }
	cond := t.node_value(cond_id)
	if cond.kind == .decl_assign { return t.transform_if_guard_condition(cond) }
	if cond.kind != .infix || cond.op !in [.logical_and, .logical_or] {
		// Not an && chain -- preserve bare smartcast checks and fully transform
		// ordinary conditions.
		if cond.kind == .is_expr { return t.transform_is_condition(cond_id) }
		return t.transform_boolean_condition(cond_id)
	}
	if cond.children_count < 2 { return cond_id }
	lhs_id, rhs_id := t.operands(cond)
	lhs := t.node_value(lhs_id)
	new_lhs := t.transform_and_chain_smartcasts(lhs_id)
	lhs_pending := t.take_pending()
	lhs_smartcasts := if cond.op == .logical_and {
		t.extract_all_is_exprs(lhs_id)
	} else {
		t.or_chain_smartcasts(lhs_id, rhs_id)
	}
	for info in lhs_smartcasts {
		t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
	}
	mut new_rhs := t.transform_and_chain_smartcasts(rhs_id)
	rhs_pending := t.take_pending()
	for _ in lhs_smartcasts {
		t.pop_smartcast()
	}
	// The left operand always evaluates, so its pending statements may run before
	// the `&&`/`||`. The right operand is conditional, so any statements its
	// lowering produced (e.g. an `in [...]` / `or {}` temporary) must run only when
	// the right operand is actually reached — wrap them in a `({ ...; value; })`
	// statement-expression to preserve short-circuit evaluation.
	t.pending_stmts << lhs_pending
	if rhs_pending.len > 0 {
		mut block_stmts := rhs_pending.clone()
		block_stmts << t.make_expr_stmt(new_rhs)
		new_rhs = t.make_block(block_stmts)
		t.annotate(new_rhs, flat.source_type_bool)
	}
	if lhs.kind == .is_expr && new_lhs == lhs_id && new_rhs == rhs_id { return cond_id }
	return t.make_infix(cond.op, new_lhs, new_rhs)
}

// transform_if_guard_condition transforms transform if guard condition data for transform.
fn (mut t Transformer) transform_if_guard_condition(node Node) NodeId {
	if node.kind != .decl_assign || node.children_count < 2 { return flat.empty_node }
	mut new_children := []NodeId{cap: node.children_count}
	for i in 0 .. node.children_count {
		child_id := t.child(node, i)
		if i == 1 {
			new_children << t.transform_expr(child_id)
		} else {
			new_children << child_id
		}
	}
	return t.rebuild_with_children(node, .decl_assign, node.typ, new_children)
}

@[direct_array_access]
fn (mut t Transformer) transform_if_branch_as_block(branch_id NodeId) NodeId {
	if branch_id < 0 {
		return t.make_block([]NodeId{})
	}
	// Auto-heaped locals are lexical bindings. Restore the incoming state after each
	// branch so same-named locals in later branches cannot reuse stale pointer storage.
	heaped_state := t.save_heaped_local_state()
	defer {
		t.restore_heaped_local_state(heaped_state)
	}
	branch := t.node_value(branch_id)
	if branch.kind == .block {
		children := t.transform_stmts(t.a.children_of(&branch))
		if t.rewrite_children_in_place(branch_id, children) { return branch_id }
		return t.make_block(children)
	}
	mut stmts := []NodeId{}
	if t.is_stmt_kind_id(int(branch.kind)) {
		expanded := t.transform_stmt(branch_id)
		t.drain_pending(mut stmts)
		stmts << expanded
		return t.make_block(stmts)
	}
	expr := t.transform_expr(branch_id)
	t.drain_pending(mut stmts)
	if expr >= 0 {
		stmts << t.make_expr_stmt(expr)
	}
	return t.make_block(stmts)
}

fn (mut t Transformer) transform_plain_if_branches(id NodeId, node Node) NodeId {
	if node.kind != .if_expr || node.children_count < 2 { return id }
	cond_id, then_id := t.operands(node)
	has_else := node.children_count >= 3
	else_id := if has_else { t.child(node, 2) } else { flat.empty_node }

	new_cond_id := t.transform_boolean_condition(cond_id)
	cond_pending := t.take_pending()
	mut new_then_id := flat.empty_node
	mut new_else_id := flat.empty_node
	if t.smartcast_stack.len == 0 {
		new_then_id = t.transform_if_branch_as_block(then_id)
		if has_else {
			else_node := t.node_value(else_id)
			new_else_id = if else_node.kind == .if_expr {
				t.transform_else_if_expr(else_id, else_node)
			} else {
				t.transform_if_branch_as_block(else_id)
			}
		}
	} else {
		base_smartcasts := t.smartcast_stack.clone()
		base_invalidated := t.invalidated_smartcasts.clone()
		new_then_id = t.transform_if_branch_as_block(then_id)
		mut then_invalidated := t.invalidated_smartcasts.clone()
		t.clear_node_type_memo()
		t.smartcast_stack = base_smartcasts.clone()
		t.clear_node_type_memo()
		t.invalidated_smartcasts = base_invalidated.clone()
		if has_else {
			else_node := t.node_value(else_id)
			new_else_id = if else_node.kind == .if_expr {
				t.transform_else_if_expr(else_id, else_node)
			} else {
				t.transform_if_branch_as_block(else_id)
			}
		}
		else_invalidated := t.invalidated_smartcasts.clone()
		for key, value in else_invalidated {
			if value {
				then_invalidated[key] = true
			}
		}
		t.clear_node_type_memo()
		t.invalidated_smartcasts = then_invalidated.move()
		t.clear_node_type_memo()
		t.smartcast_stack = t.non_invalidated_smartcasts(base_smartcasts)
	}

	mut child_count := 2
	mut new_children := [new_cond_id, new_then_id]
	if has_else {
		new_children << new_else_id
		child_count = 3
	}
	new_if := if t.rewrite_children_in_place(id, new_children) {
		id
	} else {
		if_start := t.a.children.len
		t.a.children << new_children
		t.a.add_node(Node{
			kind:           .if_expr
			children_start: if_start
			children_count: flat.child_count(child_count)
			typ:            node.typ
			pos:            node.pos
		})
	}
	t.pending_stmts << cond_pending
	return new_if
}

// transform_if_branches_with_smartcast is the main if-expr handler that
// integrates smartcasting. When the condition contains an is_expr, it
// pushes a smartcast for the then-branch, transforms the body under
// that context, pops the smartcast, then transforms the else-block.
@[direct_array_access]
fn (mut t Transformer) transform_if_branches_with_smartcast(id NodeId, node Node) NodeId {
	if node.kind != .if_expr || node.children_count < 2 { return id }
	cond_id, then_id := t.operands(node)
	has_else := node.children_count >= 3
	else_id := if has_else { t.child(node, 2) } else { flat.empty_node }

	all_is := t.extract_all_is_exprs(cond_id)
	all_none_eq := t.extract_else_branch_smartcasts(cond_id)
	cond_node := t.node_value(cond_id)
	if all_is.len == 0 && all_none_eq.len == 0 && cond_node.kind != .decl_assign {
		return t.transform_plain_if_branches(id, node)
	}
	new_cond_id := t.transform_and_chain_smartcasts(cond_id)
	cond_pending := t.take_pending()

	// Transform then-block children under the smartcast context.
	saved_var_types := t.var_types.clone()
	saved_heaped_state := t.save_heaped_local_state()
	then_base_smartcasts := t.smartcast_stack.clone()
	base_invalidated := t.invalidated_smartcasts.clone()
	for info in all_is {
		t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
	}
	new_then_id := t.transform_if_branch_as_block(then_id)
	mut then_invalidated := t.invalidated_smartcasts.clone()
	t.clear_node_type_memo()
	t.smartcast_stack = then_base_smartcasts.clone()
	t.clear_node_type_memo()
	t.invalidated_smartcasts = base_invalidated.clone()
	t.restore_var_types(saved_var_types)
	t.restore_heaped_local_state(saved_heaped_state)

	// Transform else-block. A `!is` condition narrows in the else branch, and
	// `x == none` unwraps x there.
	mut new_else_id := flat.empty_node
	if has_else {
		else_base_smartcasts := t.smartcast_stack.clone()
		for info in all_none_eq {
			t.push_smartcast(info.expr_name, info.variant_name, info.sum_type_name)
		}
		else_node := t.node_value(else_id)
		if else_node.kind == .if_expr {
			// else-if chain: recurse.
			new_else_id = t.transform_else_if_expr(else_id, else_node)
		} else {
			new_else_id = t.transform_if_branch_as_block(else_id)
		}
		t.clear_node_type_memo()
		t.smartcast_stack = else_base_smartcasts
		t.restore_var_types(saved_var_types)
		t.restore_heaped_local_state(saved_heaped_state)
	}
	else_invalidated := t.invalidated_smartcasts.clone()
	for key, value in else_invalidated {
		if value {
			then_invalidated[key] = true
		}
	}
	t.clear_node_type_memo()
	t.invalidated_smartcasts = then_invalidated.move()
	t.clear_node_type_memo()
	t.smartcast_stack = t.non_invalidated_smartcasts(then_base_smartcasts)

	// Rebuild the if_expr with (possibly) new children.
	mut child_count := 2
	mut new_children := [new_cond_id, new_then_id]
	if has_else {
		new_children << new_else_id
		child_count = 3
	}
	new_if := if t.rewrite_children_in_place(id, new_children) {
		id
	} else {
		if_start := t.a.children.len
		t.a.children << new_children
		t.a.add_node(Node{
			kind:           .if_expr
			children_start: if_start
			children_count: flat.child_count(child_count)
			typ:            node.typ
			pos:            node.pos
		})
	}
	t.pending_stmts << cond_pending
	return new_if
}

fn (t &Transformer) post_if_exit_smartcasts(id NodeId) []IsExprInfo {
	if id < 0 {
		return []IsExprInfo{}
	}
	node := t.node_value(id)
	if node.kind != .if_expr || node.children_count < 2 {
		return []IsExprInfo{}
	}
	cond_id, then_id := t.operands(node)
	if info := t.negated_is_expr_info(cond_id) {
		if t.stmt_definitely_exits(then_id) { return [info] }
	}
	// On fallthrough from an exiting guard every operand of || was false.
	// Skip the exit analysis for conditions without a candidate comparison.
	if t.if_cond_has_none_eq_shape(cond_id) && t.stmt_definitely_exits(then_id) {
		none_eq := t.extract_else_branch_smartcasts(cond_id)
		if none_eq.len > 0 { return none_eq }
	}
	if node.children_count >= 3 && t.if_cond_has_is_or_ne_shape(cond_id) {
		if t.stmt_definitely_exits(t.child(node, 2)) { return t.extract_all_is_exprs(cond_id) }
	}
	return []IsExprInfo{}
}

// if_cond_has_none_eq_shape recognizes a comparison or an OR chain
// that can contain a comparison with none, including parentheses.
@[direct_array_access]
fn (t &Transformer) if_cond_has_none_eq_shape(cond_id NodeId) bool {
	mut id := cond_id
	for id >= 0 {
		cond := &t.a.nodes[id]
		if is_paren(cond) {
			id = t.a.children[cond.children_start]
			continue
		}
		return cond.kind == .infix && cond.op in [.eq, .logical_or] && cond.children_count >= 2
	}
	return false
}

// if_cond_has_is_or_ne_shape reports whether a condition holds an `is` test or
// a `!=` comparison where collect_is_exprs looks for one: at the top, in
// parentheses, or in an `&&` chain.
@[direct_array_access]
fn (t &Transformer) if_cond_has_is_or_ne_shape(cond_id NodeId) bool {
	if cond_id < 0 { return false }
	cond := &t.a.nodes[cond_id]
	if is_paren(cond) {
		return t.if_cond_has_is_or_ne_shape(t.a.children[cond.children_start])
	}
	if cond.kind == .is_expr && cond.children_count >= 1 { return true }
	if cond.kind == .infix && cond.children_count >= 2 {
		if cond.op == .ne { return true }
		if cond.op == .logical_and {
			return t.if_cond_has_is_or_ne_shape(t.a.children[cond.children_start])
				|| t.if_cond_has_is_or_ne_shape(t.a.children[cond.children_start + 1])
		}
	}
	return false
}

fn (t &Transformer) post_assert_smartcasts(id NodeId) []IsExprInfo {
	if id < 0 {
		return []IsExprInfo{}
	}
	node := t.node_value(id)
	if node.kind != .assert_stmt || node.children_count == 0 {
		return []IsExprInfo{}
	}
	return t.extract_all_is_exprs(t.first_child(node))
}

fn (t &Transformer) negated_is_expr_info(cond_id NodeId) ?IsExprInfo {
	if cond_id < 0 { return none }
	cond := t.node_value(cond_id)
	if cond.kind != .prefix || cond.op != .not || cond.children_count == 0 { return none }
	inner_id := t.first_child(cond)
	if inner_id < 0 { return none }
	if t.node_value(inner_id).kind != .is_expr { return none }
	info := t.extract_is_expr(inner_id)
	if info.expr_name.len == 0 || info.sum_type_name == 0 || info.variant_name == 0 { return none }
	return info
}

fn (t &Transformer) stmt_definitely_exits(id NodeId) bool {
	if id < 0 { return false }
	node := t.node_value(id)
	match node.kind {
		.return_stmt {
			return true
		}
		.expr_stmt {
			// `panic(...)`/`exit(...)` end the branch like the checker's
			// `stmt_definitely_returns`, which already narrowed after them.
			return node.children_count > 0 && t.stmt_definitely_exits(t.first_child(node))
		}
		.call {
			return !isnil(t.tc) && t.is_noreturn_call(id)
		}
		.assert_stmt {
			if node.children_count == 0 { return false }
			cond := t.child_value(node, 0)
			return cond.kind == .bool_literal && cond.value == 'false'
		}
		.block {
			for i in 0 .. node.children_count {
				if t.stmt_definitely_exits(t.child(node, i)) { return true }
			}
			return false
		}
		.if_expr {
			if node.children_count < 3 { return false }
			return t.stmt_definitely_exits(t.child(node, 1))
				&& t.stmt_definitely_exits(t.child(node, 2))
		}
		.match_stmt {
			if node.children_count < 2 { return false }
			mut has_else := false
			for i in 1 .. node.children_count {
				branch := t.a.child_node(node, i)
				if branch.kind != .match_branch { return false }
				if branch.value == 'else' {
					has_else = true
				}
				body_start := if branch.value == 'else' { 0 } else { branch.value.int() }
				mut branch_exits := false
				for j in body_start .. branch.children_count {
					if t.stmt_definitely_exits(t.child(branch, j)) {
						branch_exits = true
						break
					}
				}
				if !branch_exits { return false }
			}
			return has_else
		}
		else {
			return false
		}
	}
}

// --- helpers ---

// IsExprInfo stores is expr info metadata used by transform.
struct IsExprInfo {
	type_texts    &flat.TypeTextTable = unsafe { nil }
	expr_name     string
	variant_name  u32
	sum_type_name u32
}

@[inline]
fn (info &IsExprInfo) variant_name_text() string {
	if info.variant_name == 0 { return '' }
	return info.type_texts.text(info.variant_name)
}

@[inline]
fn (info &IsExprInfo) sum_type_name_text() string {
	if info.sum_type_name == 0 { return '' }
	return info.type_texts.text(info.sum_type_name)
}

// extract_all_is_exprs supports extract all is exprs handling for Transformer.
fn (t &Transformer) extract_all_is_exprs(cond_id NodeId) []IsExprInfo {
	mut result := []IsExprInfo{}
	t.collect_is_exprs(cond_id, mut result)
	return result
}

// collect_is_exprs updates collect is exprs state for transform.
fn (t &Transformer) collect_is_exprs(cond_id NodeId, mut result []IsExprInfo) {
	if cond_id < 0 { return }
	cond := t.node_value(cond_id)
	if is_paren(cond) {
		t.collect_is_exprs(t.first_child(cond), mut result)
		return
	}
	if cond.kind == .is_expr && cond.children_count >= 1 {
		expr_id := t.first_child(cond)
		ek := t.expr_key(expr_id)
		if ek.len > 0 && cond.source_value_id() != 0 {
			expr_type := t.chained_is_expr_subject_type(expr_id, ek, cond.source_value_id(),
				result)
			stn_id := t.sum_type_for_is_expr(expr_type, cond.source_value_id())
			if stn_id != 0 {
				result << IsExprInfo{
					type_texts:    t.var_type_texts
					expr_name:     ek
					variant_name:  cond.source_value_id()
					sum_type_name: stn_id
				}
			} else {
				if t.is_interface_type_name(expr_type) {
					result << IsExprInfo{
						type_texts:    t.var_type_texts
						expr_name:     ek
						variant_name:  cond.source_value_id()
						sum_type_name: expr_type
					}
				}
			}
		}
	}
	// `x != none` (or `x != nil` for `?&T`) unwraps the option expr inside the
	// then-branch: record an option-unwrap context resolving x to its base type.
	if cond.kind == .infix && cond.op == .ne && cond.children_count >= 2 {
		if info := t.option_none_cmp_info(cond) {
			result << info
		}
	}
	if cond.kind == .infix && cond.op == .logical_and && cond.children_count >= 2 {
		// The right operand sees the left operand's narrowing through `result`.
		t.collect_is_exprs(t.first_child(cond), mut result)
		t.collect_is_exprs(t.child(cond, 1), mut result)
	}
}

// option_none_cmp_info matches a `x != none` / `x == none` (also `nil`)
// comparison where x is an option and returns the option-unwrap context.
fn (t &Transformer) option_none_cmp_info(cond Node) ?IsExprInfo {
	lhs_id, rhs_id := t.operands(cond)
	lhs := t.node_value(lhs_id)
	rhs := t.node_value(rhs_id)
	mut opt_id := flat.empty_node
	if rhs.kind == .none_expr || rhs.kind == .nil_literal {
		opt_id = lhs_id
	} else if lhs.kind == .none_expr || lhs.kind == .nil_literal {
		opt_id = rhs_id
	}
	if opt_id < 0 { return none }
	opt := t.node_value(opt_id)
	if opt.kind == .prefix && opt.op == .mul && opt.children_count == 1 {
		// An already lowered comparison reads a captured `o` as `*o`.
		storage_id := t.first_child(opt)
		if t.is_option_value_storage(storage_id) { opt_id = storage_id }
	}
	ek := t.expr_key(opt_id)
	if ek.len == 0 { return none }
	if sc := t.find_smartcast(ek) {
		// Testing an unwrapped option again must not select its payload twice.
		if sc.sum_type_name == option_unwrap_marker_id
			&& !t.is_optional_type_name(t.normalize_type_alias(sc.variant_name)) {
			return none
		}
	}
	mut expr_type := t.option_storage_value_type(opt_id, t.original_expr_type(opt_id))
	if !t.is_optional_type_name(expr_type) {
		if sc := t.find_smartcast(ek) {
			expr_type = t.smartcast_target_type(sc)
		}
	}
	if !t.is_optional_type_name(expr_type) {
		opt_node := t.a.node(opt_id)
		if opt_node.kind == .ident {
			expr_type = t.raw_var_type(opt_node.value)
		}
	}
	if !t.is_optional_type_name(expr_type) { return none }
	base_id := t.optional_base_type(expr_type)
	if !is_nonvoid_type(base_id) { return none }
	return IsExprInfo{
		type_texts:    t.var_type_texts
		expr_name:     ek
		variant_name:  base_id
		sum_type_name: t.var_type_text_id(option_unwrap_marker)
	}
}

// is_option_value_storage reports whether `id` names a `?T` variable kept behind a synthetic
// `&?T`: a mutable capture or a local moved to the heap.
fn (t &Transformer) is_option_value_storage(id NodeId) bool {
	node := t.node_value(t.unwrap_parens(id))
	return node.kind == .ident && t.pointer_value_rvalues[node.value]
		&& has_shape(t.var_type(node.value), .pointer_option)
}

// option_storage_value_type returns the `?T` of a variable that is_option_value_storage
// accepts and that can be narrowed, and `type_id` for every other expression. A variable whose
// address is taken can change through that address, so it keeps its option type throughout.
fn (t &Transformer) option_storage_value_type(id NodeId, type_id u32) u32 {
	if !has_shape(type_id, .pointer_option) || !t.is_option_value_storage(id) { return type_id }
	name := t.node_value(t.unwrap_parens(id)).value
	if t.heaped_amp_locals[name] || t.aliased_option_captures[name] { return type_id }
	return t.trim_pointer_type(type_id)
}

// collect_aliased_captures records the captures whose address the body `id` of a closure
// takes, with `&name` or as a `mut name` argument. Nested closures have their own copies.
fn (t &Transformer) collect_aliased_captures(id NodeId, captures []string, mut aliased map[string]bool) {
	node := t.checked_node(id) or { return }
	if node.kind == .fn_literal { return }
	if node.kind == .ident {
		if node.is_mut && node.value in captures { aliased[node.value] = true }
		return
	}
	if node.kind == .prefix && node.op == .amp && node.children_count == 1 {
		operand := t.node_value(t.unwrap_parens(t.first_child(&node)))
		if operand.kind == .ident && operand.value in captures { aliased[operand.value] = true }
	}
	for i in 0 .. node.children_count {
		t.collect_aliased_captures(t.child(&node, i), captures, mut aliased)
	}
}

// end_option_unwraps_written_in ends the unwraps of option captures that the loop `id` can
// replace with another option: a later iteration then starts without the narrowing.
fn (mut t Transformer) end_option_unwraps_written_in(id NodeId) {
	for sc in t.smartcast_stack.clone() {
		if sc.sum_type_name == option_unwrap_marker_id && t.is_option_storage_name(sc.expr_name)
			&& t.subtree_ends_option_unwrap(id, sc) {
			t.invalidate_smartcast_key(sc.expr_name)
		}
	}
}

fn (t &Transformer) is_option_storage_name(name string) bool {
	return t.pointer_value_rvalues[name] && has_shape(t.var_type(name), .pointer_option)
}

fn (t &Transformer) subtree_ends_option_unwrap(id NodeId, sc SmartcastContext) bool {
	node := t.checked_node(id) or { return false }
	if node.kind == .fn_literal { return false }
	if node.kind == .assign && node.op == .assign {
		lhs_count := t.multi_assign_lhs_count(node)
		for i in 0 .. lhs_count {
			lhs := t.node_value(t.multi_assign_lhs_id(node, i))
			if lhs.kind == .ident && lhs.value == sc.expr_name
				&& (lhs_count > 1 || node.children_count != 2
					|| !t.option_payload_assignment_keeps_unwrap(sc, t.child(&node, 1))) {
				return true
			}
		}
	}
	for i in 0 .. node.children_count {
		if t.subtree_ends_option_unwrap(t.child(&node, i), sc) { return true }
	}
	return false
}

// invalidate_multi_assigned_options ends the unwraps of option captures among the targets of
// a multiple assignment, which can store any option.
fn (mut t Transformer) invalidate_multi_assigned_options(node Node) {
	if t.smartcast_stack.len == 0 { return }
	for i in 0 .. t.multi_assign_lhs_count(node) {
		lhs_id := t.multi_assign_lhs_id(node, i)
		if t.is_option_value_storage(lhs_id) { t.invalidate_smartcast_for_lvalue(lhs_id) }
	}
}

// transform_defer_without_option_unwraps lowers a `defer`, whose body runs after later
// writes to the option captures that are unwrapped at the `defer` itself.
fn (mut t Transformer) transform_defer_without_option_unwraps(id NodeId, node Node) []NodeId {
	mut kept := []SmartcastContext{cap: t.smartcast_stack.len}
	for sc in t.smartcast_stack {
		if sc.sum_type_name != option_unwrap_marker_id || !t.is_option_storage_name(sc.expr_name) {
			kept << sc
		}
	}
	if kept.len == t.smartcast_stack.len { return t.transform_defer_stmt(id, node) }
	saved := t.save_guard_smartcasts()
	t.clear_node_type_memo()
	t.smartcast_stack = kept
	result := t.transform_defer_stmt(id, node)
	t.reset_guard_smartcasts(saved)
	return result
}

// extract_else_branch_smartcasts returns smartcast contexts that apply to the
// ELSE branch of an if: `if x !is T { ... } else { <x as T> }`, or
// `if x == none { ... } else { <x unwrapped here> }`.
fn (t &Transformer) extract_else_branch_smartcasts(cond_id NodeId) []IsExprInfo {
	if cond_id < 0 {
		return []IsExprInfo{}
	}
	cond := t.node_value(cond_id)
	if is_paren(cond) {
		return t.extract_else_branch_smartcasts(t.first_child(cond))
	}
	if cond.kind == .infix && cond.op == .logical_or && cond.children_count >= 2 {
		return t.none_eq_chain_smartcasts(cond_id)
	}
	if cond.kind == .prefix && cond.op == .not && cond.children_count > 0 {
		inner := t.child_value(cond, 0)
		if inner.kind == .is_expr && inner.children_count > 0 {
			expr_id := t.first_child(inner)
			ek := t.expr_key(expr_id)
			if ek.len > 0 && inner.source_value_id() != 0 {
				expr_type := t.is_expr_subject_type(expr_id, inner.source_value_id())

				stn_id := t.sum_type_for_is_expr(expr_type, inner.source_value_id())
				if stn_id != 0 {
					return [
						IsExprInfo{
							type_texts:    t.var_type_texts
							expr_name:     ek
							variant_name:  inner.source_value_id()
							sum_type_name: stn_id
						},
					]
				}
			}
		}
	}
	if cond.kind == .infix && cond.op == .eq && cond.children_count >= 2 {
		if info := t.option_none_cmp_info(cond) { return [info] }
	}
	return []IsExprInfo{}
}

fn (t &Transformer) none_eq_chain_smartcasts(cond_id NodeId) []IsExprInfo {
	return t.or_chain_smartcasts(cond_id, flat.empty_node)
}

// A write to a parent of the tested value can replace it. Distinct indices
// of the same container may alias, and a mutable index may select a new item.
fn or_subject_depends_on(subject string, key string) bool {
	if key.len == 0 { return false }
	if subject == key || subject.starts_with('${key}.') || subject.starts_with('${key}[') {
		return true
	}
	if !subject.contains('[') { return false }
	return (key.contains('[') && subject.all_before('[') == key.all_before('['))
		|| subject.contains('[${key}]') || subject.contains('[${key}.')
}

// Keep the address of a projected sum on the tagged storage, just as for
// bare locals. Unrelated mutable arguments do not invalidate an unwrap.
fn (t &Transformer) or_operand_changes_subject(id NodeId, subject string) bool {
	node := t.checked_node(id) or { return false }
	if node.kind in [.fn_literal, .lambda_expr] { return false }
	if node.is_mut && or_subject_depends_on(subject, t.expr_key(id)) { return true }
	if node.kind == .call && node.children_count > 0 && !isnil(t.tc) {
		// A method can replace the tested value through its receiver
		// without an explicit mut argument at the call site.
		callee := t.first_child_node(node)
		if is_selector(callee) {
			receiver := t.first_child(callee)
			if or_subject_depends_on(subject, t.expr_key(receiver)) {
				name := t.tc.resolved_call_name(id) or {
					t.resolve_receiver_method_name(receiver, callee.value_text())
				}
				if t.tc.mut_receiver_methods[name] { return true }
			}
		}
	} else if node.kind == .assign {
		for i in 0 .. t.multi_assign_lhs_count(node) {
			if or_subject_depends_on(subject, t.expr_key(t.multi_assign_lhs_id(node, i))) {
				return true
			}
		}
	} else if node.children_count > 0 && ((node.kind == .prefix && node.op == .amp)
		|| (node.kind == .postfix && node.op in [.inc, .dec])
		|| node.kind in [.selector_assign, .index_assign]) {
		if or_subject_depends_on(subject, t.expr_key(t.first_child(node))) { return true }
	}
	for i in 0 .. node.children_count {
		if t.or_operand_changes_subject(t.child(node, i), subject) { return true }
	}
	return false
}

// For the next operand of ||, a false `x !is T` also narrows x to T.
// Keep the original sum storage for &x and mutable arguments.
fn (t &Transformer) or_chain_smartcasts(cond_id NodeId, rhs_id NodeId) []IsExprInfo {
	if cond_id < 0 {
		return []IsExprInfo{}
	}
	cond := t.node_value(cond_id)
	if is_paren(cond) {
		return t.or_chain_smartcasts(t.first_child(cond), rhs_id)
	}
	if cond.kind == .infix && cond.op == .logical_or && cond.children_count >= 2 {
		left, right := t.operands(cond)
		mut contexts := t.or_chain_smartcasts(left, rhs_id)
		// A later operand can invalidate an earlier narrowing, including
		// when the resulting contexts are used after the whole condition.
		for i := contexts.len - 1; i >= 0; i-- {
			if t.or_operand_changes_subject(right, contexts[i].expr_name) {
				contexts.delete(i)
			}
		}
		contexts << t.or_chain_smartcasts(right, rhs_id)
		return contexts
	}
	if rhs_id >= 0 && cond.kind == .prefix {
		if info := t.negated_is_expr_info(cond_id) {
			if !t.or_operand_changes_subject(rhs_id, info.expr_name) {
				return [info]
			}
		}
	}
	return t.extract_none_eq_exprs(cond_id)
}

// extract_none_eq_exprs returns option-unwrap contexts that apply to the ELSE
// branch of an if: `if x == none { ... } else { <x unwrapped here> }`.
fn (t &Transformer) extract_none_eq_exprs(cond_id NodeId) []IsExprInfo {
	if cond_id < 0 {
		return []IsExprInfo{}
	}
	cond := t.node_value(cond_id)
	if is_paren(cond) {
		return t.extract_none_eq_exprs(t.first_child(cond))
	}
	if cond.kind == .infix && cond.op == .eq && cond.children_count >= 2 {
		if info := t.option_none_cmp_info(cond) { return [info] }
	}
	return []IsExprInfo{}
}

// extract_is_expr supports extract is expr handling for Transformer.
fn (t &Transformer) extract_is_expr(cond_id NodeId) IsExprInfo {
	if cond_id < 0 {
		return IsExprInfo{}
	}
	cond := t.node_value(cond_id)
	if cond.kind == .is_expr && cond.children_count >= 1 {
		expr_id := t.first_child(cond)
		ek := t.expr_key(expr_id)
		if ek.len > 0 && cond.source_value_id() != 0 {
			expr_type := t.is_expr_subject_type(expr_id, cond.source_value_id())

			return IsExprInfo{
				type_texts:    t.var_type_texts
				expr_name:     ek
				variant_name:  cond.source_value_id()
				sum_type_name: t.sum_type_for_is_expr(expr_type, cond.source_value_id())
			}
		}
	}
	if cond.kind == .infix && cond.op == .logical_and && cond.children_count >= 2 {
		// Check left side first (is_expr is typically on the left of &&).
		info := t.extract_is_expr(t.first_child(cond))
		if info.expr_name.len > 0 { return info }
		// Check right side as fallback.
		return t.extract_is_expr(t.child(cond, 1))
	}
	return IsExprInfo{}
}

// is_expr_subject_type returns the type whose runtime tag an `is` condition tests,
// for branch smartcasts.
fn (t &Transformer) is_expr_subject_type(expr_id NodeId, pattern_id u32) u32 {
	if sc := t.find_smartcast_for_expr(expr_id) {
		if sum_type := t.smartcasted_sum_is_subject_type_in(expr_id, sc, pattern_id) {
			return sum_type
		}
	}
	if narrowed := t.narrowed_sum_interface_for_is(expr_id) {
		if t.is_pattern_tested_on_narrowed_interface(pattern_id, narrowed) {
			return narrowed
		}
	}
	return t.original_expr_type(expr_id)
}

// chained_is_expr_subject_type returns the `is` subject type for a later `&&` operand.
// Condition lowering installs the narrowing of an earlier operand on the same subject
// before it lowers a later one, so branch contexts must test under that narrowing too.
fn (t &Transformer) chained_is_expr_subject_type(expr_id NodeId, key string, pattern_id u32, earlier []IsExprInfo) u32 {
	for i := earlier.len - 1; i >= 0; i-- {
		info := earlier[i]
		if info.expr_name != key { continue }
		sc := SmartcastContext{
			type_texts:    t.var_type_texts
			expr_name:     info.expr_name
			variant_name:  info.variant_name
			sum_type_name: info.sum_type_name
		}
		if sum_type := t.smartcasted_sum_is_subject_type_in(expr_id, sc, pattern_id) {
			return sum_type
		}
		if t.is_sum_stored_is_subject(expr_id) {
			narrowed := t.smartcast_target_type(sc)
			if t.is_pattern_tested_on_narrowed_interface(pattern_id, narrowed) {
				return narrowed
			}
		}
		return t.original_expr_type(expr_id)
	}
	return t.is_expr_subject_type(expr_id, pattern_id)
}

// sum_type_for_is_expr supports sum type for is expr handling for Transformer.
fn (t &Transformer) sum_type_for_is_expr(expr_type_id u32, variant_id u32) u32 {
	clean_expr_type := t.trim_all_pointer_type(expr_type_id)

	clean_variant_id := t.trim_pointer_type(variant_id)

	if t.is_interface_type_name(clean_expr_type) {
		if _ := t.resolve_interface_pattern(clean_variant_id, clean_expr_type) {
			return clean_expr_type
		}
		if _ := t.resolve_interface_pattern_interface(clean_variant_id) {
			return clean_expr_type
		}
	}
	if _ := t.resolve_sum_variant_pattern_for_subject(clean_expr_type, variant_id) {
		return clean_expr_type
	}
	// Preserve the fully scoped concrete application selected for the pattern.
	// A declaration in `client` can spell `maybe.Maybe[Local]`, while its union
	// field is the qualified `client.Local` (or a selectively imported type).
	for candidate_source_id in t.sum_subject_type_candidates(clean_expr_type) {
		if _ := t.sum_variant_name(candidate_source_id, variant_id) { return candidate_source_id }
		if !isnil(t.tc) {
			if _ := t.tc.sum_variant_type_for_pattern(candidate_source_id, variant_id) {
				return candidate_source_id
			}
		}
	}
	resolved_expr_sum_id := t.resolve_sum_name(clean_expr_type)
	if t.sum_types.contains(resolved_expr_sum_id) {
		if _ := t.sum_variant_name(resolved_expr_sum_id, variant_id) {
			return clean_expr_type
		}
		// `x is V` tests a variant of the sum type of `x`, also one that is
		// only found with its `&`, `&int` of `Maybe[&int]`: never a variant of
		// another sum type with the same name, `int` of `strconv.Numeric`.
		return clean_expr_type
	}
	return t.find_sum_type_for_variant(variant_id)
}

// find_sum_type_for_variant returns the sum type name that contains
// the given variant, or '' if none is found.
fn (t &Transformer) find_sum_type_for_variant(variant_id u32) u32 {
	mut best := u32(0)
	if is_dotted_type(variant_id) {
		for sum_id, variants in t.sum_types.ids {
			for v in variants {
				if v == variant_id {
					if is_dotted_type(sum_id) { return sum_id }
					if best == 0 { best = sum_id }
				}
			}
		}
		if best != 0 { return best }
	}
	for sum_id, variants in t.sum_types.ids {
		for v in variants {
			if t.variant_names_match(v, variant_id) {
				if is_dotted_type(sum_id) { return sum_id }
				if best == 0 { best = sum_id }
			}
		}
	}
	return best
}
