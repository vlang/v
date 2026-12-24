module c

import v.flat
import v.types { unalias_type }

struct LoopBodyNodeResult {
	emitted_continue_label bool
	reachable              bool
}

fn (mut g FlatGen) take_pending_loop_label() string {
	label := g.pending_loop_label
	g.pending_loop_label = ''
	return label
}

fn (mut g FlatGen) push_loop_label_depth(label string, defer_start int) LoopLabelState {
	if label.len == 0 {
		return LoopLabelState{}
	}
	mut state := LoopLabelState{
		label: label
	}
	if prev_depth := g.loop_label_depths[label] {
		state.had_prev = true
		state.prev_depth = prev_depth
	}
	if prev_defer_start := g.loop_label_defer_starts[label] {
		state.had_prev_defer_start = true
		state.prev_defer_start = prev_defer_start
	}
	g.loop_label_depths[label] = g.loop_depth + 1
	g.loop_label_defer_starts[label] = defer_start
	return state
}

fn (mut g FlatGen) pop_loop_label_depth(state LoopLabelState) {
	if state.label.len == 0 {
		return
	}
	if state.had_prev {
		g.loop_label_depths[state.label] = state.prev_depth
	} else {
		g.loop_label_depths.delete(state.label)
	}
	if state.had_prev_defer_start {
		g.loop_label_defer_starts[state.label] = state.prev_defer_start
	} else {
		g.loop_label_defer_starts.delete(state.label)
	}
}

fn (mut g FlatGen) user_goto_c_label(label string) string {
	if label.starts_with('__for_post_') {
		return g.cname(label)
	}
	for suffix in ['_continue', '_break'] {
		if label.ends_with(suffix) {
			base := label[..label.len - suffix.len]
			if base_label := g.goto_label_c_names[base] {
				return '${base_label}_${suffix}'
			}
		}
	}
	if c_label := g.goto_label_c_names[label] {
		return c_label
	}
	c_label := '__v_user_goto_${g.goto_label_count}'
	g.goto_label_count++
	g.goto_label_c_names[label] = c_label
	return c_label
}

fn (mut g FlatGen) labelled_continue_skip_drops_var(label string) string {
	return '${g.user_goto_c_label(label)}__continue_flag'
}

fn (mut g FlatGen) loop_control_c_label(label string, is_continue bool) string {
	suffix := if is_continue { '__continue' } else { '__break' }
	return g.user_goto_c_label(label) + suffix
}

fn (mut g FlatGen) gen_labelled_continue_skip_drops_var(label string) {
	if label.len > 0 {
		g.writeln('bool ${g.labelled_continue_skip_drops_var(label)} = false;')
	}
}

fn (mut g FlatGen) gen_loop_iteration_ownership_drops_for_label(label string) {
	if label.len == 0 {
		g.gen_loop_iteration_ownership_drops()
		return
	}
	skip_drops := g.labelled_continue_skip_drops_var(label)
	g.writeln('if (!${skip_drops}) {')
	g.indent++
	g.gen_loop_iteration_ownership_drops()
	g.indent--
	g.writeln('}')
	g.writeln('${skip_drops} = false;')
}

fn (g &FlatGen) is_loop_continue_label(id flat.NodeId, label string) bool {
	if label.len == 0 || int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	return node.kind == .label_stmt && node.value == '${label}_continue'
}

fn (mut g FlatGen) gen_loop_body_node(id flat.NodeId, label string, was_reachable bool, has_following bool) LoopBodyNodeResult {
	if g.is_loop_continue_label(id, label) {
		emit_here := label.starts_with('__for_post_') || has_following
		if emit_here {
			g.gen_loop_continue_label(label)
		}
		return LoopBodyNodeResult{
			emitted_continue_label: emit_here
			reachable:              true
		}
	}
	node := g.a.node(id)
	defer_start := g.defers.len
	g.gen_node(id)
	if !was_reachable {
		// Ordinary defers have no runtime activation counter. Do not let a defer
		// after an unconditional transfer leak into the enclosing loop cleanup.
		g.trim_defers(defer_start)
	}
	return LoopBodyNodeResult{
		reachable: node.kind == .label_stmt || (was_reachable && !g.stmt_tail_exits(id))
	}
}

fn (mut g FlatGen) gen_loop_continue_label(label string) {
	if label.len > 0 {
		if g.tc.autofree_mode {
			g.writeln('${g.loop_control_c_label(label, true)}: {}')
		} else {
			g.writeln('${g.loop_control_c_label(label, true)}: ;')
		}
	}
}

fn (g &FlatGen) loop_condition_has_transfer(id flat.NodeId) bool {
	if int(id) < 0 { return false }
	node := g.a.nodes[int(id)]
	if node.kind in [.break_stmt, .continue_stmt] { return true }
	if node.kind in [.for_stmt, .for_in_stmt, .fn_literal, .lambda_expr] { return false }
	for i in 0 .. node.children_count {
		if g.loop_condition_has_transfer(g.a.child(&node, i)) { return true }
	}
	return false
}

// gen_for emits for output for c.
@[direct_array_access]
fn (mut g FlatGen) gen_for(node flat.Node) {
	g.push_scope()
	defer_start := g.defers.len
	label_state := g.push_loop_label_depth(g.take_pending_loop_label(), defer_start)
	g.loop_defer_starts << defer_start
	init_node := g.a.child_node(&node, 0)
	cond_id := g.a.child(&node, 1)
	cond_node := g.a.nodes[int(cond_id)]
	post_node := g.a.child_node(&node, 2)
	wrap_init := init_node.kind != .empty
	// TCC parses a loop's condition before entering its control-flow scope.
	// An `or { break }` or `or { continue }` must therefore run inside its body.
	lower_condition := (g.tcc_program_unit || g.ccompiler == 'tinyc')
		&& g.loop_condition_has_transfer(cond_id)

	if wrap_init {
		g.writeln('{')
		g.indent++
		if init_node.kind == .block && init_node.value == 'for_init_expanded' {
			for i in 0 .. init_node.children_count {
				g.gen_node(g.a.child(init_node, i))
			}
		} else {
			g.gen_node(g.a.child(&node, 0))
		}
	}

	if init_node.kind == .empty && cond_node.kind == .empty && post_node.kind == .empty {
		g.writeln('for (;;) {')
	} else if init_node.kind == .empty && post_node.kind == .empty {
		if lower_condition {
			g.writeln('for (;;) {')
		} else {
			g.write('while (')
			g.gen_expr(cond_id)
			g.writeln(') {')
		}
	} else {
		g.write('for (; ')
		if cond_node.kind != .empty && !lower_condition {
			g.gen_expr(cond_id)
		}
		g.write('; ')
		if post_node.kind != .empty {
			g.gen_node_inline(g.a.child(&node, 2))
		}
		g.writeln(') {')
	}
	g.indent++
	g.gen_labelled_continue_skip_drops_var(label_state.label)
	g.loop_depth++
	if lower_condition {
		g.write('if (!(')
		g.gen_expr(cond_id)
		g.writeln(')) break;')
	}
	mut emitted_continue_label := false
	mut emitted_post_cleanup := false
	mut body_reachable := true
	for i in 3 .. node.children_count {
		if g.is_loop_continue_label(g.a.child(&node, i), label_state.label)
			&& i + 1 < node.children_count {
			// The moved post follows this label. Clean the body before it;
			// continue has already cleaned up and jumps past this boundary.
			g.gen_defers_from(defer_start)
			g.trim_defers(defer_start)
			if !node.skip_ownership_drops() {
				g.gen_loop_iteration_ownership_drops_for_label(label_state.label)
			}
			emitted_post_cleanup = true
		}
		result := g.gen_loop_body_node(g.a.child(&node, i), label_state.label,
			body_reachable, i + 1 < node.children_count)
		emitted_continue_label = result.emitted_continue_label || emitted_continue_label
		body_reachable = result.reachable
	}
	g.loop_depth--
	g.gen_defers_from(defer_start)
	if !emitted_continue_label {
		g.gen_loop_continue_label(label_state.label)
	}
	if !node.skip_ownership_drops() && !emitted_post_cleanup {
		g.gen_loop_iteration_ownership_drops_for_label(label_state.label)
	}
	g.trim_defers(defer_start)
	g.indent--
	g.writeln('}')
	if wrap_init {
		// A lowered for-in has a synthetic initializer, with no checker scope-drop slot.
		if !node.skip_ownership_drops() && node.value != skip_scope_drops_block_value {
			g.gen_scope_ownership_drops()
		}
		g.indent--
		g.writeln('}')
		if g.tc.autofree_mode && label_state.label.len > 0 {
			g.writeln('${g.loop_control_c_label(label_state.label, false)}: {}')
			g.emitted_loop_break_labels[label_state.label] = true
		}
	}
	g.pop_scope()
	g.loop_defer_starts.delete_last()
	g.pop_loop_label_depth(label_state)
}

// gen_for_in emits for in output for c.
fn (mut g FlatGen) gen_for_in(node flat.Node) {
	defer_start := g.defers.len
	label_state := g.push_loop_label_depth(g.take_pending_loop_label(), defer_start)
	g.loop_defer_starts << defer_start
	defer {
		g.loop_defer_starts.delete_last()
		g.pop_loop_label_depth(label_state)
	}
	g.push_scope()
	header_count := node.value.int()
	val_id := g.a.child(&node, 1)
	var_node := if int(val_id) >= 0 {
		g.a.child_node(&node, 1)
	} else {
		g.a.child_node(&node, 0)
	}
	has_index := int(val_id) >= 0
	idx_binding_name := if has_index { g.a.child_node(&node, 0).value } else { '' }
	elem_binding_name := var_node.value
	var_name := g.c_loop_local_name(var_node.value)
	var_owner := g.tc.cur_scope.insert_with_owner_id(var_node.name_id(), var_node.value, types.Type(types.int_))
	g.track_shadowed_global_local(var_node.value, var_owner)
	g.declare_local_pointer_storage(var_owner, false)
	body_start := header_count

	if header_count == 4 {
		low_id := g.a.child(&node, 2)
		high_id := g.a.child(&node, 3)
		g.gen_range_for_in(node, g.a.child(&node, 0), low_id, high_id, body_start, label_state.label)
		return
	} else if header_count == 3 {
		container := g.a.child_node(&node, 2)
		if container.kind == .range {
			if container.children_count >= 2 {
				g.gen_range_for_in(node, g.a.child(&node, 0), g.a.child(container, 0), g.a.child(container, 1), body_start, label_state.label)
				return
			}
		} else {
			container_id := g.a.child(&node, 2)
			container_type := g.for_in_container_type(node, container_id)
			mut idx_var := ''
			if has_index {
				if idx_binding_name == '_' {
					idx_var = '__Fi_${g.tmp_count}'
					g.tmp_count++
				} else {
					idx_var = g.c_loop_local_name(idx_binding_name)
				}
			} else {
				idx_var = '__iter_${var_name}'
			}
			elem_var := if has_index {
				g.c_loop_local_name(g.a.child_node(&node, 1).value)
			} else {
				var_name
			}
			mut clean_container_type := types.unwrap_pointer(container_type)
			for clean_container_type is types.Alias {
				clean_container_type =
					types.unwrap_pointer((clean_container_type as types.Alias).base_type)
			}
			mut map_snapshot_var := ''
			mut map_writeback_target := ''
			mut map_writeback_key := ''
			mut map_writeback_value := ''
			mut map_writeback_stmt := ''
			mut map_copyback_dirty_var := ''
			mut map_copyback_guard := MapLoopCopybackGuard{}
			if clean_container_type is types.Map {
				map_type := clean_container_type as types.Map
				c_key := g.map_key_temp_c_type(map_type.key_type)
				c_val := g.value_c_type(map_type.value_type)
				container_str := g.expr_to_string(g.a.child(&node, 2))
				storage_container_type := g.usable_expr_type(g.a.child(&node, 2))
				container_storage_is_pointer := unalias_type(storage_container_type) is types.Pointer
				container_is_mutable_value_storage := g.for_in_mutable_value_storage(container_id)
				mut clean_value_type := *map_type.value_type
				for clean_value_type is types.Alias {
					clean_value_type = clean_value_type.base_type
				}
				ref_container_keeps_value := clean_value_type is types.Pointer
					|| clean_value_type is types.OptionType
				map_value_by_ref := (node.op == .amp
					&& !(container_storage_is_pointer && !container_is_mutable_value_storage
						&& ref_container_keeps_value))
					|| (container_storage_is_pointer && !container_is_mutable_value_storage
						&& !ref_container_keeps_value)
				original_map_ref := if container_storage_is_pointer {
					container_str
				} else {
					'&${container_str}'
				}
				iter_var := '__mi_${g.tmp_count}'
				g.tmp_count++
				key_var := if has_index { idx_var } else { '__mk_${g.tmp_count}' }
				val_var_ := if has_index { elem_var } else { var_name }
				use_snapshot := g.for_in_body_contains_delete_call(node, body_start, g.a.child(&node, 2))
				mut key_ref := '&${key_var}'
				key_values := if use_snapshot {
					map_snapshot_var = '__for_map_${g.tmp_count}'
					g.tmp_count++
					if container_storage_is_pointer {
						g.writeln('map ${map_snapshot_var} = map__clone(${container_str});')
					} else {
						map_src := '__for_map_src_${g.tmp_count}'
						g.tmp_count++
						g.writeln('map ${map_src} = ${container_str};')
						g.writeln('map ${map_snapshot_var} = map__clone(&${map_src});')
					}
					'${map_snapshot_var}.data->key_values'
				} else {
					access := if container_storage_is_pointer { '->' } else { '.' }
					'(${container_str})${access}data->key_values'
				}
				g.writeln('for (int ${iter_var} = 0; ${iter_var} < ${key_values}.len; ${iter_var}++) {')
				g.indent++
				g.gen_labelled_continue_skip_drops_var(label_state.label)
				g.writeln('if (${key_values}.all_deleted && ${key_values}.all_deleted[${iter_var}]) continue;')
				key_slot := '${key_values}.keys + ${iter_var} * ${key_values}.key_bytes'
				if key_fixed := array_fixed_type(map_type.key_type) {
					c_elem, dims := g.fixed_array_decl_parts(key_fixed)
					g.writeln('${c_elem} ${key_var}${dims};')
					g.writeln('memmove(${key_var}, ${key_slot}, sizeof(${key_var}));')
					key_ref = key_var
				} else {
					g.writeln('${c_key} ${key_var} = *(${c_key}*)(${key_slot});')
					if has_index && idx_binding_name != '_'
						&& map_type.key_type is types.String && !node.borrows_map_key() {
						// Authored keys may escape or survive map mutation. Equality
						// keys only serve read-only lookups while both maps are alive.
						g.writeln('${key_var} = string__clone(${key_var});')
					}
				}
				snapshot_val_slot := '${key_values}.values + ${iter_var} * ${key_values}.value_bytes'
				mut val_slot := snapshot_val_slot
				mut val_is_fixed_copy := false
				if use_snapshot && map_value_by_ref {
					val_slot_var := '__for_map_val_${g.tmp_count}'
					g.tmp_count++
					g.writeln('void* ${val_slot_var} = map__get_check(${original_map_ref}, &${key_var});')
					g.writeln('if (${val_slot_var} == 0) ${val_slot_var} = (void*)(${snapshot_val_slot});')
					val_slot = val_slot_var
				}
				if val_fixed := array_fixed_type(map_type.value_type) {
					c_elem, dims := g.fixed_array_decl_parts(val_fixed)
					if map_value_by_ref {
						g.writeln('${c_elem} (*${val_var_})${dims} = (${c_elem} (*)${dims})(${val_slot});')
					} else {
						g.writeln('${c_elem} ${val_var_}${dims};')
						g.writeln('memmove(${val_var_}, ${val_slot}, sizeof(${val_var_}));')
						val_is_fixed_copy = true
					}
				} else if map_value_by_ref {
					g.writeln('${c_val}* ${val_var_} = (${c_val}*)(${val_slot});')
				} else {
					g.writeln('${c_val} ${val_var_} = *(${c_val}*)(${val_slot});')
				}
				if has_index {
					key_owner := g.tc.cur_scope.insert_with_owner_id(flat.source_type_id(idx_binding_name), idx_binding_name, map_type.key_type)
					g.track_shadowed_global_local(idx_binding_name, key_owner)
					g.declare_local_pointer_storage(key_owner, map_type.key_type is types.Pointer
						|| c_type_is_pointer_storage(c_key))
				}
				val_scope_type := if map_value_by_ref && !val_is_fixed_copy {
					types.Type(types.Pointer{
						base_type: map_type.value_type
					})
				} else {
					*map_type.value_type
				}
				val_owner := g.tc.cur_scope.insert_with_owner_id(flat.source_type_id(elem_binding_name), elem_binding_name, val_scope_type)
				g.track_shadowed_global_local(elem_binding_name, val_owner)
				g.declare_local_mutability(val_owner, node.op == .amp
					&& !(container_storage_is_pointer && !container_is_mutable_value_storage
						&& !ref_container_keeps_value))
				if map_value_by_ref && !val_is_fixed_copy {
					g.declare_local_indirect_value_type(val_owner, map_type.value_type)
				}
				g.declare_local_pointer_storage(val_owner, val_scope_type is types.Pointer
					|| (!val_is_fixed_copy && map_type.value_type is types.Pointer)
					|| c_type_is_pointer_storage(c_val))
				if node.op == .amp && val_is_fixed_copy {
					map_writeback_target = if container_storage_is_pointer {
						container_str
					} else {
						'&${container_str}'
					}
					map_writeback_key = key_var
					map_writeback_value = val_var_
					map_writeback_stmt = 'map__set(${map_writeback_target}, &${map_writeback_key}, &${map_writeback_value});'
					if use_snapshot {
						map_copyback_dirty_var = '__for_map_dirty_${g.tmp_count}'
						g.tmp_count++
						copyback_slot := '__for_map_copyback_${g.tmp_count}'
						g.tmp_count++
						map_writeback_stmt = 'if (!${map_copyback_dirty_var}) { void* ${copyback_slot} = map__get_check(${map_writeback_target}, &${map_writeback_key}); if (${copyback_slot} != 0) { map__set(${map_writeback_target}, &${map_writeback_key}, &${map_writeback_value}); } }'
						map_copyback_guard = MapLoopCopybackGuard{
							map_ref:   original_map_ref
							key_ref:   key_ref
							dirty_var: map_copyback_dirty_var
						}
					}
				}
			} else if container_type is types.Array {
				c_elem := g.value_c_type(container_type.elem_type)
				container_is_mutable_value_storage := g.for_in_mutable_value_storage(container_id)
				container_node := g.a.nodes[int(container_id)]
				mut container_str := g.expr_to_string(container_id)
				if container_node.kind == .ident {
					if raw_source_id := g.local_storage_raw_type(container_node.value) {
						clean_raw := flat.source_type_syntax(raw_source_id).trimmed()
						if flat.source_type_shape(clean_raw).has(.option_type)
							&& flat.source_type_shape(flat.source_type_syntax(flat.source_type_syntax(clean_raw).raw_base()).trimmed()).has(.array_type) {
							container_str = '(${container_str}).value'
						}
					}
				}
				if container_str.starts_with('*') && container_str.contains('->val') {
					container_str = container_str[1..]
				}
				// A call-valued container (e.g. `threads.wait()`, `xs.map(..)`) is not
				// idempotent and is referenced multiple times below; bind it to a temp so
				// it runs exactly once.
				if container_node.kind == .call {
					arr_tmp := '__for_arr_${g.tmp_count}'
					g.tmp_count++
					g.writeln('Array ${arr_tmp} = ${container_str};')
					container_str = arr_tmp
				}
				g.writeln('for (int ${idx_var} = 0; ${idx_var} < ${container_str}.len; ${idx_var}++) {')
				g.indent++
				// The loop condition proves the index is in bounds. Reread data on each
				// iteration because the body can grow or replace the array.
				if g.force_bounds_checking || g.checked_unsafe {
					if node.op == .amp {
						g.writeln('${c_elem}* ${elem_var} = (${c_elem}*)array_get(${container_str}, ${idx_var});')
					} else {
						g.writeln('${c_elem} ${elem_var} = *(${c_elem}*)array_get(${container_str}, ${idx_var});')
					}
				} else if node.op == .amp {
					g.writeln('${c_elem}* ${elem_var} = (${c_elem}*)${container_str}.data + ${idx_var};')
				} else {
					g.writeln('${c_elem} ${elem_var} = *((${c_elem}*)${container_str}.data + ${idx_var});')
				}
				elem_scope_type := if node.op == .amp {
					types.Type(types.Pointer{
						base_type: container_type.elem_type
					})
				} else {
					*container_type.elem_type
				}
				elem_owner := g.tc.cur_scope.insert_with_owner_id(flat.source_type_id(elem_binding_name), elem_binding_name, elem_scope_type)
				g.track_shadowed_global_local(elem_binding_name, elem_owner)
				g.declare_local_mutability(elem_owner, node.op == .amp
					&& (unalias_type(g.usable_expr_type(container_id)) !is types.Pointer
						|| container_is_mutable_value_storage))
				if node.op == .amp {
					g.declare_local_indirect_value_type(elem_owner, container_type.elem_type)
				}
				g.declare_local_pointer_storage(elem_owner, elem_scope_type is types.Pointer
					|| c_type_is_pointer_storage(c_elem))
				g.declare_ierror_pointer_alias(elem_var, g.for_in_array_literal_element_needs_ierror_copy(container_node))
			} else if container_type is types.String {
				container_str := g.expr_to_string(g.a.child(&node, 2))
				g.writeln('for (int ${idx_var} = 0; ${idx_var} < ${container_str}.len; ${idx_var}++) {')
				g.indent++
				g.writeln('u8 ${elem_var} = ((u8*)${container_str}.str)[${idx_var}];')
				elem_owner := g.tc.cur_scope.insert_with_owner_id(flat.source_type_id(elem_binding_name), elem_binding_name, types.Type(types.u8_))
				g.track_shadowed_global_local(elem_binding_name, elem_owner)
				g.declare_local_pointer_storage(elem_owner, false)
			} else if container_type is types.ArrayFixed {
				af := container_type
				container_is_mutable_value_storage := g.for_in_mutable_value_storage(container_id)
				c_elem := g.value_c_type(af.elem_type)
				arr_len := g.fixed_array_len_value(af)
				g.writeln('for (int ${idx_var} = 0; ${idx_var} < ${arr_len}; ${idx_var}++) {')
				g.indent++
				if node.op == .amp {
					g.write('${c_elem}* ${elem_var} = &')
				} else {
					g.write('${c_elem} ${elem_var} = ')
				}
				if af.is_packed {
					base := g.expr_to_string(container_id)
					item := 'vbi_read_${raw_integer_name(af.elem_type)}(${base}, ${idx_var})'
					g.writeln(width_pack(item, af.elem_type) + ';')
				} else {
					g.gen_expr(g.a.child(&node, 2))
					g.writeln('[${idx_var}];')
				}
				elem_scope_type := if node.op == .amp {
					types.Type(types.Pointer{
						base_type: af.elem_type
					})
				} else {
					*af.elem_type
				}
				elem_owner := g.tc.cur_scope.insert_with_owner_id(flat.source_type_id(elem_binding_name), elem_binding_name, elem_scope_type)
				g.track_shadowed_global_local(elem_binding_name, elem_owner)
				g.declare_local_mutability(elem_owner, node.op == .amp
					&& (unalias_type(g.usable_expr_type(container_id)) !is types.Pointer
						|| container_is_mutable_value_storage))
				if node.op == .amp {
					g.declare_local_indirect_value_type(elem_owner, af.elem_type)
				}
				g.declare_local_pointer_storage(elem_owner, elem_scope_type is types.Pointer
					|| c_type_is_pointer_storage(c_elem))
			} else {
				g.writeln('for (int ${idx_var} = 0; ${idx_var} < 0; ${idx_var}++) {')
				g.indent++
				g.writeln('int ${elem_var} = 0;')
				elem_owner := g.tc.cur_scope.insert_with_owner_id(flat.source_type_id(elem_binding_name), elem_binding_name, types.Type(types.int_))
				g.track_shadowed_global_local(elem_binding_name, elem_owner)
				g.declare_local_pointer_storage(elem_owner, false)
			}
			if has_index && container_type !is types.Map {
				idx_owner := g.tc.cur_scope.insert_with_owner_id(flat.source_type_id(idx_binding_name), idx_binding_name, types.Type(types.int_))
				g.track_shadowed_global_local(idx_binding_name, idx_owner)
				g.declare_local_pointer_storage(idx_owner, false)
			}
			if clean_container_type !is types.Map {
				g.gen_labelled_continue_skip_drops_var(label_state.label)
			}
			g.loop_depth++
			if map_snapshot_var.len > 0 {
				g.loop_early_exit_cleanups << LoopEarlyExitCleanup{
					loop_depth: g.loop_depth
					stmt:       'map__free(&${map_snapshot_var});'
				}
			}
			if map_copyback_guard.dirty_var.len > 0 {
				g.writeln('bool ${map_copyback_guard.dirty_var} = false;')
				g.map_loop_copyback_guards << map_copyback_guard
			}
			if map_writeback_stmt.len > 0 {
				g.loop_control_copybacks << LoopControlCopyback{
					loop_depth: g.loop_depth
					stmt:       map_writeback_stmt
				}
			}
			mut emitted_continue_label := false
			mut body_reachable := true
			for i in body_start .. node.children_count {
				result := g.gen_loop_body_node(g.a.child(&node, i), label_state.label,
					body_reachable, i + 1 < node.children_count)
				emitted_continue_label = result.emitted_continue_label
					|| emitted_continue_label
				body_reachable = result.reachable
			}
			if map_copyback_guard.dirty_var.len > 0 {
				g.map_loop_copyback_guards.delete_last()
			}
			if map_writeback_stmt.len > 0 {
				g.writeln(map_writeback_stmt)
				g.loop_control_copybacks.delete_last()
			}
			g.gen_defers_from(defer_start)
			if !emitted_continue_label {
				g.gen_loop_continue_label(label_state.label)
			}
			if !node.skip_ownership_drops() {
				g.gen_loop_iteration_ownership_drops_for_label(label_state.label)
			}
			g.trim_defers(defer_start)
			g.loop_depth--
			g.indent--
			g.writeln('}')
			if map_snapshot_var.len > 0 {
				g.writeln('map__free(&${map_snapshot_var});')
				g.loop_early_exit_cleanups.delete_last()
			}
			g.pop_scope()
			return
		}
	} else {
		g.pop_scope()
		return
	}
	g.indent++
	g.gen_labelled_continue_skip_drops_var(label_state.label)
	g.loop_depth++
	mut emitted_continue_label := false
	mut body_reachable := true
	for i in body_start .. node.children_count {
		result := g.gen_loop_body_node(g.a.child(&node, i), label_state.label, body_reachable,
			i + 1 < node.children_count)
		emitted_continue_label = result.emitted_continue_label || emitted_continue_label
		body_reachable = result.reachable
	}
	g.gen_defers_from(defer_start)
	if !emitted_continue_label {
		g.gen_loop_continue_label(label_state.label)
	}
	if !node.skip_ownership_drops() {
		g.gen_loop_iteration_ownership_drops_for_label(label_state.label)
	}
	g.trim_defers(defer_start)
	g.loop_depth--
	g.indent--
	g.writeln('}')
	g.pop_scope()
}

fn (g &FlatGen) for_in_container_type(node flat.Node, container_id flat.NodeId) types.Type {
	if flat.source_type_shape(node.typ).has(.map_type) {
		typ := g.parse_node_type(&node)
		if typ is types.Map {
			return typ
		}
	}
	return *g.usable_expr_type(container_id)
}

fn (g &FlatGen) for_in_array_literal_element_needs_ierror_copy(container flat.Node) bool {
	if container.kind != .array_literal {
		return false
	}
	for i in 0 .. container.children_count {
		if g.ierror_pointer_payload_expr_needs_heap_copy(g.a.nodes[int(g.a.child(&container, i))]) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) gen_range_for_in(node flat.Node, key_id flat.NodeId, low_id flat.NodeId, high_id flat.NodeId, body_start int, label string) {
	key := g.a.node(key_id)
	if key.kind != .ident || key.value.len == 0 {
		g.pop_scope()
		return
	}
	key_name := if key.value == '_' {
		g.discard_name(key_id)
	} else {
		g.c_loop_local_name(key.value)
	}
	low_type := g.usable_expr_type(low_id)
	range_type := if low_type is types.Primitive || low_type is types.ISize
		|| low_type is types.USize {
		low_type
	} else {
		g.tc.parse_type(flat.source_type_id('int'))
	}
	ct := g.value_c_type(range_type)
	low_name := '__range_low_${g.tmp_count}'
	g.tmp_count++
	g.write('${ct} ${low_name} = ')
	g.gen_expr(low_id)
	g.writeln(';')
	high_name := '__range_high_${g.tmp_count}'
	g.tmp_count++
	g.write('${ct} ${high_name} = ')
	g.gen_expr(high_id)
	g.writeln(';')
	g.tc.cur_scope.insert_id(key.name_id(), key.value, range_type)
	g.writeln('for (${ct} ${key_name} = ${low_name}; ${key_name} < ${high_name}; ${key_name}++) {')
	g.indent++
	g.gen_labelled_continue_skip_drops_var(label)
	g.loop_depth++
	mut emitted_continue_label := false
	mut body_reachable := true
	for i in body_start .. node.children_count {
		result := g.gen_loop_body_node(g.a.child(&node, i), label, body_reachable,
			i + 1 < node.children_count)
		emitted_continue_label = result.emitted_continue_label || emitted_continue_label
		body_reachable = result.reachable
	}
	defer_start := if g.loop_defer_starts.len > 0 {
		g.loop_defer_starts.last()
	} else {
		g.defers.len
	}
	g.gen_defers_from(defer_start)
	if !emitted_continue_label {
		g.gen_loop_continue_label(label)
	}
	if !node.skip_ownership_drops() {
		g.gen_loop_iteration_ownership_drops_for_label(label)
	}
	g.trim_defers(defer_start)
	g.loop_depth--
	g.indent--
	g.writeln('}')
	g.pop_scope()
}

fn (g &FlatGen) for_in_body_contains_delete_call(node flat.Node, body_start int, container_id flat.NodeId) bool {
	container_key := g.for_in_map_storage_key(container_id)
	if container_key.len == 0 {
		return false
	}
	for i in body_start .. node.children_count {
		if g.node_contains_delete_call(g.a.child(&node, i), container_key) {
			return true
		}
	}
	return false
}

fn (g &FlatGen) node_contains_delete_call(id flat.NodeId, container_key string) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return false
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.fn_literal, .lambda_expr, .fn_decl] {
		return false
	}
	if node.kind == .call && node.children_count > 0 {
		fn_node := g.a.child_node(&node, 0)
		if fn_node.kind == .selector && fn_node.value == 'delete' && fn_node.children_count > 0 {
			receiver_id := g.a.child(fn_node, 0)
			if g.for_in_map_storage_key(receiver_id) == container_key {
				return true
			}
		}
		if fn_node.kind == .ident && fn_node.value in ['map.delete', 'map__delete']
			&& node.children_count > 1 {
			receiver_id := g.a.child(&node, 1)
			if g.for_in_map_storage_key(receiver_id) == container_key {
				return true
			}
		}
	}
	for i in 0 .. node.children_count {
		if g.node_contains_delete_call(g.a.child(&node, i), container_key) {
			return true
		}
	}
	return false
}

fn (mut g FlatGen) gen_map_loop_copyback_dirty_checks(map_ptr_expr string, key_ptr_expr string) {
	for guard in g.map_loop_copyback_guards {
		g.writeln('if (!${guard.dirty_var} && (${map_ptr_expr}) == (${guard.map_ref}) && (${guard.map_ref})->data->key_eq_fn(${key_ptr_expr}, ${guard.key_ref})) ${guard.dirty_var} = true;')
	}
}

fn (g &FlatGen) for_in_map_storage_key(id flat.NodeId) string {
	if int(id) < 0 || int(id) >= g.a.nodes.len {
		return ''
	}
	node := g.a.nodes[int(id)]
	if node.kind in [.paren, .expr_stmt, .cast_expr, .as_expr] && node.children_count > 0 {
		return g.for_in_map_storage_key(g.a.child(&node, 0))
	}
	if node.kind == .prefix && node.op in [.amp, .mul] && node.children_count > 0 {
		return g.for_in_map_storage_key(g.a.child(&node, 0))
	}
	return g.expr_key(id)
}

fn (g &FlatGen) for_in_mutable_value_storage(container_id flat.NodeId) bool {
	mut id := container_id
	for int(id) >= 0 && int(id) < g.a.nodes.len {
		node := g.a.nodes[int(id)]
		if node.kind == .paren && node.children_count == 1 {
			id = g.a.child(&node, 0)
			continue
		}
		if node.kind == .prefix && node.op == .mul && node.children_count == 1
			&& node.value != source_mut_pointer_deref_marker {
			mut child := g.a.child_node(&node, 0)
			for child.kind == .paren && child.children_count == 1 {
				child = g.a.child_node(child, 0)
			}
			// Lowering reads a mutable pointer parameter through its ABI slot.
			// The resulting map still has the parameter's value-iteration semantics.
			if child.kind == .ident && g.current_param_is_mut(child.value) {
				return true
			}
		}
		if node.kind != .ident {
			return false
		}
		if g.current_param_is_mut(node.value) {
			return true
		}
		if g.local_storage_is_mutable(node.value) {
			if _ := g.local_indirect_value_type(node.value) {
				return true
			}
		}
		return false
	}
	return false
}

fn (g &FlatGen) c_loop_local_name(name string) string {
	if name.contains('.') {
		return g.local_decl_cname(name.all_after_last('.'))
	}
	if name.contains('__') {
		prefix := name.all_before_last('__')
		suffix := name.all_after_last('__')
		if suffix == 'index' {
			return g.local_decl_cname(suffix)
		}
		if g.has_import_alias(prefix) {
			return g.local_decl_cname(suffix)
		}
		// `prefix` has no `.`, so it is a module's short name exactly when the
		// module is `prefix` or ends with `.prefix`; compare without slicing.
		for _, mod_name in g.modules {
			if mod_name == prefix || (mod_name.len > prefix.len && mod_name.ends_with(prefix)
				&& mod_name[mod_name.len - prefix.len - 1] == `.`) {
				return g.local_decl_cname(suffix)
			}
		}
	}
	return g.local_decl_cname(name)
}

// gen_node_inline emits node inline output for c.
fn (mut g FlatGen) gen_node_inline(id flat.NodeId) {
	node := g.a.nodes[int(id)]
	match node.kind {
		.expr_stmt {
			g.gen_expr(g.a.child(&node, 0))
		}
		.decl_assign {
			lhs_id := g.a.child(&node, 0)
			rhs_id := g.a.child(&node, 1)
			lhs := g.a.nodes[int(lhs_id)]
			v_type := g.tc.resolve_type(rhs_id)
			typ := g.tc.c_type(v_type)
			g.write('${typ} ')
			if lhs.kind == .ident {
				g.write(g.c_loop_local_name(lhs.value))
			} else {
				g.gen_expr(lhs_id)
			}
			g.write(' = ')
			g.gen_expr(rhs_id)
			if lhs.kind == .ident {
				owner := g.tc.cur_scope.insert_with_owner_id(lhs.name_id(), lhs.value, v_type)
				g.track_local_pointer_storage_decl(lhs, owner, v_type, typ)
			}
		}
		.assign {
			g.gen_expr(g.a.child(&node, 0))
			g.write(' ${g.op_str(node.op)} ')
			g.gen_expr(g.a.child(&node, 1))
		}
		else {}
	}
}
