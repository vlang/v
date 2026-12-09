module eval

import v.flat

struct IterationSource {
	signal         FlowSignal
	value          Value
	expression     flat.NodeId = flat.empty_node
	reference      ReferenceValue
	live_reference bool
}

// Indexed loops reread stable lvalues, but keep calls, slices and side-effectful
// lvalue receivers captured, just as transform.lower_indexed_for_in does.
fn (mut e Eval) iteration_source(id flat.NodeId) !IterationSource {
	if e.is_stable_expr_for_reuse(id) {
		signal := e.eval_expr_flow(id)!
		return IterationSource{ signal: signal, value: flow_value(signal), expression: id }
	}
	if e.is_assignable_target(id) {
		resolved := e.resolve_lvalue_flow(id)!
		if resolved.signal.kind != .normal {
			return IterationSource{ signal: resolved.signal }
		}
		root := e.node(resolved.root_id)
		if resolved.indirect || root.kind == .ident
			|| (resolved.steps.len > 0 && resolved.steps[0].container is ModuleValue) {
			return IterationSource{
				value:          resolved.value
				reference:      e.reference_from_resolved(resolved, e.runtime_type_id(resolved.value))!
				live_reference: true
			}
		}
		return IterationSource{ value: resolved.value }
	}
	signal := e.eval_expr_flow(id)!
	return IterationSource{ signal: signal, value: flow_value(signal) }
}

fn (mut e Eval) iteration_source_value(source IterationSource) !FlowSignal {
	if int(source.expression) >= 0 {
		return e.eval_expr_flow(source.expression)
	}
	if source.live_reference {
		return value_flow(e.reference_read(source.reference)!)
	}
	return value_flow(source.value)
}

// Fixed arrays live inline in their owner. Follow that owner rather than a
// copied array header when another assignment replaces its interpreted value.
fn (mut e Eval) iteration_element_reference(source IterationSource, container ArrayValue, index int) !ReferenceValue {
	if !container.is_fixed {
		return e.container_element_reference(container, Value(i64(index)))
	}
	mut reference := source.reference
	if !source.live_reference {
		if int(source.expression) < 0 || !e.is_assignable_target(source.expression) {
			return e.container_element_reference(container, Value(i64(index)))
		}
		resolved := e.resolve_lvalue_flow(source.expression)!
		if resolved.signal.kind != .normal {
			return reference_error('v.eval: unexpected control flow in a stable iteration source')
		}
		reference = e.reference_from_resolved(resolved, e.runtime_type_id(container))!
	}
	mut steps := reference.steps.clone()
	steps << LvalueStep{ kind: .index, container: container, index: Value(i64(index)) }
	return ReferenceValue{
		type_name:  flat.source_type_composition_one(.pointer, container.elem_type_name)
		cell:       reference.cell
		allocation: reference.allocation
		offset:     reference.offset
		root_type:  if reference.root_type != 0 {
			reference.root_type
		} else {
			e.reference_pointee_type(reference)
		}
		steps:      steps
	}
}

fn (mut e Eval) bind_iteration_reference(key_id flat.NodeId, val_id flat.NodeId, reference ReferenceValue) {
	value_id := if int(val_id) >= 0 && e.node(val_id).kind != .empty { val_id } else { key_id }
	node := e.node(value_id)
	if node.kind == .ident && node.value != '_' {
		e.scopes[e.scopes.len - 1].references[node.value] = reference
	}
}

fn (e &Eval) iteration_map_snapshot(receiver MapValue) !MapValue {
	mut snapshot := MapValue{
		key_type_name:   receiver.key_type_name
		value_type_name: receiver.value_type_name
		default_value:   receiver.default_value
	}
	for entry in receiver.map_entries() {
		snapshot = e.map_set_value(snapshot, e.copy_inline_value(entry.key)!,
			e.copy_inline_value(entry.value)!)
	}
	return snapshot
}

// Deletion-capable map loops use a snapshot in the native backend. Preserve that
// behavior while ordinary loops load each value from the live entry cell.
fn (e &Eval) iteration_map_needs_snapshot(body []flat.NodeId, container_id flat.NodeId) bool {
	key := e.iteration_map_storage_key(container_id)
	if key.len == 0 { return false }
	for id in body {
		if e.iteration_contains_map_delete(id, key) { return true }
	}
	return false
}

fn (e &Eval) iteration_contains_map_delete(id flat.NodeId, key string) bool {
	if int(id) < 0 { return false }
	node := e.node(id)
	if node.kind in [.fn_literal, .lambda_expr, .fn_decl] { return false }
	if node.kind == .call && node.children_count > 0 {
		callee := e.child_node(node, 0)
		if callee.kind == .selector && callee.value == 'delete' && callee.children_count > 0
			&& e.iteration_map_storage_key(e.child(callee, 0)) == key {
			return true
		}
		if callee.kind == .ident && callee.value in ['map.delete', 'map__delete']
			&& node.children_count > 1
			&& e.iteration_map_storage_key(e.child(node, 1)) == key {
			return true
		}
	}
	for child in e.children(node) {
		if e.iteration_contains_map_delete(child, key) { return true }
	}
	return false
}

fn (e &Eval) iteration_map_storage_key(id flat.NodeId) string {
	if int(id) < 0 { return '' }
	node := e.node(id)
	if node.kind in [.paren, .expr_stmt, .cast_expr, .as_expr] && node.children_count > 0 {
		return e.iteration_map_storage_key(e.child(node, 0))
	}
	if node.kind == .prefix && node.op in [.amp, .mul] && node.children_count > 0 {
		return e.iteration_map_storage_key(e.child(node, 0))
	}
	if node.kind == .ident { return node.value }
	if node.kind == .selector && node.children_count > 0 {
		base := e.iteration_map_storage_key(e.child(node, 0))
		if base.len > 0 { return '${base}.${node.value}' }
	}
	return ''
}
