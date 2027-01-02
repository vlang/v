module eval

import v.flat

// Checked programs carry the transform's clone marker. Early $comptime and
// run_text execute parsed trees, so retain the same direct storage rule there.
fn (e &Eval) slice_expression_value(id flat.NodeId, node &flat.Node, container Value, start int, end int) !Value {
	value := e.slice_value(container, start, end, node.op == .gated_index)!
	if value is ArrayValue && e.slice_needs_implicit_clone(id, node) {
		return e.array_clone(value)!
	}
	return value
}

fn (e &Eval) slice_needs_implicit_clone(id flat.NodeId, node &flat.Node) bool {
	if int(id) < 0 { return false }
	if node.needs_implicit_slice_clone() { return true }
	target_is_mut := e.stored_slice_target_is_mut(id) or { return false }
	if !target_is_mut && !e.slice_root_is_mutable(e.child(node, 0)) { return false }
	return !e.slice_is_inside_unsafe(id)
}

// Generic specializations may already contain the native clone wrapper. Its
// argument can still carry the original index marker, so evaluate that one view
// without cloning, leaving markers on its source and bound expressions intact.
fn (mut e Eval) eval_lowered_array_clone(node &flat.Node) !FlowSignal {
	if node.children_count != 3 {
		return error('v.eval: lowered array clone expects an array and a depth')
	}
	arg_id := e.child(node, 1)
	arg := e.node(arg_id)
	mut value_signal := normal_flow()
	if arg.kind == .index && arg.value == 'range' {
		e.comptime_step()!
		mut view := *arg
		view.flags &= ~flat.node_flag_implicit_slice_clone
		value_signal = e.eval_index_flow(flat.empty_node, &view)!
	} else {
		value_signal = e.eval_expr_flow(arg_id)!
	}
	if value_signal.kind != .normal { return value_signal }
	depth_signal := e.eval_expr_flow(e.child(node, 2))!
	if depth_signal.kind != .normal { return depth_signal }
	e.comptime_call_step()!
	value := flow_value(value_signal)
	if value !is ArrayValue { return error('v.eval: lowered array clone expects an array') }
	depth := int(e.value_as_int(flow_value(depth_signal))!)
	return value_flow(e.array_clone_to_depth(value, depth)!)
}

fn (e &Eval) array_clone_to_depth(receiver ArrayValue, depth int) !ArrayValue {
	mut values := e.array_values(receiver)!.clone()
	for i, value in values {
		values[i] = if depth > 0 && value is ArrayValue && !value.is_fixed {
			Value(e.array_clone_to_depth(value, depth - 1)!)
		} else {
			e.copy_inline_value(value)!
		}
	}
	return ArrayValue{
		elem_type_name: receiver.elem_type_name
		values:         values
		is_fixed:       receiver.is_fixed
	}
}

// A wrapper expression, argument, return, or reassignment does not request a
// hidden clone. The checker marks only direct declaration and struct-field RHSs.
fn (e &Eval) stored_slice_target_is_mut(id flat.NodeId) ?bool {
	parent_id := e.a.parent(id)
	if int(parent_id) < 0 { return none }
	parent := e.node(parent_id)
	if parent.kind == .decl_assign {
		for i := 1; i < parent.children_count; i += 2 {
			if e.child(parent, i) != id { continue }
			lhs := e.child_node(parent, i - 1)
			if lhs.kind != .ident || lhs.value == '_' { return none }
			return parent.is_mut || lhs.is_mut
		}
		return none
	}
	if parent.kind != .field_init { return none }
	init_id := e.a.parent(parent_id)
	if int(init_id) < 0 { return none }
	init := e.node(init_id)
	if init.kind !in [.struct_init, .assoc] { return none }
	init_type := if init.kind == .assoc && init.children_count > 0 {
		e.infer_expr_type_name(e.child(init, 0))
	} else {
		e.infer_expr_type_name(init_id)
	}
	fields := e.struct_fields(init_type)
	mut name := parent.value
	if name.len == 0 {
		for i, field_id in e.children(init) {
			if field_id == parent_id && i < fields.len {
				name = fields[i].name
				break
			}
		}
	}
	field_type := e.struct_field_type_name_by_type(init_type, name)
	if !flat.source_type_shape(e.comptime_unaliased_type(field_type)).has(.array_type) {
		return none
	}
	for field in fields {
		if field.name == name { return field.is_mut }
	}
	return none
}

fn (e &Eval) slice_root_is_mutable(id flat.NodeId) bool {
	if int(id) < 0 { return false }
	node := e.node(id)
	match node.kind {
		.ident { return e.slice_binding_is_mutable(node.value) }
		.index, .selector, .paren {
			return node.children_count > 0 && e.slice_root_is_mutable(e.child(node, 0))
		}
		.prefix { return node.op == .mul }
		else { return false }
	}
}

fn (e &Eval) slice_binding_is_mutable(name string) bool {
	for i := e.scopes.len - 1; i >= e.comptime_scope_start(); i-- {
		if name in e.scopes[i].vars { return e.scopes[i].mutable_bindings[name] }
	}
	return name in e.global_types[e.current_module_name()]
}

// Inspect lexical parents rather than the caller's execution context: a safe
// callee still clones when called from unsafe, and a deferred unsafe view shares.
fn (e &Eval) slice_is_inside_unsafe(id flat.NodeId) bool {
	mut current := id
	for _ in 0 .. e.a.nodes.len {
		if int(current) < 0 { return false }
		node := e.node(current)
		if node.kind == .fn_decl { return false }
		if node.kind == .block && node.value == 'unsafe' { return true }
		current = e.a.parent(current)
	}
	return false
}

fn (mut e Eval) declare_node_var_typed(id flat.NodeId, value Value, type_name_id u32) {
	node := e.node(id)
	if node.value == '_' { return }
	e.declare_var_typed(node.value, value, type_name_id)
	if e.declared_node_is_mut(id) {
		e.scopes[e.scopes.len - 1].mutable_bindings[node.value] = true
	}
}

fn (mut e Eval) declare_smartcast_binding(binding SmartcastBinding) {
	is_mut := e.slice_binding_is_mutable(binding.name)
	e.declare_var_typed(binding.name, binding.value, binding.type_name)
	if is_mut { e.scopes[e.scopes.len - 1].mutable_bindings[binding.name] = true }
}

fn (e &Eval) declared_node_is_mut(id flat.NodeId) bool {
	if e.node(id).is_mut { return true }
	parent_id := e.a.parent(id)
	if int(parent_id) < 0 { return false }
	parent := e.node(parent_id)
	if parent.kind == .decl_assign { return parent.is_mut }
	if parent.kind == .for_in_stmt && parent.op == .amp {
		value_id := e.child(parent, 1)
		return if int(value_id) >= 0 && e.node(value_id).kind != .empty {
			id == value_id
		} else {
			id == e.child(parent, 0)
		}
	}
	return false
}
