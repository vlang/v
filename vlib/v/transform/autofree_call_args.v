module transform

import v.flat
import v.types

fn (mut t Transformer) autofree_call_cleanup_types(id flat.NodeId, call flat.Node) []u32 {
	if isnil(t.tc) || !t.tc.autofree_mode || t.cur_fn_manualfree || t.in_spawn_expr
		|| call.children_count == 0
		|| (t.tc.resolved_call_name(id) == none && int(id) !in t.generic_call_spec_cache) {
		return []u32{}
	}
	name := t.call_name_for_node(id, call)
	mut params := t.call_param_types_for_node(name, call)
	mut variadic := t.call_is_variadic_for_node(name, call)
	if concrete := t.concrete_generic_call_param_types(id, call) {
		params = concrete.clone()
		variadic = variadic || t.concrete_generic_call_is_variadic(id, call)
	}
	offset := if t.call_is_selector_form(call) && t.concrete_generic_call_is_method(id) {
		1
	} else {
		t.call_param_offset_for_node(name, call, params)
	}
	return t.autofree_call_arg_types(id, call, name, params, offset, if variadic { 0 } else { -1 })
}

// An unnamed fresh argument still needs an owner when a callee only reads it or
// stores an independent clone. Resolve generic parameters before proving that
// none of the temporary's storage is retained or returned by the callee.
fn (mut t Transformer) autofree_call_arg_types(id flat.NodeId, call flat.Node, name string, params []types.Type, offset int, variadic int) []u32 {
	if isnil(t.tc) || !t.tc.autofree_mode || t.in_spawn_expr || variadic >= 0
		|| int(call.children_count) - 1 + offset != params.len {
		return []u32{}
	}
	mut result := []u32{len: int(call.children_count)}
	if offset == 1 && params.len > 0 {
		result[0] = t.autofree_call_receiver_type(id, call, name, params[0])
	}
	for i in 1 .. call.children_count {
		param_index := i - 1 + offset
		arg := t.a.child(&call, i)
		arg_type := t.tc.resolve_type(arg)
		if params[param_index] is types.Pointer || arg_type is types.Unknown
			|| arg_type.source_type_id() != params[param_index].source_type_id()
			|| !t.tc.ownership_type_requires_destruction(arg_type)
			|| (!t.tc.ownership_fresh_argument(arg, t.autofree_generic_return_spec(arg, false))
				&& !t.tc.ownership_call_array_literal_borrows_elements(arg, arg_type)
				&& t.autofree_temporary_projection_root(arg) == none)
			|| t.tc.ownership_call_result_source_args(arg).len > 0 {
			continue
		}
		if t.temporary_parameter_borrows(id, name, param_index, params[param_index]) {
			result[i] = arg_type.source_type_id()
		}
	}
	return result
}

// Slot zero represents a method receiver, which is nested in the callee selector
// rather than listed among the call's explicit arguments.
fn (mut t Transformer) autofree_call_receiver_type(id flat.NodeId, call flat.Node, name string, param_type types.Type) u32 {
	if types.unalias_type(param_type) is types.Pointer {
		return 0
	}
	selector_id := t.call_selector_callee_id(call) or { return 0 }
	selector := t.a.node(selector_id)
	if selector.children_count != 1 { return 0 }
	receiver := t.a.child(selector, 0)
	if t.call_selector_base_is_namespace(receiver, selector.value, name) {
		return 0
	}
	receiver_type := t.tc.resolve_type(receiver)
	receiver_node := t.a.node(t.unwrap_parens(receiver))
	if receiver_type is types.Unknown || types.unalias_type(receiver_type) is types.Pointer
		|| receiver_type.source_type_id() != param_type.source_type_id()
		|| !t.tc.ownership_type_requires_destruction(receiver_type)
		|| t.receiver_selector_is_fn_field(t.normalize_type_alias(t.trim_pointer_type(receiver_type.source_type_id())), selector.value)
		|| (!t.tc.ownership_temporary_call_is_fresh(receiver, t.autofree_generic_return_spec(receiver, false))
			&& !(receiver_node.kind in [.struct_init, .assoc]
				&& t.tc.ownership_independent_literal(receiver, receiver_type.source_type_id()))
			&& t.autofree_temporary_projection_root(receiver) == none)
		|| !t.temporary_parameter_borrows(id, name, 0, param_type) {
		return 0
	}
	return receiver_type.source_type_id()
}

// Supply the exact specialization and its concrete result type to the checker.
// Only walk expression wrappers here; the ownership checker proves independence.
fn (mut t Transformer) autofree_generic_return_spec(id flat.NodeId, projection bool) types.OwnershipTemporaryCallSpec {
	mut source := id
	for int(source) >= 0 && int(source) < t.a.nodes.len {
		node := t.a.node(source)
		if node.children_count > 0 && (node.kind in [.paren, .expr_stmt, .cast_expr, .or_expr]
			|| (projection && node.kind == .selector && node.children_count == 1)) {
			source = t.a.child(node, 0)
			continue
		}
		if node.kind != .call { break }
		result_type := t.concrete_generic_call_return_type(source, *node)
		if result_type == 0 { break }
		spec := t.generic_call_spec_cache[int(source)] or { break }
		decls := t.cached_generic_fn_decls()
		decl := decls[spec.decl_key] or { break }
		if int(decl.id) < 0 { break }
		return types.OwnershipTemporaryCallSpec{
			call:            source
			name:            spec.decl_key
			template:        decl.id
			result_type:     result_type
			template_intact: int(decl.id) >= t.transformed_fns.len || !t.transformed_fns[int(decl.id)]
		}
	}
	return types.OwnershipTemporaryCallSpec{}
}

// Resolve generic syntax here. The ownership checker decides whether the
// concrete parameter can borrow a temporary.
fn (mut t Transformer) temporary_parameter_borrows(id flat.NodeId, name string, index int, typ types.Type) bool {
	mut template := flat.empty_node
	if spec := t.generic_call_spec_cache[int(id)] {
		decls := t.cached_generic_fn_decls()
		if decl := decls[spec.decl_key] {
			if int(decl.id) >= 0 && (int(decl.id) >= t.transformed_fns.len || !t.transformed_fns[int(decl.id)]) {
				template = decl.id
			}
		}
	}
	return t.tc.ownership_parameter_borrows_temporary(name, index, typ, template)
}

fn (mut t Transformer) materialize_autofree_call_arg(value flat.NodeId, typ u32, mut drops []flat.NodeId) flat.NodeId {
	return t.materialize_autofree_call_arg_with_cleanup(value, typ, false, mut drops)
}

fn (mut t Transformer) materialize_autofree_call_arg_with_cleanup(value flat.NodeId, typ u32, shallow_array bool, mut drops []flat.NodeId) flat.NodeId {
	name := t.new_temp('autofree_arg')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, value, typ)
	arg := t.make_ident(name)
	t.set_node_typ(int(arg), typ)
	if shallow_array {
		t.mark_fn_used('array.free')
		drops << t.make_expr_stmt(t.make_call_typed('array__free', [t.make_prefix(.amp, arg)], flat.source_type_void))
		return arg
	}
	$if ownership ? {
		for receiver in t.tc.ownership_drop_methods_for_type(t.tc.parse_type(typ)) {
			t.mark_fn_used_name('${flat.source_type_name(receiver)}.free')
		}
	}
	drops << t.make_expr_stmt(t.make_call_typed('drop_owned', [arg], flat.source_type_void))
	return arg
}

fn (mut t Transformer) finish_autofree_call_args(call flat.NodeId, typ u32, drops []flat.NodeId) flat.NodeId {
	if drops.len == 0 { return call }
	if typ == flat.source_type_void {
		t.pending_stmts << t.make_expr_stmt(call)
		t.pending_stmts << drops
		return t.make_int_literal(0)
	}
	name := t.new_temp('autofree_call_result')
	t.set_var_type(name, typ)
	t.pending_stmts << t.make_decl_assign_typed(name, call, typ)
	t.pending_stmts << drops
	result := t.make_ident(name)
	t.set_node_typ(int(result), typ)
	return result
}
