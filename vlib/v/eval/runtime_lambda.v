module eval

import v.flat

struct EvalFnSignature {
	found         bool
	param_types   []u32
	param_is_muts []bool
	return_type   u32
}

fn (e &Eval) resolve_function_signature(type_id u32, module_name string) EvalFnSignature {
	mut current := e.comptime_bound_type(type_id)
	mut seen := map[u32]bool{}
	for current != 0 && current !in seen {
		seen[current] = true
		shape := flat.source_type_shape(current)
		if shape.has(.option_type) || shape.has(.result_type) || shape.has(.mutable_type)
			|| shape.has(.pointer) {
			current = e.comptime_bound_type(flat.source_type_syntax(current).raw_base())
			continue
		}
		if shape.has(.function_compact) || shape.has(.function_spaced) {
			syntax := flat.source_type_syntax(current)
			raw_params := syntax.function_params()
			mut param_types := []u32{cap: raw_params.len}
			mut param_is_muts := []bool{cap: raw_params.len}
			for raw_param in raw_params {
				ps := flat.source_type_syntax(raw_param)
				param_types << e.qualify_expected_type_name(module_name,
					e.comptime_bound_type(ps.parameter_type()))
				param_is_muts << ps.parameter_is_mut()
			}
			raw_ret := syntax.function_result()
			return_type := if raw_ret == 0 {
				flat.source_type_void
			} else {
				e.qualify_expected_type_name(module_name, e.comptime_bound_type(raw_ret))
			}
			return EvalFnSignature{
				found:         true
				param_types:   param_types
				param_is_muts: param_is_muts
				return_type:   return_type
			}
		}
		if alias := e.type_alias_info_in_module(current, module_name) {
			current = e.comptime_bound_type(e.qualify_declared_type_name(alias.module_name,
				alias.file_name, alias.target))
			continue
		}
		if alias := e.generic_alias_info(current, module_name) {
			current = e.comptime_bound_type(e.qualify_declared_type_name(alias.module_name,
				alias.file_name, alias.target))
			continue
		}
		break
	}
	return EvalFnSignature{}
}

fn (e &Eval) has_local_var(name string) bool {
	for i := e.scopes.len - 1; i >= e.comptime_scope_start(); i-- {
		if name in e.scopes[i].vars {
			return true
		}
	}
	return false
}

fn (e &Eval) fn_node_signature_type_name(node &flat.Node, module_name string) u32 {
	mut parts := []u32{}
	children := e.children(node)
	mut i := 0
	for i < children.len && e.node(children[i]).kind == .ident {
		i++
	}
	for i < children.len {
		child := e.node(children[i])
		if child.kind != .param {
			break
		}
		if child.op == .dot {
			i++
			continue
		}
		param_type := e.qualify_expected_type_name(module_name, child.typ)
		parts << if child.is_mut {
			base := if child.op != .amp && flat.source_type_shape(param_type).has(.pointer) {
				flat.source_type_syntax(param_type).raw_base()
			} else {
				param_type
			}
			flat.source_type_composition_one(.mutable_parameter, base)
		} else {
			param_type
		}
		i++
	}
	if node.typ == 0 || node.typ == flat.source_type_void {
		return flat.source_type_composition(.void_function_type, parts)
	}
	parts << e.qualify_nested_type_name(module_name, node.typ)
	return flat.source_type_composition(.function_type, parts)
}

fn (e &Eval) fn_decl_type_name(target FunctionDef) u32 {
	context := e.declaration_type_context(target.module_name, target.file_name)
	return context.fn_node_signature_type_name(e.node(target.node), target.module_name)
}

fn (e &Eval) is_direct_function_type(type_id u32, module_name string) bool {
	if type_id == 0 {
		return false
	}
	shape := flat.source_type_shape(e.comptime_bound_type(type_id))
	if shape.has(.option_type) || shape.has(.result_type) {
		return false
	}
	return e.resolve_function_signature(type_id, module_name).found
}

fn (e &Eval) expr_references_it(id flat.NodeId) bool {
	mut names := map[string]bool{}
	e.collect_lambda_capture_names(id, map[string]bool{}, mut names)
	return 'it' in names
}

fn (e &Eval) fn_value_return_type_name(fv FnValue) u32 {
	if e.node(fv.node).kind == .lambda_expr {
		return fv.return_type
	}
	return e.qualify_declared_type_name(fv.module_name, fv.file_name, e.node(fv.node).typ)
}

fn (mut e Eval) eval_lambda_expr(id flat.NodeId, node &flat.Node, expected_type_id u32) !FnValue {
	if node.children_count == 0 {
		return error('v.eval: invalid lambda expression')
	}
	sig := if expected_type_id != 0 {
		e.resolve_function_signature(expected_type_id, e.current_module_name())
	} else {
		EvalFnSignature{}
	}
	mut params := map[string]bool{}
	param_count := int(node.children_count) - 1
	for i in 0 .. param_count {
		param := e.node(e.child(node, i))
		if param.value.len > 0 && param.value != '_' {
			params[param.value] = true
		}
	}
	body_id := e.child(node, param_count)
	mut capture_names := map[string]bool{}
	e.collect_lambda_capture_names(body_id, params, mut capture_names)
	mut captures := map[string]Value{}
	mut capture_types := flat.TypeTextBindings{}
	for name, _ in capture_names {
		if !e.has_local_var(name) {
			continue
		}
		found := e.read_var(name)!
		if !found.found {
			continue
		}
		captures[name] = found.value
		if typ_source_id := e.lookup_var_type(name) {
			capture_types.set_id(name, typ_source_id)
		}
	}
	return FnValue{
		node:          id
		module_name:   e.current_module_name()
		file_name:     e.current_file_name()
		captures:      captures
		capture_types: capture_types
		type_bindings: if e.call_stack.len > 0 {
			e.call_stack.last().type_bindings.clone()
		} else {
			map[u32]u32{}
		}
		param_types:   sig.param_types
		param_is_muts: sig.param_is_muts
		return_type:   sig.return_type
	}
}

fn (e &Eval) collect_lambda_capture_names(id flat.NodeId, locals map[string]bool, mut names map[string]bool) {
	if int(id) < 0 {
		return
	}
	node := e.node(id)
	match node.kind {
		.ident {
			if node.value.len > 0 && node.value != '_' && node.value !in locals {
				names[node.value] = true
			}
			return
		}
		.block {
			mut local_scope := locals.clone()
			for child_id in e.children(node) {
				e.collect_lambda_capture_stmt(child_id, mut local_scope, mut names)
			}
			return
		}
		.decl_assign {
			mut local_scope := locals.clone()
			e.collect_lambda_decl_assign_captures(node, mut local_scope, mut names)
			return
		}
		.for_stmt {
			if node.children_count < 3 {
				return
			}
			mut local_scope := locals.clone()
			e.collect_lambda_capture_stmt(e.child(node, 0), mut local_scope, mut names)
			e.collect_lambda_capture_names(e.child(node, 1), local_scope, mut names)
			e.collect_lambda_capture_names(e.child(node, 2), local_scope, mut names)
			for i in 3 .. int(node.children_count) {
				e.collect_lambda_capture_stmt(e.child(node, i), mut local_scope, mut names)
			}
			return
		}
		.for_in_stmt {
			header_count := if node.value.int() > 0 { node.value.int() } else { 3 }
			if int(node.children_count) < header_count {
				return
			}
			e.collect_lambda_capture_names(e.child(node, 2), locals, mut names)
			if header_count == 4 {
				e.collect_lambda_capture_names(e.child(node, 3), locals, mut names)
			}
			mut local_scope := locals.clone()
			e.note_lambda_local_binding(e.child(node, 0), mut local_scope)
			e.note_lambda_local_binding(e.child(node, 1), mut local_scope)
			for i in header_count .. int(node.children_count) {
				e.collect_lambda_capture_stmt(e.child(node, i), mut local_scope, mut names)
			}
			return
		}
		.if_expr {
			if node.children_count == 0 {
				return
			}
			cond_id := e.child(node, 0)
			mut then_scope := locals.clone()
			if int(cond_id) >= 0 && e.node(cond_id).kind == .decl_assign {
				e.collect_lambda_decl_assign_captures(e.node(cond_id), mut then_scope, mut names)
			} else {
				e.collect_lambda_capture_names(cond_id, locals, mut names)
			}
			if node.children_count > 1 {
				e.collect_lambda_capture_names(e.child(node, 1), then_scope, mut names)
			}
			for i in 2 .. int(node.children_count) {
				e.collect_lambda_capture_names(e.child(node, i), locals, mut names)
			}
			return
		}
		.or_expr {
			if node.children_count > 0 {
				e.collect_lambda_capture_names(e.child(node, 0), locals, mut names)
			}
			if node.children_count > 1 {
				mut or_scope := locals.clone()
				or_scope['err'] = true
				e.collect_lambda_capture_names(e.child(node, 1), or_scope, mut names)
			}
			return
		}
		.lambda_expr {
			if node.children_count == 0 {
				return
			}
			mut inner_scope := locals.clone()
			param_count := int(node.children_count) - 1
			for i in 0 .. param_count {
				e.note_lambda_local_binding(e.child(node, i), mut inner_scope)
			}
			e.collect_lambda_capture_names(e.child(node, param_count), inner_scope, mut names)
			return
		}
		.fn_literal {
			for child_id in e.children(node) {
				if e.node(child_id).kind != .ident {
					break
				}
				e.collect_lambda_capture_names(child_id, locals, mut names)
			}
			return
		}
		.fn_decl {
			return
		}
		.selector {
			if node.children_count > 0 {
				e.collect_lambda_capture_names(e.child(node, 0), locals, mut names)
			}
			return
		}
		.array_init {
			for child_id in e.children(node) {
				child := e.node(child_id)
				if child.kind == .field_init && child.value == 'init' && child.children_count > 0 {
					mut init_scope := locals.clone()
					init_scope['index'] = true
					init_scope['it'] = true
					e.collect_lambda_capture_names(e.child(child, 0), init_scope, mut names)
				} else {
					e.collect_lambda_capture_names(child_id, locals, mut names)
				}
			}
			return
		}
		.call {
			if node.children_count == 0 {
				return
			}
			callee_id := e.child(node, 0)
			e.collect_lambda_capture_names(callee_id, locals, mut names)
			callee := e.node(callee_id)
			if callee.kind == .selector && node.children_count == 2 {
				arg_id := e.child(node, 1)
				if e.node(arg_id).kind != .lambda_expr {
					if callee.value in ['map', 'filter', 'any', 'all', 'count'] {
						mut dsl_scope := locals.clone()
						dsl_scope['it'] = true
						e.collect_lambda_capture_names(arg_id, dsl_scope, mut names)
						return
					}
					if callee.value in ['sort', 'sorted', 'sort_with_compare', 'sorted_with_compare'] {
						mut dsl_scope := locals.clone()
						dsl_scope['a'] = true
						dsl_scope['b'] = true
						e.collect_lambda_capture_names(arg_id, dsl_scope, mut names)
						return
					}
				}
			}
			for i in 1 .. int(node.children_count) {
				e.collect_lambda_capture_names(e.child(node, i), locals, mut names)
			}
			return
		}
		else {}
	}
	for child_id in e.children(node) {
		e.collect_lambda_capture_names(child_id, locals, mut names)
	}
}

fn (e &Eval) collect_lambda_capture_stmt(id flat.NodeId, mut locals map[string]bool, mut names map[string]bool) {
	if int(id) < 0 {
		return
	}
	node := e.node(id)
	if node.kind == .decl_assign {
		e.collect_lambda_decl_assign_captures(node, mut locals, mut names)
		return
	}
	e.collect_lambda_capture_names(id, locals, mut names)
}

fn (e &Eval) collect_lambda_decl_assign_captures(node &flat.Node, mut locals map[string]bool, mut names map[string]bool) {
	children := e.children(node)
	if children.len == 0 {
		return
	}
	if children.len == 2 {
		e.collect_lambda_capture_names(children[1], locals, mut names)
		e.note_lambda_local_binding(children[0], mut locals)
		return
	}
	mut all_trailing_idents := true
	for i := 2; i < children.len; i++ {
		if int(children[i]) < 0 || e.node(children[i]).kind != .ident {
			all_trailing_idents = false
			break
		}
	}
	if children.len % 2 == 1 || (all_trailing_idents && e.node(children[1]).kind == .call) {
		e.collect_lambda_capture_names(children[1], locals, mut names)
		e.note_lambda_local_binding(children[0], mut locals)
		for i := 2; i < children.len; i++ {
			e.note_lambda_local_binding(children[i], mut locals)
		}
		return
	}
	for i := 1; i < children.len; i += 2 {
		e.collect_lambda_capture_names(children[i], locals, mut names)
	}
	for i := 0; i < children.len; i += 2 {
		e.note_lambda_local_binding(children[i], mut locals)
	}
}

fn (e &Eval) note_lambda_local_binding(id flat.NodeId, mut locals map[string]bool) {
	if int(id) < 0 {
		return
	}
	node := e.node(id)
	if node.kind == .ident && node.value.len > 0 && node.value != '_' {
		locals[node.value] = true
	}
}

fn (e &Eval) infer_array_callback_return_type(call &flat.Node) u32 {
	if call.children_count < 1 {
		return 0
	}
	callee := e.child_node(call, 0)
	if callee.kind != .selector || callee.children_count == 0 {
		return 0
	}
	method := callee.value_text()
	if method !in ['map', 'filter', 'any', 'all', 'count', 'sorted', 'sorted_with_compare'] {
		return 0
	}
	receiver_type := e.comptime_unaliased_type(eval_pointer_base_type_id(e.infer_expr_type_name(e.child(callee,
		0))))
	elem_type := array_elem_type_name_from_type(eval_pointer_base_type_id(receiver_type))
	if elem_type == 0 {
		return 0
	}
	match method {
		'any', 'all' {
			return flat.source_type_bool
		}
		'count' {
			return flat.source_type_int
		}
		'filter', 'sorted', 'sorted_with_compare' {
			return flat.source_type_composition_one(.array, elem_type)
		}
		'map' {
			if call.children_count != 2 {
				return 0
			}
			arg_id := e.child(call, 1)
			arg := e.node(arg_id)
			mut mapped_elem := u32(0)
			if arg.kind == .lambda_expr {
				mapped_elem = e.infer_lambda_return_type_name(arg, [elem_type])
			} else if arg.kind == .fn_literal {
				mapped_elem = e.qualify_nested_type_name(e.current_module_name(), arg.typ)
			} else if !e.expr_references_it(arg_id) {
				arg_type := e.infer_expr_type_name(arg_id)
				if e.is_direct_function_type(arg_type, e.current_module_name()) {
					mapped_elem = e.resolve_function_signature(arg_type, e.current_module_name()).return_type
				} else {
					mapped_elem = arg_type
				}
			} else {
				mut context := *e
				context.scopes = e.scopes.clone()
				context.open_scope()
				context.declare_var_typed('it', void_value(), elem_type)
				mapped_elem = context.infer_expr_type_name(arg_id)
			}
			if mapped_elem != 0 {
				return flat.source_type_composition_one(.array, mapped_elem)
			}
		}
		else {}
	}
	return 0
}

fn (e &Eval) infer_lambda_return_type_name(node &flat.Node, param_types []u32) u32 {
	if node.kind != .lambda_expr || node.children_count == 0 {
		return 0
	}
	mut context := *e
	context.scopes = e.scopes.clone()
	context.open_scope()
	param_count := int(node.children_count) - 1
	for i in 0 .. param_count {
		param := e.node(e.child(node, i))
		typ := if i < param_types.len { param_types[i] } else { u32(0) }
		if param.value.len > 0 && param.value != '_' {
			context.declare_var_typed(param.value, void_value(), typ)
		}
	}
	return context.infer_expr_type_name(e.child(node, param_count))
}

fn (e &Eval) infer_generic_lambda_bindings(call &flat.Node, decl &flat.Node, receiver_type u32, params []string, mut bindings map[u32]u32) {
	if params.len == 0 {
		return
	}
	for {
		before := bindings.len
		for i in 0 .. decl.children_count {
			param := e.child_node(decl, i)
			if param.kind != .param {
				break
			}
			if receiver_type != 0 && i == 0 {
				continue
			}
			arg_index := i + if receiver_type != 0 { 0 } else { 1 }
			if arg_index >= call.children_count {
				break
			}
			arg_node := e.child_node(call, arg_index)
			if arg_node.kind != .lambda_expr {
				continue
			}
			substituted := comptime_substitute_type(param.typ, bindings)
			sig := e.resolve_function_signature(substituted, e.current_module_name())
			if !sig.found || sig.return_type == 0 || sig.return_type == flat.source_type_void {
				continue
			}
			inferred_ret := e.infer_lambda_return_type_name(arg_node, sig.param_types)
			if inferred_ret != 0 {
				comptime_infer_binding(sig.return_type, inferred_ret, params, mut bindings)
			}
		}
		if bindings.len == before {
			break
		}
	}
}

fn (mut e Eval) call_lambda_value(fv FnValue, node &flat.Node, args []Value) !CallResult {
	children := e.children(node)
	if children.len == 0 {
		return error('v.eval: invalid lambda expression')
	}
	param_ids := children[..children.len - 1]
	body_id := children[children.len - 1]
	frame_return_type := if fv.return_type == flat.source_type_void { u32(0) } else { fv.return_type }
	e.open_scope()
	e.call_stack << CallFrame{
		module_name:   fv.module_name
		file_name:     fv.file_name
		fn_name:       '<lambda>'
		return_type:   frame_return_type
		scope_idx:     e.scopes.len - 1
		type_bindings: fv.type_bindings.clone()
	}
	for name, value in fv.captures {
		e.declare_var_typed(name, value, fv.capture_types.value_id(name))
	}
	e.bind_lambda_params(param_ids, fv.param_types, fv.param_is_muts, args)!
	signal := e.eval_value_expr_flow_expected(body_id, frame_return_type)!
	if signal.kind == .goto_ {
		e.close_scope_for_flow(signal)!
		e.call_stack.delete(e.call_stack.len - 1)
		return e.unresolved_goto_error([body_id], signal.label, 'lambda expression')
	}
	e.run_deferred_stmts()!
	mutated_args := e.collect_mutated_lambda_args(param_ids, fv.param_types, fv.param_is_muts, args)
	adapted_values := if signal.kind == .return_ {
		e.adapt_return_values(signal.values, fv.return_type)
	} else if fv.return_type == flat.source_type_void {
		[void_value()]
	} else {
		e.adapt_return_values(flow_values_or_void(signal.values), fv.return_type)
	}
	e.close_scope()!
	e.call_stack.delete(e.call_stack.len - 1)
	if signal.kind !in [.normal, .return_] {
		return error('v.eval: unexpected `${signal.kind}` escaped lambda expression')
	}
	return CallResult{
		values:       adapted_values
		mutated_args: mutated_args
	}
}

fn (mut e Eval) bind_lambda_params(param_ids []flat.NodeId, param_types []u32, param_is_muts []bool, args []Value) ! {
	for i, param_id in param_ids {
		param := e.node(param_id)
		raw_type := if i < param_types.len { param_types[i] } else { u32(0) }
		param_type := e.comptime_bound_type(raw_type)
		sig_is_mut := i < param_is_muts.len && param_is_muts[i]
		is_mut := param.is_mut || sig_is_mut
		if flat.source_type_shape(param_type).has(.variadic) {
			elem_type := flat.source_type_syntax(param_type).raw_base()
			mut values := []Value{cap: if args.len > i { args.len - i } else { 0 }}
			for j := i; j < args.len; j++ {
				values << e.adapt_value_to_type_name(args[j], elem_type)
			}
			e.declare_node_var_typed(param_id, ArrayValue{
				elem_type_name: elem_type
				values:         values
			}, flat.source_type_composition_one(.array, elem_type))
			return
		}
		if i < args.len {
			if args[i] is ReferenceValue {
				mut reference := args[i] as ReferenceValue
				if is_mut && (param_type == 0 || flat.source_type_shape(param_type).has(.pointer)) {
					value_type := if param_type != 0 {
						e.dereferenced_type_name(param_type)
					} else {
						e.dereferenced_type_name(reference.type_name)
					}
					reference = ReferenceValue{
						...reference
						type_name:    flat.source_type_composition_one(.pointer, value_type)
						storage_type: if reference.storage_type != 0 {
							reference.storage_type
						} else {
							reference.type_name
						}
					}
					e.declare_node_var_typed(param_id, e.reference_read(reference)!, value_type)
					if param.value.len > 0 && param.value != '_' {
						e.scopes[e.scopes.len - 1].references[param.value] = reference
						e.scopes[e.scopes.len - 1].mutable_bindings[param.value] = true
					}
					continue
				}
				if param_type != 0 && !is_reference_type(param_type) {
					e.declare_node_var_typed(param_id,
						e.adapt_value_to_type_name(e.reference_read(reference)!, param_type),
						param_type)
					if is_mut && param.value.len > 0 && param.value != '_' {
						e.scopes[e.scopes.len - 1].mutable_bindings[param.value] = true
					}
					continue
				}
			}
			value_type := if param_type == 0 {
				e.runtime_type_id(args[i])
			} else if is_mut && args[i] is ArrayValue {
				eval_pointer_base_type_id(param_type)
			} else {
				param_type
			}
			e.declare_node_var_typed(param_id, e.adapt_value_to_type_name(args[i], value_type),
				value_type)
			if is_mut && param.value.len > 0 && param.value != '_' {
				e.scopes[e.scopes.len - 1].mutable_bindings[param.value] = true
			}
		}
	}
}

fn (mut e Eval) collect_mutated_lambda_args(param_ids []flat.NodeId, param_types []u32, param_is_muts []bool, args []Value) map[int]Value {
	mut mutated_args := map[int]Value{}
	for i, param_id in param_ids {
		param := e.node(param_id)
		if param.value.len == 0 || param.value == '_' {
			continue
		}
		param_type := if i < param_types.len { e.comptime_bound_type(param_types[i]) } else { u32(0) }
		sig_is_mut := i < param_is_muts.len && param_is_muts[i]
		if flat.source_type_shape(param_type).has(.variadic) {
			continue
		}
		found := e.lookup_var(param.value)
		if !found.found {
			continue
		}
		write_back := if param_type != 0 {
			flat.source_type_shape(param_type).has(.pointer) || sig_is_mut
		} else {
			param.is_mut || sig_is_mut
		}
		if write_back {
			if i < args.len && args[i] is ReferenceValue {
				continue
			}
			mutated_args[i] = found.value
			continue
		}
		if i < args.len && args[i] is FnValue && found.value is FnValue {
			fn_value := found.value as FnValue
			if fn_value.captures.len > 0 {
				mutated_args[i] = found.value
			}
		}
	}
	return mutated_args
}
