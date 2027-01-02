module eval

import v.flat

struct GenericClosureCall {
	found  bool
	signal FlowSignal
}

fn (e &Eval) generic_type_argument_source(id flat.NodeId) !u32 {
	node := e.node(id)
	if node.typ != 0 { return node.typ }
	if node.kind == .ident { return node.source_value_id() }
	if node.kind == .selector && node.children_count > 0 {
		base := e.generic_type_argument_source(e.child(node, 0))!
		return flat.source_type_composition_two(.qualified, base, node.source_value_id())
	}
	if node.kind == .prefix && node.op == .amp && node.children_count > 0 {
		return flat.source_type_composition_one(.pointer,
			e.generic_type_argument_source(e.child(node, 0))!)
	}
	if node.kind == .index && node.children_count > 1 {
		mut parts := []u32{}
		for child in e.children(node) { parts << e.generic_type_argument_source(child)! }
		return flat.source_type_composition(.generic, parts)
	}
	return error('vmeta: unsupported generic type argument')
}

// Receiver type parameters belong to the method's frame even when the method
// does not declare additional parameters after its name.
fn (e &Eval) generic_function_params(node &flat.Node) []string {
	mut params := node.generic_params().clone()
	if node.children_count == 0 { return params }
	receiver := e.child_node(node, 0)
	if receiver.kind != .param || receiver.op != .dot { return params }
	for typ in flat.source_type_syntax(receiver.typ).generic_mentions() {
		name := flat.source_type_name(typ)
		if name !in params { params << name }
	}
	return params
}

fn (e &Eval) generic_type_bindings(params []string, args []u32, module_name string) map[u32]u32 {
	mut bindings := map[u32]u32{}
	for i, param in params {
		if i < args.len {
			bindings[flat.source_type_id(param)] = e.qualify_nested_type_name(module_name,
				e.comptime_bound_type(args[i]))
		}
	}
	return bindings
}

// Infer and apply the call's types before evaluating arguments. In particular,
// enum shorthand must resolve against the selected specialization.
fn (e &Eval) specialized_call_param_type_names(call &flat.Node, target FunctionDef, skip int, receiver_type u32) []u32 {
	decl := e.node(target.node)
	params := e.generic_function_params(decl)
	if params.len == 0 { return e.function_param_type_names(target, skip) }
	mut explicit := call.call_type_args().clone()
	callee := e.child_node(call, 0)
	if callee.kind == .index {
		explicit = e.comptime_generic_args(callee) or { explicit }
	}
	mut bindings := e.generic_type_bindings(decl.generic_params(), explicit, e.current_module_name())
	for i in 0 .. decl.children_count {
		param := e.child_node(decl, i)
		if param.kind != .param { break }
		if receiver_type != 0 && i == 0 {
			comptime_infer_binding(param.typ, receiver_type, params, mut bindings)
			continue
		}
		arg_index := i + if receiver_type != 0 { 0 } else { 1 }
		if arg_index >= call.children_count { break }
		comptime_infer_binding(param.typ, e.infer_expr_type_name(e.child(call, arg_index)), params, mut bindings)
	}
	e.infer_generic_lambda_bindings(call, decl, receiver_type, params, mut bindings)
	mut types := []u32{}
	for i in 0 .. decl.children_count {
		param := e.child_node(decl, i)
		if param.kind != .param { break }
		if i >= skip {
			types << e.qualify_declared_type_name(target.module_name, target.file_name,
				comptime_substitute_type(param.typ, bindings))
		}
	}
	return types
}

fn (e &Eval) specialized_method_param_type_names(call &flat.Node, receiver Value, receiver_type u32, method_name string) []u32 {
	typ := if receiver_type != 0 { receiver_type } else { e.runtime_type_id(receiver) }
	if target := e.resolve_method_target(typ, method_name) {
		return e.specialized_call_param_type_names(call, target, 1, typ)
	}
	return e.method_call_param_type_names(receiver, receiver_type, method_name)
}

fn (e &Eval) fn_value_type_context(fv FnValue) Eval {
	mut context := e.declaration_type_context(fv.module_name, fv.file_name)
	context.call_stack = [CallFrame{
		module_name:   fv.module_name
		file_name:     fv.file_name
		type_bindings: fv.type_bindings
	}]
	return context
}

fn (e &Eval) fn_value_type_bindings(fv FnValue, args []Value, type_args []u32) map[u32]u32 {
	mut bindings := fv.type_bindings.clone()
	node := e.node(fv.node)
	params := node.generic_params()
	for i, param in params {
		if i < type_args.len && type_args[i] != 0 {
			bindings[flat.source_type_id(param)] = e.qualify_nested_type_name(e.current_module_name(), e.comptime_bound_type(type_args[i]))
		}
	}
	mut i := 0
	for child_id in e.children(node) {
		param := e.node(child_id)
		if param.kind == .ident { continue }
		if param.kind != .param { break }
		if i < args.len {
			comptime_infer_binding(param.typ, e.comptime_value_type(args[i]), params, mut bindings)
		}
		i++
	}
	return bindings
}

fn (e &Eval) fn_value_call_return_type(call &flat.Node) ?u32 {
	callee := e.child_node(call, 0)
	base := if callee.kind == .index && callee.children_count > 1 {
		e.child_node(callee, 0)
	} else {
		callee
	}
	if base.kind != .ident { return none }
	found := e.lookup_var(base.value_text())
	if !found.found || found.value !is FnValue { return none }
	fv := found.value as FnValue
	type_args := if callee.kind == .index {
		e.comptime_generic_args(callee) or { return none }
	} else {
		call.call_type_args()
	}
	mut bindings := e.fn_value_type_bindings(fv, [], type_args)
	decl := e.node(fv.node)
	if decl.kind == .lambda_expr {
		return if fv.return_type != 0 { fv.return_type } else { none }
	}
	params := decl.generic_params()
	mut arg_index := 1
	for child_id in e.children(decl) {
		param := e.node(child_id)
		if param.kind == .ident { continue }
		if param.kind != .param || arg_index >= call.children_count { break }
		comptime_infer_binding(param.typ, e.infer_expr_type_name(e.child(call, arg_index)), params, mut bindings)
		arg_index++
	}
	return e.qualify_declared_type_name(fv.module_name, fv.file_name,
		comptime_substitute_type(decl.typ, bindings))
}

fn (mut e Eval) eval_generic_closure_call(call &flat.Node, callee &flat.Node) !GenericClosureCall {
	if callee.kind != .index || callee.children_count < 2 { return GenericClosureCall{} }
	base_id := e.child(callee, 0)
	base := e.node(base_id)
	if base.kind != .ident { return GenericClosureCall{} }
	found := e.read_var(base.value_text())!
	if !found.found || found.value !is FnValue { return GenericClosureCall{} }
	fv := found.value as FnValue
	type_args := e.comptime_generic_args(callee)!
	mut context := e.fn_value_type_context(fv)
	context.call_stack = [CallFrame{
		module_name:   fv.module_name
		file_name:     fv.file_name
		type_bindings: e.fn_value_type_bindings(fv, [], type_args)
	}]
	expected := if e.node(fv.node).kind == .lambda_expr {
		fv.param_types.clone()
	} else {
		context.fn_literal_param_type_names_in_module(e.node(fv.node), fv.module_name)
	}
	args := e.eval_call_arg_values(call, expected)!
	if args.kind != .normal { return GenericClosureCall{ found: true, signal: args } }
	e.comptime_type_args = type_args
	result := e.call_fn_value(fv, args.values)!
	e.write_back_fn_value(base_id, result)!
	e.write_back_mutated_arg_values(call, result.mutated_args, args.mut_lvalues)!
	return GenericClosureCall{ found: true, signal: value_flow(e.call_result_value(result)) }
}

// Specialize field metadata, keeping the parsed generic declaration immutable.
// Pointer fields are substituted syntactically without walking their pointees.
fn (e &Eval) generic_struct_info(type_name_id u32, module_name string) ?StructInfo {
	name := eval_pointer_base_type_id(e.comptime_bound_type(type_name_id))
	base, args := sizeof_generic_parts(name)?
	resolved := e.resolve_struct_type_name_in_module(base, module_name)
	info := e.structs[resolved] or { return none }
	if info.params.len == 0 || info.params.len != args.len { return none }
	bindings := e.generic_type_bindings(info.params, args, module_name)
	mut fields := []FieldInfo{cap: info.fields.len}
	for field in info.fields {
		fields << FieldInfo{
			name:          field.name
			typ:           comptime_substitute_type(field.typ, bindings)
			is_mut:        field.is_mut
			default_node:  field.default_node
			module_name:   field.module_name
			file_name:     field.file_name
			str_skip:      field.str_skip
			type_bindings: bindings
		}
	}
	return StructInfo{
		params:          info.params
		module_name:     info.module_name
		file_name:       info.file_name
		name:            info.name
		is_union:        info.is_union
		pack:            info.pack
		align:           info.align
		autostr_recurse: info.autostr_recurse
		fields:          fields
	}
}

fn (e &Eval) generic_alias_info(type_name_id u32, module_name string) ?TypeAliasInfo {
	base, args := sizeof_generic_parts(type_name_id)?
	qualified := e.qualify_type_name(module_name, base)
	alias := e.type_aliases[qualified] or { e.type_aliases[base] or { return none } }
	if alias.params.len == 0 || alias.params.len != args.len { return none }
	bindings := e.generic_type_bindings(alias.params, args, module_name)
	return TypeAliasInfo{
		module_name: alias.module_name
		file_name:   alias.file_name
		target:      comptime_substitute_type(alias.target, bindings)
	}
}

fn (e &Eval) qualify_generic_type_name(module_name string, type_name_id u32) ?u32 {
	if !e.sizeof_is_generic_aggregate(type_name_id, module_name) { return none }
	base, args := sizeof_generic_parts(type_name_id)?
	mut parts := [e.qualify_type_name(module_name, base)]
	for arg in args {
		parts << e.qualify_nested_type_name(module_name, arg)
	}
	return flat.source_type_composition(.generic, parts)
}

fn (e &Eval) generic_method_target(type_name_id u32, method_name string) ?FunctionDef {
	name := eval_pointer_base_type_id(e.comptime_bound_type(type_name_id))
	base, _ := sizeof_generic_parts(name)?
	resolved := e.resolve_struct_type_name(base)
	info := e.structs[resolved] or { return none }
	if info.params.len == 0 { return none }
	mut parts := [info.name]
	for param in info.params { parts << flat.source_type_id(param) }
	method := flat.source_type_name(flat.source_type_composition(.generic, parts)) + '.' + method_name
	if target := e.function_def(info.module_name, method) { return target }
	// Receiver placeholders may have names different from the declaration's.
	for _, target in e.functions[info.module_name] {
		if target.name.all_after_last('.') != method_name { continue }
		decl := e.node(target.node)
		if decl.children_count == 0 { continue }
		receiver := e.child_node(decl, 0)
		if receiver.kind != .param || receiver.op != .dot { continue }
		pattern, _ := sizeof_generic_parts(eval_pointer_base_type_id(receiver.typ)) or { continue }
		if e.qualify_declared_type_name(target.module_name, target.file_name, pattern) == resolved {
			return target
		}
	}
	return none
}

fn (e &Eval) generic_method_call_target(callee &flat.Node) ?FunctionDef {
	if callee.kind != .index || callee.children_count < 2 { return none }
	selector := e.child_node(callee, 0)
	if selector.kind != .selector || selector.children_count == 0 { return none }
	receiver_type := e.infer_expr_type_name(e.child(selector, 0))
	target := e.resolve_method_target(receiver_type, selector.value_text())?
	if e.node(target.node).generic_params().len == 0 { return none }
	return target
}

fn (e &Eval) inferred_method_type_args(node &flat.Node, receiver Value, receiver_type u32, method_name string) []u32 {
	typ := if receiver_type != 0 { receiver_type } else { e.runtime_type_id(receiver) }
	target := e.resolve_method_target(typ, method_name) or { return node.call_type_args().clone() }
	decl := e.node(target.node)
	explicit_params := decl.generic_params()
	if explicit_params.len == 0 { return []u32{} }
	params := e.generic_function_params(decl)
	mut bindings := map[u32]u32{}
	for i, arg in node.call_type_args() {
		if i < explicit_params.len {
			bindings[flat.source_type_id(explicit_params[i])] = e.qualify_nested_type_name(e.current_module_name(), e.comptime_bound_type(arg))
		}
	}
	for i in 0 .. decl.children_count {
		param := e.child_node(decl, i)
		if param.kind != .param { break }
		if i == 0 {
			comptime_infer_binding(param.typ, typ, params, mut bindings)
		} else if i < node.children_count {
			comptime_infer_binding(param.typ, e.infer_expr_type_name(e.child(node, i)), params, mut bindings)
		}
	}
	e.infer_generic_lambda_bindings(node, decl, typ, params, mut bindings)
	mut args := []u32{cap: explicit_params.len}
	for param in explicit_params { args << bindings[flat.source_type_id(param)] or { u32(0) } }
	return args
}
