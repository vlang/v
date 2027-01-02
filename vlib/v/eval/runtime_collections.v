module eval

import v.flat

fn (mut e Eval) eval_array_callback_flow(receiver ArrayValue, method_name string, call &flat.Node) !FlowSignal {
	if call.children_count != 2 {
		return error('v.eval: array.${method_name} expects one expression')
	}
	expression := e.child(call, 1)
	expr_node := e.node(expression)
	mut callback := Value(VoidValue{})
	mut callback_return_type := u32(0)
	mut lambda_param := flat.empty_node
	mut lambda_body := flat.empty_node
	if expr_node.kind == .fn_literal {
		callback = e.eval_expr(expression)!
	} else if expr_node.kind == .lambda_expr {
		if expr_node.children_count != 2 {
			return error('v.eval: array.${method_name} lambda expects one parameter')
		}
		lambda_param = e.child(expr_node, 0)
		lambda_body = e.child(expr_node, 1)
	} else if expr_node.kind == .ident && expr_node.value != 'it' {
		callback = e.eval_expr(expression)!
	} else if !e.expr_references_it(expression) {
		inferred_type := e.infer_expr_type_name(expression)
		if e.is_direct_function_type(inferred_type, e.current_module_name()) {
			cb_signal := e.eval_expr_flow(expression)!
			if cb_signal.kind != .normal {
				return cb_signal
			}
			callback = flow_value(cb_signal)
			callback_return_type = e.resolve_function_signature(inferred_type,
				e.current_module_name()).return_type
		}
	}
	mut values := []Value{}
	mut elem_type := receiver.elem_type_name
	if method_name == 'map' {
		if callback is FnValue {
			elem_type = e.fn_value_return_type_name(callback)
			if elem_type == 0 {
				elem_type = callback_return_type
			}
		} else if lambda_body != flat.empty_node {
			// Infer the result type without executing the callback, including for empty inputs.
			e.open_scope()
			e.declare_node_var_typed(lambda_param, void_value(), receiver.elem_type_name)
			elem_type = e.infer_expr_type_name(lambda_body)
			e.close_scope()!
		} else {
			// Infer the result type without executing the callback, including for empty inputs.
			e.open_scope()
			e.declare_var_typed('it', void_value(), receiver.elem_type_name)
			elem_type = e.infer_expr_type_name(expression)
			e.close_scope()!
		}
	}
	mut count := i64(0)
	for item in e.array_values(receiver)! {
		e.open_scope()
		mut signal := normal_flow()
		if callback is FnValue {
			e.declare_var_typed('it', item, receiver.elem_type_name)
			result := e.call_fn_value(callback, [item])!
			signal = value_flow(e.call_result_value(result))
			if result.fn_value_changed {
				e.write_back_fn_value(expression, result)!
				callback = result.fn_value
			}
		} else if lambda_body != flat.empty_node {
			e.declare_node_var_typed(lambda_param, item, receiver.elem_type_name)
			expected_body_type := if method_name == 'map' {
				elem_type
			} else {
				flat.source_type_bool
			}
			signal = e.eval_value_expr_flow_expected(lambda_body, expected_body_type)!
			if method_name == 'map' && elem_type == 0 {
				elem_type = e.infer_expr_type_name(lambda_body)
			}
		} else {
			e.declare_var_typed('it', item, receiver.elem_type_name)
			signal = e.eval_expr_flow(expression)!
			if method_name == 'map' && elem_type == 0 {
				elem_type = e.infer_expr_type_name(expression)
			}
		}
		e.close_scope()!
		if signal.kind != .normal { return signal }
		value := flow_value(signal)
		if method_name == 'map' {
			if elem_type == 0 { elem_type = e.runtime_type_id(value) }
			values << value
			continue
		}
		matches := e.value_as_bool(value)!
		if method_name == 'any' && matches { return value_flow(Value(true)) }
		if method_name == 'all' && !matches { return value_flow(Value(false)) }
		if matches {
			count++
			if method_name == 'filter' { values << item }
		}
	}
	return value_flow(match method_name {
		'any' { Value(false) }
		'all' { Value(true) }
		'count' { Value(count) }
		else { Value(ArrayValue{ elem_type_name: elem_type, values: values }) }
	})
}

fn (mut e Eval) call_enum_flag_method(receiver EnumValue, method_name string, args []Value) !MethodCallResult {
	mut bits := receiver.value
	mut result := void_value()
	mut changed := false
	if method_name in ['set_all', 'clear_all'] {
		if args.len != 0 { return error('v.eval: enum.${method_name} expects no arguments') }
		bits = 0
		if method_name == 'set_all' {
			for field in e.enum_fields[receiver.type_name] {
				if value := e.lookup_enum_value(receiver.type_name, field) {
					bits |= e.value_as_int(value)!
				}
			}
		}
		changed = true
	} else {
		if args.len != 1 { return error('v.eval: enum.${method_name} expects one argument') }
		mask := e.value_as_int(args[0])!
		match method_name {
			'has' { result = Value((bits & mask) != 0) }
			'all' { result = Value((bits & mask) == mask) }
			'set' {
				bits |= mask
				changed = true
			}
			'clear' {
				bits &= ~mask
				changed = true
			}
			'toggle' {
				bits ^= mask
				changed = true
			}
			else { return error('v.eval: unsupported enum method `${method_name}`') }
		}
	}
	return MethodCallResult{
		value:            result
		receiver_changed: changed
		receiver:         EnumValue{ type_name: receiver.type_name, value: bits }
	}
}
