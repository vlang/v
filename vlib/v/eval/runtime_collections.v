module eval

import v.flat

fn (mut e Eval) eval_array_callback_flow(receiver ArrayValue, method_name string, call &flat.Node) !FlowSignal {
	if call.children_count != 2 {
		return error('v.eval: array.${method_name} expects one expression')
	}
	expression := e.child(call, 1)
	mut callback := Value(VoidValue{})
	if e.node(expression).kind == .fn_literal {
		callback = e.eval_expr(expression)!
	} else if e.node(expression).kind == .ident && e.node(expression).value != 'it' {
		callback = e.eval_expr(expression)!
	}
	mut values := []Value{}
	mut elem_type := receiver.elem_type_name
	if method_name == 'map' {
		if callback is FnValue {
			elem_type = e.qualify_declared_type_name(callback.module_name, callback.file_name,
				e.node(callback.node).typ)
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
		e.declare_var_typed('it', item, receiver.elem_type_name)
		mut signal := normal_flow()
		if callback is FnValue {
			result := e.call_fn_value(callback, [item])!
			signal = value_flow(e.call_result_value(result))
			if result.fn_value_changed {
				e.write_back_fn_value(expression, result)!
				callback = result.fn_value
			}
		} else {
			signal = e.eval_expr_flow(expression)!
		}
		if method_name == 'map' && elem_type == 0 { elem_type = e.infer_expr_type_name(expression) }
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
