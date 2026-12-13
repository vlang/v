module eval

import v.flat

// Trailing named arguments initialize one options parameter. Evaluate their
// expressions in source order and leave overridden defaults unevaluated.
fn (mut e Eval) eval_named_call_arg_values(node &flat.Node, first_child int, expected_type u32) !FlowSignal {
	mut initialized := []string{}
	fields := e.struct_fields(expected_type)
	for index in first_child .. node.children_count {
		field := e.child_node(node, index)
		if field.kind != .field_init || field.value.len == 0 || field.children_count != 1 {
			return error('v.eval: named arguments must be trailing field initializers')
		}
		if field.value in initialized {
			return error('v.eval: duplicate named argument `${field.value}`')
		}
		if expected_type != 0 && !fields.any(it.name == field.value) {
			return error('v.eval: unknown named argument `${field.value}` for `${flat.source_type_name(expected_type)}`')
		}
		initialized << field.value
	}
	mut value := e.zero_struct_value(expected_type, initialized)!
	for index in first_child .. node.children_count {
		field := e.child_node(node, index)
		field_type := e.struct_field_type_name(value, field.value)
		signal := e.eval_expr_flow_expected(e.child(field, 0), field_type)!
		if signal.kind != .normal { return signal }
		value.fields[field.value] = e.adapt_value_to_type_name(flow_value(signal), field_type)
	}
	return value_flow(value)
}
