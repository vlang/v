module eval

import v.flat

fn (mut e Eval) eval_in_expr_flow(node &flat.Node) !FlowSignal {
	left_id := e.child(node, 0)
	right_id := e.child(node, 1)
	left_signal := e.eval_expr_flow(left_id)!
	if left_signal.kind != .normal { return left_signal }
	left := flow_value(left_signal)
	right_node := e.node(right_id)
	if left is i64 && right_node.kind == .array_literal {
		typ := e.comptime_numeric_type(e.infer_expr_type_name(left_id))
		if comptime_is_integer_type(typ) {
			// Inline membership lowers to comparisons. It stages a nontrivial
			// needle in its own type without storing the literal's elements.
			needle := if e.is_stable_expr_for_reuse(left_id) {
				Value(left)
			} else {
				Value(e.comptime_integer_cast(left, typ))
			}
			for child_id in e.children(right_node) {
				signal := e.eval_expr_flow_expected(child_id, typ)!
				if signal.kind != .normal { return signal }
				value := e.comptime_comparison_operand(child_id, flow_value(signal))
				if e.value_eq(needle, value) { return value_flow(Value(true)) }
			}
			return value_flow(Value(false))
		}
	}
	right_signal := e.eval_expr_flow(right_id)!
	if right_signal.kind != .normal { return right_signal }
	right := flow_value(right_signal)
	mut needle := left
	if left is i64 && right is ArrayValue
		&& comptime_is_integer_type(e.comptime_numeric_type(right.elem_type_name))
		&& (!e.is_stable_expr_for_reuse(left_id) || !e.is_stable_expr_for_reuse(right_id)) {
		// Stored-array membership stages a nontrivial needle in the element
		// type. Materializing the container also snapshots an otherwise stable
		// needle; an existing variable compared with an existing array stays wide.
		needle = e.adapt_value_to_type_name(left, right.elem_type_name)
	}
	return value_flow(Value(e.value_in(needle, right)))
}
