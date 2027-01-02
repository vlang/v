module eval

import v.flat

struct ArraySortComparator {
	expression  flat.NodeId = flat.empty_node
	compare_int bool
mut:
	callback Value = VoidValue{}
}

fn (mut e Eval) eval_array_sort_flow(receiver ArrayValue, method_name string, call &flat.Node) !FlowSignal {
	compare_int := method_name in ['sort_with_compare', 'sorted_with_compare']
	if call.children_count > 2 || (compare_int && call.children_count != 2) {
		return error('v.eval: array.${method_name} expects ${if compare_int {
			'one comparator'
		} else {
			'at most one comparison'
		}}')
	}
	mut comparator := ArraySortComparator{
		expression:  if call.children_count == 2 { e.child(call, 1) } else { flat.empty_node }
		compare_int: compare_int
	}
	if compare_int && e.node(comparator.expression).kind != .lambda_expr {
		signal := e.eval_expr_flow(comparator.expression)!
		if signal.kind != .normal { return signal }
		comparator.callback = flow_value(signal)
		if comparator.callback !is FnValue {
			return error('v.eval: array.${method_name} expects a comparator function')
		}
	}
	copy_result := method_name in ['sorted', 'sorted_with_compare']
	arr := if copy_result {
		ArrayValue{ elem_type_name: receiver.elem_type_name, values: e.array_values(receiver)!.clone() }
	} else {
		receiver
	}
	length := arr.array_len()
	mut order := []int{len: length, init: index}
	mut scratch := []int{len: length}
	// Sorting indices keeps managed and native element addresses valid during callbacks.
	for width := 1; width < length; width *= 2 {
		for start := 0; start < length; start += 2 * width {
			middle := if width < length - start { start + width } else { length }
			end := if width < length - middle { middle + width } else { length }
			mut left := start
			mut right := middle
			mut output := start
			for left < middle && right < end {
				signal := e.array_sort_precedes(arr, order[right], order[left], mut comparator)!
				if signal.kind != .normal { return signal }
				if e.value_as_bool(flow_value(signal))! {
					scratch[output] = order[right]
					right++
				} else {
					scratch[output] = order[left]
					left++
				}
				output++
			}
			for left < middle {
				scratch[output] = order[left]
				left++
				output++
			}
			for right < end {
				scratch[output] = order[right]
				right++
				output++
			}
		}
		// These two private buffers alternate roles without copying either allocation.
		unsafe {
			tmp := order
			order = scratch
			scratch = tmp
		}
		if width > length / 2 { break }
	}
	if length > 1 {
		values := e.array_values(arr)!.clone()
		for index, source in order {
			e.set_index_value(arr, Value(i64(index)), values[source])!
		}
	}
	return value_flow(if copy_result { Value(arr) } else { void_value() })
}

fn (mut e Eval) array_sort_precedes(receiver ArrayValue, left_index int, right_index int, mut comparator ArraySortComparator) !FlowSignal {
	e.comptime_call_step()!
	left := e.array_element_value(receiver, left_index)!
	right := e.array_element_value(receiver, right_index)!
	if comparator.expression == flat.empty_node {
		if left is f64 && right is f64 {
			if left != left { return value_flow(Value(false)) }
			if right != right { return value_flow(Value(true)) }
		}
		return value_flow(e.comptime_typed_infix(.lt, left, right, receiver.elem_type_name)!)
	}
	if comparator.callback is FnValue {
		left_reference := e.container_element_reference(receiver, Value(i64(left_index)))!
		right_reference := e.container_element_reference(receiver, Value(i64(right_index)))!
		result := e.call_fn_value(comparator.callback, [Value(left_reference), Value(right_reference)])!
		if result.fn_value_changed {
			e.write_back_fn_value(comparator.expression, result)!
			comparator.callback = result.fn_value
		}
		return value_flow(Value(e.value_as_int(e.call_result_value(result))! < 0))
	}
	expression := e.node(comparator.expression)
	e.open_scope()
	mut body := comparator.expression
	if expression.kind == .lambda_expr {
		if expression.children_count != 3 {
			e.close_scope()!
			return error('v.eval: array sorting lambda expects two parameters')
		}
		left_param := e.child(expression, 0)
		right_param := e.child(expression, 1)
		if comparator.compare_int {
			pointer_type := flat.source_type_composition_one(.pointer, receiver.elem_type_name)
			e.declare_node_var_typed(left_param, e.container_element_reference(receiver, Value(i64(left_index)))!, pointer_type)
			e.declare_node_var_typed(right_param, e.container_element_reference(receiver, Value(i64(right_index)))!, pointer_type)
		} else {
			e.declare_node_var_typed(left_param, left, receiver.elem_type_name)
			e.declare_node_var_typed(right_param, right, receiver.elem_type_name)
		}
		body = e.child(expression, 2)
	} else {
		e.declare_var_typed('a', left, receiver.elem_type_name)
		e.declare_var_typed('b', right, receiver.elem_type_name)
	}
	signal := e.eval_value_expr_flow(body)!
	e.close_scope()!
	if signal.kind != .normal { return signal }
	if comparator.compare_int {
		return value_flow(Value(e.value_as_int(flow_value(signal))! < 0))
	}
	return value_flow(Value(e.value_as_bool(flow_value(signal))!))
}
