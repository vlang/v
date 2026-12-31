module verify

import v.flat

fn (mut g Generator) assertion_condition(id flat.NodeId, mut state State) !Value {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return g.expression(id, mut state) }
	node := g.a.node(id)
	if node.kind != .infix || node.children_count != 2 || node.op !in [.eq, .ne, .lt, .le, .gt,
		.ge] {
		return g.expression(id, mut state)
	}
	left_id := g.a.child(node, 0)
	right_id := g.a.child(node, 1)
	// A getter can change the other operand.
	if g.contains_value_branch(left_id) || g.contains_value_branch(right_id)
		|| (g.overloads['[]'] && !g.assertion_operand_constant(left_id)
			&& !g.assertion_operand_constant(right_id) && g.has_index(id)) {
		return g.expression(id, mut state)
	}
	if !g.assertion_operand_constant(left_id) && g.builds_container(right_id)
		&& g.can_change(right_id) {
		if g.in_contract || !g.is_array_length_argument(g.unparenthesized(left_id), state) {
			return g.expression(id, mut state)
		}
		operand := g.a.node(g.unparenthesized(right_id))
		match g.literal_length_capture(operand, state) {
			.unknown { return g.expression(id, mut state) }
			.before_rhs {} // Use the ordinary assertion captures below.
			.after_rhs {
				right := g.assertion_operand(right_id, mut state)!
				left := g.assertion_operand(left_id, mut state)!
				return g.binary(node, node.op, left, g.stored_value(right), mut state)
			}
			.before_index {
				// The literal is already in a temporary when C snapshots the
				// length. The pop in the index cannot change that temporary.
				array := g.expression(g.a.child(operand, 0), mut state)!
				left := g.assertion_operand(left_id, mut state)!
				key := g.expression(g.a.child(operand, 1), mut state)!
				index := g.check_index_value(operand, key, array.length, true, mut state)!
				right := g.read_element(operand, array, index)
				return g.binary(node, node.op, left, g.stored_value(right), mut state)
			}
		}
	}
	left_node := g.a.node(left_id)
	right_node := g.a.node(right_id)
	if (g.is_wide_literal(left_id) && g.assertion_operand_pure(right_id))
		|| (g.is_wide_literal(right_id) && g.assertion_operand_pure(left_id)) {
		return g.expression(id, mut state)
	}
	for index, literal in [left_id, right_id] {
		if !g.is_wide_literal(literal) { continue }
		// Capture once in the operand's storage type before comparison conversions.
		operand := g.a.child(node, 1 - index)
		captured := g.stored_value(g.assertion_operand(operand, mut state)!)
		value, converted := g.wide_operands(node, literal, operand, captured, state) or {
			g.expression(literal, mut state)!, captured
		}
		return if index == 0 {
			g.binary(node, node.op, value, converted, mut state)
		} else {
			g.binary(node, node.op, converted, value, mut state)
		}
	}
	if (left_node.kind == .enum_val && g.assertion_operand_pure(right_id))
		|| (right_node.kind == .enum_val && g.assertion_operand_pure(left_id)) {
		// An enum member resolves against the other operand. Neither side is
		// captured: members are constants and the other operand is pure.
		return g.expression(id, mut state)
	}
	mut left := g.assertion_operand(left_id, mut state)!
	mut right := g.assertion_operand(right_id, mut state)!
	left_capture := !g.assertion_operand_pure(left_id)
	right_capture := !g.assertion_operand_pure(right_id)
	// Ordinary asserts snapshot operands for failure diagnostics using their V
	// storage types. This boundary matters for C-promoted narrow expressions.
	// Runtime contract clauses deliberately omit operand reporting and use the
	// ordinary expression model instead (transform_assert_stmt).
	if left_capture || (right_capture && !g.assertion_operand_constant(left_id)) {
		left = g.stored_value(left)
	}
	if right_capture { right = g.stored_value(right) }
	return g.binary(node, node.op, left, right, mut state)
}

enum LengthCapture {
	unknown
	before_rhs
	after_rhs
	before_index
}

// Dynamic literal elements with calls run in separate statements before
// assertion captures. A fixed initializer and the index stay inline.
fn (g &Generator) literal_length_capture(operand &flat.Node, state State) LengthCapture {
	mut pop_index := false
	source := if operand.kind == .index && operand.value == '' && operand.op == .none
		&& operand.children_count == 2 {
		key := g.a.child(operand, 1)
		pop_index = g.is_local_int_pop(g.a.node(g.unparenthesized(key)), state)
		if !pop_index && !g.is_plain_array_index(key, state) { return .unknown }
		g.a.child(operand, 0)
	} else if operand.kind == .selector && operand.value == 'len' && operand.children_count == 1 {
		g.a.child(operand, 0)
	} else if operand.kind == .call && operand.children_count == 1 {
		method := g.a.child_node(operand, 0)
		if method.kind != .selector || method.children_count != 1
			|| method.value !in ['first', 'last'] || g.array_overrides_method(method.value) {
			return .unknown
		}
		g.a.child(method, 0)
	} else {
		return .unknown
	}
	literal := g.a.node(g.unparenthesized(source))
	if literal.kind != .array_literal || literal.children_count == 0 { return .unknown }
	// C can evaluate fixed initializer elements in either order. Require
	// one pop, literal integers for the remaining elements and a literal key.
	fixed := literal.typ != 0
	if fixed && (operand.kind != .index || fixed_literal_element(literal) != 'int'
		|| g.a.child_node(operand, 1).kind != .int_literal) {
		return .unknown
	}
	mut pops := 0
	for item in g.a.children_of(literal) {
		child := g.a.node(g.unparenthesized(item))
		if child.kind == .int_literal { continue }
		if fixed || pop_index {
			if !g.is_local_int_pop(child, state) { return .unknown }
			pops++
		} else if g.is_local_array_pop(child, state) {
			pops++
		} else if !g.is_plain_array_index(item, state) {
			return .unknown
		}
	}
	if fixed { return if pops == 1 { .before_rhs } else { .unknown } }
	if pop_index { return if pops == 0 { .before_rhs } else { .before_index } }
	return if pops > 0 { .after_rhs } else { .unknown }
}

fn (g &Generator) is_local_int_pop(node &flat.Node, state State) bool {
	if !g.is_local_array_pop(node, state) { return false }
	method := g.a.child_node(node, 0)
	owner := g.a.node(g.unparenthesized(g.a.child(method, 0)))
	return state.bindings[owner.value].value.element_type == .integer
}

// A named constant can give an arithmetic expression a different inferred
// type than its evaluation precision. C captures the outer arithmetic in
// that type before an ordinary assert compares its operands.
fn (mut g Generator) assertion_operand(id flat.NodeId, mut state State) !Value {
	mut node := g.a.node(id)
	for node.children_count == 1 && (node.kind == .paren
		|| (node.kind == .prefix && node.op in [.plus, .minus])) {
		node = g.a.child_node(node, 0)
	}
	if node.kind == .infix && node.op in [.plus, .minus, .mul, .div] {
		value := g.expression_with_storage(id, .opaque, .assertion, mut state)!
		if value.typ == .float32 && g.has_imported_float_operand(id, state) {
			return Value{ ...value, captured_f32: true }
		}
		return value
	}
	return g.size_or_value(id, mut state)
}

fn (g &Generator) assertion_operand_pure(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return match node.kind {
		.ident, .int_literal, .bool_literal, .string_literal, .sizeof_expr { true }
		.selector, .paren, .cast_expr, .prefix {
			node.children_count == 1 && g.assertion_operand_pure(g.a.child(node, 0))
		}
		.postfix {
			node.op == .not && node.children_count == 1
				&& g.a.child_node(node, 0).kind == .array_literal
				&& g.assertion_operand_pure(g.a.child(node, 0))
		}
		.index, .array_literal {
			mut pure := true
			for child in g.a.children_of(node) {
				if !g.assertion_operand_pure(child) { pure = false }
			}
			pure
		}
		else { false }
	}
}

fn (g &Generator) assertion_operand_constant(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	return match node.kind {
		.int_literal, .bool_literal, .string_literal, .sizeof_expr { true }
		.paren, .cast_expr, .prefix {
			node.children_count == 1 && g.assertion_operand_constant(g.a.child(node, 0))
		}
		else { false }
	}
}

fn (g &Generator) contains_value_branch(id flat.NodeId) bool {
	if int(id) < 0 || int(id) >= g.a.nodes.len { return false }
	node := g.a.node(id)
	if node.kind in [.if_expr, .match_stmt, .or_expr, .comptime_if] { return true }
	for child in g.a.children_of(node) {
		if g.contains_value_branch(child) { return true }
	}
	return false
}
