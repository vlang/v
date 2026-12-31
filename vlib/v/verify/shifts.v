module verify

import v.flat

fn (mut g Generator) shift(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
	if !left.typ.is_integer() || !right.typ.is_integer() {
		return g.failure(node, 'shift operands must be integers')
	}
	if left.rune_literal || right.rune_literal {
		return g.failure(node, 'shifted rune literals require an explicit integer cast')
	}
	if left.is_literal && op == .right_shift_unsigned {
		return g.unknown_shift(node, 'logical right shifts of untyped literals require an explicit cast', mut state)
	}
	mut literal_result := i64(0)
	if left.is_literal && !right.is_literal && !left.rune_literal && left.literal_integer >= 0
		&& left.literal_integer <= max_i32 {
		return g.shifted_literal(node, op, left, right, mut state)
	}
	if left.is_literal {
		if !right.is_literal || right.literal_integer < 0 || right.literal_integer >= 31
			|| left.literal_integer < 0 || left.literal_integer > 2147483647 {
			return g.unknown_shift(node, 'untyped shifted literals require an explicit integer cast', mut state)
		}
		literal_result = if op == .left_shift {
			left.literal_integer << u32(right.literal_integer)
		} else {
			left.literal_integer >> u32(right.literal_integer)
		}
		if literal_result > 2147483647 {
			return g.unknown_shift(node, 'untyped shifted literals outside signed 32-bit range require a cast', mut state)
		}
	}
	value := g.stored_value(left)
	width := g.width(value.typ)
	count := g.resize(right.term, g.actual_type(right), .unsigned64)
	in_range := '(bvult ${count} (_ bv${width} 64))'
	g.safety(node, 'shift count is within the operand width', in_range, mut state)
	count_bits := g.resize(count, .unsigned64, value.typ)
	operation := if op == .left_shift {
		'bvshl'
	} else if op == .right_shift_unsigned || value.typ.is_unsigned() {
		'bvlshr'
	} else {
		'bvashr'
	}
	// V defines negative and oversized counts to produce zero, including signed
	// right shifts. Keep that value independently of the strict safety goal.
	term := '(ite ${in_range} (${operation} ${value.term} ${count_bits}) (_ bv0 ${width}))'
	typ := if op == .right_shift_unsigned { g.unsigned_type(value.typ) } else { value.typ }
	result := g.define(term, typ)
	// An explicit cast of the count makes the C backend guard the shift
	// using temporaries, even if the count is a constant.
	folded := left.typed_integer_constant && right.is_integer_constant()
		&& g.a.node(g.unwrap_value(g.a.child(node, 1))).kind != .cast_expr
	return Value{
		...result
		is_literal:             left.is_literal
		literal_integer:        literal_result
		typed_integer_constant: folded
	}
}

fn (g &Generator) unsigned_type(typ Scalar) Scalar {
	if typ.is_unsigned() { return typ }
	if typ == .size_integer { return .native_unsigned }
	return match g.width(typ) {
		8 { .unsigned8 }
		16 { .unsigned16 }
		32 { .unsigned }
		else { .unsigned64 }
	}
}

// shifted_literal translates `1 << n` and `0xff >> n`. C computes an untyped literal
// as a 32-bit `int`, and V can store the result in a wider one. Below 2^31, both
// give the same value.
// unknown_shift translates a shift of a literal whose C type does not hold the result.
// The result is not known, and neither is whether the shift is valid.
fn (mut g Generator) unknown_shift(node &flat.Node, message string, mut state State) !Value {
	if g.in_contract || g.constant_stack.len > 0 { return g.failure(node, message) }
	g.open_goal(node, 'the shifted literal fits its type', '${g.source_text(node)} fits', mut state)
	return Value{
		...g.fresh_scalar(g.source_text(node), .integer)
		unknown_literal: true
	}
}

fn (mut g Generator) shifted_literal(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
	count := g.resize(right.term, g.actual_type(right), .unsigned64)
	wide := '(_ bv${left.literal_integer} 64)'
	shifted := if op == .left_shift {
		'(bvshl ${wide} ${count})'
	} else {
		'(bvlshr ${wide} ${count})'
	}
	condition := '(and (bvult ${count} (_ bv32 64)) (bvule ${shifted} (_ bv${max_i32} 64)))'
	g.safety(node, 'shifted literal fits in a 32-bit int', condition, mut state)
	return g.define(g.resize(shifted, .unsigned64, .integer), .integer)
}

// is_shifted_literal reports whether an operand is a `shifted_literal`, or with
// `inverted` the complement of one, which converts like a literal.
fn (g &Generator) is_shifted_literal(id flat.NodeId, inverted bool) bool {
	node := g.a.node(g.unwrap_value(id))
	if inverted && node.kind == .prefix && node.op == .bit_not && node.children_count == 1 {
		return g.is_shifted_literal(g.a.child(node, 0), false)
	}
	return node.kind == .infix && node.op in [.left_shift, .right_shift] && node.children_count == 2
		&& g.a.node(g.unwrap_value(g.a.child(node, 0))).kind == .int_literal
		&& g.a.node(g.unwrap_value(g.a.child(node, 1))).kind != .int_literal
}

// adopt_shift gives a shifted literal the type of the other operand.
fn (g &Generator) adopt_shift(id flat.NodeId, op flat.Op, value Value, typ Scalar) Value {
	if value.typ != .integer || !typ.is_integer() || typ == .integer || g.width(typ) < 32
		|| g.in_contract || op in [.left_shift, .right_shift, .right_shift_unsigned]
		|| !g.is_shifted_literal(id, op in [.amp, .pipe, .xor]) {
		return value
	}
	return Value{ typ: typ, term: g.resize(value.term, .integer, typ) }
}
