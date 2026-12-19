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
		return g.failure(node, 'logical right shifts of untyped literals require an explicit cast')
	}
	mut literal_result := i64(0)
	if left.is_literal {
		if !right.is_literal || right.literal_integer < 0 || right.literal_integer >= 31
			|| left.literal_integer < 0 || left.literal_integer > 2147483647 {
			return g.failure(node, 'untyped shifted literals require an explicit integer cast')
		}
		literal_result = if op == .left_shift {
			left.literal_integer << u32(right.literal_integer)
		} else {
			left.literal_integer >> u32(right.literal_integer)
		}
		if literal_result > 2147483647 {
			return g.failure(node, 'untyped shifted literals outside signed 32-bit range require a cast')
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
	return Value{ ...result, is_literal: left.is_literal, literal_integer: literal_result }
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
