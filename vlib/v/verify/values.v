module verify

import strconv
import v.flat

fn (mut g Generator) cast(node &flat.Node, operand_id flat.NodeId, target Scalar, mut state State) !Value {
	if target !in [.integer, .unsigned] {
		return g.failure(node, 'only int and u32 casts are supported')
	}
	operand := g.a.node(operand_id)
	if operand.kind == .int_literal {
		return g.literal_cast(node, operand, false, target, mut state)
	}
	if operand.kind == .prefix && operand.op == .minus && operand.children_count == 1 {
		literal := g.a.child_node(operand, 0)
		if literal.kind == .int_literal {
			return g.literal_cast(node, literal, true, target, mut state)
		}
	}
	value := g.expression(operand_id, mut state)!
	if value.typ !in [.integer, .unsigned] {
		return g.failure(node, 'integer casts require an integer operand')
	}
	if value.typ == target { return stored(value) }
	mut condition := 'true'
	mut term := value.term
	if target == .unsigned {
		condition = '(bvsge ${value.term} (_ bv0 ${g.word_bits}))'
		if g.word_bits == 64 {
			condition = '(and ${condition} (bvsle ${value.term} (_ bv4294967295 64)))'
			term = '((_ extract 31 0) ${value.term})'
		}
	} else if g.word_bits == 32 {
		condition = '(bvule ${value.term} (_ bv2147483647 32))'
	} else {
		term = '((_ zero_extend 32) ${value.term})'
	}
	name := if target == .unsigned { 'u32' } else { 'int' }
	g.safety(node, 'cast to ${name} is in range', condition, mut state)
	return g.define(term, target)
}

fn (mut g Generator) literal_cast(node &flat.Node, literal &flat.Node, negative bool, target Scalar, mut state State) !Value {
	text := literal.value.replace('_', '').to_lower_ascii()
	mut base := 10
	mut digits := text
	if text.starts_with('0x') {
		base = 16
		digits = text[2..]
	} else if text.starts_with('0o') {
		base = 8
		digits = text[2..]
	} else if text.starts_with('0b') {
		base = 2
		digits = text[2..]
	}
	if base == 10 && text.len > 1 && text.starts_with('0') {
		return g.failure(literal, 'leading-zero integer literals are unsupported in verification')
	}
	magnitude := strconv.parse_uint(digits, base, 64) or {
		return g.failure(literal, 'integer literal is outside the supported range')
	}
	width := g.width(target)
	limit := if target == .unsigned { u64(4294967295) } else { (u64(1) << u32(width - 1)) - 1 }
	in_range := if target == .unsigned {
		(!negative || magnitude == 0) && magnitude <= limit
	} else {
		magnitude <= limit || (negative && magnitude == limit + 1)
	}
	// The cast forces the intended storage width even when C gives the raw
	// source literal an unsigned type. Range checking remains a separate goal.
	constant := '(_ bv${magnitude} ${width})'
	term := if negative { '(bvneg ${constant})' } else { constant }
	name := if target == .unsigned { 'u32' } else { 'int' }
	g.safety(node, 'cast to ${name} is in range', if in_range { 'true' } else { 'false' }, mut state)
	return g.define(term, target)
}

fn (mut g Generator) if_value(node &flat.Node, mut state State) !Value {
	if node.children_count != 3 {
		return g.failure(node, 'if expressions require an else branch')
	}
	condition := g.expression(g.a.child(node, 0), mut state)!
	if condition.typ != .boolean { return g.failure(node, 'if condition must have type bool') }
	mut yes := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, condition.term) }
	mut no := State{ bindings: state.bindings.clone(), path: g.path_and(state.path, negate(condition.term)) }
	mut left := g.value_branch(g.a.child(node, 1), mut yes)!
	mut right := g.value_branch(g.a.child(node, 2), mut no)!
	if left.typ != right.typ {
		if left.is_literal && right.typ == .unsigned {
			left = g.coerce(node, left, right.typ, false)!
		} else if right.is_literal && left.typ == .unsigned {
			right = g.coerce(node, right, left.typ, false)!
		} else {
			return g.failure(node, 'if expression branches have different types')
		}
	}
	if left.typ == .void { return g.failure(node, 'if expression must produce a scalar value') }
	g.merge_states(node, condition.term, yes, no, mut state)!
	return g.define('(ite ${condition.term} ${left.term} ${right.term})', left.typ)
}

fn (mut g Generator) value_branch(id flat.NodeId, mut state State) !Value {
	node := g.a.node(id)
	if node.kind == .if_expr { return g.if_value(node, mut state) }
	if node.kind != .block || node.value != '' || node.children_count == 0 {
		return g.failure(node, 'unsupported value branch')
	}
	children := g.a.children_of(node)
	g.statements(children[..children.len - 1], mut state)!
	last := g.a.node(children.last())
	if last.kind == .if_expr { return g.if_value(last, mut state) }
	if last.kind != .expr_stmt || last.children_count != 1 {
		return g.failure(last, 'value branch must end in a scalar expression')
	}
	return g.expression(g.a.child(last, 0), mut state)
}
