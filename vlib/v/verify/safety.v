module verify

import v.flat

fn (g &Generator) minimum_bits(typ Scalar) string {
	width := g.width(typ)
	value := u64(1) << u32(width - 1)
	return '(_ bv${value} ${width})'
}

fn (mut g Generator) safety(node &flat.Node, description string, condition string, mut state State) {
	if g.assume_safety {
		// A checked callee's postcondition is well-defined for its actual result.
		// This mode is only used to instantiate a dependency's proved summary.
		state.path = g.path_and(state.path, condition)
	} else {
		g.obligation(node, '${description}: ${g.source_text(node)}', condition, state.path)
	}
}

fn (mut g Generator) arithmetic_safety(node &flat.Node, op flat.Op, left Value, right Value, result Value, mut state State) {
	width := g.width(left.typ)
	unsigned := left.typ == .unsigned
	if op in [.plus, .minus, .mul] {
		extra := if op == .mul { width } else { 1 }
		extension := if unsigned { 'zero_extend' } else { 'sign_extend' }
		operation := match op {
			.plus { 'bvadd' }
			.minus { 'bvsub' }
			else { 'bvmul' }
		}
		wide_left := '((_ ${extension} ${extra}) ${left.term})'
		wide_right := '((_ ${extension} ${extra}) ${right.term})'
		wide_result := '((_ ${extension} ${extra}) ${result.term})'
		condition := '(= (${operation} ${wide_left} ${wide_right}) ${wide_result})'
		name := match op {
			.plus { 'addition' }
			.minus { 'subtraction' }
			else { 'multiplication' }
		}
		g.safety(node, '${name} does not overflow', condition, mut state)
	}
	if op in [.div, .mod] {
		name := if op == .div { 'division' } else { 'remainder' }
		nonzero := '(not (= ${right.term} (_ bv0 ${width})))'
		g.safety(node, '${name} divisor is nonzero', nonzero, mut state)
		if !unsigned {
			negative_one := '(bvnot (_ bv0 ${width}))'
			condition := '(not (and (= ${left.term} ${g.minimum_bits(left.typ)}) (= ${right.term} ${negative_one})))'
			g.safety(node, '${name} does not overflow', condition, mut state)
		}
		// Division by zero terminates execution. Keep later queries away from
		// SMT-LIB's totalized, non-V division-by-zero values.
		state.path = g.path_and(state.path, nonzero)
	}
}

fn (g &Generator) coerce(node &flat.Node, value Value, target Scalar, infix bool) !Value {
	if value.typ == target { return value }
	if target == .unsigned && value.typ == .integer && value.is_literal {
		if infix && !value.literal_atom {
			return g.failure(node, 'composed integer literals mixed with u32 require an explicit u32 cast')
		}
		if value.literal_integer < 0 || value.literal_integer > 4294967295 {
			return g.failure(node, 'integer literal does not fit u32')
		}
		return Value{ term: '(_ bv${value.literal_integer} 32)', typ: .unsigned }
	}
	return g.failure(node, 'incompatible scalar types; use an explicit int or u32 cast')
}
