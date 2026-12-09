module verify

import strconv
import v.flat

fn (mut g Generator) expression(id flat.NodeId, state State) !Value {
	node := g.a.node(id)
	if node.is_mut {
		return g.failure(node, 'unsupported mutable expression')
	}
	match node.kind {
		.ident {
			if node.children_count != 0 {
				return g.failure(node, 'unsupported identifier expression')
			}
			binding := state.bindings[node.value] or {
				return g.failure(node, 'unknown variable `${node.value}`')
			}
			return binding.value
		}
		.bool_literal {
			if node.value !in ['true', 'false'] {
				return g.failure(node, 'invalid boolean literal')
			}
			return Value{
				term: node.value
				typ:  .boolean
			}
		}
		.int_literal {
			return g.integer_literal(node, false)
		}
		.paren {
			if node.children_count != 1 || node.value != '' {
				return g.failure(node, 'unsupported parenthesized expression')
			}
			return g.expression(g.a.child(node, 0), state)
		}
		.prefix {
			if node.children_count != 1 {
				return g.failure(node, 'unsupported prefix expression')
			}
			child := g.a.child_node(node, 0)
			// A direct negated literal has a different C promotion path than
			// negating a composed, untyped constant expression.
			if node.op == .minus && child.kind == .int_literal {
				return g.integer_literal(child, true)
			}
			value := g.expression(g.a.child(node, 0), state)!
			if node.op == .not && value.typ == .boolean {
				return g.define('(not ${value.term})', .boolean)
			}
			if value.typ == .integer {
				match node.op {
					.plus { return value }
					.minus {
						if value.is_literal {
							if value.literal_integer < -2147483647 || value.literal_integer > 2147483647 {
								return g.literal_arithmetic_error(node)
							}
							result := g.define('(bvneg ${value.term})', .integer)
							return Value{
								...result
								is_literal:      true
								literal_integer: -value.literal_integer
							}
						}
						return g.define('(bvneg ${value.term})', .integer)
					}
					.bit_not {
						if value.is_literal {
							g.check_literal_result(node, ~value.literal_integer)!
						}
						result := g.define('(bvnot ${value.term})', .integer)
						return Value{
							...result
							is_literal:      value.is_literal
							literal_integer: ~value.literal_integer
						}
					}
					else {}
				}
			}
			return g.failure(node, 'unsupported prefix operator `${node.op}` for this type')
		}
		.infix {
			if node.children_count != 2 {
				return g.failure(node, 'unsupported binary expression')
			}
			left := g.expression(g.a.child(node, 0), state)!
			right := g.expression(g.a.child(node, 1), state)!
			return g.binary(node, node.op, left, right)
		}
		else {
			return g.failure(node, 'unsupported verification expression `${node.kind}`')
		}
	}
}

fn (g &Generator) integer_literal(node &flat.Node, negative bool) !Value {
	text := node.value.replace('_', '').to_lower_ascii()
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
		return g.failure(node, 'leading-zero integer literals are unsupported in verification')
	}
	value := strconv.parse_uint(digits, base, 64) or {
		return g.failure(node, 'integer literal is outside the supported int range')
	}
	cutoff := u64(1) << u32(g.word_bits - 1)
	if value >= cutoff {
		if negative && value == cutoff {
			return g.failure(node, 'minimum-int literal is unsupported in verification; use the bitwise complement of the maximum-int literal')
		}
		return g.failure(node, 'integer literal is outside the ${g.word_bits}-bit int range')
	}
	// C gives nondecimal literals in this range unsigned 32-bit storage, even
	// on a 64-bit V target. For example ~0xffffffff evaluates to 0, not ~int(x).
	if base != 10 && value > 2147483647 {
		return g.failure(node, 'nondecimal literals above 2147483647 are unsupported in verification')
	}
	// MSVC can give these unsuffixed decimal literals unsigned 32-bit storage.
	// Reject both spellings of the magnitude instead of depending on whether
	// a particular surrounding operator causes the backend to append LL.
	if base == 10 && value > 2147483647 && value <= 4294967295 {
		return g.failure(node, 'literal magnitudes from 2147483648 through 4294967295 are unsupported in verification')
	}
	term := '(_ bv${value} ${g.word_bits})'
	return Value{
		term:            if negative { '(bvneg ${term})' } else { term }
		typ:             .integer
		is_literal:      true
		literal_integer: if negative { -i64(value) } else { i64(value) }
	}
}

fn (mut g Generator) binary(node &flat.Node, op flat.Op, left Value, right Value) !Value {
	if left.typ != right.typ {
		return g.failure(node, 'binary operands must have the same type')
	}
	if op in [.eq, .ne] {
		equal := '(= ${left.term} ${right.term})'
		return g.define(if op == .eq { equal } else { '(not ${equal})' }, .boolean)
	}
	if left.typ == .boolean {
		// Every supported expression is pure and total. Thus ordinary boolean
		// conjunction/disjunction has exactly V's short-circuit truth value;
		// operators with partial evaluation, such as division, are rejected.
		smt_op := match op {
			.logical_and { 'and' }
			.logical_or { 'or' }
			else { return g.failure(node, 'unsupported boolean operator `${op}`') }
		}
		return g.define('(${smt_op} ${left.term} ${right.term})', .boolean)
	}
	if left.typ != .integer {
		return g.failure(node, 'binary operands must have type bool or int')
	}
	smt_op := match op {
		.plus { 'bvadd' }
		.minus { 'bvsub' }
		.mul { 'bvmul' }
		.amp { 'bvand' }
		.pipe { 'bvor' }
		.xor { 'bvxor' }
		.lt { 'bvslt' }
		.le { 'bvsle' }
		.gt { 'bvsgt' }
		.ge { 'bvsge' }
		else { return g.failure(node, 'unsupported integer operator `${op}`') }
	}
	typ := if op in [.lt, .le, .gt, .ge] { Scalar.boolean } else { Scalar.integer }
	if typ == .integer && left.is_literal && right.is_literal {
		value := g.literal_binary(node, op, left.literal_integer, right.literal_integer)!
		result := g.define('(${smt_op} ${left.term} ${right.term})', typ)
		return Value{
			...result
			is_literal:      true
			literal_integer: value
		}
	}
	return g.define('(${smt_op} ${left.term} ${right.term})', typ)
}

fn (g &Generator) literal_arithmetic_error(node &flat.Node) IError {
	return g.failure(node, 'literal-only arithmetic outside the signed 32-bit range is unsupported; assign operands to int variables first')
}

fn (g &Generator) check_literal_result(node &flat.Node, value i64) ! {
	if value > 2147483647 && value <= 4294967295 {
		return g.failure(node, 'literal-only values from 2147483648 through 4294967295 are unsupported; use int variables instead')
	}
}

fn (g &Generator) literal_binary(node &flat.Node, op flat.Op, left i64, right i64) !i64 {
	if op in [.amp, .pipe, .xor] {
		value := match op {
			.amp { left & right }
			.pipe { left | right }
			else { left ^ right }
		}
		g.check_literal_result(node, value)!
		return value
	}
	if g.word_bits == 32 {
		return g.failure(node, 'literal-only arithmetic on 32-bit targets is unsupported; assign operands to int variables first')
	}
	// The C backend widens some, but not all, untyped literal expression trees.
	// Constrain every arithmetic subtree, not just its final result. Checking
	// the operands first also makes evaluating their product in i64 overflow-free.
	if left < -2147483648 || left > 2147483647 || right < -2147483648 || right > 2147483647 {
		return g.literal_arithmetic_error(node)
	}
	value := match op {
		.plus { left + right }
		.minus { left - right }
		.mul { left * right }
		else { return g.failure(node, 'unsupported literal operator `${op}`') }
	}
	if value < -2147483648 || value > 2147483647 {
		return g.literal_arithmetic_error(node)
	}
	return value
}
