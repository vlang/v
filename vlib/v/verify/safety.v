module verify

import math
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
		g.obligations[g.obligations.len - 1].safety_path = state.path
		g.obligations[g.obligations.len - 1].safety_node = voidptr(node)
	}
}

// open_goal records a goal about a number whose type or value is not known. It
// fails whatever the values are.
fn (mut g Generator) open_goal(node &flat.Node, description string, label string, mut state State) string {
	fits := g.fresh_scalar(label, .boolean)
	before := g.obligations.len
	g.safety(node, description, fits.term, mut state)
	g.hold_for_all(before)
	return fits.term
}

// hold_for_all marks the goals since `before` as goals about every value of the numbers
// that they are about.
fn (mut g Generator) hold_for_all(before int) {
	for index in before .. g.obligations.len {
		g.obligations[index].for_all = true
	}
}

fn (mut g Generator) arithmetic_safety(node &flat.Node, op flat.Op, left Value, right Value, result Value, mut state State) {
	width := g.width(left.typ)
	unsigned := left.typ.is_unsigned()
	if op in [.plus, .minus, .mul] {
		left_type := g.actual_type(left)
		right_type := g.actual_type(right)
		mut operand_width := g.width(left_type)
		if g.width(right_type) > operand_width { operand_width = g.width(right_type) }
		if width > operand_width { operand_width = width }
		wide_width := if op == .mul { operand_width * 2 } else { operand_width + 1 }
		operation := match op {
			.plus { 'bvadd' }
			.minus { 'bvsub' }
			else { 'bvmul' }
		}
		wide_left := g.extend_to(left.term, left_type, wide_width)
		wide_right := g.extend_to(right.term, right_type, wide_width)
		stored_result := g.stored_value(result)
		wide_result := g.extend_to(stored_result.term, result.typ, wide_width)
		condition := '(= (${operation} ${wide_left} ${wide_right}) ${wide_result})'
		name := if node.kind == .prefix && node.op == .minus {
			'negation'
		} else {
			match op {
				.plus { 'addition' }
				.minus { 'subtraction' }
				else { 'multiplication' }
			}
		}
		g.safety(node, '${name} does not overflow', condition, mut state)
	}
	if op in [.div, .mod] {
		name := if op == .div { 'division' } else { 'remainder' }
		nonzero := '(not (= ${right.term} (_ bv0 ${width})))'
		g.safety(node, '${name} divisor is nonzero', nonzero, mut state)
		if !g.assume_safety && g.with_context && node.children_count == 2 {
			divisor := g.a.child_node(node, 1)
			if divisor.kind == .ident {
				last := g.obligations.len - 1
				g.obligations[last] = &Obligation{ ...g.obligations[last], candidate: 'assert ${divisor.value} != 0' }
			}
		}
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

fn (mut g Generator) coerce(node &flat.Node, value Value, target Scalar, infix bool) !Value {
	if value.typ == target { return value }
	if value.typ == .float32 && target == .float64 {
		// V widens `f32` to `f64` implicitly; the conversion is exact.
		return Value{
			term: '((_ to_fp ${target.fp_format()}) RNE ${value.term})'
			typ:  target
		}
	}
	if target.is_float() && value.typ == .integer && value.is_literal
		&& (value.literal_atom || !infix) {
		// `return 0` and `f(1)` convert an integer literal that the format
		// represents exactly.
		limit := if target == .float32 { i64(1) << 24 } else { i64(1) << 53 }
		if value.literal_integer > limit || value.literal_integer < -limit {
			return g.failure(node, 'integer literal is not exact as ${target.name()}')
		}
		bits := if target == .float32 {
			u64(math.f32_bits(f32(value.literal_integer)))
		} else {
			math.f64_bits(f64(value.literal_integer))
		}
		g.uses_floats = true
		return g.define('((_ to_fp ${target.fp_format()}) (_ bv${bits} ${g.width(target)}))', target)
	}
	// A `noreturn` call, as in `x or { fail() }`, gives no value at all.
	if value.typ in [.opaque, .void] && !g.in_contract && g.constant_stack.len == 0
		&& (target.is_integer() || target.is_float() || target == .boolean) {
		// An unmodeled value, such as `C.errno`, can be any value of the type
		// that V's checker accepted it for.
		return g.fresh_scalar(g.source_text(node), target)
	}
	if value.unknown_literal && target.is_integer() {
		return g.fresh_scalar('literal', target)
	}
	if target.is_integer() && (value.typ == .integer || value.rune_literal) && value.is_literal {
		if infix && !value.literal_atom && value.literal_integer < 0
			&& value.literal_integer >= -2147483648 && target.is_unsigned() && g.width(target) >= 32
			&& node.op in [.amp, .pipe, .xor, .amp_assign, .pipe_assign, .xor_assign] {
			// `x & ~7`: C converts the `int` by extending its sign.
			return Value{
				term: '(bvneg (_ bv${-value.literal_integer} ${g.width(target)}))'
				typ:  target
			}
		}
		if infix && !value.literal_atom
			&& (value.literal_integer < 0 || value.literal_integer > max_i32 || g.width(target) < 32) {
			return g.failure(node, 'composed integer literals mixed with ${target.name()} require an explicit cast')
		}
		if !infix && value.literal_integer < 0 && value.literal_integer >= -2147483648
			&& target == .unsigned && !g.in_contract && g.constant_stack.len == 0 {
			// `return -1` of a `rune` function: C converts modulo 2^32.
			return Value{
				term: '(bvneg (_ bv${-value.literal_integer} 32))'
				typ:  target
			}
		}
		negative := value.literal_integer < 0
		magnitude := if negative { u64(-value.literal_integer) } else { u64(value.literal_integer) }
		limit := g.maximum(target)
		extra := if negative && !target.is_unsigned() { u64(1) } else { u64(0) }
		if (negative && target.is_unsigned()) || magnitude > limit + extra {
			return g.failure(node, 'integer literal does not fit ${target.name()}')
		}
		term := '(_ bv${magnitude} ${g.width(target)})'
		return Value{ term: if negative { '(bvneg ${term})' } else { term }, typ: target }
	}
	if target.is_integer() && value.typ.is_integer()
		&& ((target.is_unsigned() == value.typ.is_unsigned()
			&& g.width(target) >= g.width(value.typ))
			|| ((!infix || g.width(target) >= 32) && g.widens(value.typ, target))) {
		return Value{ term: g.resize(value.term, g.actual_type(value), target), typ: target }
	}
	if !infix && target.is_integer() && value.typ.is_integer() && !value.is_literal {
		// C converts a stored, passed or returned integer to the target type
		// modulo 2^n, which drops the high bits of a wider value.
		return Value{ term: g.resize(value.term, g.actual_type(value), target), typ: target }
	}
	if !infix && target.is_float() && value.typ.is_integer() && !value.is_literal {
		g.uses_floats = true
		return g.integer_as_float(value, target)
	}
	if !infix && target == .float32 && value.typ == .float64 {
		// V accepts only literals here, as in `return 0.5`; C rounds them.
		return g.define('((_ to_fp ${target.fp_format()}) RNE ${value.term})', target)
	}
	return g.failure(node, 'incompatible scalar types; use an explicit integer cast')
}

// widens reports whether the signed type `target` has every value of the
// unsigned type `source`.
fn (g &Generator) widens(source Scalar, target Scalar) bool {
	return source.is_integer() && target.is_integer() && source.is_unsigned()
		&& !target.is_unsigned() && g.width(target) > g.width(source)
}

fn (g &Generator) extend_to(term string, typ Scalar, width int) string {
	extra := width - g.width(typ)
	if extra == 0 { return term }
	extension := if typ.is_unsigned() { 'zero_extend' } else { 'sign_extend' }
	return '((_ ${extension} ${extra}) ${term})'
}

fn (g &Generator) cast_condition(value Value, target Scalar) string {
	source := g.actual_type(value)
	source_width := g.width(source)
	target_width := g.width(target)
	zero := '(_ bv0 ${source_width})'
	maximum := '(_ bv${g.maximum(target)} ${source_width})'
	if source.is_unsigned() {
		if (target.is_unsigned() && target_width >= source_width)
			|| (!target.is_unsigned() && target_width > source_width) {
			return 'true'
		}
		return '(bvule ${value.term} ${maximum})'
	}
	if target.is_unsigned() {
		nonnegative := '(bvsge ${value.term} ${zero})'
		return if target_width >= source_width {
			nonnegative
		} else {
			'(and ${nonnegative} (bvsle ${value.term} ${maximum}))'
		}
	}
	if target_width >= source_width { return 'true' }
	minimum := g.resize(g.minimum_bits(target), target, source)
	return '(and (bvsge ${value.term} ${minimum}) (bvsle ${value.term} ${maximum}))'
}
