module verify

import math
import strconv
import v.flat

fn (typ Scalar) is_float() bool {
	return typ in [.float32, .float64]
}

fn (typ Scalar) fp_format() string {
	return if typ == .float32 { '8 24' } else { '11 53' }
}

fn (g &Generator) logic() string {
	if g.uses_reals { return 'ALL' }
	if g.uses_floats { return if g.uses_arrays { 'ALL' } else { 'QF_FPBV' } }
	return if g.uses_arrays { 'QF_AUFBV' } else { 'QF_BV' }
}

// Both the numerator and the power of ten are exactly representable in
// binary64. The single division rounds the literal once, to nearest-even.
fn (mut g Generator) float_literal(node &flat.Node) !Value {
	text := node.value.replace('_', '')
	if text.contains_any('eE') || text.replace('.', '').len > 15 {
		return g.exact_float_literal(node, text)
	}
	digits := text.replace('.', '')
	if text.count('.') != 1 || digits.len == 0 || digits.len > 15 || !digits.bytes().all(it >= 48 && it <= 57) {
		return g.failure(node, 'expected a decimal float with at most 15 digits and no exponent')
	}
	n := strconv.parse_uint(digits, 10, 64)!
	mut scale := 1.0
	for _ in 0 .. text.all_after('.').len { scale *= 10.0 }
	bits := math.f64_bits(f64(n) / scale)
	g.uses_floats = true
	return g.define('((_ to_fp 11 53) (_ bv${bits} 64))', .float64)
}

// exact_float_literal rounds the literal's exact rational value once, to
// nearest-even binary64, as a correctly rounding C compiler does.
fn (mut g Generator) exact_float_literal(node &flat.Node, text string) !Value {
	mantissa := text.to_lower_ascii().all_before('e')
	exponent_text := if text.to_lower_ascii().contains('e') {
		text.to_lower_ascii().all_after('e')
	} else {
		'0'
	}
	if mantissa.count('.') > 1 || exponent_text.trim_left('+-').len == 0
		|| !exponent_text.trim_left('+-').bytes().all(it.is_digit()) || exponent_text.len > 5 {
		return g.failure(node, 'unsupported float literal')
	}
	fraction := mantissa.all_after('.')
	mut digits := mantissa.replace('.', '').trim_left('0')
	if digits == '' { digits = '0' }
	if !digits.bytes().all(it.is_digit()) || (fraction != mantissa && !fraction.bytes().all(it.is_digit())) {
		return g.failure(node, 'unsupported float literal')
	}
	scale := exponent_text.int() - if mantissa.contains('.') { fraction.len } else { 0 }
	if scale > 400 || scale < -800 {
		return g.failure(node, 'float literal exponent is out of range')
	}
	real := if scale >= 0 {
		'${digits}${'0'.repeat(scale)}.0'
	} else {
		'(/ ${digits}.0 1${'0'.repeat(-scale)}.0)'
	}
	g.uses_floats = true
	g.uses_reals = true
	return g.define('((_ to_fp 11 53) RNE ${real})', .float64)
}

fn (mut g Generator) float_binary(node &flat.Node, op flat.Op, left_value Value, right_value Value, mut state State) !Value {
	// C converts an integer operand to the floating-point type.
	mut left := g.integer_as_float(left_value, right_value.typ)
	mut right := g.integer_as_float(right_value, left_value.typ)
	if left.typ != right.typ && (left.typ == .opaque || right.typ == .opaque) && !g.in_contract {
		// The other operand has a floating-point type; its value is unknown.
		known := if left.typ == .opaque { right } else { left }
		if known.typ != .float64 && op !in [.eq, .ne, .lt, .le, .gt, .ge] {
			// An `f64` operand widens the operation, so the result has either type.
			return Value{ typ: .opaque }
		}
		if left.typ == .opaque { left = g.fresh_scalar('left operand', right.typ) }
		if right.typ == .opaque { right = g.fresh_scalar('right operand', left.typ) }
	}
	if left.typ != right.typ {
		return g.failure(node, 'floating-point operands require identical types')
	}
	args := '${left.term} ${right.term}'
	if op in [.eq, .ne] {
		// SMT equality identifies NaNs and distinguishes signed zeros.
		// IEEE comparisons require fp.eq instead.
		equal := '(fp.eq ${args})'
		return g.define(if op == .eq { equal } else { negate(equal) }, .boolean)
	}
	operation := match op {
		.plus { 'add RNE' }
		.minus { 'sub RNE' }
		.mul { 'mul RNE' }
		.div {
			g.safety(node, 'floating-point divisor is nonzero', '(not (fp.isZero ${right.term}))', mut state)
			'div RNE'
		}
		.lt { 'lt' }
		.le { 'leq' }
		.gt { 'gt' }
		.ge { 'geq' }
		else { return g.failure(node, 'unsupported floating-point operation') }
	}
	result := if op in [.lt, .le, .gt, .ge] { Scalar.boolean } else { left.typ }
	return g.define('(fp.${operation} ${args})', result)
}

fn (mut g Generator) integer_as_float(value Value, other Scalar) Value {
	if !value.typ.is_integer() || !other.is_float() { return value }
	source := g.actual_type(value)
	conversion := if source.is_unsigned() { 'to_fp_unsigned' } else { 'to_fp' }
	return g.define('((_ ${conversion} ${other.fp_format()}) RNE ${value.term})', other)
}
