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
	if g.uses_floats { return if g.uses_arrays { 'ALL' } else { 'QF_FPBV' } }
	return if g.uses_arrays { 'QF_AUFBV' } else { 'QF_BV' }
}

// Both the numerator and the power of ten are exactly representable in
// binary64. The single division rounds the literal once, to nearest-even.
fn (mut g Generator) float_literal(node &flat.Node) !Value {
	text := node.value.replace('_', '')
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

fn (mut g Generator) float_binary(node &flat.Node, op flat.Op, left Value, right Value, mut state State) !Value {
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
