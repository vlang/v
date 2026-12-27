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

// has_declared_float reports whether an operand of an operator node has a declared
// type. A literal, or a constant or expression of literals, takes the type of the
// other operand instead.
fn (g &Generator) has_declared_float(node &flat.Node, index int, state &State) bool {
	if node.kind !in [.infix, .assign, .selector_assign, .index_assign] || node.children_count != 2 {
		return false
	}
	return g.is_declared_float(g.a.child(node, index), state)
}

fn (g &Generator) is_declared_float(id flat.NodeId, state &State) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident {
			binding := state.bindings[node.value] or { return false }
			!binding.value.typ.is_integer()
		}
		// `math.pi` is a constant of another module, which can be a literal.
		.selector {
			object := g.a.child_node(node, 0)
			object.kind != .ident || object.value in state.bindings
		}
		.index, .call, .cast_expr { true }
		.paren, .prefix { g.is_declared_float(g.a.child(node, 0), state) }
		// Of an operation, only locals count: the type of another integer operand
		// is not known here.
		.infix {
			g.a.children_of(node).any(g.is_declared_local(it, state))
		}
		else { false }
	}
}

fn (g &Generator) is_declared_local(id flat.NodeId, state &State) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident { g.is_declared_float(id, state) }
		.paren, .prefix, .infix { g.a.children_of(node).any(g.is_declared_local(it, state)) }
		else { false }
	}
}

// Resolve a named operand in its declaring module. Follow plain aliases,
// but leave computed initializers that themselves name constants unknown.
fn (g &Generator) named_float_precision(node &flat.Node, state &State, depth int) Scalar {
	file := g.node_source_file(node)
	mut module_name := g.modules[file]
	if node.kind == .selector {
		if node.children_count != 1 { return .opaque }
		owner := g.a.child_node(node, 0)
		if owner.kind != .ident || owner.value in state.bindings { return .opaque }
		module_name = g.file_imports[file][owner.value] or { return .opaque }
	} else if node.value in state.bindings {
		return .opaque
	}
	mut name := node.value
	// Match the C backend's 16-level limit for literal expressions.
	for level in depth + 1 .. 17 {
		id := g.module_constants[module_name][name] or { return .opaque }
		if int(id) < 0 || int(id) >= g.a.nodes.len { return .opaque }
		value := g.a.node(id)
		if value.kind == .ident {
			name = value.value
			continue
		}
		if value.kind == .cast_expr && value.value_text() == 'f64' { return .float64 }
		if g.numeric_literal_type(id) == .opaque { return .opaque }
		return if g.untyped_float_operand(id, level) { Scalar.float32 } else { Scalar.float64 }
	}
	return .opaque
}

// An untyped decimal expression rounds as a whole beside an f32. A
// declared f64 instead widens the operation.
fn (g &Generator) mixed_float_precision(wide flat.NodeId, state &State, depth int) Scalar {
	if depth > 16 { return .opaque }
	if g.numeric_literal_type(wide) in [.integer, .float64] {
		return if g.untyped_float_operand(wide, depth) { Scalar.float32 } else { Scalar.float64 }
	}
	if g.is_declared_float(wide, state) { return .float64 }
	node := g.a.node(wide)
	match node.kind {
		.ident, .selector { return g.named_float_precision(node, state, depth) }
		.paren, .prefix {
			if node.children_count == 1 && (node.kind == .paren || node.op == .minus) {
				return g.mixed_float_precision(g.a.child(node, 0), state, depth + 1)
			}
		}
		.infix {
			if node.op in [.plus, .minus, .mul, .div] && node.children_count == 2 {
				left := g.mixed_float_precision(g.a.child(node, 0), state, depth + 1)
				right := g.mixed_float_precision(g.a.child(node, 1), state, depth + 1)
				if left == right { return left }
			}
		}
		else {}
	}
	return .opaque
}

// V can use a wider comparison for an intermediate such as x + decimal
// than for the same value stored in an f32 local. A cast fixes its type.
fn (g &Generator) mixed_float_intermediate(id flat.NodeId, state &State, in_operation bool) bool {
	node := g.a.node(id)
	return match node.kind {
		.ident { in_operation && node.value !in state.bindings }
		.selector { in_operation && !g.is_declared_float(id, state) }
		.paren, .prefix, .infix {
			g.a.children_of(node).any(g.mixed_float_intermediate(it, state, in_operation || node.kind == .infix))
		}
		else { false }
	}
}

// When the precision is unknown, a divisor must survive rounding to
// either format. Checking the narrower one covers both signs of zero.
fn (mut g Generator) uncertain_float_divisor(node &flat.Node, divisor Value, mut state State) ! {
	narrow := g.coerce(node, divisor, .float32, false)!
	g.safety(node, 'floating-point divisor is nonzero', '(not (fp.isZero ${narrow.term}))', mut state)
}

fn (mut g Generator) float_binary(node &flat.Node, op flat.Op, left_value Value, right_value Value, mut state State) !Value {
	// C converts an integer operand to the floating-point type.
	mut left := g.integer_as_float(left_value, right_value.typ)
	mut right := g.integer_as_float(right_value, left_value.typ)
	if left.typ.is_float() && right.typ.is_float() && left.typ != right.typ
		&& node.kind == .infix && node.op == op && node.children_count == 2
		&& op in [.plus, .minus, .mul, .div, .eq, .ne, .lt, .le, .gt, .ge] {
		wide := if left.typ == .float64 { 0 } else { 1 }
		precision := g.mixed_float_precision(g.a.child(node, wide), state, 0)
		if precision == .float64 || (precision == .float32
			&& !g.mixed_float_intermediate(g.a.child(node, 1 - wide), state, false)) {
			left = g.coerce(node, left, precision, false)!
			right = g.coerce(node, right, precision, false)!
		}
	}
	if left.typ != right.typ && (left.typ == .opaque || right.typ == .opaque) && !g.in_contract {
		// The other operand has a floating-point type; its value is unknown.
		known := if left.typ == .opaque { right } else { left }
		unmodeled := if left.typ == .opaque { left } else { right }
		// A declared `f64` operand widens the operation.
		widens := known.typ == .float64 && (unmodeled.type_name == 'f64'
			|| g.has_declared_float(node, if left.typ == .opaque { 1 } else { 0 }, state))
		if !widens
			&& op !in [.eq, .ne, .lt, .le, .gt, .ge] {
			// An `f32` operand may be widened by the other operand, and a literal
			// takes its type, so the result has either type.
			if op == .div {
				divisor := if right.typ == .opaque {
					g.fresh_scalar('right operand', known.typ)
				} else {
					right
				}
				g.uncertain_float_divisor(node, divisor, mut state)!
			}
			return Value{ typ: .opaque }
		}
		if left.typ == .opaque { left = g.fresh_scalar('left operand', right.typ) }
		if right.typ == .opaque { right = g.fresh_scalar('right operand', left.typ) }
	}
	if left.typ != right.typ {
		if !left.typ.is_float() || !right.typ.is_float() || g.in_contract {
			return g.failure(node, 'floating-point operands require identical types')
		}
		// The operand types alone do not determine the evaluation precision.
		if op in [.eq, .ne, .lt, .le, .gt, .ge] {
			return g.fresh_scalar(g.source_text(node), .boolean)
		}
		if op !in [.plus, .minus, .mul, .div, .power] {
			return g.failure(node, 'unsupported floating-point operation')
		}
		if op == .div {
			g.uncertain_float_divisor(node, right, mut state)!
		}
		return Value{ typ: .opaque }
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
		.power {
			if g.in_contract { '' } else { 'power' }
		}
		else { '' }
	}
	if operation == '' { return g.failure(node, 'unsupported floating-point operation') }
	result := if op in [.lt, .le, .gt, .ge] { Scalar.boolean } else { left.typ }
	value := if operation == 'power' {
		// C computes it with `pow`; the result can be any number.
		g.fresh_scalar(g.source_text(node), result)
	} else {
		g.define('(fp.${operation} ${args})', result)
	}
	if result.is_float() && 'no_nan' in g.policies[g.function_name] && !g.in_contract {
		g.safety(node, 'floating-point result is not NaN', '(not (fp.isNaN ${value.term}))', mut state)
	}
	return value
}

fn (mut g Generator) integer_as_float(value Value, other Scalar) Value {
	if !value.typ.is_integer() || !other.is_float() { return value }
	source := g.actual_type(value)
	conversion := if source.is_unsigned() { 'to_fp_unsigned' } else { 'to_fp' }
	return g.define('((_ ${conversion} ${other.fp_format()}) RNE ${value.term})', other)
}
