module driver

import v.flat
import v.util

// The compatibility backend accepts only self-contained println arguments.
// Keep the type alongside an expression so each operation wraps at its own width.
struct JsInteger {
	code   string
	width  int
	signed bool
}

fn js_integer_wrap(value string, width int, signed bool) JsInteger {
	method := if signed { 'asIntN' } else { 'asUintN' }
	return JsInteger{
		code:   'BigInt.${method}(${width}, ${value})'
		width:  width
		signed: signed
	}
}

fn js_integer_literal(text string, width int, signed bool) ?JsInteger {
	limbs := util.integer_bits(text, width, signed)?
	mut words := []string{cap: limbs.len}
	for i := limbs.len - 1; i >= 0; i-- {
		words << limbs[i].hex_full()
	}
	return js_integer_wrap('0x' + words.join('') + 'n', width, signed)
}

fn js_integer_expr(a &flat.FlatAst, node &flat.Node) ?JsInteger {
	if node.kind == .paren && node.children_count == 1 {
		return js_integer_expr(a, a.child_node(node, 0))
	}
	if node.kind == .cast_expr && node.children_count == 1 {
		name := node.value_text()
		if !flat.is_custom_integer_name(name) || name[0] == `$` { return none }
		width := int(flat.integer_width(name))
		signed := name[0] == `i`
		operand := a.child_node(node, 0)
		if operand.kind == .int_literal {
			return js_integer_literal(operand.value, width, signed)
		}
		if operand.kind == .prefix && operand.op == .minus && operand.children_count == 1
			&& a.child_node(operand, 0).kind == .int_literal {
			return js_integer_literal('-' + a.child_node(operand, 0).value, width, signed)
		}
		arg := js_integer_expr(a, operand)?
		return js_integer_wrap(arg.code, width, signed)
	}
	if node.kind == .prefix && node.children_count == 1 && node.op in [.minus, .bit_not] {
		arg := js_integer_expr(a, a.child_node(node, 0))?
		op := if node.op == .minus { '-' } else { '~' }
		return js_integer_wrap(op + arg.code, arg.width, arg.signed)
	}
	if node.kind != .infix || node.children_count != 2 { return none }
	left := js_integer_expr(a, a.child_node(node, 0))?
	operand := a.child_node(node, 1)
	shift := node.op in [.left_shift, .right_shift, .right_shift_unsigned]
	right := if operand.kind == .int_literal {
		if shift {
			js_integer_literal(operand.value, 64, false)?
		} else {
			js_integer_literal(operand.value, left.width, left.signed)?
		}
	} else {
		js_integer_expr(a, operand)?
	}
	if !shift && (left.width != right.width || left.signed != right.signed) { return none }
	op := match node.op {
		.plus { '+' }
		.minus { '-' }
		.mul { '*' }
		.div { '/' }
		.mod { '%' }
		.pipe { '|' }
		.amp { '&' }
		.xor { '^' }
		.left_shift { '<<' }
		.right_shift, .right_shift_unsigned { '>>' }
		else { return none }
	}
	unsigned_shift := node.op == .right_shift_unsigned
	lhs := if unsigned_shift {
		js_integer_wrap(left.code, left.width, false).code
	} else {
		left.code
	}
	// Bounding a shift avoids creating a huge intermediate BigInt.
	rhs := if shift {
		'((n) => n < 0n || n >= ${left.width}n ? ${left.width}n : n)(${right.code})'
	} else {
		right.code
	}
	return js_integer_wrap('(${lhs} ${op} ${rhs})', left.width, left.signed && !unsigned_shift)
}

// Report types that need backend-specific storage support before lowering.
fn unsupported_integer_width(node &flat.Node) ?string {
	id := if node.kind in [.cast_expr, .sizeof_expr] { node.source_value_id() } else { node.typ }
	if id != 0 && flat.source_type_shape(id).has(.builtin_alias) {
		name := flat.source_type_name(id)
		if flat.packed_element(name) != '' || (flat.is_custom_integer_name(name) && flat.integer_width(name) > 64) {
			return name
		}
	}
	return none
}
