module eval

import math.big
import v.flat
import v.util

// Packed storage is always a byte buffer. Only an extracted wide element
// needs a multiword evaluator value.
struct WideInteger {
	typ    u32
	number big.Integer
}

fn (e &Eval) new_packed_array(typ u32, info flat.PackedArray) !ArrayValue {
	if e.comptime_mode && u64(info.bytes) > e.comptime_limit {
		return error('vmeta: fixed-array allocation exceeds compile-time evaluation limit (${e.comptime_limit})')
	}
	return ArrayValue{
		elem_type_name: info.elem
		is_fixed:       true
		packed_type:    typ
		packed_data:    []u8{len: info.bytes}
		native_len:     info.len
	}
}

fn (arr ArrayValue) packed_get(index int) Value {
	name := flat.source_type_name(arr.elem_type_name)
	width := int(flat.integer_width(name))
	mut bytes := []u8{len: (width + 7) / 8}
	for bit in 0 .. width {
		pos := index * width + bit
		bytes[bytes.len - 1 - bit / 8] |= ((arr.packed_data[pos / 8] >> (pos & 7)) & 1) << (bit & 7)
	}
	if width > 64 { return wide_value(arr.elem_type_name, big.integer_from_bytes(bytes)) }
	mut x := u64(0)
	for byte in bytes { x = (x << 8) | byte }
	if name[0] == `i` {
		sign := u64(1) << (width - 1)
		x = (x ^ sign) - sign
	}
	return Value(i64(x))
}

fn (e &Eval) packed_set(mut arr ArrayValue, index int, value Value) ! {
	width := int(flat.integer_width(flat.source_type_name(arr.elem_type_name)))
	mut data := []u8{len: (width + 7) / 8}
	if width > 64 {
		raw, _ := wide_unsigned(wide_number(value)!, width).bytes()
		for i, byte in raw { data[raw.len - 1 - i] = byte }
	} else {
		x := u64(e.value_as_int(value)!)
		for i in 0 .. data.len { data[i] = u8(x >> (8 * i)) }
	}
	for bit in 0 .. width {
		pos := index * width + bit
		mask := u8(1 << (pos & 7))
		arr.packed_data[pos / 8] = (arr.packed_data[pos / 8] & ~mask) |
			(((data[bit / 8] >> (bit & 7)) & 1) << (pos & 7))
	}
}

fn wide_number(value Value) !big.Integer {
	if value is WideInteger { return value.number }
	if value is i64 { return big.integer_from_i64(value) }
	return error('v.eval: expected integer operand')
}

fn wide_unsigned(x big.Integer, bits int) big.Integer {
	return x.mod_euclid(big.integer_from_int(1).left_shift(u32(bits)))
}

fn wide_value(typ u32, number big.Integer) Value {
	name := flat.source_type_name(typ)
	bits := int(flat.integer_width(name))
	mut result := wide_unsigned(number, bits)
	if name[0] == `i` && result.bit_len() == bits {
		result = result - big.integer_from_int(1).left_shift(u32(bits))
	}
	return Value(WideInteger{typ, result})
}

fn (w WideInteger) low_word() i64 {
	data, _ := wide_unsigned(w.number, 64).bytes()
	mut n := u64(0)
	for byte in data { n = (n << 8) | byte }
	return i64(n)
}

fn (e &Eval) wide_literal(node &flat.Node) ?Value {
	typ := node.source_value_id()
	name := flat.source_type_name(typ)
	if !flat.is_custom_integer_name(name) || flat.integer_width(name) <= 64 { return none }
	mut child := e.child_node(node, 0)
	negative := child.kind == .prefix && child.op == .minus
	if negative { child = e.child_node(child, 0) }
	if child.kind != .int_literal { return none }
	text := if negative { '-' + child.value } else { child.value }
	limbs := util.integer_bits(text, int(flat.integer_width(name)), name[0] == `i`)?
	mut bytes := []u8{len: limbs.len * 8}
	for i, limb in limbs {
		for j in 0 .. 8 { bytes[bytes.len - 1 - i * 8 - j] = u8(limb >> (8 * j)) }
	}
	return wide_value(typ, big.integer_from_bytes(bytes))
}

fn wide_infix(op flat.Op, left Value, right Value) !Value {
	mut typ := if left is WideInteger { left.typ } else { u32(0) }
	if right is WideInteger && (typ == 0 || (op !in [.left_shift, .right_shift, .right_shift_unsigned]
		&& flat.integer_width(flat.source_type_name(right.typ)) > flat.integer_width(flat.source_type_name(typ)))) {
		typ = right.typ
	}
	bits := int(flat.integer_width(flat.source_type_name(typ)))
	a := wide_number(left)!
	b := wide_number(right)!
	zero := big.integer_from_int(0)
	if op in [.div, .mod] && b == zero { return error('v.eval: division by zero') }
	match op {
		.eq { return Value(a == b) }
		.ne { return Value(a != b) }
		.lt { return Value(a < b) }
		.le { return Value(a <= b) }
		.gt { return Value(a > b) }
		.ge { return Value(a >= b) }
		.left_shift, .right_shift, .right_shift_unsigned {
			count := if b < zero || b >= big.integer_from_int(bits) {
				u32(bits)
			} else {
				u32(b.int())
			}
			if op == .left_shift { return wide_value(typ, a.left_shift(count)) }
			if op == .right_shift_unsigned {
				return wide_value(flat.source_type_id('u${bits}'), wide_unsigned(a, bits).right_shift(count))
			}
			if a < zero {
				one := big.integer_from_int(1)
				return wide_value(typ, zero - one - (zero - one - a).right_shift(count))
			}
			return wide_value(typ, a.right_shift(count))
		}
		else {}
	}
	result := match op {
		.plus { a + b }
		.minus { a - b }
		.mul { a * b }
		.div { a / b }
		.mod { a % b }
		.amp { wide_unsigned(a, bits).bitwise_and(wide_unsigned(b, bits)) }
		.pipe { wide_unsigned(a, bits).bitwise_or(wide_unsigned(b, bits)) }
		.xor { wide_unsigned(a, bits).bitwise_xor(wide_unsigned(b, bits)) }
		else { return error('v.eval: unsupported wide operator ${op}') }
	}
	return wide_value(typ, result)
}
