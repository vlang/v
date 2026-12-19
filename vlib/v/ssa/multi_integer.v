module ssa

import v.flat
import v.types
import v.util

// The native ABIs pass aggregates by value. Give each width a distinct type
// with its exact byte size, so arrays and embedded fields use the same stride.
fn (mut ts TypeStore) multi_integer_type(width int, unsigned bool) TypeID {
	key := if unsigned { 'multi_u${width}' } else { 'multi_i${width}' }
	if id := ts.cache[key] { return id }
	size := (width + 7) / 8
	id := ts.register(Type{
		kind:         .struct_t
		size:         size
		alignment:    if size % 8 == 0 { 8 } else { 1 }
		integer_bits: u16(width)
		is_unsigned:  unsigned
	})
	ts.cache[key] = id
	return id
}

@[inline]
fn (b &Builder) is_multi_type(typ TypeID) bool {
	return typ > 0 && typ < b.m.type_store.types.len && b.m.type_store.types[typ].integer_bits > 64
}

fn (mut b Builder) multi_expr_type(id flat.NodeId) TypeID {
	if int(id) < 0 { return 0 }
	node := b.a.node(id)
	if node.kind == .cast_expr {
		name := flat.source_type_name(node.source_value_id())
		if flat.is_custom_integer_name(name) && flat.integer_width(name) > 64 {
			return b.resolve_type(node.source_value_id())
		}
	}
	if !isnil(b.tc) {
		typ := types.unalias_type(b.tc.resolve_type(id))
		if typ is types.Primitive && typ.is_custom_integer() && typ.size > 64 {
			return b.ssa_type_from_checker_type(typ)
		}
	}
	name_id := b.checked_expr_type_name(id)
	name := flat.source_type_name(name_id)
	if flat.is_custom_integer_name(name) && flat.integer_width(name) > 64 {
		return b.resolve_type(name_id)
	}
	return 0
}

fn (mut b Builder) multi_int(n int) ValueID {
	return b.m.get_or_add_const(b.i64_type, n.str())
}

fn (mut b Builder) multi_bool(flag bool) ValueID {
	return b.m.get_or_add_const(b.i1_type, if flag { '1' } else { '0' })
}

fn (mut b Builder) multi_slot(typ TypeID) ValueID {
	return b.emit0(.alloca, b.m.type_store.get_ptr(typ))
}

// The runtime may consume scratch operands during division or formatting.
fn (mut b Builder) multi_copy(value ValueID) ValueID {
	slot := b.multi_slot(b.value_type(value))
	b.emit2(.store, b.void_type, value, slot)
	return slot
}

fn (mut b Builder) multi_literal(text string, typ TypeID) ValueID {
	t := b.m.type_store.types[typ]
	width := int(t.integer_bits)
	limbs := util.integer_bits(text, width, !t.is_unsigned) or {
		panic('ssa: invalid literal `${text}` for ${width}-bit integer')
	}
	slot := b.multi_slot(typ)
	ptr := b.m.type_store.get_ptr(b.u8_type)
	data := b.emit1(.bitcast, ptr, slot)
	zero := b.multi_int(0)
	b.emit_runtime_call('memset', ptr, [data, zero, b.multi_int(t.size)])
	for i, limb in limbs {
		if limb == 0 { continue }
		mut offset := i * 8
		mut rest := limb
		mut remaining := if t.size - offset < 8 { t.size - offset } else { 8 }
		for remaining > 0 {
			size := if remaining >= 8 {
				8
			} else if remaining >= 4 {
				4
			} else if remaining >= 2 {
				2
			} else {
				1
			}
			part := b.m.type_store.get_uint(size * 8)
			pos := b.emit2(.get_element_ptr, ptr, data, b.multi_int(offset))
			dest := b.emit1(.bitcast, b.m.type_store.get_ptr(part), pos)
			mask := ~u64(0) >> (64 - size * 8)
			b.emit2(.store, b.void_type, b.m.get_or_add_const(part, (rest & mask).str()), dest)
			offset += size
			remaining -= size
			if remaining > 0 { rest >>= size * 8 }
		}
	}
	return b.emit1(.load, typ, slot)
}

fn (mut b Builder) multi_convert(value ValueID, target TypeID, signed128 bool) ValueID {
	from := b.value_type(value)
	if from == target { return value }
	if b.is_multi_type(from) && b.is_int_type(target) {
		slot := b.multi_copy(value)
		ptr := b.emit1(.bitcast, b.m.type_store.get_ptr(b.u64_type), slot)
		return b.coerce_int_value(b.emit1(.load, b.u64_type, ptr), target)
	}
	mut src := value
	mut width := 64
	mut signed := !b.is_unsigned_type(from)
	if b.is_multi_type(from) {
		t := b.m.type_store.types[from]
		width = int(t.integer_bits)
		signed = !t.is_unsigned
	} else if from == b.wide_integer_type() {
		width = 128
		signed = signed128
	} else if b.is_int_type(from) {
		src = b.coerce_int_value(value, b.i64_type)
	} else {
		return value
	}
	bits := if target == b.wide_integer_type() {
		128
	} else {
		int(b.m.type_store.types[target].integer_bits)
	}
	if bits == 0 { return value }
	dst := b.multi_slot(target)
	b.emit_runtime_call('v3_multi_cast', b.void_type, [dst, b.multi_int(bits), b.multi_copy(src),
		b.multi_int(width), b.multi_bool(signed)])
	return b.emit1(.load, target, dst)
}

fn (mut b Builder) multi_operand(id flat.NodeId, typ TypeID) ValueID {
	if text := b.wide_integer_literal_value(id) {
		return b.multi_literal(text, typ)
	}
	return b.multi_convert(b.build_expr(id), typ, b.is_signed_wide_integer_expr(id))
}

fn (mut b Builder) multi_infix(id flat.NodeId, node flat.Node) ?ValueID {
	if node.children_count != 2 || node.value_text() == 'push' || node.op !in [.plus, .minus, .mul,
		.div, .mod, .amp, .pipe, .xor, .left_shift, .right_shift, .right_shift_unsigned, .eq, .ne,
		.lt, .le, .gt, .ge] {
		return none
	}
	lid := b.a.child(&node, 0)
	rid := b.a.child(&node, 1)
	lt := b.multi_expr_type(lid)
	shift := node.op in [.left_shift, .right_shift, .right_shift_unsigned]
	if shift && lt == 0 { return none }
	rt := if shift { TypeID(0) } else { b.multi_expr_type(rid) }
	if lt == 0 && rt == 0 { return none }
	mut typ := if shift { lt } else { b.multi_expr_type(id) }
	if typ == 0 {
		typ = if b.m.type_store.types[lt].integer_bits >= b.m.type_store.types[rt].integer_bits {
			lt
		} else {
			rt
		}
	}
	standard_wider := !shift && b.m.type_store.types[typ].integer_bits < 128
		&& (b.is_wide_integer_expr(lid) || b.is_wide_integer_expr(rid))
	if standard_wider {
		signed := b.is_signed_wide_integer_expr(lid) || b.is_signed_wide_integer_expr(rid)
		typ = b.m.type_store.multi_integer_type(128, !signed)
	}
	left := b.multi_operand(lid, typ)
	right := if shift { b.build_expr(rid) } else { b.multi_operand(rid, typ) }
	if node.op in [.eq, .ne, .lt, .le, .gt, .ge] {
		// After extension both values have the same size, but an unsigned high
		// bit must never be treated as a sign bit, even at the maximum width.
		return b.multi_compare(node.op, left, right, typ, b.multi_operand_signed(lid, typ),
			b.multi_operand_signed(rid, typ))
	}
	result := b.multi_operation(node.op, left, right, typ)
	if standard_wider && b.is_multi_type(b.value_type(result)) {
		return b.multi_convert(result, b.wide_integer_type(), false)
	}
	return result
}

fn (b &Builder) multi_operand_signed(id flat.NodeId, typ TypeID) bool {
	if !isnil(b.tc) && !b.is_integer_literal_expr(id) {
		_, signed := types.integer_precision(b.tc.resolve_type(id)) or {
			return !b.m.type_store.types[typ].is_unsigned
		}
		return signed
	}
	return !b.m.type_store.types[typ].is_unsigned
}

fn (mut b Builder) multi_compare(op flat.Op, left ValueID, right ValueID, typ TypeID, signed_left bool, signed_right bool) ValueID {
	bits := b.multi_int(int(b.m.type_store.types[typ].integer_bits))
	native_int := b.resolve_type(flat.source_type_int)
	cmp := b.emit_runtime_call('v3_multi_compare', native_int, [b.multi_copy(left),
		b.multi_copy(right), bits, b.multi_bool(signed_left), b.multi_bool(signed_right)])
	code := match op {
		.eq { OpCode.eq }
		.ne { OpCode.ne }
		.lt { OpCode.lt }
		.le { OpCode.le }
		.gt { OpCode.gt }
		else { OpCode.ge }
	}
	return b.emit2(code, b.i1_type, cmp, b.m.get_or_add_const(native_int, '0'))
}

fn (mut b Builder) multi_shift_count(value ValueID) ValueID {
	typ := b.value_type(value)
	if b.is_multi_type(typ) || typ == b.wide_integer_type() {
		width := if typ == b.wide_integer_type() {
			128
		} else {
			int(b.m.type_store.types[typ].integer_bits)
		}
		count := b.emit_runtime_call('v3_multi_count', b.resolve_type(flat.source_type_int),
			[b.multi_copy(value), b.multi_int(width)])
		return b.coerce_int_value(count, b.i64_type)
	}
	return b.coerce_int_value(value, b.i64_type)
}

fn (mut b Builder) multi_operation(op flat.Op, left ValueID, right ValueID, typ TypeID) ValueID {
	t := b.m.type_store.types[typ]
	bits := b.multi_int(int(t.integer_bits))
	signed := b.multi_bool(!t.is_unsigned)
	a := b.multi_copy(left)
	if op in [.left_shift, .right_shift, .right_shift_unsigned, .left_shift_assign,
		.right_shift_assign, .right_shift_unsigned_assign] {
		logical := op in [.right_shift_unsigned, .right_shift_unsigned_assign]
		leftward := op in [.left_shift, .left_shift_assign]
		arithmetic := !leftward && !logical && !t.is_unsigned
		result := if op == .right_shift_unsigned {
			b.m.type_store.multi_integer_type(int(t.integer_bits), true)
		} else {
			typ
		}
		dst := b.multi_slot(result)
		amount := b.multi_shift_count(right)
		b.emit_runtime_call('v3_multi_shift', b.void_type, [dst, a, bits, amount,
			b.multi_bool(leftward), b.multi_bool(arithmetic)])
		return b.emit1(.load, result, dst)
	}
	rhs := b.multi_copy(b.multi_convert(right, typ, false))
	dst := b.multi_slot(typ)
	match op {
		.mul, .mul_assign {
			b.emit_runtime_call('v3_multi_multiply', b.void_type, [dst, a, rhs, bits])
		}
		.div, .div_assign, .mod, .mod_assign {
			rem := b.multi_bool(op in [.mod, .mod_assign])
			b.emit_runtime_call('v3_multi_divide', b.void_type, [dst, a, rhs, bits, signed, rem])
		}
		else {
			symbol := match op {
				.plus, .plus_assign { `+` }
				.minus, .minus_assign { `-` }
				.amp, .amp_assign { `&` }
				.pipe, .pipe_assign { `|` }
				.xor, .xor_assign { `^` }
				else { panic('ssa: unsupported multiword operation ${op}') }
			}
			b.emit_runtime_call('v3_multi_binary', b.void_type, [dst, a, rhs, bits,
				b.multi_int(int(symbol))])
		}
	}
	return b.emit1(.load, typ, dst)
}

fn (mut b Builder) multi_format(node flat.Node, method string, bits int, signed bool) ValueID {
	value := b.build_expr(b.a.child(&node, 1))
	base := match method {
		'hex' { b.multi_int(16) }
		'bin' { b.multi_int(2) }
		'str_base' { b.coerce_int_value(b.build_expr(b.a.child(&node, 2)), b.i64_type) }
		else { b.multi_int(10) }
	}
	return b.emit_runtime_call('v3_multi_format', b.str_type, [b.multi_copy(value), b.multi_int(bits),
		b.multi_bool(signed), base])
}
