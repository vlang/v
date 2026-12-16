module ssa

import v.flat
import v.types

// Keep registers at a conventional width and record the precise number of bits
// for values whose memory footprint is smaller than the register.
fn (mut b Builder) integer_carrier(name string) ?TypeID {
	if !flat.is_custom_integer_name(name) { return none }
	width := int(flat.integer_width(name))
	if width > 64 { return b.m.type_store.multi_integer_type(width, name[0] == `u`) }
	carrier := if width < 8 {
		8
	} else if width < 16 {
		16
	} else if width < 32 {
		32
	} else {
		64
	}
	if (width + 7) / 8 < carrier / 8 {
		return b.m.type_store.compact_integer_type(width, name[0] == `u`)
	}
	if name[0] == `u` { return b.m.type_store.get_uint(carrier) }
	return b.m.type_store.get_int(carrier)
}

fn (mut ts TypeStore) compact_integer_type(width int, unsigned bool) TypeID {
	key := if unsigned { 'compact_u${width}' } else { 'compact_i${width}' }
	if id := ts.cache[key] { return id }
	id := ts.register(Type{
		kind:         .int_t
		width:        if width < 32 { 32 } else { 64 }
		integer_bits: u16(width)
		is_unsigned:  unsigned
		alignment:    1
	})
	ts.has_compact_integers = true
	ts.cache[key] = id
	return id
}

fn (mut b Builder) narrow_integer(value ValueID, name_id u32) ValueID {
	if name_id == 0 || !flat.source_type_shape(name_id).has(.builtin_alias) { return value }
	name := flat.source_type_name(name_id)
	carrier := b.integer_carrier(name) or { return value }
	width := int(flat.integer_width(name))
	if width > 64 { return b.multi_convert(value, carrier, false) }
	mask := b.m.get_or_add_const(b.u64_type, ((u64(1) << width) - 1).str())
	word := b.coerce_int_value(value, b.u64_type)
	mut narrowed := b.emit2(.and_, b.u64_type, word, mask)
	if name[0] == `i` {
		sign := b.m.get_or_add_const(b.u64_type, (u64(1) << (width - 1)).str())
		narrowed = b.emit2(.sub, b.u64_type, b.emit2(.xor, b.u64_type, narrowed, sign), sign)
	}
	return b.coerce_int_value(narrowed, carrier)
}

fn (mut b Builder) integer_shift(op OpCode, left ValueID, right ValueID, name_id u32) ?ValueID {
	name := flat.source_type_name(name_id)
	carrier := b.integer_carrier(name) or { return none }
	width := int(flat.integer_width(name))
	count := b.coerce_int_value(right, b.u64_type)
	limit := b.m.get_or_add_const(b.u64_type, width.str())
	over := b.emit2(.uge, b.i1_type, count, limit)
	shift := b.emit3(.select, b.u64_type, over, limit, count)
	mut value := b.coerce_int_value(left, b.u64_type)
	if op == .lshr {
		mask := b.m.get_or_add_const(b.u64_type, ((u64(1) << width) - 1).str())
		value = b.emit2(.and_, b.u64_type, value, mask)
	}
	result := b.emit2(op, b.u64_type, value, shift)
	return b.narrow_integer(b.coerce_int_value(result, carrier), name_id)
}

// The checker need not retain an annotation for a temporary infix result.
// Reuse its resolved result type before the SSA carrier loses the precision.
fn (mut b Builder) narrow_integer_expr(id flat.NodeId, value ValueID) ValueID {
	if !b.is_int_type(b.value_type(value)) { return value }
	if !isnil(b.tc) {
		typ := b.tc.resolve_type(id)
		if types.is_custom_integer(typ) {
			return b.narrow_integer(value, types.unalias_type(typ).source_type_id())
		}
	}
	return b.narrow_integer(value, b.checked_expr_type_name(id))
}

// Split a non-power-of-two load or store before instruction selection. The
// supported native targets and wasm use little-endian memory. No access may
// touch the byte following the value, including at the end of an array.
fn (mut m Module) compact_integer_access(op OpCode, block BlockID, typ TypeID, operands []ValueID) ?ValueID {
	address := operands[operands.len - 1]
	mut scalar := typ
	if op == .store {
		ptr := m.type_store.types[m.values[address].typ]
		if ptr.kind != .ptr_t { return none }
		scalar = ptr.elem_type
	}
	t := m.type_store.types[scalar]
	if t.kind != .int_t || t.integer_bits == 0 { return none }
	width := int(t.integer_bits)
	bytes := (width + 7) / 8
	raw := m.type_store.get_uint(t.width)
	byte_ptr := m.type_store.get_ptr(m.type_store.get_uint(8))
	base := m.add_instr(.bitcast, block, byte_ptr, [address])
	mut word := ValueID(0)
	if op == .store {
		src := operands[0]
		src_type := m.type_store.types[m.values[src].typ]
		if src_type.kind != .int_t { return none }
		conv := if src_type.width > t.width {
			OpCode.trunc
		} else if src_type.width < t.width {
			if src_type.is_unsigned { OpCode.zext } else { OpCode.sext }
		} else {
			OpCode.bitcast
		}
		word = m.add_instr(conv, block, raw, [src])
		if width % 8 != 0 {
			mask := m.get_or_add_const(raw, ((u64(1) << width) - 1).str())
			word = m.add_instr(.and_, block, raw, [word, mask])
		}
	}
	mut last_store := ValueID(0)
	for offset := 0; offset < bytes; {
		remaining := bytes - offset
		size := if remaining >= 4 {
			4
		} else if remaining >= 2 {
			2
		} else {
			1
		}
		part := m.type_store.get_uint(size * 8)
		ptr := m.type_store.get_ptr(part)
		index := m.get_or_add_const(m.type_store.get_int(64), offset.str())
		pos := if offset == 0 {
			base
		} else {
			m.add_instr(.get_element_ptr, block, byte_ptr, [base, index])
		}
		slot := m.add_instr(.bitcast, block, ptr, [pos])
		shift := m.get_or_add_const(raw, (offset * 8).str())
		if op == .store {
			shifted := if offset == 0 {
				word
			} else {
				m.add_instr(.lshr, block, raw, [word, shift])
			}
			piece := m.add_instr(.trunc, block, part, [shifted])
			last_store = m.add_instr(.store, block, typ, [piece, slot])
		} else {
			piece := m.add_instr(.load, block, part, [slot])
			extended := m.add_instr(.zext, block, raw, [piece])
			if offset == 0 {
				word = extended
			} else {
				shifted := m.add_instr(.shl, block, raw, [extended, shift])
				word = m.add_instr(.or_, block, raw, [word, shifted])
			}
		}
		offset += size
	}
	if op == .store { return last_store }
	if width % 8 != 0 {
		mask := m.get_or_add_const(raw, ((u64(1) << width) - 1).str())
		word = m.add_instr(.and_, block, raw, [word, mask])
	}
	if !t.is_unsigned {
		sign := m.get_or_add_const(raw, (u64(1) << (width - 1)).str())
		biased := m.add_instr(.xor, block, raw, [word, sign])
		word = m.add_instr(.sub, block, raw, [biased, sign])
	}
	return m.add_instr(.bitcast, block, scalar, [word])
}

// Decimal conversion preserves the sign. Other bases display exactly the
// declared bits, including the sign bit, without register sign extension.
fn (mut b Builder) custom_integer_format(name string, node flat.Node) ?ValueID {
	typ := name.all_before('__')
	method := name.all_after('__')
	if !flat.is_custom_integer_name(typ) || method !in ['hex', 'bin', 'str_base', 'str'] {
		return none
	}
	width := int(flat.integer_width(typ))
	if width > 64 { return b.multi_format(node, method, width, typ[0] == `i`) }
	if method == 'str' || node.children_count != (if method == 'str_base' { 3 } else { 2 }) {
		return none
	}
	value := b.coerce_int_value(b.build_expr(b.a.child(&node, 1)), b.i64_type)
	mut base := b.m.get_or_add_const(b.i64_type, if method == 'hex' { '16' } else { '2' })
	if method == 'str_base' {
		base = b.coerce_int_value(b.build_expr(b.a.child(&node, 2)), b.i64_type)
		two := b.m.get_or_add_const(b.i64_type, '2')
		limit := b.m.get_or_add_const(b.i64_type, '34')
		valid := b.emit2(.ule, b.i1_type, b.emit2(.sub, b.i64_type, base, two), limit)
		ready := b.m.add_block(b.cur_func, 'integer_format')
		invalid := b.m.add_block(b.cur_func, 'invalid_base')
		b.emit3(.br, b.void_type, valid, ValueID(ready), ValueID(invalid))
		b.cur_block = invalid
		message := b.m.add_value(.string_literal, b.str_type, 'invalid integer base', 0)
		b.emit_runtime_call('panic', b.void_type, [message])
		b.emit0(.unreachable, b.void_type)
		b.cur_block = ready
	}
	mask := b.m.get_or_add_const(b.i64_type, ((u64(1) << width) - 1).str())
	bits := b.emit2(.and_, b.i64_type, value, mask)
	ten := b.m.get_or_add_const(b.i64_type, '10')
	decimal := b.emit2(.eq, b.i1_type, base, ten)
	number := b.emit3(.select, b.i64_type, decimal, value, bits)
	return b.emit_runtime_call('strconv__format_int', b.str_type, [number, base])
}
