module ssa

import v.flat
import v.types

// Keep the ABI at a conventional byte width. Computations are narrowed at
// expression boundaries, including before a signed result is widened again.
fn (mut b Builder) integer_carrier(name string) ?TypeID {
	if !flat.is_custom_integer_name(name) { return none }
	width := int(flat.integer_width(name))
	if width > 64 { return none }
	carrier := if width < 8 {
		8
	} else if width < 16 {
		16
	} else if width < 32 {
		32
	} else {
		64
	}
	if name[0] == `u` { return b.m.type_store.get_uint(carrier) }
	return b.m.type_store.get_int(carrier)
}

fn (mut b Builder) narrow_integer(value ValueID, name_id u32) ValueID {
	if name_id == 0 || !flat.source_type_shape(name_id).has(.builtin_alias) { return value }
	name := flat.source_type_name(name_id)
	carrier := b.integer_carrier(name) or { return value }
	width := int(flat.integer_width(name))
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
