module ssa

import v.flat
import v.types

// Keep the bytes inline in records and on the stack. A scalar SSA type
// would introduce alignment padding and could truncate the last byte.
fn (mut ts TypeStore) packed_array_type(size int) TypeID {
	key := 'packed_bytes_${size}'
	if id := ts.cache[key] { return id }
	id := ts.register(Type{
		kind:      .struct_t
		size:      size
		alignment: 1
	})
	ts.cache[key] = id
	return id
}

fn (b &Builder) packed_array_info(id flat.NodeId) ?flat.PackedArray {
	if !b.has_packed_arrays { return none }
	name := ssa_pointer_base_source_type(b.checked_expr_type_name(id))
	if info := flat.packed_array(name) { return info }
	if !isnil(b.tc) {
		typ := types.unalias_type(b.tc.resolve_type(id))
		if typ is types.ArrayFixed && typ.is_packed {
			return flat.packed_array(typ.source_type_id())
		}
	}
	return none
}

fn (mut b Builder) packed_zero_slot(typ TypeID) ValueID {
	slot := b.multi_slot(typ)
	ptr := b.m.type_store.get_ptr(b.u8_type)
	data := b.emit1(.bitcast, ptr, slot)
	b.emit_runtime_call('memset', ptr, [data, b.multi_int(0), b.multi_int(b.m.type_size(typ))])
	return slot
}

fn (mut b Builder) packed_read(info flat.PackedArray, base ValueID, bit ValueID) ValueID {
	typ := b.resolve_type(info.elem)
	// A temporary scalar may occupy more bytes than its significant bits.
	// Clear those high bytes before sign extension.
	slot := b.packed_zero_slot(typ)
	b.emit_runtime_call('v3_packed_copy', b.void_type, [slot, b.multi_int(0), base, bit,
		b.multi_int(info.bits)])
	raw := b.emit1(.load, typ, slot)
	return b.narrow_integer(raw, info.elem)
}

// Evaluate the base and index once for both the read and write of an update.
fn (mut b Builder) packed_access(id flat.NodeId, op flat.Op, rhs flat.NodeId) ?ValueID {
	node := b.a.nodes[int(id)]
	if node.kind != .index || node.children_count < 2 { return none }
	base_id := b.a.child(&node, 0)
	info := b.packed_array_info(base_id)?
	base := b.build_lvalue_addr(base_id)
	index := b.coerce_int_value(b.build_index_operand(base_id, b.a.child(&node, 1)), b.i64_type)
	bit := if !b.bounds_checks && b.unsafe_depth == 0 && !node.is_in_range_index() {
		b.emit_runtime_call('v3_packed_offset', b.i64_type, [index, b.multi_int(info.len),
			b.multi_int(info.bits)])
	} else {
		if b.index_needs_bounds_check(&node) {
			b.emit_index_bounds_check(index, b.multi_int(info.len), .fixed_array)
		}
		b.emit2(.mul, b.i64_type, index, b.multi_int(info.bits))
	}
	if op == .assign && rhs == flat.empty_node { return b.packed_read(info, base, bit) }
	typ := b.resolve_type(info.elem)
	mut current := ValueID(0)
	if op != .assign { current = b.packed_read(info, base, bit) }
	inc := op in [.inc, .dec]
	value := if inc {
		b.multi_int(1)
	} else if b.is_multi_type(typ) && op == .assign {
		b.multi_operand(rhs, typ)
	} else {
		b.build_expr(rhs)
	}
	operation := match op {
		.inc { flat.Op.plus_assign }
		.dec { flat.Op.minus_assign }
		else { op }
	}
	result := if op == .assign {
		b.coerce_value_for_type(value, typ)
	} else {
		b.build_compound_assign_value(operation, current, value, id, rhs, info.elem)
	}
	slot := b.multi_copy(b.coerce_value_for_type(result, typ))
	b.emit_runtime_call('v3_packed_copy', b.void_type, [base, bit, slot, b.multi_int(0),
		b.multi_int(info.bits)])
	return if inc { current } else { result }
}
