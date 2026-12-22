module ssa

import v.flat

// emit_checked_index validates `index` for `base[index]`, where an element is
// `elem_size` bytes, against the checked allocator's live-range registry, and
// returns the index unchanged in its original type. The registry check anchors
// at `base`, so an index that walks out of one object into another is rejected.
// Without checked-unsafe mode, or when the runtime helper is not available, the
// index is returned unchanged.
fn (mut b Builder) emit_checked_index(base ValueID, index ValueID, elem_size int) ValueID {
	if !b.checked_unsafe || elem_size <= 0 || b.in_checked_unsafe_runtime() {
		return index
	}
	fn_id := b.fn_ids['cu_checked_index'] or { return index }
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	base_ptr := if b.value_type(base) == ptr_i8 {
		base
	} else {
		b.emit1(.bitcast, ptr_i8, base)
	}
	index64 := b.coerce_int_value(index, b.i64_type)
	size := b.m.get_or_add_const(b.i64_type, '${elem_size}')
	fn_ref := b.m.add_value(.func_ref, b.i64_type, 'cu_checked_index', fn_id)
	checked := b.emit4(.call, b.i64_type, fn_ref, base_ptr, index64, size)
	return b.coerce_int_value(checked, b.value_type(index))
}

// emit_checked_deref validates that a full `elem_type` value at `ptr` lies in
// the tracked allocation. It returns nothing and keeps `ptr` as the address.
fn (mut b Builder) emit_checked_deref(ptr ValueID, elem_type TypeID) {
	elem_size := b.m.type_size(elem_type)
	if elem_size <= 0 {
		return
	}
	zero := b.m.get_or_add_const(b.i64_type, '0')
	b.emit_checked_index(ptr, zero, elem_size)
}

// pointer_index_addr computes the address of `base[index]` for a pointer base.
// The index is validated against the checked registry before it is scaled, so
// both the read and the lvalue path share the same check.
fn (mut b Builder) pointer_index_addr(base ValueID, base_typ TypeID, index ValueID, elem_type TypeID) ValueID {
	elem_size := b.m.type_size(elem_type)
	checked_index := b.emit_checked_index(base, index, elem_size)
	offset := if elem_size > 1 {
		elem_size_const := b.m.get_or_add_const(b.i64_type, '${elem_size}')
		b.emit2(.mul, b.i64_type, checked_index, elem_size_const)
	} else {
		checked_index
	}
	return b.emit2(.add, base_typ, base, offset)
}

// in_checked_unsafe_runtime reports whether the function being built belongs to
// the checked allocator or registry. Their pointer accesses must stay plain:
// the registry lock is not recursive, so instrumenting them would deadlock.
fn (b &Builder) in_checked_unsafe_runtime() bool {
	if b.cur_func < 0 || b.cur_func >= b.m.funcs.len {
		return false
	}
	return b.m.funcs[b.cur_func].name.starts_with('cu_')
}

// emit_c_buffer_check validates `size` bytes at `ptr` against the tracked
// allocation before a C call reads or writes them. A constant zero size is
// skipped: C allows a null pointer when the length is zero.
fn (mut b Builder) emit_c_buffer_check(ptr ValueID, size ValueID, write bool) {
	if b.m.values[size].kind == .constant && b.m.values[size].name == '0' {
		return
	}
	name := if write { 'cu_check_write' } else { 'cu_check_read' }
	fn_id := b.fn_ids[name] or { return }
	ptr_type := b.resolve_type(flat.source_type_voidptr)
	base := if b.value_type(ptr) == ptr_type {
		ptr
	} else {
		b.emit1(.bitcast, ptr_type, ptr)
	}
	int_type := b.resolve_type(flat.source_type_int)
	len := b.coerce_int_value(size, int_type)
	fn_ref := b.m.add_value(.func_ref, b.void_type, name, fn_id)
	b.emit3(.call, b.void_type, fn_ref, base, len)
}

// emit_c_call_buffer_checks validates the buffer arguments of the C library
// calls whose size argument SSA knows, before the call runs. Unknown calls,
// and the checked runtime itself, are left alone.
fn (mut b Builder) emit_c_call_buffer_checks(name string, args []ValueID) {
	if !b.checked_unsafe || b.in_checked_unsafe_runtime() {
		return
	}
	short := if name.starts_with('C.') { name[2..] } else { name }
	match short {
		'memcpy', 'memmove' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[1], args[3], true)
				b.emit_c_buffer_check(args[2], args[3], false)
			}
		}
		'memset' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[1], args[3], true)
			}
		}
		'memcmp' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[1], args[3], false)
				b.emit_c_buffer_check(args[2], args[3], false)
			}
		}
		'read' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[2], args[3], true)
			}
		}
		'write' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[2], args[3], false)
			}
		}
		else {}
	}
}
