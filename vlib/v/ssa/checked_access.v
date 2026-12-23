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

// emit_checked_call_target validates the target of an indirect call against
// the function table main registers at startup, so a corrupted function
// pointer cannot jump into the middle of code or into data.
fn (mut b Builder) emit_checked_call_target(block BlockID, target ValueID) {
	if !b.checked_unsafe || b.in_checked_unsafe_runtime() {
		return
	}
	fn_id := b.fn_ids['cu_check_call_target'] or { return }
	target_type := b.resolve_type(flat.source_type_voidptr)
	arg := if b.value_type(target) == target_type {
		target
	} else {
		b.block_instr1(.bitcast, block, target_type, target)
	}
	fn_ref := b.m.add_value(.func_ref, b.void_type, 'cu_check_call_target', fn_id)
	b.m.add_instr(.call, block, b.void_type, [fn_ref, arg])
}

// emit_call_target_registration registers the address of every emitted V
// function at the start of main, then seals the table. It runs after all
// bodies are built, so the set of functions is final.
fn (mut b Builder) emit_call_target_registration() {
	if !b.checked_unsafe {
		return
	}
	main_id := b.fn_ids['main'] or { return }
	if main_id < 0 || main_id >= b.m.funcs.len || b.m.funcs[main_id].blocks.len == 0 {
		return
	}
	register_id := b.fn_ids['cu_call_target_register'] or { return }
	seal_id := b.fn_ids['cu_call_targets_seal'] or { return }
	entry := b.m.funcs[main_id].blocks[0]
	start := b.m.blocks[entry].instrs.len
	register_ref := b.m.add_value(.func_ref, b.void_type, 'cu_call_target_register', register_id)
	mut target_ids := []int{}
	mut chosen := []bool{len: b.m.funcs.len}
	for i, f in b.m.funcs {
		if f.is_c_extern || f.blocks.len == 0 {
			continue
		}
		target_ids << i
		chosen[i] = true
	}
	// A C function whose address the program takes can be an indirect call
	// target too, as in `release := FnRelease(C.free)`. Register only those:
	// registering every extern would force the linker to resolve symbols the
	// program never uses.
	for instr in b.m.instrs {
		for j, op in instr.operands {
			if instr.is_block_operand(j) || instr.is_definition_operand(j) {
				continue
			}
			val := b.m.values[op]
			if instr.op in [.call, .call_sret] && j == 0 {
				continue
			}
			if val.kind != .func_ref || val.index < 0 || val.index >= b.m.funcs.len
				|| !b.m.funcs[val.index].is_c_extern || chosen[val.index] {
				continue
			}
			target_ids << val.index
			chosen[val.index] = true
		}
	}
	for i in target_ids {
		target := b.m.add_value(.func_ref, b.void_type, b.m.funcs[i].name, i)
		b.m.add_instr(.call, entry, b.void_type, [register_ref, target])
	}
	seal_ref := b.m.add_value(.func_ref, b.void_type, 'cu_call_targets_seal', seal_id)
	b.m.add_instr(.call, entry, b.void_type, [seal_ref])
	if start == 0 {
		return
	}
	// The registrations were appended; move them before main's first statement
	// so no indirect call can run first.
	mut reordered := []ValueID{cap: b.m.blocks[entry].instrs.len}
	reordered << b.m.blocks[entry].instrs[start..]
	reordered << b.m.blocks[entry].instrs[..start]
	b.m.blocks[entry].instrs = reordered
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
		'read', 'recv', 'recvfrom' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[2], args[3], true)
			}
		}
		'write', 'send', 'sendto' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[2], args[3], false)
			}
		}
		'pread' {
			if args.len >= 5 {
				b.emit_c_buffer_check(args[2], args[3], true)
			}
		}
		'pwrite' {
			if args.len >= 5 {
				b.emit_c_buffer_check(args[2], args[3], false)
			}
		}
		'snprintf', 'vsnprintf' {
			if args.len >= 3 {
				b.emit_c_buffer_check(args[1], args[2], true)
			}
		}
		'strncpy' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[1], args[3], true)
			}
		}
		'fgets' {
			if args.len >= 3 {
				b.emit_c_buffer_check(args[1], args[2], true)
			}
		}
		'getcwd' {
			if args.len >= 3 {
				b.emit_c_buffer_check(args[1], args[2], true)
			}
		}
		'readlink' {
			if args.len >= 4 {
				b.emit_c_buffer_check(args[2], args[3], true)
			}
		}
		'fread', 'fwrite' {
			if args.len >= 5 {
				size := b.coerce_int_value(args[2], b.i64_type)
				count := b.coerce_int_value(args[3], b.i64_type)
				bytes := b.emit2(.mul, b.i64_type, size, count)
				b.emit_c_buffer_check(args[1], bytes, short == 'fread')
			}
		}
		else {}
	}
}
