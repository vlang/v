module device

// The instruction slice is shared with the rest of the body worker.
// A failed emission must never overwrite the next function.
struct ArrayCode {
mut:
	code   []u32
	pc     u32
	limit  u32
	err    u32
	relocs u32
}

const push = u32(0xf81f0fe0)
const pop = u32(0xf84107e0)
const call_malloc = u32(0xff000003)

@[noinline]
fn put(mut a ArrayCode, instruction u32) {
	if a.pc >= a.limit {
		a.err = 11
		return
	}
	a.code[a.pc] = instruction
	a.pc++
}

fn load_count(mut a ArrayCode, reg u32, count u32) {
	put(mut a, 0x52800000 | ((count & 65535) << 5) | reg)
	if count > 65535 { put(mut a, 0x72a00000 | ((count >> 16) << 5) | reg) }
}

fn array_alloc(mut a ArrayCode, size u32) {
	if size != 0 { load_count(mut a, 0, size) }
	put(mut a, call_malloc)
	a.relocs++
}

// The array pointer and current index share one stack slot so nested fills
// and calls in an initializer can use all scratch registers.
fn begin_fill(mut a ArrayCode, count u32) u32 {
	if count != 0 {
		load_count(mut a, 0, count)
	} else {
		put(mut a, 0xd35ffc01) // lsr x1, x0, #31
		put(mut a, 0xb4000041) // require a nonnegative 31-bit row count
		put(mut a, 0xd4200020)
	}
	put(mut a, push)
	put(mut a, 0x91000400) // include the length slot
	put(mut a, 0xd37df000) // lsl x0, x0, #3
	array_alloc(mut a, 0)
	put(mut a, pop | 1)
	put(mut a, 0xf9000001) // str x1, [x0]
	put(mut a, 0xa9bf7fe0) // stp x0, xzr, [sp, #-16]!
	if count == 0 { put(mut a, 0xb4000001) } // cbz x1, done
	return a.pc
}

fn end_fill(mut a ArrayCode, loop u32, t u32) {
	put(mut a, 0xa9400be1) // ldp x1, x2, [sp]
	if fixed_i32(t) {
		put(mut a, 0x8b020823) // add x3, x1, x2, lsl #2
		put(mut a, 0xb9000860) // str w0, [x3, #8]
	} else {
		put(mut a, 0x8b020c23)
		put(mut a, 0xf9000460)
	}
	put(mut a, 0x91000442) // add x2, x2, #1
	put(mut a, 0xf90007e2)
	put(mut a, 0xf9400023) // ldr x3, [x1]
	put(mut a, 0xeb03005f) // cmp x2, x3
	if a.err != 0 || loop == 0 || a.pc - loop + 2 >= (1 << 18) {
		a.err = 11
		return
	}
	put(mut a, 0x54000003 | (((loop - a.pc) & 0x7ffff) << 5)) // b.lo loop
	if fixed_length(t) == 0 {
		a.code[loop - 1] |= (a.pc - loop + 1) << 5
	}
	put(mut a, pop)
}

fn zero_row(mut a ArrayCode, row u32, strings bool) {
	count := fixed_length(row)
	words := fixed_i32(row)
	mut stride := u32(8)
	if words { stride = 4 }
	mut size := 8 + count * stride
	if sum_array(row) { size += 16 }
	array_alloc(mut a, size)
	load_count(mut a, 1, count)
	put(mut a, 0xf9000001)
	if sum_array(row) {
		// Unset slots share an immutable, untagged box after the last slot.
		// Assignment replaces a slot, leaving other slots and copies untouched.
		put(mut a, 0x8b010c02) // add x2, x0, x1, lsl #3
		put(mut a, 0x91002042) // add x2, x2, #8
		put(mut a, 0x92800003) // mov x3, #-1
		put(mut a, 0xa9007c43) // stp x3, xzr, [x2]
		put(mut a, 0xf8217802) // str x2, [x0, x1, lsl #3]
	} else if strings {
		put(mut a, 0xaa0003e2) // save array in x2
		put(mut a, 0x10000040) // all slots share an empty string
		put(mut a, 0x14000002)
		put(mut a, 0)
		put(mut a, 0xf8217840)
	} else if words {
		put(mut a, 0x91001002) // skip half the length slot
		put(mut a, 0xb821785f)
	} else {
		put(mut a, 0xf821781f)
	}
	put(mut a, 0x71000421) // subs w1, w1, #1
	put(mut a, 0x54ffffc1) // b.ne loop
	if strings { put(mut a, 0xaa0203e0) }
}

// Copy the length and payload, including the packed i32 layout.
fn copy_row(mut a ArrayCode, row u32) {
	words := fixed_i32(row)
	mut stride := u32(8)
	if words { stride = 4 }
	size := 8 + fixed_length(row) * stride
	put(mut a, push)
	array_alloc(mut a, size)
	put(mut a, pop | 1)
	load_count(mut a, 2, size / stride)
	put(mut a, 0xf1000442) // subs x2, x2, #1
	if words {
		put(mut a, 0xb8627823)
		put(mut a, 0xb8227803)
	} else {
		put(mut a, 0xf8627823)
		put(mut a, 0xf8227803)
	}
	put(mut a, 0x54ffffa1) // b.ne loop
}

fn fixed_storage(mut a ArrayCode, t u32, row u32, strings bool, duplicate bool) {
	if t == row {
		if duplicate { copy_row(mut a, row) } else { zero_row(mut a, row, strings) }
		return
	}
	if duplicate { put(mut a, push) }
	loop := begin_fill(mut a, fixed_length(t))
	if duplicate {
		put(mut a, 0xf9400be1) // source matrix
		put(mut a, 0xf94007e2) // current row
		put(mut a, 0x8b020c21)
		put(mut a, 0xf9400420)
		copy_row(mut a, row)
	} else {
		zero_row(mut a, row, strings)
	}
	end_fill(mut a, loop, t)
	if duplicate { put(mut a, 0x910043ff) }
}

// On entry x0 holds the index and the array pointer is on the stack.
// The unsigned comparison also traps negative indices.
fn indexed_address(mut a ArrayCode, words bool, descend bool) {
	put(mut a, pop | 1)
	put(mut a, 0xf9400022) // ldr x2, [x1]
	put(mut a, 0xeb02001f) // cmp x0, x2
	put(mut a, 0x54000043) // b.lo in_bounds
	put(mut a, 0xd4200020)
	if words {
		put(mut a, 0x8b000820) // add x0, x1, x0, lsl #2
	} else {
		put(mut a, 0x8b000c20) // add x0, x1, x0, lsl #3
	}
	if descend {
		put(mut a, 0xf9400400) // load the checked row
	} else {
		put(mut a, push)
	}
}

// Round a pointer up inside an allocation with alignment - 1 extra bytes.
// The stride and table offset already include the natural slot alignment.
fn align_pointer(mut a ArrayCode, reg u32, alignment u32) {
	if alignment <= 8 { return }
	pair := (reg << 5) | reg
	put(mut a, 0x91000000 | ((alignment - 1) << 10) | pair)
	put(mut a, 0xd2800004 | ((alignment - 1) << 5)) // mov x4, #mask
	put(mut a, 0x8a240000 | pair) // bic xN, xN, x4
}

fn record_alloc(mut a ArrayCode, fields u32, layout u32) {
	alignment := layout & (owns_fixed_arrays - 1)
	mut size := record_stride(fields, layout)
	if alignment > 16 { size += alignment - 1 }
	array_alloc(mut a, size)
	if alignment > 16 { align_pointer(mut a, 0, alignment) }
}

// Copy the slots of one record from x1 to x2, preserving both pointers.
fn record_slots(mut a ArrayCode, fields u32, duplicate bool) {
	if fields == 0 { return }
	put(mut a, 0x52800003 | (fields << 5))
	put(mut a, 0xf1000463) // subs x3, x3, #1
	if duplicate {
		put(mut a, 0xf8637824) // ldr x4, [x1, x3, lsl #3]
		put(mut a, 0xf8237844)
		put(mut a, 0x54ffffa1) // b.ne copy
	} else {
		put(mut a, 0xf823785f) // str xzr, [x2, x3, lsl #3]
		put(mut a, 0x54ffffc1)
	}
}

fn copy_record(mut a ArrayCode, fields u32, layout u32) {
	put(mut a, push)
	record_alloc(mut a, fields, layout)
	put(mut a, pop | 1)
	put(mut a, 0xaa0003e2)
	record_slots(mut a, fields, true)
}

// The usual length and pointer slots precede one contiguous slab. This
// keeps indexing, iteration and bounds checks identical to dynamic arrays.
// A copy rebuilds every pointer so no element refers to the old slab.
fn record_storage(mut a ArrayCode, count u32, fields u32, layout u32, duplicate bool) {
	stride := record_stride(fields, layout)
	alignment := layout & (owns_fixed_arrays - 1)
	header := (count + 1) * 8
	if duplicate { put(mut a, push) }
	array_alloc(mut a, header + alignment + count * stride)
	if duplicate { put(mut a, pop | 6) }
	put(mut a, 0x52800005 | (count << 5))
	put(mut a, 0xf9000005) // length
	put(mut a, 0x91000002 | (header << 10)) // x2 = first record
	align_pointer(mut a, 2, alignment)
	put(mut a, 0xaa0003e7) // x7 = table cursor
	loop := a.pc
	put(mut a, 0xf8008ce2) // str x2, [x7, #8]!
	if duplicate { put(mut a, 0xf8408cc1) } // ldr x1, [x6, #8]!
	record_slots(mut a, fields, duplicate)
	if stride == 4096 {
		put(mut a, 0x91400442) // add x2, x2, #1, lsl #12
	} else {
		put(mut a, 0x91000042 | (stride << 10))
	}
	put(mut a, 0xf10004a5)
	put(mut a, 0x54000001 | (((loop - a.pc) & 0x7ffff) << 5))
}

// x0 is a fresh shallow copy of the owner. Replace the borrowed array
// with a fresh slab and restore the owner for subsequent fields.
fn copy_fixed_field(mut a ArrayCode, slot u32, t u32, fields u32, layout u32) {
	put(mut a, push)
	put(mut a, 0xf9400000 | (slot << 10))
	if record_array(t) {
		record_storage(mut a, fixed_length(t), fields, layout, true)
	} else {
		mut row := t
		if matrix_type(t) { row = matrix_row(t) }
		fixed_storage(mut a, t, row, false, true)
	}
	put(mut a, pop | 1)
	put(mut a, 0xf9000020 | (slot << 10))
	put(mut a, 0xaa0103e0)
}

// indexed_address leaves a checked table entry on the stack, biased by
// eight bytes for the length header. Replace it with the selected field.
fn indexed_field(mut a ArrayCode, offset u32) {
	put(mut a, pop)
	put(mut a, 0xf9400400)
	put(mut a, 0x91000000 | ((offset * 8) << 10))
	put(mut a, 0xd1002000)
	put(mut a, push)
}

// x0 is the checked table and x1 is the index. Return the address of
// the field itself, so a native operation sees the original storage.
fn record_field_address(mut a ArrayCode, offset u32) {
	put(mut a, 0x8b010c00)
	put(mut a, 0xf9400400)
	if offset != 0 { put(mut a, 0x91000000 | (offset << 13)) }
}

fn store_record(mut a ArrayCode, fields u32) {
	put(mut a, 0xf9400422) // load destination without changing its address
	put(mut a, 0xaa0003e1)
	record_slots(mut a, fields, true)
}

// ARM64 masks variable shift counts. Trap an out-of-range count before
// the shift, including a negative signed count.
fn shift_right(mut a ArrayCode, wide bool, arithmetic bool) {
	mut width := u32(32)
	mut op := u32(0x1ac12400) // lsrv w0, w0, w1
	if wide {
		width = 64
		op |= 0x80000000
	}
	if arithmetic { op += 0x400 } // asrv
	put(mut a, 0xf100003f | (width << 10)) // cmp x1, #width
	put(mut a, 0x54000043)
	put(mut a, 0xd4200020)
	put(mut a, op)
}

// All members share a single zero-initialized slot. A narrow write must
// preserve the other bytes, even when the value is sign-extended in x1.
fn union_store(mut a ArrayCode, member u32) {
	width := member & 15
	if width == 1 {
		put(mut a, 0x39000001) // strb w1, [x0]
	} else if width == 2 {
		put(mut a, 0x79000001)
	} else if width == 4 {
		put(mut a, 0xb9000001)
	} else {
		put(mut a, 0xf9000001)
	}
}

fn union_load(mut a ArrayCode, member u32) {
	width := member & 15
	mut op := u32(0xf9400000)
	if width == 1 { op = 0x39400000 }
	if width == 2 { op = 0x79400000 }
	if width == 4 { op = 0xb9400000 }
	if (member & signed_member) != 0 { op += 0x00400000 }
	put(mut a, op)
}

fn union_storage(mut a ArrayCode) {
	array_alloc(mut a, 8)
	put(mut a, 0xf900001f) // str xzr, [x0]
}

fn load_reference(mut a ArrayCode) {
	put(mut a, 0xf9400000) // ldr x0, [x0]
}

// A reference field occupies a pointer-sized slot, including at offset zero.
fn link_field_address(mut a ArrayCode, slot u32, through_link bool) {
	if through_link { load_reference(mut a) }
	if slot != 0 { put(mut a, 0x91000000 | (slot << 13)) } // add x0, x0, #slot*8
}

// x1 holds the destination record or link, x0 holds the new pointer.
fn store_reference(mut a ArrayCode, slot u32) {
	put(mut a, 0xf9000020 | (slot << 10)) // str x0, [x1, #slot*8]
}

// x0 holds a new value and the stack holds the original global's address.
// Keep that allocation alive for references handed out before the write.
fn update_global_record(mut a ArrayCode, fields u32, field bool, offset u32) {
	if field {
		put(mut a, pop | 1)
		store_reference(mut a, offset)
		return
	}
	put(mut a, pop | 2)
	put(mut a, 0xaa0003e1) // mov x1, x0
	record_slots(mut a, fields, true)
}

// x28 points at pairs of value and state slots. A forward read may run a
// later initializer early. Trap if it re-enters before publishing the value.
fn begin_startup(mut a ArrayCode, index u32) u32 {
	slot := index << 11
	put(mut a, 0xf9400781 | slot) // ldr x1, [x28, #slot+8]
	put(mut a, 0xb4000081) // cbz x1, initialize
	put(mut a, 0x7100083f) // cmp w1, #2
	ready := a.pc
	put(mut a, 0x54000000) // b.eq ready
	put(mut a, 0xd4200020) // brk #1
	put(mut a, 0x52800021) // initialize: mov w1, #1
	put(mut a, 0xf9000781 | slot)
	return ready
}

fn end_startup(mut a ArrayCode, index u32, ready u32) {
	slot := index << 11
	put(mut a, 0x52800041) // mov w1, #2
	put(mut a, 0xf9000380 | slot)
	put(mut a, 0xf9000781 | slot)
	if a.err == 0 { a.code[ready] |= (a.pc - ready) << 5 }
	put(mut a, 0xf9400380 | slot) // ready: ldr x0, [x28, #slot]
}

// The caller checked the unsafe context. Unlike arrays, raw tables have
// no length word. x0 is the index and the top of the stack is the base.
fn pointer_slot(mut a ArrayCode, layout u32, read bool) {
	put(mut a, pop | 1)
	width := layout & 15
	mut shift := u32(0)
	if width == 8 { shift = 3 }
	if width == 4 { shift = 2 }
	if width == 2 { shift = 1 }
	put(mut a, 0x8b000020 | (shift << 10)) // add x0, x1, x0, lsl #shift
	if read { union_load(mut a, layout) }
	put(mut a, push)
}

// Store the low bytes of x0 at x1 without touching adjacent table entries.
fn store_slot(mut a ArrayCode, layout u32) {
	width := layout & 15
	mut op := u32(0xf9000020)
	if width == 1 { op = 0x39000020 }
	if width == 2 { op = 0x79000020 }
	if width == 4 { op = 0xb9000020 }
	put(mut a, op)
}

// Update the existing header so references follow reassignment of a map.
// x0 holds the new map, x1 the address already visible to borrowers.
fn replace_map(mut a ArrayCode) {
	put(mut a, 0xa9400c02) // ldp x2, x3, [x0]
	put(mut a, 0xa9000c22) // stp x2, x3, [x1]
}

fn pointer_is_nil(mut a ArrayCode) {
	put(mut a, pop)
	put(mut a, 0xf100001f) // cmp x0, #0
	put(mut a, 0x1a9f17e0) // cset w0, eq
	put(mut a, push)
}
