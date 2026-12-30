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

fn put(mut a ArrayCode, instruction u32) {
	if a.pc >= a.limit {
		a.err = 11
		return
	}
	a.code[a.pc] = instruction
	a.pc++
}

fn array_alloc(mut a ArrayCode, size u32) {
	if size != 0 {
		put(mut a, 0x52800000 | ((size & 65535) << 5))
		if size > 65535 { put(mut a, 0x72a00000 | ((size >> 16) << 5)) }
	}
	put(mut a, call_malloc)
	a.relocs++
}

// The array pointer and current index share one stack slot so nested fills
// and calls in an initializer can use all scratch registers.
fn begin_fill(mut a ArrayCode, count u32) u32 {
	if count != 0 {
		put(mut a, 0x52800000 | (count << 5))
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
	array_alloc(mut a, 8 + count * stride)
	put(mut a, 0x52800001 | (count << 5))
	put(mut a, 0xf9000001)
	if strings {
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
	put(mut a, 0x52800002 | ((size / stride) << 5))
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
