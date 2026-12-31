module device

// The two high bits encode the ARM64 access size. Pointer operations use
// the same instructions as u64 but have different V signatures.
const atom_load = u32(1)
const atom_store = u32(2)
const atom_swap = u32(3)
const atom_add = u32(4)
const atom_sub = u32(5)
const atom_cas = u32(6)
const atom_fence = u32(7)
const atom_relax = u32(8)
const atom_pointer = u32(256)

@[noinline]
fn atomic_binding(src []u8, name Token) u32 {
	if spelling(src, name, 'cpu_relax') { return atom_relax }
	if spelling(src, name, 'atomic_thread_fence') { return atom_fence }
	mut split := name.end
	for split > name.start && src[split - 1] != `_` { split-- }
	if split == name.start { return 0 }
	suffix := Token{split, name.end, name.kind}
	prefix := Token{name.start, split - 1, name.kind}
	mut size := u32(0)
	if spelling(src, suffix, 'ptr') {
		size = (u32(3) << 30) | atom_pointer
	} else if spelling(src, suffix, 'u64') {
		size = u32(3) << 30
	} else if spelling(src, suffix, 'u32') {
		size = u32(2) << 30
	} else if spelling(src, suffix, 'u16') {
		size = u32(1) << 30
	} else if !spelling(src, suffix, 'byte') {
		return 0
	}
	if spelling(src, prefix, 'atomic_load') { return size | atom_load }
	if spelling(src, prefix, 'atomic_store') { return size | atom_store }
	if spelling(src, prefix, 'atomic_exchange') { return size | atom_swap }
	if spelling(src, prefix, 'atomic_fetch_add') { return size | atom_add }
	if spelling(src, prefix, 'atomic_fetch_sub') { return size | atom_sub }
	if spelling(src, prefix, 'atomic_compare_exchange_weak')
		|| spelling(src, prefix, 'atomic_compare_exchange_strong') {
		return size | atom_cas
	}
	return 0
}

// Arguments arrive in x0 (address), x1 (operand or expected address) and
// x2 (desired value). Acquire/release exclusive pairs keep the old value
// in x3 across a successful update. Both forms of CAS retry lost reservations.
@[noinline]
fn emit_atomic(mut a ArrayCode, binding u32) {
	op := binding & 255
	size := binding & u32(0xc0000000)
	if op == atom_relax {
		put(mut a, 0xd503203f) // yield
	} else if op == atom_fence {
		put(mut a, 0xd5033bbf) // dmb ish
	} else if op == atom_load {
		put(mut a, size | 0x08dffc00) // ldar x0, [x0]
	} else if op == atom_store {
		put(mut a, size | 0x089ffc01) // stlr x1, [x0]
	} else if op == atom_cas {
		put(mut a, size | 0x39400024) // ldr x4, [x1]
		put(mut a, size | 0x085ffc03) // retry: ldaxr x3, [x0]
		put(mut a, 0xeb04007f) // cmp x3, x4
		put(mut a, 0x540000a1) // b.ne mismatch
		put(mut a, size | 0x0805fc02) // stlxr w5, x2, [x0]
		put(mut a, 0x35ffff85) // cbnz w5, retry
		put(mut a, 0x52800020) // mov w0, #1
		put(mut a, 0x14000004) // b done
		put(mut a, 0xd5033f5f) // mismatch: clrex
		put(mut a, size | 0x39000023) // str x3, [x1]
		put(mut a, 0x52800000) // mov w0, #0
	} else {
		put(mut a, size | 0x085ffc03) // retry: ldaxr x3, [x0]
		if op == atom_add {
			put(mut a, 0x8b010062) // add x2, x3, x1
		} else if op == atom_sub {
			put(mut a, 0xcb010062) // sub x2, x3, x1
		} else {
			put(mut a, 0xaa0103e2) // mov x2, x1
		}
		put(mut a, size | 0x0805fc02) // stlxr w5, x2, [x0]
		put(mut a, 0x35ffffa5) // cbnz w5, retry
		put(mut a, 0xaa0303e0) // mov x0, x3
	}
}
