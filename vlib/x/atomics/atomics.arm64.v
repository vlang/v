module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

// Ordered 32/64-bit word primitives used by ordering.v.
// AArch64 LL/SC (ldaxr/stlxr) is used instead of LSE so these run on every
// ARMv8 CPU. .relaxed uses plain ldr/str/ldxr/stxr; acquire and release are
// strengthened to acq_rel, which is always semantically valid.
// seq_cst adds `dmb ish` before and after the operation.
// Raw templates are used so the 32-bit operands can carry explicit `%w`
// width modifiers; GCC otherwise allocates them to x registers.
// All pointers must be naturally aligned.

fn load_u32o(ptr &u32, order Ordering) u32 {
	mut out := u32(0)
	if order == .relaxed {
		asm volatile arm64 raw {
			"ldr %w[out], [%[ptr]]\n\t"
			; =&r (out)
			; r (ptr)
			; memory
		}
		return out
	}
	o := int(order)
	asm volatile arm64 raw {
		"cmp %[o], #4\n\t"
		"b.ne 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"ldar %w[out], [%[ptr]]\n\t"
		"cmp %[o], #4\n\t"
		"b.ne 2f\n\t"
		"dmb ish\n\t"
		"2:\n\t"
		; =&r (out)
		; r (ptr)
		  r (o)
		; cc
		  memory
	}
	return out
}

fn store_u32o(ptr &u32, val u32, order Ordering) {
	if order == .relaxed {
		asm volatile arm64 raw {
			"str %w[val], [%[ptr]]\n\t"
			; ; r (ptr)
			  r (val)
			; memory
		}
		return
	}
	o := int(order)
	asm volatile arm64 raw {
		"cmp %[o], #4\n\t"
		"b.ne 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"stlr %w[val], [%[ptr]]\n\t"
		; ; r (ptr)
		  r (val)
		  r (o)
		; cc
		  memory
	}
}

fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
	mut out := false
	if order == .relaxed {
		asm volatile arm64 raw {
			"1:\n\t"
			"ldxr w4, [%[ptr]]\n\t"
			"cmp w4, %w[old]\n\t"
			"b.ne 2f\n\t"
			"stxr w5, %w[new], [%[ptr]]\n\t"
			"cbnz w5, 1b\n\t"
			"2:\n\t"
			"cmp w4, %w[old]\n\t"
			"cset %w[out], eq\n\t"
			; =&r (out)
			; r (ptr)
			  r (old)
			  r (new)
			; x4
			  x5
			  cc
			  memory
		}
		return out
	}
	o := int(order)
	asm volatile arm64 raw {
		"cmp %[o], #4\n\t"
		"b.ne 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"ldaxr w4, [%[ptr]]\n\t"
		"cmp w4, %w[old]\n\t"
		"b.ne 2f\n\t"
		"stlxr w5, %w[new], [%[ptr]]\n\t"
		"cbnz w5, 1b\n\t"
		"2:\n\t"
		"cmp %[o], #4\n\t"
		"b.ne 3f\n\t"
		"dmb ish\n\t"
		"3:\n\t"
		"cmp w4, %w[old]\n\t"
		"cset %w[out], eq\n\t"
		; =&r (out)
		; r (ptr)
		  r (old)
		  r (new)
		  r (o)
		; x4
		  x5
		  cc
		  memory
	}
	return out
}

fn load_u64o(ptr &u64, order Ordering) u64 {
	mut out := u64(0)
	if order == .relaxed {
		asm volatile arm64 raw {
			"ldr %x[out], [%[ptr]]\n\t"
			; =&r (out)
			; r (ptr)
			; memory
		}
		return out
	}
	o := int(order)
	asm volatile arm64 raw {
		"cmp %[o], #4\n\t"
		"b.ne 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"ldar %x[out], [%[ptr]]\n\t"
		"cmp %[o], #4\n\t"
		"b.ne 2f\n\t"
		"dmb ish\n\t"
		"2:\n\t"
		; =&r (out)
		; r (ptr)
		  r (o)
		; cc
		  memory
	}
	return out
}

fn store_u64o(ptr &u64, val u64, order Ordering) {
	if order == .relaxed {
		asm volatile arm64 raw {
			"str %x[val], [%[ptr]]\n\t"
			; ; r (ptr)
			  r (val)
			; memory
		}
		return
	}
	o := int(order)
	asm volatile arm64 raw {
		"cmp %[o], #4\n\t"
		"b.ne 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"stlr %x[val], [%[ptr]]\n\t"
		; ; r (ptr)
		  r (val)
		  r (o)
		; cc
		  memory
	}
}

fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
	mut out := false
	if order == .relaxed {
		asm volatile arm64 raw {
			"1:\n\t"
			"ldxr x4, [%[ptr]]\n\t"
			"cmp x4, %x[old]\n\t"
			"b.ne 2f\n\t"
			"stxr w5, %x[new], [%[ptr]]\n\t"
			"cbnz w5, 1b\n\t"
			"2:\n\t"
			"cmp x4, %x[old]\n\t"
			"cset %w[out], eq\n\t"
			; =&r (out)
			; r (ptr)
			  r (old)
			  r (new)
			; x4
			  x5
			  cc
			  memory
		}
		return out
	}
	o := int(order)
	asm volatile arm64 raw {
		"cmp %[o], #4\n\t"
		"b.ne 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"ldaxr x4, [%[ptr]]\n\t"
		"cmp x4, %x[old]\n\t"
		"b.ne 2f\n\t"
		"stlxr w5, %x[new], [%[ptr]]\n\t"
		"cbnz w5, 1b\n\t"
		"2:\n\t"
		"cmp %[o], #4\n\t"
		"b.ne 3f\n\t"
		"dmb ish\n\t"
		"3:\n\t"
		"cmp x4, %x[old]\n\t"
		"cset %w[out], eq\n\t"
		; =&r (out)
		; r (ptr)
		  r (old)
		  r (new)
		  r (o)
		; x4
		  x5
		  cc
		  memory
	}
	return out
}
