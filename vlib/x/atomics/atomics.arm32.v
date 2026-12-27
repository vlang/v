module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

// Ordered word primitives for ARMv7 used by ordering.v.
// Relaxed emits no barrier; other orderings use a full `dmb ish`.
// 64-bit primitives use the documented C path in atomics.fallback.c.v.
// Pointers must be naturally aligned.

fn load_u32o(ptr &u32, order Ordering) u32 {
	mut out := u32(0)
	o := int(order)
	asm volatile arm32 raw {
		"cmp %[o], #0\n\t"
		"beq 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"ldr %[out], [%[ptr]]\n\t"
		"cmp %[o], #0\n\t"
		"beq 2f\n\t"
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
	o := int(order)
	asm volatile arm32 raw {
		"cmp %[o], #0\n\t"
		"beq 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"str %[val], [%[ptr]]\n\t"
		"cmp %[o], #0\n\t"
		"beq 2f\n\t"
		"dmb ish\n\t"
		"2:\n\t"
		; ; r (ptr)
		  r (val)
		  r (o)
		; cc
		  memory
	}
}

// Clear out on every retry so a failed strex never looks like a successful compare.
fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
	mut cur := u32(0)
	mut out := u32(0)
	o := int(order)
	asm volatile arm32 raw {
		"cmp %[o], #0\n\t"
		"beq 1f\n\t"
		"dmb ish\n\t"
		"1:\n\t"
		"3:\n\t"
		"mov %[out], #0\n\t"
		"ldrex %[cur], [%[ptr]]\n\t"
		"cmp %[cur], %[old]\n\t"
		"bne 2f\n\t"
		"strex %[out], %[new], [%[ptr]]\n\t"
		"cmp %[out], #0\n\t"
		"bne 3b\n\t"
		"mov %[out], #1\n\t"
		"2:\n\t"
		"cmp %[o], #0\n\t"
		"beq 4f\n\t"
		"dmb ish\n\t"
		"4:\n\t"
		; =&r (cur)
		  =&r (out)
		; r (ptr)
		  r (old)
		  r (new)
		  r (o)
		; r4
		  r5
		  cc
		  memory
	}
	return out != 0
}
