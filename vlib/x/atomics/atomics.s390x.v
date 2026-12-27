module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

// Ordered word primitives for s390x. Relaxed emits no barrier; other orderings
// use the full `bcr 15, 0` barrier. Pointers must be aligned.

fn load_u32o(ptr &u32, order Ordering) u32 {
	mut out := u32(0)
	o := int(order)
	asm volatile s390x raw {
		"chi %[o], 0\n\t"
		"je 1f\n\t"
		"bcr 15, 0\n\t"
		"1:\n\t"
		"l %[out], 0(%[ptr])\n\t"
		"chi %[o], 0\n\t"
		"je 2f\n\t"
		"bcr 15, 0\n\t"
		"2:\n\t"
		; +&r (out)
		; a (ptr)
		  r (o)
		; cc
		  memory
	}
	return out
}

fn store_u32o(ptr &u32, val u32, order Ordering) {
	o := int(order)
	asm volatile s390x raw {
		"chi %[o], 0\n\t"
		"je 1f\n\t"
		"bcr 15, 0\n\t"
		"1:\n\t"
		"st %[val], 0(%[ptr])\n\t"
		"chi %[o], 0\n\t"
		"je 2f\n\t"
		"bcr 15, 0\n\t"
		"2:\n\t"
		; ; a (ptr)
		  r (val)
		  r (o)
		; cc
		  memory
	}
}

fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
	mut cur := old
	mut out := u32(0)
	o := int(order)
	asm volatile s390x raw {
		"chi %[o], 0\n\t"
		"je 1f\n\t"
		"bcr 15, 0\n\t"
		"1:\n\t"
		"cs %[cur], %[new], 0(%[ptr])\n\t"
		"jne 2f\n\t"
		"lhi %[out], 1\n\t"
		"2:\n\t"
		"chi %[o], 0\n\t"
		"je 3f\n\t"
		"bcr 15, 0\n\t"
		"3:\n\t"
		; +&r (cur)
		  +&r (out)
		; a (ptr)
		  r (old)
		  r (new)
		  r (o)
		; cc
		  memory
	}
	return out != 0
}

fn load_u64o(ptr &u64, order Ordering) u64 {
	mut out := u64(0)
	o := int(order)
	asm volatile s390x raw {
		"chi %[o], 0\n\t"
		"je 1f\n\t"
		"bcr 15, 0\n\t"
		"1:\n\t"
		"lg %[out], 0(%[ptr])\n\t"
		"chi %[o], 0\n\t"
		"je 2f\n\t"
		"bcr 15, 0\n\t"
		"2:\n\t"
		; +&r (out)
		; a (ptr)
		  r (o)
		; cc
		  memory
	}
	return out
}

fn store_u64o(ptr &u64, val u64, order Ordering) {
	o := int(order)
	asm volatile s390x raw {
		"chi %[o], 0\n\t"
		"je 1f\n\t"
		"bcr 15, 0\n\t"
		"1:\n\t"
		"stg %[val], 0(%[ptr])\n\t"
		"chi %[o], 0\n\t"
		"je 2f\n\t"
		"bcr 15, 0\n\t"
		"2:\n\t"
		; ; a (ptr)
		  r (val)
		  r (o)
		; cc
		  memory
	}
}

fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
	mut out := u32(0)
	o := int(order)
	asm volatile s390x raw {
		"chi %[o], 0\n\t"
		"je 1f\n\t"
		"bcr 15, 0\n\t"
		"1:\n\t"
		"lgr %%r4, %[old]\n\t"
		"lgr %%r6, %[new]\n\t"
		"csg %%r4, %%r6, 0(%[ptr])\n\t"
		"jne 2f\n\t"
		"lhi %[out], 1\n\t"
		"2:\n\t"
		"chi %[o], 0\n\t"
		"je 3f\n\t"
		"bcr 15, 0\n\t"
		"3:\n\t"
		; +&r (out)
		; a (ptr)
		  r (old)
		  r (new)
		  r (o)
		; r4
		  r5
		  r6
		  r7
		  cc
		  memory
	}
	return out != 0
}
