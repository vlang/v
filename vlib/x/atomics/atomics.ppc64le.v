module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

// Ordered word primitives for 64-bit PowerPC (big and little endian).
// Relaxed emits no barrier; other orderings use `sync`. Pointers must be aligned.

fn load_u32o(ptr &u32, order Ordering) u32 {
	mut out := u32(0)
	o := int(order)
	asm volatile ppc64le raw {
		"cmpwi %[o], 0\n\t"
		"beq 1f\n\t"
		"sync\n\t"
		"1:\n\t"
		"lwz %[out], 0(%[ptr])\n\t"
		"cmpwi %[o], 0\n\t"
		"beq 2f\n\t"
		"sync\n\t"
		"2:\n\t"
		; +&r (out)
		; b (ptr)
		  r (o)
		; cr0
		  memory
	}
	return out
}

fn store_u32o(ptr &u32, val u32, order Ordering) {
	o := int(order)
	asm volatile ppc64le raw {
		"cmpwi %[o], 0\n\t"
		"beq 1f\n\t"
		"sync\n\t"
		"1:\n\t"
		"stw %[val], 0(%[ptr])\n\t"
		"cmpwi %[o], 0\n\t"
		"beq 2f\n\t"
		"sync\n\t"
		"2:\n\t"
		; ; b (ptr)
		  r (val)
		  r (o)
		; cr0
		  memory
	}
}

fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
	mut cur := u32(0)
	mut out := u32(0)
	o := int(order)
	asm volatile ppc64le raw {
		"cmpwi %[o], 0\n\t"
		"beq 1f\n\t"
		"sync\n\t"
		"1:\n\t"
		"3:\n\t"
		"lwarx %[cur], 0, %[ptr]\n\t"
		"cmpw %[cur], %[old]\n\t"
		"bne 2f\n\t"
		"stwcx. %[new], 0, %[ptr]\n\t"
		"bne 3b\n\t"
		"li %[out], 1\n\t"
		"2:\n\t"
		"cmpwi %[o], 0\n\t"
		"beq 4f\n\t"
		"sync\n\t"
		"4:\n\t"
		; +&r (cur)
		  +&r (out)
		; b (ptr)
		  r (old)
		  r (new)
		  r (o)
		; cr0
		  memory
	}
	return out != 0
}

fn load_u64o(ptr &u64, order Ordering) u64 {
	mut out := u64(0)
	o := int(order)
	asm volatile ppc64le raw {
		"cmpwi %[o], 0\n\t"
		"beq 1f\n\t"
		"sync\n\t"
		"1:\n\t"
		"ld %[out], 0(%[ptr])\n\t"
		"cmpwi %[o], 0\n\t"
		"beq 2f\n\t"
		"sync\n\t"
		"2:\n\t"
		; +&r (out)
		; b (ptr)
		  r (o)
		; cr0
		  memory
	}
	return out
}

fn store_u64o(ptr &u64, val u64, order Ordering) {
	o := int(order)
	asm volatile ppc64le raw {
		"cmpwi %[o], 0\n\t"
		"beq 1f\n\t"
		"sync\n\t"
		"1:\n\t"
		"std %[val], 0(%[ptr])\n\t"
		"cmpwi %[o], 0\n\t"
		"beq 2f\n\t"
		"sync\n\t"
		"2:\n\t"
		; ; b (ptr)
		  r (val)
		  r (o)
		; cr0
		  memory
	}
}

fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
	mut cur := u64(0)
	mut out := u64(0)
	o := int(order)
	asm volatile ppc64le raw {
		"cmpwi %[o], 0\n\t"
		"beq 1f\n\t"
		"sync\n\t"
		"1:\n\t"
		"3:\n\t"
		"ldarx %[cur], 0, %[ptr]\n\t"
		"cmpd %[cur], %[old]\n\t"
		"bne 2f\n\t"
		"stdcx. %[new], 0, %[ptr]\n\t"
		"bne 3b\n\t"
		"li %[out], 1\n\t"
		"2:\n\t"
		"cmpwi %[o], 0\n\t"
		"beq 4f\n\t"
		"sync\n\t"
		"4:\n\t"
		; +&r (cur)
		  +&r (out)
		; b (ptr)
		  r (old)
		  r (new)
		  r (o)
		; cr0
		  memory
	}
	return out != 0
}
