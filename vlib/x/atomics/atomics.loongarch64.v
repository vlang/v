module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

// Ordered word primitives for LoongArch64. Relaxed emits no barrier; other
// orderings use `dbar 0`. Pointers must be aligned.

fn load_u32o(ptr &u32, order Ordering) u32 {
	mut out := u32(0)
	o := int(order)
	asm volatile loongarch64 raw {
		"li.w $t0, 0\n\t"
		"beq %[o], $t0, 1f\n\t"
		"dbar 0\n\t"
		"1:\n\t"
		"ld.w %[out], %[ptr], 0\n\t"
		"beq %[o], $t0, 2f\n\t"
		"dbar 0\n\t"
		"2:\n\t"
		; +&r (out)
		; r (ptr)
		  r (o)
		; $t0
		  memory
	}
	return out
}

fn store_u32o(ptr &u32, val u32, order Ordering) {
	o := int(order)
	asm volatile loongarch64 raw {
		"li.w $t0, 0\n\t"
		"beq %[o], $t0, 1f\n\t"
		"dbar 0\n\t"
		"1:\n\t"
		"st.w %[val], %[ptr], 0\n\t"
		; ; r (ptr)
		  r (val)
		  r (o)
		; $t0
		  memory
	}
}

fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
	mut cur := u32(0)
	mut out := u32(0)
	o := int(order)
	asm volatile loongarch64 raw {
		"li.w $t0, 0\n\t"
		"beq %[o], $t0, 1f\n\t"
		"dbar 0\n\t"
		"1:\n\t"
		"3:\n\t"
		"ll.w %[cur], %[ptr], 0\n\t"
		"bne %[cur], %[old], 2f\n\t"
		"addi.w %[out], %[new], 0\n\t"
		"sc.w %[out], %[ptr], 0\n\t"
		"beqz %[out], 3b\n\t"
		"li.w %[out], 1\n\t"
		"2:\n\t"
		"beq %[o], $t0, 4f\n\t"
		"dbar 0\n\t"
		"4:\n\t"
		; +&r (cur)
		  +&r (out)
		; r (ptr)
		  r (old)
		  r (new)
		  r (o)
		; $t0
		  memory
	}
	return out != 0
}

fn load_u64o(ptr &u64, order Ordering) u64 {
	mut out := u64(0)
	o := int(order)
	asm volatile loongarch64 raw {
		"li.w $t0, 0\n\t"
		"beq %[o], $t0, 1f\n\t"
		"dbar 0\n\t"
		"1:\n\t"
		"ld.d %[out], %[ptr], 0\n\t"
		"beq %[o], $t0, 2f\n\t"
		"dbar 0\n\t"
		"2:\n\t"
		; +&r (out)
		; r (ptr)
		  r (o)
		; $t0
		  memory
	}
	return out
}

fn store_u64o(ptr &u64, val u64, order Ordering) {
	o := int(order)
	asm volatile loongarch64 raw {
		"li.w $t0, 0\n\t"
		"beq %[o], $t0, 1f\n\t"
		"dbar 0\n\t"
		"1:\n\t"
		"st.d %[val], %[ptr], 0\n\t"
		; ; r (ptr)
		  r (val)
		  r (o)
		; $t0
		  memory
	}
}

fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
	mut cur := u64(0)
	mut out := u64(0)
	o := int(order)
	asm volatile loongarch64 raw {
		"li.w $t0, 0\n\t"
		"beq %[o], $t0, 1f\n\t"
		"dbar 0\n\t"
		"1:\n\t"
		"3:\n\t"
		"ll.d %[cur], %[ptr], 0\n\t"
		"bne %[cur], %[old], 2f\n\t"
		"addi.d %[out], %[new], 0\n\t"
		"sc.d %[out], %[ptr], 0\n\t"
		"beqz %[out], 3b\n\t"
		"li.w %[out], 1\n\t"
		"2:\n\t"
		"beq %[o], $t0, 4f\n\t"
		"dbar 0\n\t"
		"4:\n\t"
		; +&r (cur)
		  +&r (out)
		; r (ptr)
		  r (old)
		  r (new)
		  r (o)
		; $t0
		  memory
	}
	return out != 0
}
