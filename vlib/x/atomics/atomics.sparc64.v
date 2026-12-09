module atomics

// Ordered word primitives for SPARC64. Relaxed emits no barrier; other
// orderings use `membar #Sync`. SPARC has branch delay slots, so every branch
// that must not execute the next instruction carries an explicit `nop`.
// Pointers must be naturally aligned.

fn load_u32o(ptr &u32, order Ordering) u32 {
	mut out := u32(0)
	o := int(order)
	asm volatile sparc64 raw {
		"cmp %[o], 0\n\t"
		"be 1f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"1:\n\t"
		"ld [%[ptr]], %[out]\n\t"
		"cmp %[o], 0\n\t"
		"be 2f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"2:\n\t"
		; +r (out)
		; r (ptr)
		  r (o)
		; cc
		  memory
	}
	return out
}

fn store_u32o(ptr &u32, val u32, order Ordering) {
	o := int(order)
	asm volatile sparc64 raw {
		"cmp %[o], 0\n\t"
		"be 1f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"1:\n\t"
		"st %[val], [%[ptr]]\n\t"
		"cmp %[o], 0\n\t"
		"be 2f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"2:\n\t"
		; ; r (ptr)
		  r (val)
		  r (o)
		; cc
		  memory
	}
}

fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
	mut cur := old
	mut tmp := new
	mut out := u32(0)
	o := int(order)
	asm volatile sparc64 raw {
		"cmp %[o], 0\n\t"
		"be 1f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"1:\n\t"
		"cas [%[ptr]], %[cur], %[tmp]\n\t"
		"cmp %[tmp], %[old]\n\t"
		"bne 2f\n\t"
		"nop\n\t"
		"mov 1, %[out]\n\t"
		"2:\n\t"
		"cmp %[o], 0\n\t"
		"be 3f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"3:\n\t"
		; +r (cur)
		  +r (tmp)
		  +r (out)
		; r (ptr)
		  r (old)
		  r (o)
		; cc
		  memory
	}
	return out != 0
}

fn load_u64o(ptr &u64, order Ordering) u64 {
	mut out := u64(0)
	o := int(order)
	asm volatile sparc64 raw {
		"cmp %[o], 0\n\t"
		"be 1f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"1:\n\t"
		"ldx [%[ptr]], %[out]\n\t"
		"cmp %[o], 0\n\t"
		"be 2f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"2:\n\t"
		; +r (out)
		; r (ptr)
		  r (o)
		; cc
		  memory
	}
	return out
}

fn store_u64o(ptr &u64, val u64, order Ordering) {
	o := int(order)
	asm volatile sparc64 raw {
		"cmp %[o], 0\n\t"
		"be 1f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"1:\n\t"
		"stx %[val], [%[ptr]]\n\t"
		"cmp %[o], 0\n\t"
		"be 2f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"2:\n\t"
		; ; r (ptr)
		  r (val)
		  r (o)
		; cc
		  memory
	}
}

fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
	mut cur := old
	mut tmp := new
	mut out := u32(0)
	o := int(order)
	asm volatile sparc64 raw {
		"cmp %[o], 0\n\t"
		"be 1f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"1:\n\t"
		"casx [%[ptr]], %[cur], %[tmp]\n\t"
		"cmp %[tmp], %[old]\n\t"
		"bne 2f\n\t"
		"nop\n\t"
		"mov 1, %[out]\n\t"
		"2:\n\t"
		"cmp %[o], 0\n\t"
		"be 3f\n\t"
		"nop\n\t"
		"membar #Sync\n\t"
		"3:\n\t"
		; +r (cur)
		  +r (tmp)
		  +r (out)
		; r (ptr)
		  r (old)
		  r (o)
		; cc
		  memory
	}
	return out != 0
}
