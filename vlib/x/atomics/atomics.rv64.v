module atomics

// Contract: every public operation below is non-blocking and lock-free; it
// never waits on a lock, channel, or another thread. Callers must pass a
// properly aligned pointer to a value with a stable address.

// Ordered 32/64-bit word primitives for RISC-V 64 with the A extension.
// Relaxed orderings emit no fences; acquire/release/acq_rel use the `.aqrl`
// LR/SC variants; seq_cst additionally uses `fence rw,rw`.
// Non-relaxed stores provide at least release ordering, including .acq_rel.
// All pointers must be naturally aligned.

fn load_u32o(ptr &u32, order Ordering) u32 {
	mut out := u32(0)
	o := int(order)
	asm volatile rv64 {
		li t0, 4
		beq o, t0, '1f'
		j '2f'
		1:
		fence rw, rw
		2:
		lw out, (ptr)
		li t0, 4
		beq o, t0, '3f'
		beqz o, '5f'
		fence r, rw
		j '5f'
		3:
		fence r, rw
		5:
		; =&r (out)
		; r (ptr)
		  r (o)
		; t0
		  memory
	}
	return out
}

fn store_u32o(ptr &u32, val u32, order Ordering) {
	o := int(order)
	asm volatile rv64 {
		li t0, 4
		beq o, t0, '1f'
		beqz o, '3f'
		fence rw, w
		j '3f'
		1:
		fence rw, rw
		3:
		sw val, (ptr)
		; ; r (ptr)
		  r (val)
		  r (o)
		; t0
		  memory
	}
}

fn cas_u32o(ptr &u32, old u32, new u32, order Ordering) bool {
	mut out := false
	o := int(order)
	asm volatile rv64 {
		li t0, 4
		beq o, t0, '1f'
		j '2f'
		1:
		fence rw, rw
		2:
		lr.w.aqrl t1, (ptr)
		bne t1, old, '3f'
		sc.w.aqrl t2, new, (ptr)
		bnez t2, '2b'
		3:
		li t0, 4
		beq o, t0, '4f'
		j '5f'
		4:
		fence rw, rw
		5:
		xor t3, t1, old
		seqz out, t3
		; =&r (out)
		; r (ptr)
		  r (old)
		  r (new)
		  r (o)
		; t0
		  t1
		  t2
		  t3
		  memory
	}
	return out
}

fn load_u64o(ptr &u64, order Ordering) u64 {
	mut out := u64(0)
	o := int(order)
	asm volatile rv64 {
		li t0, 4
		beq o, t0, '1f'
		j '2f'
		1:
		fence rw, rw
		2:
		ld out, (ptr)
		li t0, 4
		beq o, t0, '3f'
		beqz o, '5f'
		fence r, rw
		j '5f'
		3:
		fence r, rw
		5:
		; =&r (out)
		; r (ptr)
		  r (o)
		; t0
		  memory
	}
	return out
}

fn store_u64o(ptr &u64, val u64, order Ordering) {
	o := int(order)
	asm volatile rv64 {
		li t0, 4
		beq o, t0, '1f'
		beqz o, '3f'
		fence rw, w
		j '3f'
		1:
		fence rw, rw
		3:
		sd val, (ptr)
		; ; r (ptr)
		  r (val)
		  r (o)
		; t0
		  memory
	}
}

fn cas_u64o(ptr &u64, old u64, new u64, order Ordering) bool {
	mut out := false
	o := int(order)
	asm volatile rv64 {
		li t0, 4
		beq o, t0, '1f'
		j '2f'
		1:
		fence rw, rw
		2:
		lr.d.aqrl t1, (ptr)
		bne t1, old, '3f'
		sc.d.aqrl t2, new, (ptr)
		bnez t2, '2b'
		3:
		li t0, 4
		beq o, t0, '4f'
		j '5f'
		4:
		fence rw, rw
		5:
		xor t3, t1, old
		seqz out, t3
		; =&r (out)
		; r (ptr)
		  r (old)
		  r (new)
		  r (o)
		; t0
		  t1
		  t2
		  t3
		  memory
	}
	return out
}
