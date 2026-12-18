// vtest build: loongarch64

module atomics

const loongarch64_orders = [Ordering.relaxed, Ordering.acquire, Ordering.release, Ordering.acq_rel,
	Ordering.seq_cst]

fn test_loongarch64_word_primitives() {
	for o in loongarch64_orders {
		mut a := u32(5)
		assert load_u32o(&a, o) == 5
		store_u32o(&a, 9, o)
		assert load_u32o(&a, o) == 9
		assert cas_u32o(&a, 9, 12, o)
		assert load_u32o(&a, o) == 12
		assert !cas_u32o(&a, 9, 13, o)
		mut b := u64(100)
		assert load_u64o(&b, o) == 100
		store_u64o(&b, 200, o)
		assert load_u64o(&b, o) == 200
		assert cas_u64o(&b, 200, 300, o)
		assert load_u64o(&b, o) == 300
	}
}

fn test_loongarch64_narrow_types() {
	for o in loongarch64_orders {
		mut a := u8(3)
		mut b := i16(-4)
		assert add(&a, u8(2), o) == 5
		assert and(&b, i16(0x0f), o) == -4
		assert or_(&b, i16(1), o) == -4 & 0x0f
		assert a == 5
		assert b == 13
	}
}
