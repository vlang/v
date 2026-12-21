// vtest build: !msvc

module atomics

const all_orderings = [Ordering.relaxed, Ordering.acquire, Ordering.release, Ordering.acq_rel,
	Ordering.seq_cst]

fn roundtrip[T](order Ordering, start T, value T, mask T) {
	mut x := start
	store(&x, value, order)
	assert load(&x, order) == value
	assert swap(&x, start, order) == value
	assert load(&x, order) == start
	assert cas(&x, start, value, order)
	assert load(&x, order) == value
	old_and := and(&x, mask, order)
	assert old_and == value
	after_and := value & mask
	assert load(&x, order) == after_and
	old_or := or_(&x, start, order)
	assert old_or == after_and
	after_or := after_and | start
	assert load(&x, order) == after_or
	assert add(&x, value, order) == after_or + value
	assert load(&x, order) == after_or + value
}

fn test_i8_orderings() {
	for o in all_orderings {
		roundtrip(o, i8(1), i8(42), i8(0x0f))
	}
}

fn test_u8_orderings() {
	for o in all_orderings {
		roundtrip(o, u8(1), u8(42), u8(0x0f))
	}
}

fn test_i16_orderings() {
	for o in all_orderings {
		roundtrip(o, i16(1), i16(4000), i16(0x0ff0))
	}
}

fn test_u16_orderings() {
	for o in all_orderings {
		roundtrip(o, u16(1), u16(4000), u16(0x0ff0))
	}
}

fn test_i32_orderings() {
	for o in all_orderings {
		roundtrip(o, i32(1), i32(400_000), i32(0x00ff_ff00))
	}
}

fn test_u32_orderings() {
	for o in all_orderings {
		roundtrip(o, u32(1), u32(400_000), u32(0x00ff_ff00))
	}
}

fn test_i64_orderings() {
	for o in all_orderings {
		roundtrip(o, i64(1), i64(4_000_000_000), i64(0x00ff_ffff_ffff_ff00))
	}
}

fn test_u64_orderings() {
	for o in all_orderings {
		roundtrip(o, u64(1), u64(4_000_000_000), u64(0x00ff_ffff_ffff_ff00))
	}
}

fn test_int_orderings() {
	for o in all_orderings {
		roundtrip(o, int(1), int(400_000), int(0x00ff_ff00))
		roundtrip(o, int(-3), int(-400_000), int(-16))
	}
}

fn test_uint_orderings() {
	for o in all_orderings {
		roundtrip(o, uint(1), uint(400_000), uint(0x00ff_ff00))
	}
}

fn test_pointer_sized_full_width() {
	for o in all_orderings {
		mut u := uint(0)
		store(&u, ~uint(0), o)
		assert load(&u, o) == ~uint(0)
		assert cas(&u, ~uint(0), uint(0), o)
		assert u == 0
		mut i := int(0)
		store(&i, min_int, o)
		assert load(&i, o) == min_int
		assert !cas(&i, max_int, int(1), o)
		assert i == min_int
		assert swap(&i, max_int, o) == min_int
		assert load(&i, o) == max_int
	}
}

fn test_concurrent_add_uint() {
	mut x := uint(0)
	mut threads := []thread{cap: 4}
	for _ in 0 .. 4 {
		threads << spawn fn (p &uint) {
			for _ in 0 .. 10_000 {
				add(p, uint(1), .acq_rel)
			}
		}(&x)
	}
	for t in threads {
		t.wait()
	}
	assert x == 40_000
}

fn test_cas_failure_all_types() {
	for o in all_orderings {
		mut a := u8(7)
		assert !cas(&a, u8(8), u8(9), o)
		assert a == 7
		mut b := i16(-7)
		assert !cas(&b, i16(8), i16(9), o)
		assert b == -7
		mut c := u32(77)
		assert !cas(&c, u32(8), u32(9), o)
		assert c == 77
		mut d := i64(-77)
		assert !cas(&d, i64(8), i64(9), o)
		assert d == -77
	}
}

fn test_concurrent_add_u8() {
	mut x := u8(0)
	mut threads := []thread{cap: 4}
	for _ in 0 .. 4 {
		threads << spawn fn (p &u8) {
			for _ in 0 .. 10_000 {
				add(p, u8(1), .seq_cst)
			}
		}(&x)
	}
	for t in threads {
		t.wait()
	}
	assert x == u8(40_000 % 256)
}

fn test_concurrent_add_u64() {
	mut x := u64(0)
	mut threads := []thread{cap: 4}
	for _ in 0 .. 4 {
		threads << spawn fn (p &u64) {
			for _ in 0 .. 10_000 {
				add(p, u64(1), .relaxed)
			}
		}(&x)
	}
	for t in threads {
		t.wait()
	}
	assert x == 40_000
}

fn test_concurrent_cas_u32() {
	mut x := u32(0)
	mut threads := []thread{cap: 4}
	for _ in 0 .. 4 {
		threads << spawn fn (p &u32) {
			for _ in 0 .. 10_000 {
				for {
					old := load(p, .acquire)
					if cas(p, old, old + 1, .acq_rel) {
						break
					}
				}
			}
		}(&x)
	}
	for t in threads {
		t.wait()
	}
	assert x == 40_000
}

fn test_narrow_operations_preserve_adjacent_values() {
	for order in all_orderings {
		mut bytes := [u8(11), 22, 33, 44]!
		mut halves := [u16(0x1234), 0xabcd]!
		for i in 0 .. bytes.len {
			old := bytes[i]
			assert cas(&bytes[i], old, u8(i), order)
			assert bytes[i] == i
		}
		assert bytes == [u8(0), 1, 2, 3]!
		store(&halves[1], u16(0x4321), order)
		assert halves == [u16(0x1234), 0x4321]!
		assert load(&halves[0], order) == 0x1234
	}
}
