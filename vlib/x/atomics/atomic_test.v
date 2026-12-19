// vtest build: !msvc

module atomics

fn test_atomic_wrapper_u32() {
	a := new_atomic(u32(1))
	a.store(u32(5), .seq_cst)
	assert a.load(.seq_cst) == 5
	assert a.add(u32(2), .seq_cst) == 7
	assert a.swap(u32(9), .seq_cst) == 7
	assert a.cas(u32(9), u32(3), .seq_cst)
	assert a.and(u32(1), .seq_cst) == 3
	assert a.or_(u32(4), .seq_cst) == 1
}

fn test_atomic_wrapper_i8() {
	a := new_atomic(i8(1))
	a.store(i8(3), .relaxed)
	assert a.load(.relaxed) == 3
	assert a.add(i8(2), .acq_rel) == 5
}

fn test_atomic_wrapper_concurrent() {
	a := new_atomic(u64(0))
	mut threads := []thread{}
	for _ in 0 .. 4 {
		threads << spawn fn (p &Atomic[u64]) {
			for _ in 0 .. 10_000 {
				p.add(u64(1), .seq_cst)
			}
		}(&a)
	}
	for t in threads {
		t.wait()
	}
	assert a.load(.seq_cst) == 40_000
}

fn test_atomic_wrapper_pointer_sized() {
	u := new_atomic(uint(1))
	u.store(uint(5), .release)
	assert u.load(.acquire) == 5
	assert u.add(uint(2), .seq_cst) == 7
	assert u.swap(~uint(0), .seq_cst) == 7
	assert u.cas(~uint(0), uint(3), .seq_cst)
	assert u.and(uint(1), .seq_cst) == 3
	assert u.or_(uint(4), .seq_cst) == 1
	assert u.load(.seq_cst) == 5
	i := new_atomic(int(-1))
	assert i.add(int(-2), .relaxed) == -3
	assert i.swap(min_int, .seq_cst) == -3
	assert !i.cas(int(0), int(1), .seq_cst)
	assert i.load(.seq_cst) == min_int
}
