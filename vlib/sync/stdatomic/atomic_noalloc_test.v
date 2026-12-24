import sync.stdatomic

@[noalloc]
fn atomic_u64_ops(p &u64) u64 {
	stdatomic.store_u64(p, 10)
	_ = stdatomic.add_u64(p, 5)
	_ = stdatomic.sub_u64(p, 2)
	_ = stdatomic.fetch_add_u64(p, 3)
	_ = stdatomic.fetch_sub_u64(p, 1)
	C.atomic_thread_fence(C.memory_order_relaxed)
	C.cpu_relax()
	return stdatomic.load_u64(p)
}

@[noalloc]
fn atomic_i64_ops(p &i64) i64 {
	stdatomic.store_i64(p, -5)
	_ = stdatomic.add_i64(p, 10)
	_ = stdatomic.sub_i64(p, 3)
	return stdatomic.load_i64(p)
}

fn test_stdatomic_functions_satisfy_noalloc() {
	mut u := u64(0)
	assert atomic_u64_ops(&u) == 15
	mut s := i64(0)
	assert atomic_i64_ops(&s) == 2
}
