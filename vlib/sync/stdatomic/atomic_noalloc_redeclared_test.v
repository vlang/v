// `sync` and `sync.pool` redeclare some of the C atomics of `sync.stdatomic`. They are imported
// after it here, because the noalloc check uses the last declaration of each C function.
import sync.stdatomic
import sync
import sync.pool

@[noalloc]
fn redeclared_atomic_u64_ops(p &u64, expected &u64) u64 {
	stdatomic.store_u64(p, 10)
	_ = stdatomic.add_u64(p, 5)
	// The weak form can fail spuriously. `expected` then still holds the current value.
	for !C.atomic_compare_exchange_weak_u64(voidptr(p), voidptr(expected), 20) {
	}
	_ = C.atomic_fetch_add_u64(voidptr(p), 2)
	return stdatomic.load_u64(p)
}

@[noalloc]
fn redeclared_atomic_u32_add(p &u32) u32 {
	return C.atomic_fetch_add_u32(voidptr(p), 3)
}

struct Doubled {
	value int
}

fn double_item(mut p pool.PoolProcessor, idx int, _task_id int) &Doubled {
	return &Doubled{p.get_item[int](idx) * 2}
}

fn test_redeclared_atomics_satisfy_noalloc() {
	mut u := u64(0)
	mut expected := u64(15)
	assert redeclared_atomic_u64_ops(&u, &expected) == 22
	mut n := u32(4)
	assert redeclared_atomic_u32_add(&n) == 4
	assert n == 7
}

fn test_wait_group_and_pool_still_work() {
	mut wg := sync.new_waitgroup()
	wg.add(1)
	spawn fn [mut wg] () {
		wg.done()
	}()
	wg.wait()

	mut pp := pool.new_pool_processor(callback: double_item)
	pp.work_on_items([1, 2, 3])
	assert pp.get_results[Doubled]().map(it.value) == [2, 4, 6]
}
