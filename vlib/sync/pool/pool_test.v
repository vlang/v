import sync
import sync.pool
import time

pub struct SResult {
	s string
}

pub struct IResult {
	i int
}

struct SeenContext {
mut:
	mutex &sync.Mutex = sync.new_mutex()
	seen  []int
}

fn worker_s(mut p pool.PoolProcessor, idx int, _ int) &SResult {
	item := p.get_item[string](idx)
	return &SResult{'${item} ${item}'}
}

fn worker_i(mut p pool.PoolProcessor, idx int, _ int) &IResult {
	item := p.get_item[int](idx)
	return &IResult{item * 1000}
}

fn worker_slow_i(mut p pool.PoolProcessor, idx int, _ int) &IResult {
	item := p.get_item[int](idx)
	// Finish in an order that differs from the input order.
	time.sleep(time.Duration(7 - (item % 7)) * time.millisecond)
	return &IResult{item * 1000}
}

fn worker_reuse(mut p pool.PoolProcessor, idx int, _ int) voidptr {
	item := p.get_item[int](idx)
	mut ctx := unsafe { &SeenContext(p.get_shared_context()) }
	ctx.mutex.lock()
	ctx.seen << item
	ctx.mutex.unlock()
	return pool.no_result
}

fn test_work_on_strings() {
	mut pool_s := pool.new_pool_processor(
		callback: worker_s
		maxjobs:  8
	)

	items := ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h', 'i', 'j']
	expected := items.map('${it} ${it}')
	pool_s.work_on_items(items)
	assert pool_s.get_results[SResult]().map(it.s) == expected
	assert pool_s.get_results_ref[SResult]().map(it.s) == expected
}

fn test_work_on_ints() {
	// Note: since maxjobs is left empty here,
	// the pool processor will use njobs = runtime.nr_jobs so that
	// it will work optimally without overloading the system
	mut pool_i := pool.new_pool_processor(
		callback: worker_i
	)

	items := [1, 2, 3, 4, 5, 6, 7, 8]
	expected := items.map(it * 1000)
	pool_i.work_on_items(items)
	assert pool_i.get_results[IResult]().map(it.i) == expected
	assert pool_i.get_results_ref[IResult]().map(it.i) == expected
}

fn test_pool_can_be_reused() {
	mut ctx := &SeenContext{}
	mut pool_i := pool.new_pool_processor(
		callback: worker_reuse
		maxjobs:  2
	)
	pool_i.set_shared_context(ctx)
	pool_i.work_on_items([1, 2, 3])
	ctx.mutex.lock()
	mut first_seen := ctx.seen.clone()
	ctx.seen = []int{}
	ctx.mutex.unlock()
	first_seen.sort()
	assert first_seen == [1, 2, 3]
	pool_i.work_on_items([4, 5])
	ctx.mutex.lock()
	mut second_seen := ctx.seen.clone()
	ctx.mutex.unlock()
	second_seen.sort()
	assert second_seen == [4, 5]
}

fn test_empty_items() {
	mut pool_e := pool.new_pool_processor(
		callback: worker_i
		maxjobs:  8
	)
	pool_e.work_on_items([]int{})
	assert pool_e.get_results[IResult]().len == 0
	assert pool_e.get_results_ref[IResult]().len == 0
	assert pool_e.get_result_pointers().len == 0
}

fn test_more_workers_than_items() {
	mut pool_m := pool.new_pool_processor(
		callback: worker_i
		maxjobs:  8
	)
	pool_m.work_on_items([1, 2, 3])
	assert pool_m.get_results[IResult]().map(it.i) == [1000, 2000, 3000]
}

fn test_single_job() {
	mut pool_1 := pool.new_pool_processor(
		callback: worker_i
		maxjobs:  1
	)
	pool_1.work_on_items([4, 5, 6])
	assert pool_1.get_results[IResult]().map(it.i) == [4000, 5000, 6000]
}

fn test_repeated_calls_replace_results() {
	mut pool_r := pool.new_pool_processor(
		callback: worker_i
		maxjobs:  4
	)
	pool_r.work_on_items([1, 2, 3])
	assert pool_r.get_results[IResult]().map(it.i) == [1000, 2000, 3000]
	pool_r.work_on_items([10, 20])
	results := pool_r.get_results[IResult]()
	assert results.len == 2
	assert results.map(it.i) == [10000, 20000]
	assert pool_r.get_result[IResult](0).i == 10000
	assert pool_r.get_result[IResult](1).i == 20000
}

fn test_results_keep_input_order() {
	// The worker finishes items in an order that differs from the input order,
	// but results must still be stored at the index of their input item.
	mut pool_o := pool.new_pool_processor(
		callback: worker_slow_i
		maxjobs:  8
	)
	items := []int{len: 40, init: index}
	pool_o.work_on_items(items)
	expected := items.map(it * 1000)
	results := pool_o.get_results[IResult]()
	assert results.len == items.len
	assert results.map(it.i) == expected
	refs := pool_o.get_results_ref[IResult]()
	assert refs.len == items.len
	assert refs.map(it.i) == expected
	for i in 0 .. items.len {
		assert pool_o.get_result[IResult](i).i == expected[i]
	}
	pointers := pool_o.get_result_pointers()
	assert pointers.len == items.len
	for i, ptr in pointers {
		assert unsafe { &IResult(ptr) }.i == expected[i]
	}
}
