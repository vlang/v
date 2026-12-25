module pool

import sync

// Context records what each worker callback observed, under a mutex because
// several pool threads may run the callback at once.
struct Context {
mut:
	mutex    &sync.Mutex = sync.new_mutex()
	task_ids []int
	items    []int
}

struct ItemResult {
	value int
}

fn context_worker(mut p PoolProcessor, idx int, task_id int) voidptr {
	mut ctx := unsafe { &Context(p.get_shared_context()) }
	item := p.get_item[int](idx)
	assert p.get_item_ptr(idx) != unsafe { nil }
	p.set_thread_context(task_id, voidptr(&item))
	assert p.get_thread_context(task_id) == voidptr(&item)
	ctx.mutex.lock()
	ctx.task_ids << task_id
	ctx.items << item
	ctx.mutex.unlock()
	return &ItemResult{
		value: idx
	}
}

fn sorted_context(ctx &Context) ([]int, []int) {
	ctx.mutex.lock()
	defer {
		ctx.mutex.unlock()
	}
	mut items := ctx.items.clone()
	items.sort()
	mut task_ids := ctx.task_ids.clone()
	task_ids.sort()
	return items, task_ids
}

// maxjobs: 1 runs the callback on the calling thread instead of spawning.
fn test_single_job_pool_uses_the_calling_thread_and_visits_every_item() {
	mut ctx := &Context{}
	mut p := new_pool_processor(
		callback: context_worker
		maxjobs:  1
	)
	p.set_shared_context(ctx)
	p.work_on_items([10, 20, 30])
	items, task_ids := sorted_context(ctx)
	assert items == [10, 20, 30], 'every item must be visited exactly once'
	assert task_ids == [0, 0, 0], 'a one job pool must only use worker 0'
	assert p.get_results[ItemResult]().map(it.value) == [0, 1, 2]
}

// set_max_jobs overrides the configured job count after construction.
fn test_set_max_jobs_overrides_the_config() {
	mut ctx := &Context{}
	mut p := new_pool_processor(
		callback: context_worker
		maxjobs:  8
	)
	p.set_max_jobs(1)
	p.set_shared_context(ctx)
	p.work_on_items([4, 5])
	_, task_ids := sorted_context(ctx)
	assert task_ids == [0, 0], 'set_max_jobs(1) must keep the work on the caller'
}

// Without an explicit callback the pool default is a no-op worker.
fn test_default_callback_processes_items_without_results() {
	mut p := new_pool_processor(maxjobs: 1)
	p.work_on_items([1, 2, 3])
	assert p.results.len == 3
	for result in p.get_result_pointers() {
		assert result == unsafe { nil }
	}
}

// get_result_pointers returns the raw results in input order.
fn test_result_pointers_are_in_input_order() {
	mut ctx := &Context{}
	mut p := new_pool_processor(
		callback: context_worker
		maxjobs:  2
	)
	p.set_shared_context(ctx)
	p.work_on_items([1, 2, 3, 4])
	pointers := p.get_result_pointers()
	assert pointers.len == 4
	for i, pointer in pointers {
		assert pointer != unsafe { nil }
		value := unsafe { (&ItemResult(pointer)).value }
		assert value == i, 'result ${i} must be at index ${i}'
	}
}
