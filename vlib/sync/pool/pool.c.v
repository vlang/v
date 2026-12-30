module pool

import runtime

@[noalloc; trusted]
fn C.atomic_fetch_add_u32(voidptr, u32) u32

pub const no_result = unsafe { nil }

pub struct PoolProcessor {
	thread_cb voidptr
mut:
	njobs int
	items []voidptr
	// results is written by the workers at disjoint indices, each obtained
	// once from ntask, and read by the main thread only after all workers finish,
	// so no lock is needed on it.
	results         []voidptr
	ntask           u32 // reading/writing to this should be atomic
	shared_context  voidptr
	thread_contexts []voidptr
}

pub type ThreadCB = fn (mut p PoolProcessor, idx int, task_id int) voidptr

fn empty_cb(mut _p PoolProcessor, _idx int, _task_id int) voidptr {
	unsafe {
		return nil
	}
}

pub struct PoolProcessorConfig {
pub:
	maxjobs  int
	callback ThreadCB = empty_cb
}

// new_pool_processor returns a new PoolProcessor instance.
// For scope cleanup under -ownership, use new_owned_pool_processor instead.
// The parameters of new_pool_processor are:
// - `context.maxjobs`: when 0 (the default), the PoolProcessor will use a
//   number of threads, that is optimal for your system to process your items.
// - `context.callback`: this should be a callback function, that each worker
//   thread in the pool will run for each item.
//
// The callback function will receive as parameters:
// 1. the PoolProcessor instance, so it can call
//    `p.get_item[int](idx)` to get the actual item at index idx
// 2. `idx` - the index of the currently processed item
// 3. `task_id` - the index of the worker thread in which the callback
//    function is running.
pub fn new_pool_processor(context PoolProcessorConfig) &PoolProcessor {
	if context.callback == unsafe { nil } {
		panic('You need to pass a valid callback to new_pool_processor.')
	}
	mut pool := PoolProcessor{
		items:           []
		results:         []
		shared_context:  unsafe { nil }
		thread_contexts: []
		njobs:           context.maxjobs
		ntask:           0
		thread_cb:       voidptr(context.callback)
	}
	return &pool
}

// set_max_jobs gives you the ability to override the number
// of jobs *after* the PoolProcessor had been created already.
pub fn (mut pool PoolProcessor) set_max_jobs(njobs int) {
	pool.njobs = njobs
}

// work_on_items receives a list of items of type T,
// then starts a work pool of pool.njobs threads, each running
// pool.thread_cb in a loop, until all items in the list,
// are processed.
// When pool.njobs is 0, the number of jobs is determined
// by the number of available cores on the system.
// work_on_items returns *after* all threads finish.
// You can optionally call get_results after that.
@[manualfree]
pub fn (mut pool PoolProcessor) work_on_items[T](items []T) {
	pointers := unsafe { items.pointers() }
	pool.work_on_pointers(pointers)
	// work_on_pointers copies the pointers into the processor's own buffer.
	unsafe { pointers.free() }
}

fn (pool &PoolProcessor) free_buffers() {
	// Only the pointer arrays belong to the processor, never their pointees.
	unsafe {
		pool.items.free()
		pool.results.free()
		pool.thread_contexts.free()
	}
}

// work_on_pointers processes caller-owned pointers and waits for all workers.
@[manualfree]
pub fn (mut pool PoolProcessor) work_on_pointers(items []voidptr) {
	mut njobs := runtime.nr_jobs()
	if pool.njobs > 0 {
		njobs = pool.njobs
	}
	pool.free_buffers()
	pool.ntask = 0
	// Callbacks use worker IDs, and existing callers also use item indices.
	ncontexts := if njobs > items.len { njobs } else { items.len }
	// Unused contexts and pending results start as nil pointers.
	unsafe {
		pool.thread_contexts = []voidptr{len: ncontexts}
		pool.results = []voidptr{len: items.len}
	}
	pool.items = []voidptr{cap: items.len}
	pool.items << items
	if njobs == 1 {
		process_in_thread(mut pool, 0)
		return
	}
	mut workers := []thread{cap: njobs}
	for i in 0 .. njobs {
		workers << spawn process_in_thread(mut pool, i)
	}
	workers.wait()
	// The batch owns the handle array until all workers have joined.
	unsafe { workers.free() }
}

// process_in_thread does the actual work of worker thread.
// It is a workaround for the current inability to pass a
// method in a callback.
fn process_in_thread(mut pool PoolProcessor, task_id int) {
	cb := ThreadCB(pool.thread_cb)
	ilen := pool.items.len
	for {
		idx := int(C.atomic_fetch_add_u32(voidptr(&pool.ntask), 1))
		if idx >= ilen {
			break
		}
		res := cb(mut pool, idx, task_id)
		// idx is unique to this worker for the whole run, so this write
		// cannot race with another worker's write.
		pool.results[idx] = res
	}
}

// get_item - called by the worker callback.
// Retrieves a type safe instance of the currently processed item
pub fn (pool &PoolProcessor) get_item[T](idx int) T {
	return unsafe { *(&T(pool.items[idx])) }
}

// get_item_ptr returns the raw pointer for an item at `idx`.
pub fn (pool &PoolProcessor) get_item_ptr(idx int) voidptr {
	return pool.items[idx]
}

// get_result - called by the main thread to get a specific result.
// Retrieves a type safe instance of the produced result.
pub fn (pool &PoolProcessor) get_result[T](idx int) T {
	return unsafe { *(&T(pool.results[idx])) }
}

// get_results - get a list of type safe results in the main thread.
pub fn (pool &PoolProcessor) get_results[T]() []T {
	mut res := []T{cap: pool.results.len}
	for i in 0 .. pool.results.len {
		res << unsafe { *(&T(pool.results[i])) }
	}
	return res
}

// get_results_ref - get a list of type safe results in the main thread.
pub fn (pool &PoolProcessor) get_results_ref[T]() []&T {
	mut res := []&T{cap: pool.results.len}
	for i in 0 .. pool.results.len {
		res << unsafe { &T(pool.results[i]) }
	}
	return res
}

// get_result_pointers returns the raw result pointers in input order.
pub fn (pool &PoolProcessor) get_result_pointers() []voidptr {
	mut res := []voidptr{cap: pool.results.len}
	for result in pool.results {
		res << result
	}
	return res
}

// set_shared_context - can be called during the setup so that you can
// provide a context that is shared between all worker threads, like
// common options/settings.
pub fn (mut pool PoolProcessor) set_shared_context(context voidptr) {
	pool.shared_context = context
}

// get_shared_context - can be called in each worker callback, to get
// the context set by pool.set_shared_context
pub fn (pool &PoolProcessor) get_shared_context() voidptr {
	return pool.shared_context
}

// set_thread_context - can be called during the setup at the start of
// each worker callback, so that the worker callback can have some thread
// local storage area where it can write/read information that is private
// to the given thread, without worrying that it will get overwritten by
// another thread
pub fn (mut pool PoolProcessor) set_thread_context(idx int, context voidptr) {
	pool.thread_contexts[idx] = context
}

// get_thread_context - returns a pointer, that was set with
// pool.set_thread_context . This pointer is private to each thread.
pub fn (pool &PoolProcessor) get_thread_context(idx int) voidptr {
	return pool.thread_contexts[idx]
}
