// vtest ownership
// vtest vflags: -ownership
module main

import sync.pool

fn borrow_item(mut p pool.PoolProcessor, idx int, task_id int) voidptr {
	p.set_thread_context(task_id, p.get_shared_context())
	return p.get_item_ptr(idx)
}

fn test_owned_pool_processor_reuse() {
	items := [u8(11), 22, 33]!
	{
		owner := pool.new_owned_pool_processor(maxjobs: 1, callback: borrow_item)
		mut p := owner.get()
		// Keep the backing storage alive across both batches and owner cleanup.
		data := unsafe { voidptr(&items[0]) }
		p.set_shared_context(data)
		p.work_on_items(unsafe { data.vbytes(items.len) })
		assert p.get_thread_context(0) == p.get_shared_context()
		assert p.get_result[u8](1) == 22
		p.set_max_jobs(2)
		p.work_on_items(unsafe { data.vbytes(items.len) })
		assert p.get_result[u8](2) == 33
		p.set_max_jobs(4)
		p.work_on_items(unsafe { data.vbytes(1) })
		assert p.get_result[u8](0) == 11
		mut used := 0
		for id in 0 .. 4 {
			if p.get_thread_context(id) == data {
				used++
			}
		}
		assert used == 1
	}
	assert items[0] == 11
}

fn test_owned_pool_processor_early_release() {
	mut owner := pool.new_owned_pool_processor(maxjobs: 1)
	owner.drop()
	owner.drop()
}

fn test_owned_pool_processor_without_work() {
	owner := pool.new_owned_pool_processor(maxjobs: 1)
	assert voidptr(owner.get()) == voidptr(owner.get())
}
