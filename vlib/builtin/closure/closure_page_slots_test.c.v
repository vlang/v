module closure

fn closure_page_slots_callback() int {
	return 0
}

// Every slot handed out on a later closure page must be releasable, like those on the first page.
fn test_closures_on_later_pages_are_released() {
	closure_ensure_initialized()
	closure_mtx_lock_platform()
	live_before := g_closure.live.len
	slots := g_closure.v_page_size / closure_size
	closure_mtx_unlock_platform()
	// Three pages of closures always open at least two new pages.
	mut callbacks := []voidptr{cap: 3 * slots}
	for _ in 0 .. 3 * slots {
		callbacks << closure_create_with_data(voidptr(closure_page_slots_callback), unsafe { nil },
			false)
	}
	closure_mtx_lock_platform()
	mut unmanaged := 0
	for callback in callbacks {
		if !closure_is_managed(closure_exec_ptr(callback)) {
			unmanaged++
		}
	}
	closure_mtx_unlock_platform()
	for callback in callbacks {
		closure_try_destroy(callback)
	}
	closure_mtx_lock_platform()
	live_after := g_closure.live.len
	closure_mtx_unlock_platform()
	assert unmanaged == 0
	assert live_after == live_before
}
