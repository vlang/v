// vtest vflags: -prealloc -gc none
// Regression test: v_realloc must not panic for ordinary heap blocks just
// because the thread is outside a prealloc heap scope, and it must keep
// arena blocks away from the platform allocator.
module builtin

fn test_prealloc_owns_distinguishes_arena_and_ordinary_heap() {
	$if prealloc {
		arena_ptr := unsafe { malloc(64) }
		assert unsafe { prealloc_block_available(arena_ptr) >= 64 }

		token := unsafe { prealloc_heap_begin() }
		heap_ptr := unsafe { malloc(64) }
		// Entering the ordinary heap scope does not change what the arena owns:
		// v_realloc must still reject arena_ptr here.
		assert unsafe { prealloc_block_available(arena_ptr) >= 64 }
		unsafe { prealloc_heap_end(token) }

		assert unsafe { prealloc_block_available(heap_ptr) == -1 }
		// The ordinary block is only freeable while the ordinary heap is selected.
		free_token := unsafe { prealloc_heap_begin() }
		unsafe { free(heap_ptr) }
		unsafe { prealloc_heap_end(free_token) }
	}
}

fn test_v_realloc_ordinary_heap_block_outside_prealloc_scope() {
	$if prealloc {
		token := unsafe { prealloc_heap_begin() }
		p := unsafe { malloc(64) }
		for i in 0 .. 64 {
			unsafe { p[i] = u8(i + 1) }
		}
		unsafe { prealloc_heap_end(token) }

		assert unsafe { prealloc_block_available(p) == -1 }
		// p is ordinary heap memory, so v_realloc has to forward to the
		// platform realloc even outside the heap scope.
		q := unsafe { v_realloc(p, 128) }
		assert q != unsafe { nil }
		for i in 0 .. 64 {
			assert unsafe { q[i] } == u8(i + 1)
		}
		unsafe { q[127] = 7 }

		free_token := unsafe { prealloc_heap_begin() }
		unsafe { free(q) }
		unsafe { prealloc_heap_end(free_token) }
	}
}

fn test_realloc_knows_suspended_and_retained_prealloc_blocks() {
	$if prealloc {
		unsafe {
			scope := prealloc_scope_begin()
			p := malloc(64)
			p[0] = 29
			p[63] = 77
			available := prealloc_block_available(p)
			assert available >= 64
			state := prealloc_scope_suspend(scope)
			assert state != nil
			assert prealloc_block_available(p) == available
			q := v_realloc(p, 128)
			assert q[0] == 29
			assert q[63] == 77
			prealloc_scope_resume(scope, state)
			other := malloc(16)
			address := uint(other)
			handle := prealloc_scope_retain_current()
			prealloc_scope_leave(scope)
			assert prealloc_block_available(&u8(address)) >= 16
			prealloc_scope_free_after(scope)
			assert prealloc_block_available(&u8(address)) >= 16
			prealloc_scope_release(handle)
			assert prealloc_block_available(&u8(address)) == -1
		}
	}
}
