// vtest vflags: -prealloc -gc none
// Regression test: v_realloc must not panic for ordinary heap blocks just
// because the thread is outside a prealloc heap scope, and it must keep
// rejecting blocks that the prealloc arena owns.
module builtin

fn test_prealloc_owns_distinguishes_arena_and_ordinary_heap() {
	$if prealloc {
		arena_ptr := unsafe { malloc(64) }
		assert unsafe { prealloc_owns(arena_ptr) }

		token := unsafe { prealloc_heap_begin() }
		heap_ptr := unsafe { malloc(64) }
		// Entering the ordinary heap scope does not change what the arena owns:
		// v_realloc must still reject arena_ptr here.
		assert unsafe { prealloc_owns(arena_ptr) }
		unsafe { prealloc_heap_end(token) }

		assert !unsafe { prealloc_owns(heap_ptr) }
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

		assert !unsafe { prealloc_owns(p) }
		// p is ordinary heap memory, so v_realloc has to forward to the
		// platform realloc (previously this panicked).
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
