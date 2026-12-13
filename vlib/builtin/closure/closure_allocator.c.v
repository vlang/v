module closure

// Process-owned bookkeeping uses the configured ordinary allocator rather
// than a caller's scoped arena. Never keep this scope around a user drop.
@[inline]
fn closure_allocator_begin() voidptr {
	$if prealloc {
		return unsafe { prealloc_heap_begin() }
	} $else $if !no_builtin_arena ? {
		return unsafe { v_arena_suspend() }
	}
	return unsafe { nil }
}

@[inline]
fn closure_allocator_end(previous voidptr) {
	$if prealloc {
		unsafe { prealloc_heap_end(previous) }
	} $else $if !no_builtin_arena ? {
		unsafe { v_arena_resume(previous) }
	}
}
