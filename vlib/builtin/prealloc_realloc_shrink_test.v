// Regression test: shrinking the most recent allocation must invalidate the
// known-zero boundary, or a later calloc skips its memset and returns the
// shrunk-away bytes.
// vtest vflags: -prealloc -gc none
module builtin

fn test_prealloc_calloc_zeroed_after_realloc_shrink() {
	$if prealloc {
		scope := unsafe { prealloc_scope_begin() }
		p := unsafe { malloc(64) }
		unsafe { vmemset(p, 42, 64) }
		q := unsafe { realloc_data(p, 64, 16) }
		// The shrink applies in place: the freed tail is still mapped here.
		assert q == p
		z := unsafe { vcalloc(16) }
		for i in 0 .. 16 {
			assert unsafe { z[i] } == 0
		}
		unsafe { prealloc_scope_end(scope) }
	}
}

fn test_prealloc_realloc_grow_in_place_keeps_prefix() {
	$if prealloc {
		scope := unsafe { prealloc_scope_begin() }
		p := unsafe { malloc(64) }
		unsafe { vmemset(p, 42, 64) }
		q := unsafe { realloc_data(p, 64, 128) }
		assert q == p
		for i in 0 .. 64 {
			assert unsafe { q[i] } == 42
		}
		// The grown allocation is live, so calloc past it must still zero.
		z := unsafe { vcalloc(16) }
		for i in 0 .. 16 {
			assert unsafe { z[i] } == 0
		}
		unsafe { prealloc_scope_end(scope) }
	}
}
