// vtest vflags: -gc vgc
// vcalloc_noscan() promises zeroed memory. Small pointer-free objects are packed into one
// block, and that block can come from string.clone(), which does not need it cleared. When
// the block reuses memory freed by an earlier collection, the rest of it is not zero.
module builtin

fn dirty_small_noscan_blocks() {
	for i in 0 .. 200_000 {
		s := i.str().clone()
		assert s.len > 0
	}
}

fn nonzero_bytes(size int) int {
	// One byte and its NUL start a block that is not cleared, or reuse the current one.
	s := 'x'.clone()
	assert s.len == 1
	p := unsafe { &u8(vcalloc_noscan(size)) }
	mut n := 0
	for i in 0 .. size {
		if unsafe { p[i] } != 0 {
			n++
		}
	}
	return n
}

fn test_vgc_small_vcalloc_noscan_is_zeroed_in_a_reused_block() {
	for _ in 0 .. 10 {
		dirty_small_noscan_blocks()
		gc_collect()
	}
	for size in [1, 2, 3, 4, 7, 8, 12, 15] {
		mut dirty := 0
		for _ in 0 .. 1000 {
			if nonzero_bytes(size) != 0 {
				dirty++
			}
		}
		assert dirty == 0, '${dirty} of 1000 allocations of ${size} bytes are not zeroed'
	}
}
