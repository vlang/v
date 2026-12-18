// vtest vflags: -gc vgc
// The default object-queue marker must not pay for the GreenTea density
// counters: without -d vgc_mark_stats they are never updated, so a
// collection over a live pointer-heavy heap leaves them at zero.

struct MSNode {
mut:
	left  &MSNode = unsafe { nil }
	right &MSNode = unsafe { nil }
	val   int
}

@[noinline]
fn build_msnode(depth int) &MSNode {
	if depth == 0 {
		return &MSNode{
			val: 1
		}
	}
	return &MSNode{
		left:  build_msnode(depth - 1)
		right: build_msnode(depth - 1)
		val:   depth
	}
}

@[noinline]
fn count_msnode(n &MSNode) int {
	if isnil(n) {
		return 0
	}
	return 1 + count_msnode(n.left) + count_msnode(n.right)
}

fn test_vgc_default_mark_does_not_count_stats() {
	root := build_msnode(12)
	assert count_msnode(root) == 8191
	gc_collect()
	assert count_msnode(root) == 8191
	stats := vgc_mark_stats()
	assert stats.gc_cycles > 0
	assert stats.work_puts == 0
	assert stats.work_gets == 0
	assert stats.spans_visited == 0
	assert stats.objs_scanned == 0
}
