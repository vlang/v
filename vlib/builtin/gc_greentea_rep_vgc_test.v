// vtest vflags: -gc vgc -d vgc_greentea
// vtest build: !race?
// The single-object span fast path must keep scanning the original
// representative: shading same-span children re-enqueues the span and
// replaces rep_addr, but the replaced object has not been visited yet.
module builtin

struct GTRepLeaf {
	v int
}

struct GTRepNode {
mut:
	left  &GTRepNode = unsafe { nil }
	right &GTRepNode = unsafe { nil }
	leaf  &GTRepLeaf = unsafe { nil }
}

fn test_vgc_greentea_representative_keeps_grandchild_marked() {
	$if vgc ? {
		gc_disable()
		a := &GTRepNode{}
		b := &GTRepNode{}
		c := &GTRepNode{}
		d := &GTRepLeaf{ v: 42 }
		a.left = b
		a.right = c
		b.leaf = d
		assert vgc_find_span(voidptr(a)) == vgc_find_span(voidptr(b))
		assert vgc_find_span(voidptr(b)) == vgc_find_span(voidptr(c))
		vgc_clear_mark_bits()
		vgc_shade(uint(a))
		vgc_drain_mark_work()
		leaf_span := vgc_find_span(voidptr(d))
		leaf_idx := u32((uint(d) - leaf_span.base) / uint(leaf_span.elem_size))
		assert C.vgc_bitmap_get(leaf_span.mark_bits, leaf_idx) != 0
		gc_enable()
	}
}
