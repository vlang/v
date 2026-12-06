// vtest vflags: -gc vgc -d vgc_greentea
// vtest build: !race?
// GreenTea single-object fast path must mark the representative scanned
// before visiting its edges. Scanning it can shade a same-span child, which
// re-enqueues the span and replaces `rep_addr`; marking the stale address
// afterwards would mark the new representative without scanning it, leaving
// its children unmarked and eligible for reclamation.
//
// The queue is driven directly (shade only the root, then drain) so no
// conservative stack scan can shade the children first and mask the bug.
module builtin

struct GTRepNode {
mut:
	first  &GTRepNode = unsafe { nil }
	second &GTRepNode = unsafe { nil }
	n      int
}

fn gtrep_span_index(span &VGC_Span, p &GTRepNode) u32 {
	return u32((uint(voidptr(p)) - span.base) / uint(span.elem_size))
}

fn gtrep_is_marked(span &VGC_Span, p &GTRepNode) bool {
	return C.vgc_bitmap_get(span.mark_bits, gtrep_span_index(span, p)) != 0
}

fn test_vgc_greentea_representative_scanned_before_children() {
	mut a := &GTRepNode{}
	mut b := &GTRepNode{}
	c := &GTRepNode{}
	d := &GTRepNode{
		n: 42
	}
	a.first = b
	a.second = c
	b.first = d
	// The four nodes are allocated back to back, so they share one span.
	span := vgc_find_span(voidptr(a))
	assert span != unsafe { nil }
	assert vgc_find_span(voidptr(b)) == span
	assert vgc_find_span(voidptr(c)) == span
	assert vgc_find_span(voidptr(d)) == span
	// Fresh marking state, as at the start of a collection cycle.
	vgc_clear_mark_bits()
	// Shade only the root, then drain exactly like the marker does.
	vgc_shade(uint(voidptr(a)))
	vgc_drain_spanq()
	assert vgc_heap.spanq_len == 0
	assert gtrep_is_marked(span, a)
	assert gtrep_is_marked(span, b)
	assert gtrep_is_marked(span, c)
	// The grandchild is reachable only through the re-enqueued
	// representative: with the stale-rep bitmap update it stays unmarked.
	assert gtrep_is_marked(span, d)
	assert d.n == 42
}
