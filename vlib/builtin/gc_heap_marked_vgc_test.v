// vtest vflags: -gc vgc
// vtest build: !race?
// The sweep adds up the marked bytes (vgc_heap.heap_marked). It skips the spans that threads
// allocate from, but the live objects in them count as well.
@[has_globals]
module builtin

// vgc_test_count_marked adds up the marked bytes of all spans in a walk of its own.
fn vgc_test_count_marked() u64 {
	mut total := u64(0)
	mut arena := 0
	mut page := uint(0)
	for {
		span, next_arena, next_page := vgc_next_span(arena, page)
		if span == unsafe { nil } {
			break
		}
		arena = next_arena
		page = next_page
		if !span.in_use || span.mark_bits == unsafe { nil } {
			continue
		}
		mut count := u64(0)
		for i in 0 .. span.nelems {
			// The index is below nelems, the number of bits in the bitmap.
			if unsafe { span.mark_bits[i / 8] } & (u8(1) << (i % 8)) != 0 {
				count++
			}
		}
		total += count * u64(span.elem_size)
	}
	return total
}

fn test_live_objects_in_a_cached_span_are_counted() {
	$if vgc ? {
		mut kept := []voidptr{}
		for _ in 0 .. 3 {
			kept << vgc_malloc_noscan(1000)
		}
		last := kept[kept.len - 1]
		span := vgc_find_span(last)
		assert span != unsafe { nil }
		assert span.cached_by == C.vgc_get_cache_idx() + 1
		gc_collect()
		marked := C.vgc_atomic_load_u64(&vgc_heap.heap_marked)
		assert span.cached_by == C.vgc_get_cache_idx() + 1
		assert marked >= u64(span.elem_size)
		assert marked == vgc_test_count_marked()
		assert kept.len == 3
	}
}

fn test_live_objects_in_swept_spans_are_counted() {
	$if vgc ? {
		// These objects fill many spans, with one bitmap word or several, and a third of them
		// is garbage.
		mut kept := []voidptr{}
		for i in 0 .. 30000 {
			p := vgc_malloc_noscan(uint(16 + i % 7 * 100))
			if i % 3 != 0 {
				kept << p
			}
		}
		kept << vgc_malloc_noscan(100000)
		gc_collect()
		marked := C.vgc_atomic_load_u64(&vgc_heap.heap_marked)
		assert marked == vgc_test_count_marked()
		assert marked > 20000 * 16 + 100000
		assert kept.len == 20001
	}
}
