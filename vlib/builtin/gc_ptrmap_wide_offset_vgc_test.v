// vtest vflags: -gc vgc
// vtest build: !race?
// A pointer field at a word offset outside the 64-bit ptrmap must make the
// struct use conservative scanning, so the out-of-range child stays marked.
module builtin

struct VGWideLeaf {
	v int
}

struct VGWideHolder {
mut:
	first &VGWideLeaf = unsafe { nil }
	pad   [63]u64
	last  &VGWideLeaf = unsafe { nil }
}

fn test_vgc_wide_ptrmap_offset_uses_conservative_scan() {
	$if vgc ? {
		gc_disable()
		holder := &VGWideHolder{
			first: &VGWideLeaf{ v: 11 }
			last:  &VGWideLeaf{ v: 22 }
		}
		vgc_clear_mark_bits()
		vgc_shade(uint(holder))
		vgc_drain_mark_work()
		for child in [holder.first, holder.last] {
			span := vgc_find_span(voidptr(child))
			idx := u32((uint(child) - span.base) / uint(span.elem_size))
			assert C.vgc_bitmap_get(span.mark_bits, idx) != 0
		}
		gc_enable()
	}
}
