// vtest vflags: -gc vgc
// vtest build: !race?
// A struct with 22 strings followed by a child pointer reaches word 66
// (22 * 24 bytes = 528 bytes): the child cannot be named in the 64-bit
// pointer map, so the struct must fall back to conservative scanning.
// Counting a string as two words would estimate offset 44, emit `1ULL << 66`
// (undefined behavior) and miss the child.
module builtin

struct VGCStringHeavyLeaf {
	v int
}

struct VGCStringHeavy {
	s00   string
	s01   string
	s02   string
	s03   string
	s04   string
	s05   string
	s06   string
	s07   string
	s08   string
	s09   string
	s10   string
	s11   string
	s12   string
	s13   string
	s14   string
	s15   string
	s16   string
	s17   string
	s18   string
	s19   string
	s20   string
	s21   string
	child &VGCStringHeavyLeaf
}

fn test_vgc_string_heavy_struct_child_is_marked() {
	$if vgc ? {
		gc_disable()
		p := &VGCStringHeavy{
			child: &VGCStringHeavyLeaf{ v: 7 }
		}
		parent_span := vgc_find_span(voidptr(p))
		assert parent_span != unsafe { nil }
		assert !parent_span.has_ptrmap
		vgc_clear_mark_bits()
		vgc_shade(uint(p))
		vgc_drain_mark_work()
		child_span := vgc_find_span(voidptr(p.child))
		child_idx := u32((uint(p.child) - child_span.base) / uint(child_span.elem_size))
		assert C.vgc_bitmap_get(child_span.mark_bits, child_idx) != 0
		assert p.child.v == 7
		gc_enable()
	}
}
