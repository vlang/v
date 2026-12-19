module raster

// Pack pins: bottom-left placement, skyline merge, rejection when a rect
// does not fit, and reset returning the atlas to its root node.

fn pack_expect(mut a PackAtlas, w int, h int, want_x int, want_y int) {
	x, y := a.insert(w, h) or { panic('insert ${w}x${h} did not fit') }
	assert x == want_x && y == want_y, 'insert(${w}x${h}) = (${x}, ${y}), want (${want_x}, ${want_y})'
}

fn pack_expect_none(mut a PackAtlas, w int, h int) {
	a.insert(w, h) or { return }
	assert false, 'insert(${w}x${h}) should not fit'
}

fn test_pack_new_atlas() {
	a := new_pack_atlas(8, 4)
	assert !a.is_empty()
	assert a.width == 8 && a.height == 4
	assert a.nodes.len == 1
	assert a.nodes[0].x == 0 && a.nodes[0].y == 0
	assert a.nodes[0].width == 8
	bad := new_pack_atlas(0, 4)
	assert bad.is_empty()
	assert bad.nodes.len == 0
}

fn test_pack_row_and_stack() {
	mut a := new_pack_atlas(8, 8)
	pack_expect(mut a, 4, 4, 0, 0)
	pack_expect(mut a, 4, 4, 4, 0)
	pack_expect(mut a, 8, 4, 0, 4)
	pack_expect_none(mut a, 1, 1)
}

fn test_pack_row_merges_skyline() {
	mut a := new_pack_atlas(8, 4)
	pack_expect(mut a, 2, 2, 0, 0)
	pack_expect(mut a, 2, 2, 2, 0)
	pack_expect(mut a, 2, 2, 4, 0)
	pack_expect(mut a, 2, 2, 6, 0)
	// The four top edges merged into one skyline node of full width at y=2.
	assert a.nodes[0].x == 0 && a.nodes[0].y == 2
	assert a.nodes[0].width == 8
	pack_expect(mut a, 2, 2, 0, 2)
}

fn test_pack_rejects_oversize() {
	mut a := new_pack_atlas(4, 4)
	pack_expect_none(mut a, 5, 1)
	pack_expect_none(mut a, 1, 5)
	pack_expect_none(mut a, 0, 1)
	pack_expect_none(mut a, 1, 0)
	mut empty := new_pack_atlas(0, 0)
	pack_expect_none(mut empty, 1, 1)
}

fn test_pack_exact_fit() {
	mut a := new_pack_atlas(4, 4)
	pack_expect(mut a, 4, 4, 0, 0)
	pack_expect_none(mut a, 1, 1)
}

fn test_pack_reset() {
	mut a := new_pack_atlas(8, 8)
	pack_expect(mut a, 4, 4, 0, 0)
	a.reset(8, 8)
	assert a.nodes.len == 1
	assert a.nodes[0].width == 8
	pack_expect(mut a, 8, 8, 0, 0)
	a.reset(0, 0)
	assert a.is_empty()
	assert a.nodes.len == 0
	a.reset(2, 2)
	assert a.nodes.len == 1
	pack_expect(mut a, 2, 2, 0, 0)
}
