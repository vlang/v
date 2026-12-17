module raster

// Hint pins: the stem curve is the documented linear stretch, the
// passthrough options are the identity, and trimming moves the box with the
// cut border.

fn test_hint_option_sets() {
	d := default_grid_fit_options()
	assert d.snap_lo == 16 && d.snap_hi == 240 && d.trim
	p := passthrough_grid_fit_options()
	assert p.snap_lo == 0 && p.snap_hi == 255 && !p.trim
}

fn test_hint_passthrough_is_identity() {
	src := GlyphBitmap{
		coverage: [u8(0), 17, 128, 255]
		width:    2
		height:   2
		left:     1
		top:      2
	}
	out := grid_fit_bitmap_opt(src, passthrough_grid_fit_options())
	assert out.coverage == src.coverage
	assert out.width == 2 && out.height == 2
	assert out.left == 1 && out.top == 2
}

fn test_hint_stem_curve() {
	src := GlyphBitmap{
		coverage: [u8(0), 16, 17, 128, 239, 240, 255]
		width:    7
		height:   1
	}
	opt := GridFitOptions{
		snap_lo: 16
		snap_hi: 240
		trim:    false
	}
	out := grid_fit_bitmap_opt(src, opt)
	// At or below lo drops out, at or above hi saturates, between stretches.
	assert out.coverage == [u8(0), 0, 1, 127, 253, 255, 255]
}

fn test_hint_inverted_window_is_identity() {
	src := GlyphBitmap{
		coverage: [u8(0), 100, 255]
		width:    3
		height:   1
	}
	out := grid_fit_bitmap_opt(src, GridFitOptions{
		snap_lo: 200
		snap_hi: 100
	})
	assert out.coverage == src.coverage
}

fn test_hint_default_trims_border() {
	src := GlyphBitmap{
		coverage: [u8(0), 0, 0, 0, 255, 0, 0, 0, 0]
		width:    3
		height:   3
		left:     5
		top:      5
	}
	out := grid_fit_bitmap(src)
	assert out.width == 1 && out.height == 1
	assert out.left == 4 && out.top == 4
	assert out.coverage == [u8(255)]
	all_zero := GlyphBitmap{
		coverage: [u8(0), 0, 0, 0]
		width:    2
		height:   2
	}
	assert grid_fit_bitmap(all_zero).is_empty()
	// No border to cut: the box survives unchanged.
	full := GlyphBitmap{
		coverage: [u8(255), 255, 255, 255]
		width:    2
		height:   2
		left:     3
		top:      3
	}
	kept := grid_fit_bitmap(full)
	assert kept.width == 2 && kept.height == 2
	assert kept.left == 3 && kept.top == 3
}

fn test_hint_empty_and_coverageless() {
	assert grid_fit_bitmap(GlyphBitmap{}).is_empty()
	short := GlyphBitmap{
		coverage: [u8(255)]
		width:    2
		height:   2
	}
	out := grid_fit_bitmap_opt(short, default_grid_fit_options())
	assert out.coverage.len == 1
	assert out.width == 2 && out.height == 2
	assert trim_empty_border(GlyphBitmap{}).is_empty()
	assert trim_empty_border(short).width == 2
}

fn test_hint_fit_bitmap_to_box() {
	src := GlyphBitmap{
		coverage: [u8(1), 2, 3, 4]
		width:    2
		height:   2
		left:     0
		top:      2
	}
	box := GlyphBitmap{
		width:  3
		height: 3
		left:   0
		top:    3
	}
	out := fit_bitmap_to_box(src, box)
	assert out.width == 3 && out.height == 3
	assert out.left == 0 && out.top == 3
	// src row 0 sits at pen y=2, so it lands on destination row 1.
	assert out.coverage == [u8(0), 0, 0, 1, 2, 0, 3, 4, 0]
	clip := GlyphBitmap{
		width:  1
		height: 1
		left:   0
		top:    2
	}
	assert fit_bitmap_to_box(src, clip).coverage == [u8(1)]
	assert fit_bitmap_to_box(GlyphBitmap{}, box).is_empty()
	assert fit_bitmap_to_box(src, GlyphBitmap{}).is_empty()
}

fn test_hint_coverage_sum() {
	b := GlyphBitmap{
		coverage: [u8(1), 2, 3]
		width:    3
		height:   1
	}
	assert b.coverage_sum() == 6
	assert GlyphBitmap{}.coverage_sum() == 0
}
