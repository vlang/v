module raster

// Synth pins: the FreeType em/24 default, explicit overrides, max-dilation
// embolden with its grown box, and a linear shear that trims to the ink.

fn test_synth_default_strength() {
	assert default_embolden_strength_px(32) == 32.0 / 24.0
	assert default_embolden_strength_px(24) == 1.0
	assert default_embolden_strength_px(0) == 0
	assert default_embolden_strength_px(-8) == 0
}

fn test_synth_effective_options() {
	assert SynthOptions{ strength_px: 2, em_px: 24 }.effective_strength() == 2
	assert SynthOptions{ em_px: 24 }.effective_strength() == 1
	assert SynthOptions{}.effective_strength() == 0
	assert SynthOptions{ slant: 0.5 }.effective_slant() == 0.5
	assert SynthOptions{}.effective_slant() == default_oblique_slant
}

fn test_synth_identity() {
	src := GlyphBitmap{
		coverage: [u8(10), 20, 30, 40]
		width:    2
		height:   2
		left:     1
		top:      1
	}
	out := apply_synth(src, SynthOptions{})
	assert out.coverage == src.coverage
	assert out.width == 2 && out.height == 2
	assert out.left == 1 && out.top == 1
}

fn test_synth_embolden_dilates() {
	src := GlyphBitmap{
		coverage: [u8(0), 0, 0, 0, 255, 0, 0, 0, 0]
		width:    3
		height:   3
		left:     0
		top:      3
	}
	out := embolden_bitmap(src, 1)
	assert out.width == 5 && out.height == 5
	assert out.left == 1 && out.top == 4
	assert out.coverage == [
		u8(0),
		0,
		0,
		0,
		0,
		0,
		255,
		255,
		255,
		0,
		0,
		255,
		255,
		255,
		0,
		0,
		255,
		255,
		255,
		0,
		0,
		0,
		0,
		0,
		0,
	]
	// A sub-pixel strength still dilates by one pixel; zero is identity.
	assert embolden_bitmap(src, 0.4).width == 5
	assert embolden_bitmap(src, 0).width == 3
	full := GlyphBitmap{
		coverage: [u8(255), 255, 255, 255]
		width:    2
		height:   2
	}
	big := embolden_bitmap(full, 1)
	assert big.width == 4 && big.height == 4
	for v in big.coverage {
		assert v == 255
	}
	// A coverageless box is left alone by both transforms.
	short := GlyphBitmap{
		coverage: [u8(255)]
		width:    2
		height:   2
	}
	assert embolden_bitmap(short, 1).coverage.len == 1
	assert oblique_bitmap(short, 0.5).coverage.len == 1
}

fn test_synth_oblique_shears() {
	src := GlyphBitmap{
		coverage: [u8(255), 255, 255, 255]
		width:    2
		height:   2
		left:     0
		top:      2
	}
	out := oblique_bitmap(src, 0.5)
	assert out.width == 3 && out.height == 2
	assert out.left == 0 && out.top == 2
	assert out.coverage == [u8(0), 255, 255, 128, 255, 128]
	assert oblique_bitmap(src, 0).coverage == src.coverage
	assert oblique_bitmap(GlyphBitmap{
		coverage: [u8(0)]
		width:    1
		height:   1
	}, 1.0).is_empty()
}

fn test_synth_order_embolden_then_oblique() {
	src := GlyphBitmap{
		coverage: [u8(255)]
		width:    1
		height:   1
	}
	out := apply_synth(src, SynthOptions{
		embolden:    true
		oblique:     true
		strength_px: 1
		slant:       0.5
	})
	// Bold first grows the box to 3x3 at left/top 1; the shear then widens
	// it to 5 columns and moves left to 2. The reverse order would leave a
	// 3x3 box at left 1.
	assert out.width == 5 && out.height == 3
	assert out.left == 2 && out.top == 1
	assert out.coverage == [
		u8(0),
		128,
		255,
		255,
		128,
		0,
		255,
		255,
		255,
		0,
		128,
		255,
		255,
		128,
		0,
	]
}
