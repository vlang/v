module raster

// Quantize pins: threshold and level tables, the identity gamma table, and
// the exact 3x3 box-blur matrix over one center pixel.

fn test_quantize_mono_threshold() {
	src := GlyphBitmap{
		coverage: [u8(0), 126, 127, 128, 255]
		width:    5
		height:   1
		left:     1
		top:      2
	}
	out := quantize_mono(src)
	assert out.coverage == [u8(0), 0, 255, 255, 255]
	assert out.left == 1 && out.top == 2
	assert quantize_mono(GlyphBitmap{}).is_empty()
}

fn test_quantize_gray_levels() {
	gray2 := GlyphBitmap{
		coverage: [u8(0), 1, 42, 43, 85, 128, 170, 213, 255]
		width:    9
		height:   1
	}
	assert quantize_gray2(gray2).coverage == [u8(0), 0, 0, 85, 85, 170, 170, 255, 255]
	gray4 := GlyphBitmap{
		coverage: [u8(0), 8, 9, 17, 128, 255]
		width:    6
		height:   1
	}
	assert quantize_gray4(gray4).coverage == [u8(0), 0, 17, 17, 136, 255]
	short := GlyphBitmap{
		coverage: [u8(200)]
		width:    2
		height:   2
	}
	assert quantize_gray2(short).coverage.len == 1
	// gray4 shares the coverageless guard.
	assert quantize_gray4(short).coverage.len == 1
}

fn test_gamma_lut_identity_and_guards() {
	identity := gamma_lut(0.5, 1.0)
	assert identity.len == 256
	for i in 0 .. 256 {
		assert identity[i] == u8(i)
	}
	dark := gamma_lut(0.5, 0.0)
	for v in dark {
		assert v == 0
	}
	bright := gamma_lut(0.5, 2.2)
	assert bright[0] == 0
	assert bright[255] == 255
	for i in 1 .. 256 {
		assert bright[i] >= bright[i - 1]
	}
	flat := gamma_lut(0.0, 1.0)
	for v in flat {
		assert v == 0
	}
	// Negative contrast clamps at black; high contrast saturates at white.
	for v in gamma_lut(-1.0, 1.0) {
		assert v == 0
	}
	hot := gamma_lut(1.0, 1.0)
	assert hot[64] == 128
	assert hot[128] == 255
	assert hot[255] == 255
}

fn test_apply_lut_remaps() {
	mut inv := []u8{len: 256}
	for i in 0 .. 256 {
		inv[i] = u8(255 - i)
	}
	src := GlyphBitmap{
		coverage: [u8(0), 128, 255]
		width:    3
		height:   1
	}
	out := apply_lut(src, inv)
	assert out.coverage == [u8(255), 127, 0]
	// A table that is not 256 entries is ignored.
	short := apply_lut(src, []u8{len: 10})
	assert short.coverage == src.coverage
	assert apply_lut(GlyphBitmap{}, inv).is_empty()
	gapless := GlyphBitmap{
		coverage: [u8(1)]
		width:    2
		height:   2
	}
	assert apply_lut(gapless, inv).coverage.len == 1
	assert blur_bitmap(gapless, 1).coverage.len == 1
}

fn test_blur_bitmap_box() {
	center := GlyphBitmap{
		coverage: [u8(0), 0, 0, 0, 255, 0, 0, 0, 0]
		width:    3
		height:   3
		left:     2
		top:      2
	}
	one := blur_bitmap(center, 1)
	// Each pixel averages its in-bounds neighbours: 255/9 center, /6 edge,
	// /4 corner.
	assert one.coverage == [u8(63), 42, 63, 42, 28, 42, 63, 42, 63]
	two := blur_bitmap(center, 2)
	assert two.coverage == [u8(43), 46, 43, 46, 49, 46, 43, 46, 43]
	assert two.left == 2 && two.top == 2
	assert blur_bitmap(center, 0).coverage == center.coverage
	solid := GlyphBitmap{
		coverage: [u8(255), 255, 255, 255]
		width:    2
		height:   2
	}
	assert blur_bitmap(solid, 3).coverage == [u8(255), 255, 255, 255]
	assert blur_bitmap(GlyphBitmap{}, 1).is_empty()
}
