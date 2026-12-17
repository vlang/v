module raster

// Accessor pins: out-of-range ink reads answer zero and an empty bitmap is
// exactly one with no box.

fn test_glyph_bitmap_accessors() {
	b := GlyphBitmap{
		coverage: [u8(1), 2, 3, 4]
		width:    2
		height:   2
	}
	assert !b.is_empty()
	assert b.ink(0, 0) == 1
	assert b.ink(1, 1) == 4
	assert b.ink(-1, 0) == 0
	assert b.ink(0, -1) == 0
	assert b.ink(2, 0) == 0
	assert b.ink(0, 2) == 0
	assert GlyphBitmap{}.is_empty()
}
