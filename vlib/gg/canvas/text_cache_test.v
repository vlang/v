module canvas

// The whole text path is pure V now, so these cache and ownership tests run on
// every platform. The font is versioned with V rather than taken from the host.
const cache_test_font = $embed_file('../../../examples/assets/fonts/RobotoMono-Regular.ttf').to_bytes()

fn cache_test_typeface() !&Typeface {
	return Typeface.from_data(cache_test_font)
}

fn test_typeface_free_is_idempotent_and_rejects_reuse() {
	clear_text_cache()
	defer { clear_text_cache() }
	mut face := cache_test_typeface()!
	face.free()
	face.free()
	mut s := new_raster_surface(width: 40, height: 40)!
	s.clear(0xff123456)
	s.draw_glyphs(Font{ typeface: face }, [u16(36)], [Point{2, 25}], Point{}, Paint{}) or {
		assert err.msg().contains('freed')
		assert s.pixels.all(it == 0xff123456)
		return
	}
	assert false, 'a freed typeface was rasterized'
}

fn test_strike_cache_is_bounded_and_preserves_recently_used_entries() {
	clear_text_cache()
	defer { clear_text_cache() }
	mut face := cache_test_typeface()!
	defer { face.free() }
	mut s := new_raster_surface(width: 80, height: 80)!
	for i in 0 .. max_text_strikes {
		s.draw_glyphs(Font{ typeface: face, size: f32(8 + i) }, [u16(36)], [Point{1, 60}],
			Point{}, Paint{})!
	}
	assert strike_cache.strikes.len == max_text_strikes
	oldest := strike_cache.strikes[0].rec.key()
	second := strike_cache.strikes[1].rec.key()
	s.draw_glyphs(Font{ typeface: face, size: 8 }, [u16(36)], [Point{1, 60}], Point{}, Paint{})!
	assert strike_cache.strikes.last().rec.key() == oldest
	s.draw_glyphs(Font{ typeface: face, size: f32(8 + max_text_strikes) }, [u16(36)],
		[Point{1, 60}], Point{}, Paint{})!
	assert strike_cache.strikes.len == max_text_strikes
	assert strike_cache.strikes.any(it.rec.key() == oldest)
	assert !strike_cache.strikes.any(it.rec.key() == second)
	clear_text_cache()
	clear_text_cache()
	assert strike_cache.strikes.len == 0
	// Clearing cached strikes does not close the caller's face.
	s.draw_glyphs(Font{ typeface: face, size: 8 }, [u16(36)], [Point{1, 60}], Point{}, Paint{})!
	assert strike_cache.strikes.len == 1
}

fn test_glyph_cache_limits_masks_and_regenerates_identical_pixels() {
	clear_text_cache()
	defer { clear_text_cache() }
	mut face := cache_test_typeface()!
	defer { face.free() }
	assert face.font.num_glyphs() > 512
	rec := make_rec(Font{ typeface: face, size: 128 }, 0xff000000, SurfaceProps{},
		RasterMatrix.identity())!
	mut strike := find_or_create_strike(rec, face)!
	first := strike.glyph(u32(36) << 2)!
	expected := first.image.clone()
	defer { unsafe { expected.free() } }
	assert expected.len > 0
	for id in 37 .. 550 {
		strike.glyph(u32(id) << 2)!
		assert strike.glyphs.len <= max_strike_glyphs
		assert strike.image_bytes <= max_strike_image_bytes
	}
	assert u32(36) << 2 !in strike.glyph_index
	regenerated := strike.glyph(u32(36) << 2)!
	assert regenerated.image == expected
}

fn test_typeface_free_removes_only_its_owned_strikes() {
	clear_text_cache()
	defer { clear_text_cache() }
	mut first := cache_test_typeface()!
	mut second := cache_test_typeface()!
	defer { second.free() }
	mut s := new_raster_surface(width: 40, height: 40)!
	for face in [first, second] {
		s.draw_glyphs(Font{ typeface: face }, [u16(36)], [Point{2, 25}], Point{}, Paint{})!
	}
	assert strike_cache.strikes.len == 2
	first.free()
	assert strike_cache.strikes.len == 1
	assert strike_cache.strikes[0].rec.typeface_id == second.id
	s.draw_glyphs(Font{ typeface: second }, [u16(36)], [Point{2, 25}], Point{}, Paint{})!
}
