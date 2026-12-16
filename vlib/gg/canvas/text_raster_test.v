module canvas

import os

// The whole text path is pure V now, so these tests run on every platform.
// The font is versioned with V, not selected from the host's collection.
const text_test_font = $embed_file('../../../examples/assets/fonts/RobotoMono-Regular.ttf').to_bytes()

fn text_test_glyph(face &Typeface) u16 {
	index := face.font.glyph_index(`A`)
	assert index > 0
	return index
}

fn text_test_surface() !RasterSurface {
	return new_raster_surface(
		width:  72
		height: 64
		props:  SurfaceProps{ text_gamma: 1, text_contrast: 0 }
	)
}

fn test_typeface_owns_data_and_loads_the_same_file() {
	mut data := text_test_font.clone()
	defer { unsafe { data.free() } }
	mut face := Typeface.from_data(data)!
	defer { face.free() }
	for i in 0 .. data.len {
		data[i] = 0
	}
	path := os.join_path(@VMODROOT, 'examples', 'assets', 'fonts', 'RobotoMono-Regular.ttf')
	mut from_file := Typeface.from_file(path)!
	defer { from_file.free() }
	assert face.id != from_file.id
	mut surface := text_test_surface()!
	mut expected := text_test_surface()!
	glyph := text_test_glyph(face)
	surface.draw_glyphs(Font{ typeface: face }, [glyph], [Point{4, 24}], Point{}, Paint{})!
	expected.draw_glyphs(Font{ typeface: from_file }, [glyph], [Point{4, 24}], Point{}, Paint{})!
	assert surface.pixels == expected.pixels
	assert surface.pixels.any(it != 0)
}

// The compositor places a mask at (pen - left, baseline - top) and blends its
// coverage; this checks both against the rasterizer the typeface exposes.
fn test_drawn_coverage_lands_on_the_rasterized_box() {
	mut face := Typeface.from_data(text_test_font)!
	defer { face.free() }
	glyph := text_test_glyph(face)
	size := f32(24)
	pen := Point{10, 40}
	mut surface := text_test_surface()!
	surface.draw_glyphs(Font{
		typeface:      face
		size:          size
		hinting:       .none
		subpixel:      true
		baseline_snap: false
	}, [glyph], [pen], Point{}, Paint.rgba8(0, 0, 0, 255))!
	bmp := face.font.rasterize(glyph, f64(size), 0, 0)
	assert !bmp.is_empty()
	left := int(pen.x) + bmp.left
	top := int(pen.y) - bmp.top
	mut inked := 0
	for y in 0 .. surface.height {
		for x in 0 .. surface.width {
			mut expected := u32(0)
			if x >= left && x < left + bmp.width && y >= top && y < top + bmp.height {
				expected = u32(bmp.coverage[(y - top) * bmp.width + (x - left)]) << 24
			}
			assert surface.pixels[y * surface.width + x] == expected, 'pixel ${x},${y}'
			if expected != 0 {
				inked++
			}
		}
	}
	assert inked > 0
}

fn test_text_origin_translation_and_clipping() {
	mut face := Typeface.from_data(text_test_font)!
	defer { face.free() }
	font := Font{ typeface: face, size: 20, hinting: .none, subpixel: true }
	glyph := text_test_glyph(face)
	paint := Paint.rgba8(60, 120, 180, 128)
	mut direct := text_test_surface()!
	mut origin := text_test_surface()!
	mut transformed := text_test_surface()!
	direct.draw_glyphs(font, [glyph, glyph], [Point{7.25, 25}, Point{23.25, 25}], Point{},
		paint)!
	origin.draw_glyphs(font, [glyph, glyph], [Point{0.25, 20}, Point{16.25, 20}], Point{7, 5},
		paint)!
	transformed.set_matrix(Matrix.values([f32(1), 0, 7, 0, 1, 5, 0, 0, 1]!))
	transformed.draw_glyphs(font, [glyph, glyph], [Point{0.25, 20}, Point{16.25, 20}], Point{},
		paint)!
	assert direct.pixels == origin.pixels
	assert direct.pixels == transformed.pixels
	assert direct.pixels.any(it != 0)
	for pixel in direct.pixels {
		alpha := pixel >> 24
		assert pixel & 255 <= alpha
		assert (pixel >> 8) & 255 <= alpha
		assert (pixel >> 16) & 255 <= alpha
	}
	mut offscreen := text_test_surface()!
	offscreen.clear(0xff123456)
	offscreen.draw_glyphs(font, [glyph, glyph], [Point{-1000, 20}, Point{1000, 20}], Point{},
		paint)!
	assert offscreen.pixels.all(it == 0xff123456)
}

fn test_text_cache_is_bounded_and_faces_own_their_strikes() {
	clear_text_cache()
	defer { clear_text_cache() }
	mut first := Typeface.from_data(text_test_font)!
	mut second := Typeface.from_data(text_test_font)!
	defer { first.free() }
	defer { second.free() }
	glyph := text_test_glyph(first)
	mut surface := text_test_surface()!
	for i in 0 .. max_text_strikes {
		surface.draw_glyphs(Font{ typeface: first, size: f32(8 + i) }, [glyph], [Point{1, 50}],
			Point{}, Paint{})!
	}
	assert strike_cache.strikes.len == max_text_strikes
	oldest := strike_cache.strikes[0].rec.key()
	second_key := strike_cache.strikes[1].rec.key()
	surface.draw_glyphs(Font{ typeface: first, size: 8 }, [glyph], [Point{1, 50}], Point{}, Paint{})!
	surface.draw_glyphs(Font{ typeface: second }, [glyph], [Point{1, 50}], Point{}, Paint{})!
	assert strike_cache.strikes.len == max_text_strikes
	assert strike_cache.strikes.any(it.rec.key() == oldest)
	assert !strike_cache.strikes.any(it.rec.key() == second_key)
	first.free()
	first.free()
	assert strike_cache.strikes.len == 1
	assert strike_cache.strikes[0].rec.typeface_id == second.id
	before := surface.pixels.clone()
	defer { unsafe { before.free() } }
	surface.draw_glyphs(Font{ typeface: first }, [glyph], [Point{1, 25}], Point{}, Paint{}) or {
		assert err.msg().contains('freed')
		assert surface.pixels == before
		clear_text_cache()
		clear_text_cache()
		assert strike_cache.strikes.len == 0
		surface.draw_glyphs(Font{ typeface: second }, [glyph], [Point{1, 25}], Point{}, Paint{})!
		assert strike_cache.strikes.len == 1
		return
	}
	assert false, 'drawing with a freed typeface succeeded'
}

fn text_expect_draw_error(mut surface RasterSurface, font Font, glyphs []u16, positions []Point, paint Paint, message string) {
	before := surface.pixels.clone()
	defer { unsafe { before.free() } }
	surface.draw_glyphs(font, glyphs, positions, Point{}, paint) or {
		assert err.msg().contains(message)
		assert surface.pixels == before
		return
	}
	assert false, 'expected a text error containing ${message}'
}

fn test_text_reports_invalid_and_unsupported_inputs() {
	if _ := Typeface.from_data([]u8{}) {
		assert false, 'empty font accepted'
	} else {
		assert err.msg().contains('empty font')
	}
	if _ := Typeface.from_data([u8(0), 1, 2, 3]) {
		assert false, 'invalid font accepted'
	} else {
		assert err.msg().contains('cannot load the font data')
	}
	if _ := Typeface.from_ct_font(unsafe { nil }) {
		assert false, 'CTFont accepted'
	} else {
		assert err.msg().contains('CoreText')
	}
	mut face := Typeface.from_data(text_test_font)!
	defer { face.free() }
	glyph := text_test_glyph(face)
	font := Font{ typeface: face }
	positions := [Point{1, 25}]
	mut surface := text_test_surface()!
	surface.clear(0xff123456)
	text_expect_draw_error(mut surface, Font{}, [glyph], positions, Paint{}, 'without a typeface')
	text_expect_draw_error(mut surface, Font{ typeface: face, embolden: true }, [glyph],
		positions, Paint{}, 'bold')
	text_expect_draw_error(mut surface, Font{ typeface: face, size: 300 }, [glyph], positions,
		Paint{}, 'path rendering')
	text_expect_draw_error(mut surface, Font{ typeface: face, size: -1 }, [glyph], positions,
		Paint{}, 'invalid text size')
	text_expect_draw_error(mut surface, font, [glyph], []Point{}, Paint{}, 'positions')
	// A glyph id past the font's glyph count has no outline: it draws nothing
	// rather than failing, and the surface keeps its pixels.
	surface.draw_glyphs(font, [u16(65535)], positions, Point{}, Paint{})!
	assert surface.pixels.all(it == 0xff123456)
	text_expect_draw_error(mut surface, font, [glyph], positions, Paint{ style: .stroke },
		'stroked text')
	gradient := Paint{
		gradient: Gradient{
			p1:     Point{40, 0}
			colors: [
				Color4f{1, 0, 0, 1},
				Color4f{0, 0, 1, 1},
			]
		}
	}
	text_expect_draw_error(mut surface, font, [glyph], positions, gradient, 'gradient text')
	surface.set_matrix(Matrix.values([f32(1), 0, 0, 0, 1, 0, 0.1, 0, 1]!))
	text_expect_draw_error(mut surface, font, [glyph], positions, Paint{}, 'perspective')
	surface.set_matrix(Matrix.identity())
	surface.draw_glyphs(Font{ typeface: face, size: 0 }, [glyph], positions, Point{}, Paint{})!
	assert surface.pixels.all(it == 0xff123456)
	surface.props = SurfaceProps{ text_gamma: -1 }
	text_expect_draw_error(mut surface, font, [glyph], positions, Paint{}, 'gamma or contrast')
}
