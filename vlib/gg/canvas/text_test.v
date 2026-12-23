module canvas

import os

// The expected hashes were captured from LibWeb's Skia (m144, CPU raster)
// drawing the same runs into BGRA8 premultiplied sRGB surfaces with the
// Chromium text settings Vox uses (subpixel positioning, linear metrics,
// zero contrast). The glyph masks came from CoreGraphics, which the pure V
// text backend no longer uses, so the hashes are kept only as a record of
// the old native masks and are not compared. The tests below check every run
// without assuming another host has identical masks.

struct TextCase {
	name       string
	font       string
	size       f32
	antialias  bool // font-smoothing: antialiased (unhinted, gamma 1)
	width      int
	height     int
	background u32 // premultiplied 0xAARRGGBB, 0 for transparent
	matrix     [6]f32
	color      [4]u8
	origin     Point
	glyphs     []u16
	positions  []Point
	sha256     string
}

const identity_6 = [f32(1), 0, 0, 1, 0, 0]!

fn text_cases() []TextCase {
	arial := '/System/Library/Fonts/Supplemental/Arial.ttf'
	return [
		TextCase{
			name:      'black on transparent'
			font:      arial
			size:      16
			width:     120
			height:    40
			matrix:    identity_6
			color:     [u8(0), 0, 0, 255]!
			origin:    Point{4.25, 24}
			glyphs:    [u16(36), 37, 38, 39, 40]
			positions: [Point{0, 0}, Point{10.3, 0}, Point{21.7, 0}, Point{33.1, 0}, Point{44.9, 0}]
			sha256:    'a9ba124bbc22bb2a0c111dda5bff4850ce64112355f59304b2e8ea25c915cf68'
		},
		TextCase{
			name:       'opaque color on white'
			font:       arial
			size:       16
			width:      120
			height:     40
			background: 0xffffffff
			matrix:     identity_6
			color:      [u8(20), 60, 200, 255]!
			origin:     Point{4.6, 24.3}
			glyphs:     [u16(68), 69, 70, 71]
			positions:  [Point{0, 0}, Point{9.4, 0}, Point{18.2, 0}, Point{27.7, 0}]
			sha256:     '4f3d855ba0ebbfb2322961b4d65a95582f5e5d20a3ff934ada693fc754e80dd9'
		},
		TextCase{
			name:       'translucent color'
			font:       arial
			size:       13
			width:      120
			height:     40
			background: 0xffdce6f0
			matrix:     identity_6
			color:      [u8(200), 30, 30, 128]!
			origin:     Point{2.1, 20.5}
			glyphs:     [u16(68), 69, 70, 71, 72]
			positions:  [Point{0, 0}, Point{9.4, 0}, Point{18.2, 0}, Point{27.7, 0}, Point{37.1, 0}]
			sha256:     '510e57e9444e1c30173027a189cfbee7b91a239b2af29033aabd0516f6ddfff8'
		},
		TextCase{
			name:       'unhinted antialiased'
			font:       '/System/Library/Fonts/Supplemental/Georgia.ttf'
			size:       15
			antialias:  true
			width:      120
			height:     40
			background: 0xffffffff
			matrix:     identity_6
			color:      [u8(0), 0, 0, 255]!
			origin:     Point{3.3, 25}
			glyphs:     [u16(40), 41, 42]
			positions:  [Point{0, 0}, Point{9.4, 0}, Point{18.2, 0}]
			sha256:     '7287c7cf944fbf639b14dae4bafb5fee6e7623a83ebc520a65ee0c6ad682e310'
		},
		TextCase{
			name:       'rotated translucent'
			font:       '/System/Library/Fonts/Geneva.ttf'
			size:       15.14
			width:      160
			height:     64
			background: 0xff9211cc
			matrix:     [f32(0.991236), -0.1321, 0.1321, 0.991236, 8.841, 2.488]!
			color:      [u8(125), 140, 70, 175]!
			origin:     Point{11.856, 23.959}
			glyphs:     [u16(25), 27, 177, 185, 110, 127, 21]
			positions:  [Point{0, 0.9395}, Point{9.9026, 0}, Point{18.4504, 0}, Point{29.5345, 0},
				Point{34.6033, 0}, Point{42.1437, 0}, Point{51.343, 0}]
			sha256:     '89f87e394683aee0d4f21f00fe3b5a7699d906ad2636e499a3fdd99e91079b16'
		},
	]
}

fn text_case_font(c TextCase, typeface &Typeface) Font {
	mut font := Font{
		typeface:       typeface
		size:           c.size
		subpixel:       true
		linear_metrics: true
		edging:         .subpixel_antialias
	}
	if c.antialias {
		font.edging = .antialias
		font.hinting = .none
	}
	return font
}

fn render_text_case(c TextCase, font Font, offset Point, padding int) ![]u32 {
	mut surface := new_raster_surface(
		width:  c.width + 2 * padding
		height: c.height + 2 * padding
		props:  SurfaceProps{
			text_contrast: 0
			text_gamma:    if c.antialias { f32(1) } else { f32(0) }
		}
	)!
	surface.clear(c.background)
	m := c.matrix
	surface.set_matrix(Matrix.values([m[0], m[2], m[4] + offset.x + f32(padding), m[1], m[3],
		m[5] + offset.y + f32(padding), 0, 0, 1]!))
	mut positions := []Point{}
	for p in c.positions {
		positions << Point{p.x + c.origin.x, p.y + c.origin.y}
	}
	surface.draw_glyphs(font, c.glyphs, positions, Point{}, Paint.rgba8(c.color[0],
		c.color[1], c.color[2], c.color[3]))!
	return surface.pixels
}

fn test_glyph_runs_preserve_pixels_across_cache_and_integer_translation() {
	$if !macos {
		return
	}
	clear_text_cache()
	defer { clear_text_cache() }
	mut rendered := 0
	for c in text_cases() {
		if !os.exists(c.font) {
			eprintln('skipping ${c.name}: ${c.font} is missing')
			continue
		}
		mut typeface := Typeface.from_file(c.font)!
		defer { typeface.free() }
		font := text_case_font(c, typeface)
		pixels := render_text_case(c, font, Point{}, 0)!
		rendered++
		assert pixels.any(it != c.background), c.name
		for p in pixels {
			alpha := p >> 24
			assert (p & 0xff) <= alpha && ((p >> 8) & 0xff) <= alpha
				&& ((p >> 16) & 0xff) <= alpha, c.name
			if c.background >> 24 == 255 {
				assert alpha == 255, c.name
			}
		}
		if c.background == 0 {
			assert pixels.all((it & 0xffffff) == 0), c.name
			assert pixels.any((it >> 24) > 0 && (it >> 24) < 255), c.name
		}
		assert render_text_case(c, font, Point{}, 0)! == pixels, '${c.name}: cached glyphs'
		clear_text_cache()
		assert render_text_case(c, font, Point{}, 0)! == pixels, '${c.name}: regenerated glyphs'
		// Check that the original surface did not discard any mask pixels. The
		// translation comparisons below can then use its full raster as input.
		padding := 32
		padded := render_text_case(c, font, Point{}, padding)!
		padded_width := c.width + 2 * padding
		for y in 0 .. c.height + 2 * padding {
			for x in 0 .. padded_width {
				expected := if x >= padding && x < padding + c.width && y >= padding
					&& y < padding + c.height {
					pixels[(y - padding) * c.width + x - padding]
				} else {
					c.background
				}
				assert padded[y * padded_width + x] == expected, '${c.name}: source bounds'
			}
		}
		// Integer device translations preserve subpixel buckets and the masks.
		// The negative translation also clips the beginning/top of these runs.
		for offset in [Point{7, 5}, Point{-12, -16}] {
			mut shifted := []u32{len: pixels.len, init: c.background}
			for y in 0 .. c.height {
				for x in 0 .. c.width {
					dx := x + int(offset.x)
					dy := y + int(offset.y)
					if dx >= 0 && dx < c.width && dy >= 0 && dy < c.height {
						shifted[dy * c.width + dx] = pixels[y * c.width + x]
					}
				}
			}
			assert shifted.any(it != c.background), c.name
			assert render_text_case(c, font, offset, 0)! == shifted, '${c.name}: integer translation ${offset}'
		}
	}
	assert rendered > 0, 'none of the fixture glyph-run test fonts are installed'
}

fn test_gradient_text_is_rejected_without_changing_pixels() {
	$if !macos {
		return
	}
	mut face := Typeface.from_file('/System/Library/Fonts/Supplemental/Arial.ttf')!
	defer { face.free() }
	mut s := new_raster_surface(width: 40, height: 40)!
	s.clear(0xff123456)
	paint := Paint{
		gradient: Gradient{
			p1:     Point{40, 0}
			colors: [Color4f{1, 0, 0, 1}, Color4f{0, 0, 1, 1}]
		}
		dither:   true
	}
	s.draw_glyphs(Font{ typeface: face }, [u16(36)], [Point{5, 25}], Point{}, paint) or {
		assert err.msg().contains('gradient text')
		assert s.pixels.all(it == 0xff123456)
		return
	}
	assert false, 'unsupported gradient text was drawn as a solid color'
}

fn test_lowp_div255_is_exact() {
	$if macos || linux {
		// The NEON lowp div255 rounds correctly for every product of two bytes.
		for v in u32(0) .. 255 * 255 + 1 {
			assert div255(v) == (v + 127) / 255
		}
	}
}

fn test_pipeline_color_matches_append_constant_color() {
	$if macos || linux {
		// uniform_color slots hold (uint16_t)(premul * 255 + 0.5) of the float color.
		c := PipelineColor.from_sk_color(0x80c81e1e)
		assert c.r == 100 && c.g == 15 && c.b == 15 && c.a == 128
		assert !c.opaque
		assert PipelineColor.from_sk_color(0xff142896).opaque
	}
}

fn test_packed_glyph_id_subpixel_buckets() {
	$if macos || linux {
		// x keeps two subpixel bits, y is snapped when the baseline is horizontal.
		assert pack_glyph_id(7, Point{10.125, 3.5}, 3, 0) == u32(7) << 2
		assert pack_glyph_id(7, Point{10.375, 3.5}, 3, 0) == (u32(7) << 2 | 1)
		assert pack_glyph_id(7, Point{-0.375, 3.5}, 3, 0) == (u32(7) << 2 | 2)
		assert pack_glyph_id(7, Point{0.5, 0.75}, 3, u32(3) << 18) == (u32(7) << 2 | 2 | u32(3) << 18)
	}
}

fn test_unsupported_text_reports_errors() {
	$if !macos {
		return
	}
	path := '/System/Library/Fonts/Supplemental/Arial.ttf'
	if !os.exists(path) {
		return
	}
	typeface := Typeface.from_file(path)!
	mut surface := new_raster_surface(width: 32, height: 32)!
	paint := Paint.rgba8(0, 0, 0, 255)
	surface.draw_glyphs(Font{ typeface: typeface, size: 300 }, [u16(36)], [Point{1, 30}],
		Point{}, paint) or { assert err.msg().contains('path rendering') }
	surface.draw_glyphs(Font{ typeface: typeface, size: 12, embolden: true }, [u16(36)],
		[Point{1, 30}], Point{}, paint) or { assert err.msg().contains('bold') }
}

fn test_typeface_from_ct_font_is_unsupported() {
	Typeface.from_ct_font(unsafe { nil }) or {
		assert err.msg().contains('CoreText')
		return
	}
	assert false, 'CTFont wrapping succeeded without CoreText'
}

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
