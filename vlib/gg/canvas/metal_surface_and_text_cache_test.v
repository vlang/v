// vtest build: macos
module canvas

import crypto.sha256

const gradient_stops = [Color4f{1, 0, 0, 1}, Color4f{0, 1, 0, 1}, Color4f{0, 0, 1, 1}]

fn gradient_scene_hash(mut ctx GpuContext, rotated_radial bool) !string {
	mut s := ctx.new_surface(width: 64, height: 48)!
	defer {
		s.free()
	}
	s.clear(Color4f{})
	mut paint := Paint{
		anti_alias: true
		dither:     true
	}
	if rotated_radial {
		s.clip_rrect(RRect.rect_radii(Rect.ltrb(4, 4, 60, 44), [Point{12, 12}, Point{12, 12},
			Point{12, 12}, Point{12, 12}]!), .intersect, true)!
		paint.gradient = Gradient{
			kind:      .radial
			p0:        Point{32, 24}
			radius:    30
			colors:    gradient_stops
			positions: [f32(0), 0.5, 1]
			premul:    true
		}
		s.set_matrix(Matrix.values([f32(0.8660254), -0.5, 20, 0.5, 0.8660254, -6, 0, 0, 1]!))
		s.draw_rect(Rect.ltrb(4, 4, 40, 30), paint)!
	} else {
		paint.gradient = Gradient{
			kind:      .linear
			p0:        Point{4, 4}
			p1:        Point{60, 40}
			colors:    gradient_stops
			positions: [f32(0), 0.5, 1]
		}
		s.draw_rect(Rect.ltrb(2, 2, 62, 46), paint)!
	}
	mut px := []u8{len: 64 * 48 * 4}
	s.read_pixels(px.data, 64 * 4)!
	return sha256.sum(px).hex()[..16]
}

// The SHA-256 prefixes of Skia Graphite's pixels for the same draws: a
// pixel-aligned linear gradient rect (cover bounds), and a rotated rect with
// a premultiplied radial gradient under an rrect clip (analytic rrect with
// the analytic clip shader).
fn test_gradients_match_graphite_pixels() {
	mut ctx := new_gpu_context() or {
		eprintln('skipping: ${err}')
		return
	}
	defer {
		ctx.free()
	}
	assert gradient_scene_hash(mut ctx, false)! == '3b90b310064516c5'
	assert gradient_scene_hash(mut ctx, true)! == '2dded391c5fb0c20'
}

fn gradient_path_hash(mut ctx GpuContext, stroke bool) !string {
	mut s := ctx.new_surface(width: 64, height: 48)!
	defer {
		s.free()
	}
	s.clear(Color4f{})
	s.clip_rrect(RRect.rect_radii(Rect.ltrb(3, 3, 61, 45), [Point{8, 8}, Point{8, 8}, Point{8, 8},
		Point{8, 8}]!), .intersect, true)!
	mut b := PathBuilder{}
	if stroke {
		b.move_to(4, 4)
		b.line_to(60, 10)
		b.line_to(20, 44)
	} else {
		b.move_to(32, 2)
		b.line_to(40, 44)
		b.line_to(6, 16)
		b.line_to(58, 16)
		b.line_to(24, 44)
		b.close()
	}
	s.draw_path(b.detach(), Paint{
		anti_alias:   true
		dither:       true
		style:        if stroke { PaintStyle.stroke } else { PaintStyle.fill }
		stroke_width: 3
		gradient:     Gradient{
			kind:      .linear
			p0:        Point{4, 4}
			p1:        Point{60, 40}
			colors:    if stroke {
				[Color4f{1, 0, 0, 1}, Color4f{1, 1, 0, 1}, Color4f{0, 1, 0, 1}, Color4f{0, 1, 1, 1},
					Color4f{0, 0, 1, 1}, Color4f{1, 0, 1, 1}]
			} else {
				gradient_stops
			}
			positions: if stroke {
				[f32(0), 0.2, 0.4, 0.6, 0.8, 1]
			} else {
				[f32(0), 0.5, 1]
			}
			premul:    stroke
		}
	})!
	mut px := []u8{len: 64 * 48 * 4}
	s.read_pixels(px.data, 64 * 4)!
	return sha256.sum(px).hex()[..16]
}

// Graphite's pixels for gradient paths under an rrect clip: a concave fill
// (stencil wedges, then the cover-bounds gradient shader) and a stroke.
fn test_gradient_paths_match_graphite_pixels() {
	mut ctx := new_gpu_context() or {
		eprintln('skipping: ${err}')
		return
	}
	defer {
		ctx.free()
	}
	assert gradient_path_hash(mut ctx, false)! == '034ed0ac42400a65'
	assert gradient_path_hash(mut ctx, true)! == '44d14951e590f9a8'
}

// Graphite's pixels for an inverse even-odd path: even-odd stencil wedges,
// then the inverse cover of the scissor where the stencil is zero.
fn test_inverse_fills_match_graphite_pixels() {
	mut ctx := new_gpu_context() or {
		eprintln('skipping: ${err}')
		return
	}
	defer {
		ctx.free()
	}
	mut s := ctx.new_surface(width: 64, height: 48)!
	defer {
		s.free()
	}
	s.clear(Color4f{})
	mut b := PathBuilder{}
	b.move_to(4.4044533115656295, 9.05474489751748)
	b.cubic_to(5.275330990981304, 8.44699277472387, 5.630927183102384, 6.323505941470868,
		2.0960942432789023, 5.116001526384584)
	b.cubic_to(2.6403499688462855, 8.264720441454003, 4.3405849236372935, 6.065771144271345,
		2.2923395909772486, 6.1651676076721085)
	b.close()
	b.set_fill_type(.inverse_even_odd)
	s.draw_path(b.detach(), Paint{})!
	mut px := []u8{len: 64 * 48 * 4}
	s.read_pixels(px.data, 64 * 4)!
	assert sha256.sum(px).hex()[..16] == '9b08627a29d8eb90'
}

fn C.CFGetRetainCount(ref voidptr) i64

fn test_wrapped_typeface_releases_its_retained_font_and_rejects_reuse() {
	$if macos {
		mut face := Typeface.from_file('/System/Library/Fonts/Supplemental/Arial.ttf')!
		defer { face.free() }
		before := C.CFGetRetainCount(face.ct_font)
		mut wrapped := Typeface.from_ct_font(face.ct_font)!
		assert C.CFGetRetainCount(face.ct_font) == before + 1
		wrapped.free()
		wrapped.free()
		assert C.CFGetRetainCount(face.ct_font) == before
		mut s := new_raster_surface(width: 40, height: 40)!
		s.clear(0xff123456)
		s.draw_glyphs(Font{ typeface: wrapped }, [u16(36)], [Point{2, 25}], Point{}, Paint{}) or {
			assert err.msg().contains('freed')
			assert s.pixels.all(it == 0xff123456)
			return
		}
		assert false, 'a freed font was passed to CoreText'
	}
}

fn test_strike_cache_is_bounded_and_preserves_recently_used_entries() {
	$if macos {
		clear_text_cache()
		defer { clear_text_cache() }
		mut face := Typeface.from_file('/System/Library/Fonts/Supplemental/Arial.ttf')!
		defer { face.free() }
		mut s := new_raster_surface(width: 80, height: 80)!
		for i in 0 .. max_text_strikes {
			s.draw_glyphs(Font{ typeface: face, size: f32(8 + i) }, [u16(36)],
				[Point{1, 60}], Point{}, Paint{})!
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
		// Clearing native strike resources does not close the caller's face.
		s.draw_glyphs(Font{ typeface: face, size: 8 }, [u16(36)], [Point{1, 60}], Point{}, Paint{})!
		assert strike_cache.strikes.len == 1
	}
}

fn test_glyph_cache_limits_masks_and_regenerates_identical_pixels() {
	$if macos {
		clear_text_cache()
		defer { clear_text_cache() }
		mut face := Typeface.from_file('/System/Library/Fonts/Supplemental/Arial.ttf')!
		defer { face.free() }
		rec := make_rec(Font{ typeface: face, size: 128 }, 0xff000000,
			SurfaceProps{}, RasterMatrix.identity())!
		mut strike := find_or_create_strike(rec, face)!
		first := strike.glyph(u32(36) << 2)!
		expected := first.image.clone()
		defer { unsafe { expected.free() } }
		for id in 37 .. 550 {
			strike.glyph(u32(id) << 2)!
			assert strike.glyphs.len <= max_strike_glyphs
			assert strike.image_bytes <= max_strike_image_bytes
		}
		assert u32(36) << 2 !in strike.glyph_index
		regenerated := strike.glyph(u32(36) << 2)!
		assert regenerated.image == expected
	}
}

fn test_typeface_free_removes_only_its_owned_strikes() {
	$if macos {
		clear_text_cache()
		defer { clear_text_cache() }
		mut first := Typeface.from_file('/System/Library/Fonts/Supplemental/Arial.ttf')!
		mut second := Typeface.from_ct_font(first.ct_font)!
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
}
