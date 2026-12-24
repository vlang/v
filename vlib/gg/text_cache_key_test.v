// vtest build: !msvc && !musl? && !self_ubuntu_musl_ci? // needs X11/GL headers
module gg

import math
import text.layout
import text.shape

const cache_key_primary_font = $embed_file('@VEXEROOT/examples/assets/fonts/Graduate-Regular.ttf')
const cache_key_fallback_font = $embed_file('@VEXEROOT/examples/assets/fonts/RobotoMono-Regular.ttf')

fn subpixel_offset(v f64) i32 {
	return i32(math.floor((v - math.floor(v)) * 4))
}

// draw_at_matching_subpixels draws each single-glyph text only when the two
// rasterizations differ solely by their font, so their cache keys must differ.
fn draw_at_matching_subpixels(mut ft FT, fs &shape.FontSet, em f64, first string, second string) bool {
	first_line := layout.layout_paragraph_str_with(ft.ctx, first, .auto, fs, em, &layout.LayoutOptions{})
	if first_line.glyphs.len != 1 {
		return false
	}
	first_glyph := first_line.glyphs[0]
	second_line := layout.layout_paragraph_str_with(ft.ctx, second, .auto, fs, em, &layout.LayoutOptions{})
	if second_line.glyphs.len != 1 {
		return false
	}
	second_glyph := second_line.glyphs[0]
	if first_glyph.gid != second_glyph.gid {
		return false
	}
	first_font := first_glyph.font or { return false }
	second_font := second_glyph.font or { return false }
	if first_font == second_font {
		return false
	}
	first_ascent := if first_line.ascent > 0 { first_line.ascent } else { f64(ft.ascender) }
	second_ascent := if second_line.ascent > 0 { second_line.ascent } else { f64(ft.ascender) }
	first_y := f32(0)
	// Put the second baseline where the first one was, so the subpixel offsets agree.
	second_y := f32(first_ascent - second_ascent)
	if subpixel_offset(first_glyph.x) != subpixel_offset(second_glyph.x) {
		return false
	}
	if subpixel_offset(f64(first_y) + first_ascent + first_glyph.y) != subpixel_offset(f64(second_y) +
		second_ascent + second_glyph.y) {
		return false
	}
	ft.draw_run(0, first_y, first)
	ft.draw_run(0, second_y, second)
	return true
}

// test_glyph_cache_key_uses_the_glyph_font draws two characters that resolve to
// the same glyph index from different fonts of one fallback chain, at positions
// where every other cache-key component agrees. Keying the atlas on the selected
// font instead of the glyph's own font would make the second draw reuse the
// first entry and draw the wrong ink.
fn test_glyph_cache_key_uses_the_glyph_font() {
	mut ft := &FT{
		scale: 1.0
		size:  16.0
	}
	primary_id := ft.add_font_bytes('primary', cache_key_primary_font.to_bytes()) or {
		panic('failed to load the primary test font')
	}
	fallback_id := ft.add_font_bytes('fallback', cache_key_fallback_font.to_bytes()) or {
		panic('failed to load the fallback test font')
	}
	ft.font_sets[primary_id].add(ft.fonts[fallback_id])
	ft.current = primary_id
	ft.ctx = shape.new_context()
	ft.rt = &TextRenderTarget{}
	ft.rt.init_atlas(128, 128)
	fs := ft.font_sets[primary_id]
	primary := ft.fonts[primary_id]
	fallback := ft.fonts[fallback_id]
	em := f64(ft.size)
	// Characters the two fonts resolve to the same glyph index, one in each font.
	mut fallback_cp_by_gid := map[u16]rune{}
	for cp in rune(0xA0) .. rune(0x3000) {
		if primary.has_glyph(cp) {
			continue
		}
		gid := fallback.glyph_index(cp)
		if gid != 0 && gid !in fallback_cp_by_gid {
			fallback_cp_by_gid[gid] = cp
		}
	}
	mut drawn := false
	for cp in rune(0xA0) .. rune(0x3000) {
		if !primary.has_glyph(cp) {
			continue
		}
		other := fallback_cp_by_gid[primary.glyph_index(cp)]
		if other == 0 {
			continue
		}
		if draw_at_matching_subpixels(mut ft, fs, em, '${cp}', '${other}') {
			drawn = true
			break
		}
	}
	assert drawn, 'the test fonts need one shared glyph index'
	assert ft.rt.glyphs.len == 2
}
