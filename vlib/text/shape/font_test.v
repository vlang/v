module shape

import os
import text.font

// font_test exercises the Font facade over one real bundled face. Every
// number is the face's own table value scaled by em/units_per_em, so the
// pins are the font file's facts at this commit, not guesses.
const font_test_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn font_test_font() &Font {
	f := load_font_file(font_test_path) or { panic('cannot load test font: ${err}') }
	return f
}

fn font_test_load_fails(path string) bool {
	_ := load_font_file(path) or { return true }
	return false
}

fn font_test_load_bytes_fails(data []u8) bool {
	_ := load_font_bytes(data) or { return true }
	return false
}

fn font_test_has_offset(off ?font.Offset2) bool {
	_ := off or { return false }
	return true
}

fn test_load_font_file() {
	f := font_test_font()
	assert f.path() == font_test_path
	// The whole file, as the face holds it.
	assert f.data().len == 114624
	assert f.units_per_em() == 2048
	assert f.num_glyphs() == 1041
	assert !f.is_cff_outlined()
	// Roboto Mono is a monospaced design, but its post table does not set
	// isFixedPitch, so the accessor reports the flag rather than the design.
	assert !f.is_monospaced()
}

fn test_load_font_file_missing() {
	assert font_test_load_fails('C:/does-not-exist-font.ttf')
}

fn test_load_font_bytes() {
	f := font_test_font()
	data := os.read_bytes(font_test_path) or { panic('cannot read test font: ${err}') }
	from_memory := load_font_bytes(data) or { panic('cannot parse test font: ${err}') }
	assert from_memory.path() == ''
	assert from_memory.num_glyphs() == f.num_glyphs()
	assert from_memory.units_per_em() == f.units_per_em()
}

fn test_load_font_bytes_garbage() {
	assert font_test_load_bytes_fails([u8(1), 2, 3])
}

fn test_font_metrics() {
	f := font_test_font()
	// The hhea ascent 2146 and descent 555 over a 2048 upm, at 16px.
	assert f.ascent(16.0) == 16.765625
	assert f.descent(16.0) == 4.3359375
	assert f.line_height(16.0) == 21.1015625
	assert f.underline_thickness(16.0) == 0.78125
	assert f.underline_position(16.0) == -1.171875
}

fn test_glyph_lookup() {
	f := font_test_font()
	assert f.glyph_index(rune(0x41)) == 35
	assert f.has_glyph(rune(0x41))
	assert !f.has_glyph(rune(0x4E00))
	// A codepoint the font does not cover is .notdef through glyph_for.
	assert f.glyph_for(rune(0x4E00), 16.0).gid == 0
	// An empty selector list is exactly the plain lookup.
	assert f.glyph_index_variation(rune(0x41), []) == 35
	assert f.glyph_index_variation(rune(0x2764), [rune(0xFE0F)]) == f.glyph_index(rune(0x2764))
	assert !f.has_variation_sequence(rune(0x2764), rune(0xFE0F))
}

fn test_codepoint_for() {
	f := font_test_font()
	if cp := f.codepoint_for(35) {
		assert cp == rune(0x41)
	} else {
		assert false, 'gid 35 has no codepoint'
	}
	// Glyph zero is .notdef and has no answer.
	mut found := false
	if _ := f.codepoint_for(0) {
		found = true
	}
	assert !found
}

fn test_glyph_advance() {
	f := font_test_font()
	// 1229 design units over 2048 upm at 16px.
	assert f.glyph_advance(35, 16.0) == 9.6015625
	assert f.glyph_advance(35, 2048.0) == 1229.0
}

fn test_mark_glyph() {
	f := font_test_font()
	m := f.mark_glyph(rune(0x301), 16.0)
	assert m.gid == 166
	assert m.advance == 0.0
	assert m.is_mark
}

fn test_rasterize() {
	f := font_test_font()
	bm := f.rasterize(35, 16.0, 0, 0)
	assert bm.width == 10
	assert bm.height == 12
	assert bm.left == 0
	assert bm.top == 12
	assert bm.coverage.len == bm.width * bm.height
}

fn test_substitute_glyphs_default_features() {
	f := font_test_font()
	glyphs := [f.glyph_for(rune(0x61), 16.0), f.glyph_for(rune(0x41), 16.0)]
	assert glyphs[0].gid == 67
	out := f.substitute_glyphs(glyphs, 'DFLT', 'dflt', 16.0, [], false)
	assert out.len == 2
	// No default feature in this font touches these letters.
	assert out[0].gid == 67
	assert out[1].gid == 35
	// Every advance is read again from the glyph it ended up on.
	assert out[0].advance == f.glyph_advance(67, 16.0)
	// The vertical path applies no `vert` here but must still return the run.
	vert := f.substitute_glyphs(glyphs, 'DFLT', 'dflt', 16.0, [], true)
	assert vert.len == 2
}

fn test_font_feature_queries() {
	f := font_test_font()
	assert f.has_gsub()
	assert !f.has_mark_attachment()
	// With no GPOS the cmap mark is what the positioning rules would use.
	assert f.mark_glyphs_passthrough()
	// GDEF classifies no glyph as a mark in this font, so the U+0301 gid and
	// the letter A both answer false.
	assert !f.is_mark_glyph(u16(166))
	assert !f.is_mark_glyph(u16(35))
	assert !f.has_legacy_kern()
	assert !f.kerns('Latn', 'dflt')
	assert !f.contextually_positions('Latn', 'dflt')
	assert !f.places_marks_on_ligatures()
	assert !f.stacks_marks()
	assert !f.has_vertical_metrics()
}

fn test_font_positioning_queries_are_absent() {
	f := font_test_font()
	assert !font_test_has_offset(f.kern_offset(35, 35, 'Latn', 'dflt'))
	assert !font_test_has_offset(f.vkern_offset(35, 35, 'Latn', 'dflt'))
	assert !font_test_has_offset(f.mark_offset(u16(166), u16(35), false))
	assert !font_test_has_offset(f.mark_offset_in(u16(166), u16(35), false, 'Latn', 'dflt'))
	assert !font_test_has_offset(f.context_placement([u16(35), u16(35)], 0, 1, 'Latn', 'dflt'))
	// The remaining queries answer options of their own types.
	mut found := false
	if _ := f.legacy_kern_offset(35, 35) {
		found = true
	}
	if _ := f.single_adjustment(u16(35), 'Latn', 'dflt', [], false) {
		found = true
	}
	if _ := f.cursive_anchors(u16(35), 'Latn', 'dflt') {
		found = true
	}
	assert !found
	// shaped_glyph_index answers the base glyph when no rule applies.
	assert f.shaped_glyph_index(u16(35), .isolated, 'Latn', 'dflt') == 35
}

fn test_font_vertical_metrics_absent() {
	f := font_test_font()
	assert f.vertical_advance(35, 16.0) == 0.0
	// With no VORG the origin is the top of the vertical em box.
	assert f.vertical_origin_y(35, 16.0) == 16.765625
}

fn test_font_variation() {
	f := font_test_font()
	assert f.var_coords().len == 0
	mut failed := false
	if _ := f.instanced_glyph_points(35) {
		failed = false
	} else {
		failed = true
	}
	assert failed
	// A static font has no fvar table, so storing design coordinates fails.
	font_test_font()
		.set_var_coords([1.0]) or {
		assert err.msg().contains('fvar')
		return
	}
	assert false, 'a font with no fvar accepted variable coordinates'
}
