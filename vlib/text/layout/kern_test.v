module layout

import os
import text.shape

// Kern and substitution pins through the bundled font: the passes run on real
// glyphs, marks and empty runs are handled, and every per-font memo answers
// the same thing twice.

const kern_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn kern_test_font() &shape.Font {
	assert os.is_file(kern_test_font_path), 'missing test font ${kern_test_font_path}'
	return shape.load_font_file(kern_test_font_path) or {
		panic('cannot load test font: ${err}')
	}
}

// kern_glyphs turns text into placed glyphs at 16 pixels, one per rune, with
// clusters set to the input index.
fn kern_glyphs(text string) []shape.Glyph {
	return kern_glyphs_in(kern_test_font(), text)
}

// kern_glyphs_in is kern_glyphs through one given font.
fn kern_glyphs_in(f &shape.Font, text string) []shape.Glyph {
	mut out := []shape.Glyph{cap: text.len}
	for i, cp in text.runes() {
		mut g := f.glyph_for(cp, 16.0)
		g.cluster = i
		out << g
	}
	return out
}

// kern_gpos_font is the bundled font that carries a GPOS table: RobotoMono
// has none, and the pair and chaining passes only read one that exists.
fn kern_gpos_font() &shape.Font {
	path := @VMODROOT + '/examples/assets/fonts/Imprima-Regular.ttf'
	assert os.is_file(path), 'missing test font ${path}'
	return shape.load_font_file(path) or {
		panic('cannot load test font: ${err}')
	}
}

fn test_kern_pairs_degenerate_runs() {
	mut empty := []shape.Glyph{}
	kern_pairs(mut empty, 16.0, 'latn', '', false)
	assert empty.len == 0
	mut one := kern_glyphs('A')
	before := one[0].advance
	kern_pairs(mut one, 16.0, 'latn', '', false)
	assert one[0].advance == before
	mut empty_v := []shape.Glyph{}
	vkern_pairs(mut empty_v, 16.0, 'latn', '', false)
	assert empty_v.len == 0
}

fn test_kern_pairs_runs() {
	mut ltr := kern_glyphs('AV')
	kern_pairs(mut ltr, 16.0, 'latn', '', false)
	for g in ltr {
		assert g.advance > 0
	}
	// A right-to-left run folds the pair into the second glyph.
	mut rtl := kern_glyphs('AV')
	for mut g in rtl {
		g.rtl = true
	}
	kern_pairs(mut rtl, 16.0, 'latn', '', true)
	for g in rtl {
		assert g.advance > 0
	}
	// A pair straddling two runs keeps the caller's direction.
	mut mixed := kern_glyphs('AV')
	mixed[0].rtl = true
	kern_pairs(mut mixed, 16.0, 'latn', '', false)
	for g in mixed {
		assert g.advance > 0
	}
}

fn test_kern_pairs_with_marks() {
	f := kern_test_font()
	mut base := f.glyph_for(`A`, 16.0)
	mut mark := f.mark_glyph(rune(0x301), 16.0)
	base.cluster = 0
	mark.cluster = 1
	mut glyphs := [base, mark]
	kern_pairs(mut glyphs, 16.0, 'latn', '', false)
	assert glyphs[0].advance > 0
	// Two marks in a row have nowhere to go and are skipped.
	mut two_marks := [mark, f.mark_glyph(rune(0x301), 16.0)]
	kern_pairs(mut two_marks, 16.0, 'latn', '', false)
	assert two_marks[0].advance == 0
	assert two_marks[1].advance == 0
}

fn test_kern_pairs_legacy_flag() {
	// The legacy half is the same walk with the `kern` table as a fallback;
	// with the flag on it must still answer one stable result per glyph.
	mut legacy := kern_glyphs('To')
	kern_pairs_legacy(mut legacy, 16.0, 'latn', '', false, true)
	for g in legacy {
		assert g.advance > 0
	}
	mut again := kern_glyphs('To')
	kern_pairs_legacy(mut again, 16.0, 'latn', '', false, true)
	assert legacy.len == again.len
	for i in 0 .. legacy.len {
		assert legacy[i].advance == again[i].advance
	}
}

fn test_vkern_pairs_skips_marks() {
	mut glyphs := kern_glyphs('AV')
	vkern_pairs(mut glyphs, 16.0, 'latn', '', false)
	for g in glyphs {
		assert g.advance > 0
	}
	f := kern_test_font()
	mut mark := f.mark_glyph(rune(0x301), 16.0)
	mut with_mark := [mark, f.mark_glyph(rune(0x301), 16.0)]
	vkern_pairs(mut with_mark, 16.0, 'latn', '', false)
	assert with_mark[0].advance == 0
}

fn test_single_positions_runs() {
	mut glyphs := kern_glyphs('AV')
	single_positions(mut glyphs, 16.0, 'latn', '', []string{}, false)
	for g in glyphs {
		assert g.advance > 0
	}
	// The vertical half reads y advances instead.
	mut vertical := kern_glyphs('AV')
	single_positions(mut vertical, 16.0, 'latn', '', []string{}, true)
	for g in vertical {
		assert g.advance > 0
	}
	// A mark is placed by the mark pass, not here.
	f := kern_test_font()
	mut mark := f.mark_glyph(rune(0x301), 16.0)
	mark_x := mark.x
	mut marks := [mark]
	single_positions(mut marks, 16.0, 'latn', '', []string{}, false)
	assert marks[0].x == mark_x
}

fn test_substitute_in_fonts() {
	glyphs := kern_glyphs('ffi')
	out := substitute_in_fonts(glyphs, 16.0, 'latn', '', []string{}, false, false)
	assert out.len > 0
	// Substitution may fuse, never grow.
	assert out.len <= glyphs.len
	for g in out {
		assert g.advance > 0
	}
	// The vertical half skips the horizontal GPOS pass.
	vertical := substitute_in_fonts(kern_glyphs('ffi'), 16.0, 'latn', '', []string{}, true, false)
	assert vertical.len > 0
	// An empty run comes back untouched.
	empty := substitute_in_fonts([]shape.Glyph{}, 16.0, 'latn', '', []string{}, false, false)
	assert empty.len == 0
	// A glyph with no font is passed through.
	no_font := substitute_in_fonts([shape.Glyph{
		cluster: 0
		advance: 5
	}], 16.0, 'latn', '', []string{}, false, false)
	assert no_font.len == 1
	assert no_font[0].advance == 5
	// A run that changes font mid-way is substituted in two stretches.
	other := shape.load_font_file(@VMODROOT + '/examples/assets/fonts/Imprima-Regular.ttf') or {
		panic('cannot load second test font: ${err}')
	}
	mixed := substitute_in_fonts([kern_test_font().glyph_for(`a`, 16.0), other.glyph_for(`b`, 16.0)],
		16.0, 'latn', '', []string{}, false, false)
	assert mixed.len == 2
}

fn test_apply_vertical_advances() {
	f := kern_test_font()
	g := f.glyph_for(`a`, 16.0)
	before := g.advance
	mark := f.mark_glyph(rune(0x301), 16.0)
	mut glyphs := [g, mark]
	apply_vertical_advances(mut glyphs, 16.0)
	if f.has_vertical_metrics() {
		assert glyphs[0].advance == f.vertical_advance(g.gid, 16.0)
	} else {
		// A face without vmtx keeps its horizontal advance.
		assert glyphs[0].advance == before
	}
	// A mark is never advanced.
	assert glyphs[1].advance == 0
}

fn test_gpos_passes_run() {
	mut glyphs := kern_glyphs('AV')
	apply_gpos_in_fonts(mut glyphs, 16.0, 'latn', '', []string{}, false, false)
	for g in glyphs {
		assert g.advance > 0
	}
	mut cursive := kern_glyphs('AV')
	apply_cursive_in_fonts(mut cursive, 16.0, 'latn', '')
	for g in cursive {
		assert g.advance > 0
	}
	// The same passes through a face that really carries GPOS enter the
	// pair, chain and cursive lookups rather than stopping at the guard.
	gf := kern_gpos_font()
	mut gpos_glyphs := kern_glyphs_in(gf, 'AV')
	apply_gpos_in_fonts(mut gpos_glyphs, 16.0, 'latn', '', []string{}, false, false)
	for g in gpos_glyphs {
		assert g.advance > 0
	}
	mut gpos_cursive := kern_glyphs_in(gf, 'AV')
	apply_cursive_in_fonts(mut gpos_cursive, 16.0, 'latn', '')
	for g in gpos_cursive {
		assert g.advance > 0
	}
	// Vertical kerning reads the same pair lists on the downward axis.
	mut gpos_vkern := kern_glyphs_in(gf, 'AV')
	vkern_pairs(mut gpos_vkern, 16.0, 'latn', '', false)
	for g in gpos_vkern {
		assert g.advance > 0
	}
}

fn test_gpos_lookup_memos() {
	f := kern_gpos_font()
	gpos := f.face.gpos or { panic('Imprima has no GPOS') }
	mut pair_memo := []GposPairLookupsMemo{}
	a := gpos_pair_lookups_for(mut pair_memo, f, 'latn', '')
	b := gpos_pair_lookups_for(mut pair_memo, f, 'latn', '')
	// The second ask is a hit: one entry, same lists.
	assert pair_memo.len == 1
	assert a.script == 'latn'
	assert a.kern == b.kern
	assert a.vkrn == b.vkrn
	assert a.marks == b.marks
	mut singles_memo := []GposSinglesLookupsMemo{}
	s1 := gpos_singles_lookups_for(mut singles_memo, f, 'latn', '', []string{}, false)
	s2 := gpos_singles_lookups_for(mut singles_memo, f, 'latn', '', []string{}, false)
	assert singles_memo.len == 1
	assert s1 == s2
	// A different feature set is a different entry, not a stale hit.
	gpos_singles_lookups_for(mut singles_memo, f, 'latn', '', ['dlig'], false)
	assert singles_memo.len == 2
	mut chain_memo := []KernChainMemo{}
	mut gids := []u16{cap: 2}
	gids << f.glyph_index(`A`)
	gids << f.glyph_index(`V`)
	c1 := kern_chain_for(mut chain_memo, f, gpos, gids, 'latn', '')
	c2 := kern_chain_for(mut chain_memo, f, gpos, gids, 'latn', '')
	assert chain_memo.len == 1
	assert c1.len == c2.len
}
