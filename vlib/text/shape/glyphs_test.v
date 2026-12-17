module shape

// glyphs_test drives the font layer over the bundled face: a FontSet is a
// chain, and shaped_glyphs turns one shaped letter into the glyphs that draw
// it. The font carries no Arabic forms, which is exactly the case the base
// letter fallback exists for.

const glyphs_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn glyphs_test_font() &Font {
	f := load_font_file(glyphs_test_font_path) or { panic('cannot load test font: ${err}') }
	return f
}

fn glyphs_test_ctx() &Context {
	return new_context()
}

fn glyphs_test_picks(fs &FontSet, cp rune) bool {
	_ := fs.pick(cp) or { return false }
	return true
}

fn test_glyph_defaults() {
	g := Glyph{}
	assert g.gid == 0
	assert g.advance == 0.0
	assert !g.is_mark
	assert !g.rtl
	mut has_font := false
	if _ := g.font {
		has_font = true
	}
	assert !has_font
}

fn test_font_set_chain() {
	f := glyphs_test_font()
	mut fs := new_font_set()
	assert fs.len() == 0
	assert !glyphs_test_picks(fs, rune(0x41))
	fs.add(f)
	assert fs.len() == 1
	assert glyphs_test_picks(fs, rune(0x41))
	// A character no font covers still answers the first font: .notdef is
	// better than dropping the character and reflowing the line.
	picked := fs.pick(rune(0x4E00)) or {
		assert false, 'empty chain'
		return
	}
	assert picked.path() == f.path()
	assert fs.covers(rune(0x41))
	assert !fs.covers(rune(0x4E00))
}

fn test_font_set_of() {
	f := glyphs_test_font()
	fs := new_font_set_of(f)
	assert fs.len() == 1
	assert fs.covers(rune(0x41))
}

fn test_glyph_lookup_through_chain() {
	f := glyphs_test_font()
	fs := new_font_set_of(f)
	g := fs.glyph(rune(0x41), 16.0)
	assert g.gid == 35
	assert g.advance == 9.6015625
	// An empty chain answers an empty glyph rather than panicking.
	empty := new_font_set()
	assert empty.glyph(rune(0x41), 16.0).gid == 0
}

fn test_glyph_variation_for() {
	f := glyphs_test_font()
	// The font has no format 14 cmap, so the selector leaves the base lookup.
	g := f.glyph_variation_for(rune(0x41), [rune(0xFE0F)], 16.0)
	assert g.gid == 35
	assert g.advance == 9.6015625
}

fn test_script_font_set_lookup() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_script_font_set(f, f)
	// A per-script set keeps its fonts in primary/general, not in fonts.
	assert fs.len() == 0
	if picked := fs.lookup_font(ctx, rune(0x41)) {
		assert picked.path() == f.path()
	} else {
		assert false, 'script set found no font'
	}
	// The Arabic script consults primary first, and this font covers A.
	if picked := fs.pick_script(ctx, rune(0x41), 'Arab') {
		assert picked.path() == f.path()
	} else {
		assert false, 'primary font not consulted'
	}
}

fn test_glyph_in_script_aware() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_font_set_of(f)
	assert fs.glyph_in(ctx, rune(0x41), 16.0).gid == 35
	assert fs.glyph_variation_in(ctx, rune(0x41), []rune{}, 16.0).gid == 35
	m := fs.mark_glyph_in(ctx, rune(0x301), 16.0, '')
	assert m.gid == 166
	assert m.is_mark
	assert m.advance == 0.0
}

fn test_shaped_glyphs_simple() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_font_set_of(f)
	sg := ShapedGlyph{
		cps:    [rune(0x41)]
		base:   [rune(0x41)]
		form:   .isolated
		script: 'Latn'
	}
	out := fs.shaped_glyphs(ctx, sg, 16.0)
	assert out.len == 1
	assert out[0].gid == 35
	assert out[0].form == .isolated
	// The presentation form is the base letter, so no base gid is recorded.
	assert out[0].base_gid == 0
}

fn test_shaped_glyphs_records_base_gid() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_font_set_of(f)
	// A shaped form that differs from its base: the base glyph is looked up
	// for mark attachment.
	sg := ShapedGlyph{
		cps:    [rune(0x41)]
		base:   [rune(0x42)]
		form:   .final
		script: 'Latn'
	}
	out := fs.shaped_glyphs(ctx, sg, 16.0)
	assert out.len == 1
	assert out[0].form == .final
	assert out[0].base_gid == f.glyph_index(rune(0x42))
}

fn test_shaped_glyphs_splits_uncovered_ligature() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_font_set_of(f)
	// The font has no lam-alef form, so the ligature is drawn as its two
	// base letters: the lam joins the alef ahead of it, so it is medial, and
	// the alef takes the pair's final form.
	sg := ShapedGlyph{
		cps:    [rune(0x10FFFF)]
		base:   [rune(0x644), rune(0x627)]
		form:   .final
		script: 'Arab'
	}
	out := fs.shaped_glyphs(ctx, sg, 16.0)
	assert out.len == 2
	assert out[0].form == .medial
	assert out[1].form == .final
	// Neither letter is in this font.
	assert out[0].gid == 0
	assert out[1].gid == 0
}

fn test_shaped_glyphs_split_keeps_isolated() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_font_set_of(f)
	sg := ShapedGlyph{
		cps:    [rune(0x10FFFF)]
		base:   [rune(0x628), rune(0x628)]
		form:   .isolated
		script: 'Arab'
	}
	out := fs.shaped_glyphs(ctx, sg, 16.0)
	assert out.len == 2
	assert out[0].form == .isolated
	assert out[1].form == .isolated
}

fn test_shaped_glyphs_mark() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_font_set_of(f)
	sg := ShapedGlyph{
		cps:     [rune(0x301)]
		base:    [rune(0x301)]
		form:    .isolated
		script:  'Latn'
		is_mark: true
	}
	out := fs.shaped_glyphs(ctx, sg, 16.0)
	assert out.len == 1
	assert out[0].gid == 166
	assert out[0].is_mark
	assert out[0].advance == 0.0
}

fn test_shaped_glyphs_empty_base() {
	f := glyphs_test_font()
	ctx := glyphs_test_ctx()
	fs := new_font_set_of(f)
	sg := ShapedGlyph{
		cps:  [rune(0x41)]
		form: .isolated
	}
	assert fs.shaped_glyphs(ctx, sg, 16.0).len == 0
}
