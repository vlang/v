module shape

import text.font

// math_test drives the MATH pass from a hand-built table: the pass never maps
// glyphs itself, so a construction with known constants is enough to pin each
// query, and the bundled font carries no MATH table to pin the absent case.

const math_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn math_test_font() &Font {
	f := load_font_file(math_test_font_path) or { panic('cannot load test font: ${err}') }
	return f
}

fn math_test_has_pass(data []u8, upm int, enabled bool) bool {
	_ := new_math_pass(data, upm, enabled) or { return false }
	return true
}

fn math_test_has_assembly(p &MathPass, gid u16, vertical bool) bool {
	_ := p.assembly(gid, vertical) or { return false }
	return true
}

// math_test_bytes is a minimal valid MATH table: version 1.0, 56 constants at
// offset 16, and no glyph-info or variants sections.
fn math_test_bytes() []u8 {
	mut data := []u8{len: 16 + 8 + 52 * 4}
	data[1] = 1 // major version 1
	data[5] = 16 // constants offset
	// The two script percentages, then axis height in the MathValueRecords.
	data[17] = 70 // scriptPercentScaleDown at offset 16
	data[29] = 250 // axisHeight is constant 5: 16 + 8 + (5 - 4) * 4
	return data
}

fn math_test_table() font.MathTable {
	mut t := font.MathTable{}
	t.constants[int(font.MathConstant.axis_height)] = 250
	t.constants[int(font.MathConstant.script_percent_scale_down)] = 70
	t.italics_cover = [font.CoverageRange{
		first: 5
		last:  5
	}]
	t.italics = [12]
	t.accents_cover = [font.CoverageRange{
		first: 7
		last:  7
	}]
	t.accents = [33]
	t.extended = [font.CoverageRange{
		first: 9
		last:  9
	}]
	t.vert_cover = [font.CoverageRange{
		first: 10
		last:  10
	}]
	t.vert_constr = [
		font.MathConstruction{
			variants: [
				font.MathVariant{
					glyph:   11
					advance: 100
				},
				font.MathVariant{
					glyph:   12
					advance: 200
				},
			]
		},
	]
	t.horiz_cover = [font.CoverageRange{
		first: 16
		last:  16
	}]
	t.horiz_constr = [
		font.MathConstruction{
			assembly: font.MathAssembly{
				italics_correction: 3
				parts:              [
					font.MathPart{
						glyph: 20
					},
				]
			}
		},
	]
	t.min_overlap = 7
	return t
}

fn test_new_math_pass_rejects_garbage() {
	assert !math_test_has_pass([]u8{}, 1000, true)
	assert !math_test_has_pass([u8(1), 2, 3], 1000, true)
	// A table whose constants offset points past the bytes is refused.
	mut bad := []u8{len: 16}
	bad[1] = 1
	bad[5] = 200
	assert !math_test_has_pass(bad, 1000, true)
}

fn test_new_math_pass_parses_constants() {
	p := new_math_pass(math_test_bytes(), 1000, true) or {
		assert false, 'minimal MATH table was refused'
		return
	}
	assert p.units(.axis_height) == 250
	assert p.units(.script_percent_scale_down) == 70
	// Design units scale with the em size; percentages are a ratio at any size.
	assert p.px(.axis_height, 50.0) == 12.5
	assert p.px(.script_percent_scale_down, 50.0) == 0.7
}

fn test_new_math_pass_defaults_units_per_em() {
	p := new_math_pass(math_test_bytes(), 0, false) or {
		assert false, 'minimal MATH table was refused'
		return
	}
	assert p.units_per_em == 1000
	assert !p.enabled
	// A zero units-per-em still scales as the 1000 default.
	assert p.px(.axis_height, 100.0) == 25.0
}

fn test_math_pass_disabled_answers_unstretched() {
	p := MathPass{
		table:        math_test_table()
		units_per_em: 1000
		enabled:      false
	}
	assert p.italics_correction(5) == 0
	assert p.top_accent_attachment(7) == 0
	assert p.top_accent_with_fallback(7, 100) == 0
	assert !p.is_extended_shape(9)
	assert p.variants(10, true).len == 0
	assert p.select_variant(10, 500, true) == 10
	assert !math_test_has_assembly(p, 16, false)
	// The constants are still readable: only stretching is gated.
	assert p.units(.axis_height) == 250
	assert p.min_connector_overlap() == 7
}

fn test_math_pass_enabled_reads_table() {
	p := MathPass{
		table:        math_test_table()
		units_per_em: 1000
		enabled:      true
	}
	assert p.italics_correction(5) == 12
	// A glyph outside the coverage has no correction.
	assert p.italics_correction(6) == 0
	assert p.italics_px(5, 500.0) == 6.0
	assert p.top_accent_attachment(7) == 33
	assert p.top_accent_with_fallback(7, 100) == 33
	// An uncovered glyph falls back to half its advance, truncated.
	assert p.top_accent_with_fallback(8, 101) == 50
	assert p.is_extended_shape(9)
	assert !p.is_extended_shape(8)
}

fn test_math_pass_variants() {
	p := MathPass{
		table:        math_test_table()
		units_per_em: 1000
		enabled:      true
	}
	vs := p.variants(10, true)
	assert vs.len == 2
	assert vs[0].glyph == 11
	// The first variant reaching the target wins, and the largest answers
	// when none does.
	assert p.select_variant(10, 50, true) == 11
	assert p.select_variant(10, 150, true) == 12
	assert p.select_variant(10, 500, true) == 12
	// No construction at all answers the base glyph.
	assert p.select_variant(11, 500, true) == 11
	// 10px at a 100px em is 100 design units at 1000 upm.
	assert p.select_variant_px(10, 10.0, true, 100.0) == 11
}

fn test_math_pass_assembly() {
	p := MathPass{
		table:        math_test_table()
		units_per_em: 1000
		enabled:      true
	}
	a := p.assembly(16, false) or {
		assert false, 'no assembly for covered glyph'
		return
	}
	assert a.italics_correction == 3
	assert a.parts.len == 1
	assert a.parts[0].glyph == 20
	// No assembly for a glyph the table does not cover.
	assert !math_test_has_assembly(p, 17, false)
}

fn test_font_without_math_table() {
	f := math_test_font()
	assert !f.has_math()
	mut has := false
	if _ := f.math_pass(true) {
		has = true
	}
	assert !has
}
