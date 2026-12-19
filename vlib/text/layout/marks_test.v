module layout

import os
import text.font
import text.shape

// Mark pins: stack ordering on hand-built glyph lists, then placement against
// the bundled font's own anchors.

const marks_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn marks_test_context() &shape.Context {
	return shape.new_context()
}

fn marks_test_font() &shape.Font {
	assert os.is_file(marks_test_font_path), 'missing test font ${marks_test_font_path}'
	return shape.load_font_file(marks_test_font_path) or {
		panic('cannot load test font: ${err}')
	}
}

// marks_gpos_font is the bundled font that carries a GPOS table: RobotoMono
// has none, and the chaining pass only runs when one is present.
fn marks_gpos_font() &shape.Font {
	path := @VMODROOT + '/examples/assets/fonts/Imprima-Regular.ttf'
	assert os.is_file(path), 'missing test font ${path}'
	return shape.load_font_file(path) or {
		panic('cannot load test font: ${err}')
	}
}

// marks_glyph is one glyph with only the fields the mark passes read.
fn marks_glyph(cluster int, is_mark bool) shape.Glyph {
	return shape.Glyph{
		gid:     1
		cluster: cluster
		is_mark: is_mark
	}
}

fn test_mark_indices_by_cluster_sorts_stably() {
	glyphs := [
		marks_glyph(0, false),
		marks_glyph(5, true),
		marks_glyph(2, true),
		marks_glyph(3, true),
		marks_glyph(2, true),
	]
	// Ascending cluster, and equal clusters keep their line order.
	assert mark_indices_by_cluster(glyphs) == [2, 4, 3, 1]
	assert mark_indices_by_cluster([marks_glyph(0, false)]) == []
	assert mark_indices_by_cluster([]) == []
}

fn test_neighbour_script() {
	ctx := marks_test_context()
	// a, combining acute, Hebrew letter.
	cps := [rune(0x61), rune(0x301), rune(0x05E9)]
	// A mark takes the nearest strong neighbour, preceding first.
	assert neighbour_script(ctx.properties, cps, 1) == 'Latn'
	// At the start there is no preceding strong character: the following one wins.
	assert neighbour_script(ctx.properties, cps, 0) == 'Hebr'
	// Preceding wins over following.
	assert neighbour_script(ctx.properties, [rune(0x05E9), rune(0x301), rune(0x61)], 1) == 'Hebr'
	// Nothing strong anywhere keeps the historical default.
	assert neighbour_script(ctx.properties, [rune(0x301)], 0) == 'arab'
}

fn test_mark_script_reads_base_codepoint() {
	ctx := marks_test_context()
	f := marks_test_font()
	base := f.glyph_for(`a`, 16.0)
	assert mark_script(ctx.properties, f, base, [rune(0x61)]) == 'Latn'
	// Glyph zero names no codepoint, so the neighbour decides: preceding
	// first, then following, and the position itself is not a neighbour.
	unknown := shape.Glyph{
		cluster: 1
	}
	assert mark_script(ctx.properties, f, unknown, [rune(0x05E9), rune(0x61)]) == 'Hebr'
	following := shape.Glyph{}
	assert mark_script(ctx.properties, f, following, [rune(0x61), rune(0x05E9)]) == 'Hebr'
	// A mark with nothing strong around it keeps the default.
	assert mark_script(ctx.properties, f, following, [rune(0x301)]) == 'arab'
}

fn test_position_marks_without_marks_is_noop() {
	f := marks_test_font()
	mut line := Line{
		glyphs: [f.glyph_for(`a`, 16.0)]
	}
	position_marks(mut line, 16.0, marks_test_context(), false, [rune(0x61)], '')
	assert line.glyphs.len == 1
}

fn test_position_marks_skips_mark_without_font() {
	mut line := Line{
		glyphs: [shape.Glyph{
			cluster: 0
			advance: 10
		}, shape.Glyph{
			cluster: 0
			is_mark: true
		}]
	}
	position_marks(mut line, 16.0, marks_test_context(), false, [rune(0x61)], '')
	// Nothing to anchor against: the mark stays where the pen left it.
	assert line.glyphs[1].x == 0
	assert line.glyphs[1].y == 0
}

fn test_position_marks_places_mark_on_base() {
	f := marks_test_font()
	mut base := f.glyph_for(`a`, 16.0)
	mut mark := f.mark_glyph(rune(0x301), 16.0)
	mark.x = base.advance
	mut line := Line{
		glyphs:  [base, mark]
		ascent:  8
		descent: 2
	}
	cps := [rune(0x61), rune(0x301)]
	position_marks(mut line, 16.0, marks_test_context(), false, cps, '')
	// Anchored, the mark sits over its base; with no rule it keeps the pen.
	// Either way it does not move left of the base and not below the baseline.
	assert line.glyphs[1].x >= line.glyphs[0].x
	assert line.glyphs[1].y <= 0
}

fn test_apply_mark_chain_memoizes_per_font_script_lang() {
	f := marks_gpos_font()
	assert f.face.gpos != none
	mut line := Line{
		glyphs: [f.glyph_for(`a`, 16.0), f.mark_glyph(rune(0x301), 16.0)]
	}
	mut gids := []u16{cap: 2}
	gids << line.glyphs[0].gid
	gids << line.glyphs[1].gid
	mut memo := []ChainMemo{}
	apply_mark_chain(mut line, 1, gids, f, 16.0, 'latn', '', mut memo)
	assert memo.len == 1
	// The same font, script and language is a hit.
	apply_mark_chain(mut line, 1, gids, f, 16.0, 'latn', '', mut memo)
	assert memo.len == 1
	// A different script is a different entry, never a stale hit.
	apply_mark_chain(mut line, 1, gids, f, 16.0, 'arab', '', mut memo)
	assert memo.len == 2
	// Positions outside the line are ignored before anything is memoized.
	mut guard := []ChainMemo{}
	apply_mark_chain(mut line, -1, gids, f, 16.0, 'latn', '', mut guard)
	apply_mark_chain(mut line, 99, gids, f, 16.0, 'latn', '', mut guard)
	assert guard.len == 0
}

fn test_shaped_mark_offset_is_deterministic() {
	f := marks_test_font()
	base := f.glyph_for(`a`, 16.0)
	mark_gid := f.glyph_index(rune(0x301))
	miss := font.Offset2{
		x: -99999
		y: 0
	}
	a := shaped_mark_offset(f, mark_gid, base, 'latn', '', []u16{}) or { miss }
	b := shaped_mark_offset(f, mark_gid, base, 'latn', '', []u16{}) or { miss }
	assert a == b
	// With a presentation-form base glyph the fallback cascade reads
	// base_gid too, and answers the same way twice.
	mut presented := base
	presented.base_gid = f.glyph_index(`a`)
	c := shaped_mark_offset(f, mark_gid, presented, 'latn', '', []u16{}) or { miss }
	d := shaped_mark_offset(f, mark_gid, presented, 'latn', '', []u16{}) or { miss }
	assert c == d
}
