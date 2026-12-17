module easy

import text.shape
import text.layout
import math

// Easy Mode: the whole common path in three calls.
//
// The full API (shape.Context, FontSet, layout_paragraph, rasterize) stays
// for anything unusual — font fallback chains, script overrides, wrapping,
// vertical text, measuring. These three cover the rest: point at one font
// file, hand over a string, get shaped glyphs, positioned glyphs, or ink.
// Every one of them runs the full pipeline internally (normalization, bidi,
// joining, GSUB/GPOS, fallback to the one font) and adds no new shaping
// decisions of its own.
//
// Sizes are points at a dots-per-inch resolution, the way a UI toolkit asks:
// em_px = size * dpi / 72. The default 16 pt at 96 dpi is a 21.3 px line.

// RenderOptions are the only choices Easy Mode asks for: which font file,
// which text, and how big. Everything else is the default the full API
// shapes with (first-strong-character direction, discretionary ligatures on).
pub struct RenderOptions {
pub:
	// font_path names one font file to shape and rasterize with.
	font_path string
	// text is the string to shape, in logical order.
	text string
	// size is the em square in points. Zero or negative is an error.
	size f32 = 16.0
	// dpi is the resolution the points are rendered at. Zero or negative
	// is an error.
	dpi f32 = 96.0
}

// Bitmap is one rendered text image: row-major 8-bit coverage, width times
// height bytes, 0 empty and 255 solid ink. It is ink on nothing rather than
// ink on a background: compositing onto a page stays the caller's, the way
// raster.GlyphBitmap leaves it to its caller.
pub struct Bitmap {
pub:
	width    int
	height   int
	coverage []u8
}

// ShapedGlyph is one shaped character: its glyph, the input character it
// came from, and how far the pen moves past it. There are no positions:
// placing is the layout pass's job, which layout_text does.
//
// This is not shape.ShapedGlyph under another spelling: that names one
// letter after joining (a codepoint plus its joining form, before GSUB), and
// this names one drawable glyph after substitution. The qualification tells
// them apart.
pub struct ShapedGlyph {
pub:
	// gid is the glyph index within the font. Zero is .notdef.
	gid u16
	// cluster is the index of the input character this glyph came from.
	cluster int
	// advance is how far the pen moves past this glyph, in pixels. Zero
	// for a mark.
	advance f64
	// is_mark reports a combining mark: drawn at its base's position.
	is_mark bool
}

// PositionedGlyph is one drawable glyph: a ShapedGlyph plus where its left
// edge sits from the line's start and how far its baseline sits below the
// line's own, both in pixels. Marks share their base's position.
//
// font is the font the glyph was found in, borrowed from the caller's set:
// a glyph without its font is not rasterizable. It is none only when the
// chain was empty, which is a wiring mistake rather than a missing
// character.
pub struct PositionedGlyph {
pub:
	// gid is the glyph index within font. Zero is .notdef.
	gid u16
	// cluster is the index of the input character this glyph came from.
	cluster int
	// advance is how far the pen moves past this glyph, in pixels.
	advance f64
	// x is the left edge of the glyph, in pixels from the start of the line.
	x f64
	// y is the baseline offset, in pixels from the line's baseline.
	y f64
	// is_mark reports a combining mark.
	is_mark bool
	// font is the font this glyph was found in.
	font ?&shape.Font
}

// em_of answers the em square in pixels, or an error when size and dpi do
// not name one. Points at a resolution is pixels per em: 16 pt at 96 dpi is
// a 21.3 px line.
fn em_of(opts RenderOptions) !f64 {
	if opts.size <= 0 || opts.dpi <= 0 {
		return error('easy: size and dpi must both be positive, got size=${opts.size} dpi=${opts.dpi}')
	}
	if opts.text == '' {
		return error('easy: nothing to shape')
	}
	return f64(opts.size) * f64(opts.dpi) / 72.0
}

// easy_line runs the whole pipeline for one paragraph and returns it: one
// font, direction read from the text, no discretionary extras. Every public
// entry point below goes through here, so Easy Mode cannot drift from what
// the full API draws.
fn easy_line(opts RenderOptions) !layout.Line {
	em_px := em_of(opts) or { return err }
	f := shape.load_font_file(opts.font_path) or {
		return error('easy: cannot load font "${opts.font_path}": ${err}')
	}
	ctx := shape.new_context()
	fs := shape.new_font_set_of(f)
	return layout.layout_paragraph(ctx, opts.text.runes(), .auto, fs, em_px)
}

// shape_text shapes without laying out: glyphs, clusters and advances, but
// no positions. The advances are final — kerning and single positioning are
// already folded in — so measuring needs no second pass.
pub fn shape_text(opts RenderOptions) ![]ShapedGlyph {
	line := easy_line(opts) or { return err }
	mut out := []ShapedGlyph{cap: line.glyphs.len}
	for g in line.glyphs {
		out << ShapedGlyph{
			gid:     g.gid
			cluster: g.cluster
			advance: g.advance
			is_mark: g.is_mark
		}
	}
	return out
}

// layout_text lays the text out on one unwrapped line: every glyph with its
// position, left to right, ready to draw back to front. Wrapping needs the
// full API (layout.wrap_paragraph*), which is the line this function stops
// at by design.
pub fn layout_text(opts RenderOptions) ![]PositionedGlyph {
	line := easy_line(opts) or { return err }
	mut out := []PositionedGlyph{cap: line.glyphs.len}
	for g in line.glyphs {
		out << PositionedGlyph{
			gid:     g.gid
			cluster: g.cluster
			advance: g.advance
			x:       g.x
			y:       g.y
			is_mark: g.is_mark
			font:    g.font
		}
	}
	return out
}

// render_text lays the text out and rasterizes it into one image: the line's
// ink box (ascent above the baseline, descent below), composited with the
// same max() rule the difftest harness reads, so overlapping ink — a mark on
// its base — keeps whichever covers more rather than whichever drew last.
pub fn render_text(opts RenderOptions) !Bitmap {
	line := easy_line(opts) or { return err }
	if line.glyphs.len == 0 {
		return error('easy: nothing to render')
	}
	em_px := em_of(opts) or { return err }
	w := int(math.ceil(line.width))
	h := int(math.ceil(line.ascent + line.descent))
	if w <= 0 || h <= 0 {
		return error('easy: the line has no ink box')
	}
	mut ink := []u8{len: w * h}
	base := line.ascent
	for g in line.glyphs {
		f := g.font or { continue }
		// Quarter-pixel subpixel bins, the way the rasteriser counts them:
		// the fractional pen rides the glyph, the whole pixels stay behind.
		sub_x := i32(math.round(f64(g.x - f64(int(g.x))) * 4.0))
		sub_y := i32(math.round(f64(g.y - f64(int(g.y))) * 4.0))
		bm := f.rasterize(g.gid, em_px, sub_x, sub_y)
		if bm.is_empty() {
			continue
		}
		ox := int(math.floor(g.x)) - bm.left
		oy := int(math.floor(base)) - bm.top + int(math.floor(g.y))
		for by in 0 .. bm.height {
			for bx in 0 .. bm.width {
				cov := bm.ink(bx, by)
				if cov == 0 {
					continue
				}
				px := ox + bx
				py := oy + by
				if px < 0 || py < 0 || px >= w || py >= h {
					continue
				}
				at := py * w + px
				if cov > ink[at] {
					ink[at] = cov
				}
			}
		}
	}
	return Bitmap{
		width:    w
		height:   h
		coverage: ink
	}
}

// ink_sum answers how much ink a bitmap holds: the sum of its coverage
// bytes. Zero means nothing drew, which is what a test that renders text
// asserts against — visible output is a positive sum.
pub fn (b &Bitmap) ink_sum() u64 {
	mut sum := u64(0)
	for v in b.coverage {
		sum += u64(v)
	}
	return sum
}
