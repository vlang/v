module font

import text.raster

// The rasteriser is pure V: glyph outlines come from this module's own glyf
// and CFF readers, flatten in text.raster, and fill by exact-area scanline
// coverage. The C font stack is gone from this file. The file name and the
// stb_ok field keep their historical names.

// stbtt_get_font_offset_for_index resolves the sfnt offset of a face,
// handling font collections ('ttcf'). It returns a negative value on
// failure, the same contract the stb function had. Pure V: a collection
// stores the u32 offset of each face after its header, and a single font
// starts at zero.
pub fn stbtt_get_font_offset_for_index(data []u8, index int) int {
	if data.len < 12 || index < 0 {
		return -1
	}
	if data[0] == `t` && data[1] == `t` && data[2] == `c` && data[3] == `f` {
		count := int(u32_be(data, 8))
		if index >= count || 12 + (index + 1) * 4 > data.len {
			return -1
		}
		offset := int(u32_be(data, 12 + index * 4))
		if offset < 0 || offset + 4 > data.len {
			return -1
		}
		return offset
	}
	if index != 0 {
		return -1
	}
	return 0
}

// stbtt_init_font validates that data[offset..] is an sfnt this library can
// read. It returns non-zero on success, the same contract the stb function
// had. The pure V rasterizer reads outlines per glyph and keeps no handle
// state.
pub fn stbtt_init_font(data []u8, offset int) int {
	if data.len == 0 || offset < 0 || offset + 4 > data.len {
		return 0
	}
	version := u32_be(data, offset)
	// The sfnt versions a font may carry: TrueType 1.0, 'true', 'OTTO' (CFF)
	// and the deprecated 'typ1'.
	if version == 0x0001_0000 || version == 0x7472_7565 || version == 0x4f54_544f
		|| version == 0x7479_7031 {
		return 1
	}
	return 0
}

// px_scale returns the pixels-per-design-unit scale for an em size: the
// reciprocal of what Face.scale does, which converts the other way round.
pub fn (f &Face) px_scale(em_px f64) f32 {
	if f.units_per_em_f <= 0 {
		return 0
	}
	return f32(em_px / f.units_per_em_f)
}

// raster_ops answers gid's outline as raster.OutlineOp in bitmap space:
// design units scaled to pixels, y flipped so rows grow downward, and the
// caller's quarter-pixel shift added, the same placement rasterize_glyph and
// render_into have always used. TrueType glyf outlines go through
// quad_to_cubic so both outline flavours arrive as move/line/curve ops. An
// empty glyph, a font with no outline table, or an unreadable outline
// answers no ops, which the fill treats as no ink.
@[manualfree]
fn (f &Face) raster_ops(gid u16, scale f64, fx f64, fy f64) []raster.OutlineOp {
	mut src := []CffOp{}
	if f.sfnt.has(tag_glyf) && f.sfnt.has(tag_loca) {
		mut o := f.glyph_outline(gid) or { return []raster.OutlineOp{} }
		src = glyf_quad_to_cubic(o) or {
			free_glyf_outline(mut o)
			return []raster.OutlineOp{}
		}
		free_glyf_outline(mut o)
	} else if f.sfnt.has(tag_cff) {
		// CFF1 has no cached table on Face yet, so the table is parsed per
		// glyph. Charstring execution dominates that cost, and CFF1 faces
		// are rare next to glyf ones.
		c := parse_cff_from_sfnt(f.sfnt) or { return []raster.OutlineOp{} }
		o := c.outline(int(gid)) or { return []raster.OutlineOp{} }
		src = o.ops
	} else {
		return []raster.OutlineOp{}
	}
	mut out := []raster.OutlineOp{cap: src.len}
	// Indexed: under -ownership `for op in src` deep-copies every op.
	for oi in 0 .. src.len {
		op := src[oi]
		mut pts := []f64{cap: op.pts.len}
		for i in 0 .. op.pts.len / 2 {
			pts << op.pts[i * 2] * scale + fx
			pts << -op.pts[i * 2 + 1] * scale + fy
		}
		kind := match op.kind {
			.move_to { raster.OutlineOpKind.move_to }
			.line_to { raster.OutlineOpKind.line_to }
			.curve_to { raster.OutlineOpKind.cubic_to }
			.close_path { raster.OutlineOpKind.close_path }
		}
		out << raster.OutlineOp{ kind: kind, pts: pts }
	}
	free_cff_ops(mut src)
	return out
}

// free_cff_ops releases ops and the points of each op once they have been
// converted.
@[manualfree]
fn free_cff_ops(mut ops []CffOp) {
	for mut op in ops {
		unsafe { op.pts.free() }
	}
	unsafe { ops.free() }
}

// render_into draws gid into a caller-owned buffer of exactly w*h bytes, at
// the same scale and subpixel shift rasterize_glyph would use. The buffer is
// the caller's so that a C caller can own it outright: a V array dropped
// across the C boundary would have to be freed with the C free, which
// couples the caller to the allocator the V array came from. The fill is
// text.raster's exact-area scanline coverage, the same one rasterize_glyph
// calls, so the two agree pixel for pixel; a buffer smaller than the ink box
// is clipped rather than written past.
// When the face carries a non-default variation instance, the instanced
// outline is authoritative instead: the fill comes from the flattened
// instanced polygons, so instanced (and composite) glyphs rasterize varied
// rather than as their default. CBDT/sbix strikes and COLR layers keep their
// own paths and never reach this branch for strike glyphs.
@[manualfree]
pub fn (f &Face) render_into(gid u16, em_px f64, sub_x i32, sub_y i32, out &u8, w int, h int) {
	if f.is_cff2() {
		f.cff2_render_into(gid, em_px, sub_x, sub_y, out, w, h)
		return
	}
	if f.var_wants_instanced() {
		f.var_render_into(gid, em_px, sub_x, sub_y, out, w, h)
		return
	}
	if !f.stb_ok || w <= 0 || h <= 0 {
		return
	}
	scale := f.px_scale(em_px)
	if scale <= 0 {
		return
	}
	quant := f32(1.0) / 4.0
	fx := f32(sub_x) * quant
	fy := f32(sub_y) * quant
	mut ops := f.raster_ops(gid, f64(scale), f64(fx), f64(fy))
	mut bm := raster.fill_outline(ops, .nonzero, 0)
	raster.free_outline_ops(mut ops)
	defer {
		unsafe { bm.coverage.free() }
	}
	// Zero first: the fill may be smaller than the caller's buffer when the
	// caller measured a different shift, and every byte of w*h belongs to
	// the caller's contract.
	unsafe {
		for i in 0 .. w * h {
			out[i] = u8(0)
		}
		if !bm.is_empty() {
			for y in 0 .. h {
				if y >= bm.height {
					break
				}
				for x in 0 .. w {
					if x >= bm.width {
						break
					}
					out[y * w + x] = bm.coverage[y * bm.width + x]
				}
			}
		}
	}
}

// rasterize_glyph renders one glyph at an integer pixel size.
//
// sub_x and sub_y snap the position to quarter-pixel bins, which is what stops
// animated text from shimmering as the pen lands on fractional coordinates.
// A non-default variation instance renders from the instanced outline;
// otherwise the outline fills through text.raster.
@[manualfree]
pub fn (f &Face) rasterize_glyph(gid u16, em_px f64, sub_x i32, sub_y i32) raster.GlyphBitmap {
	if f.is_cff2() {
		return f.cff2_bitmap(gid, em_px, sub_x, sub_y)
	}
	if f.var_wants_instanced() {
		return f.var_instanced_bitmap(gid, em_px, sub_x, sub_y)
	}
	mut out := raster.GlyphBitmap{}
	if !f.stb_ok {
		return out
	}
	scale := f.px_scale(em_px)
	if scale <= 0 {
		return out
	}
	quant := f32(1.0) / 4.0
	fx := f32(sub_x) * quant
	fy := f32(sub_y) * quant
	mut ops := f.raster_ops(gid, f64(scale), f64(fx), f64(fy))
	out = raster.fill_outline(ops, .nonzero, 0)
	raster.free_outline_ops(mut ops)
	return out
}

// box_only reports a glyph's ink box without rendering it.
//
// The bitmap it returns carries left, top, width and height and no coverage, which is everything a caller
// measuring an extent needs and nothing a caller drawing would want. This is the difference between
// measuring a line and drawing one: rasterize_glyph runs a scanline fill over the whole box and allocates
// a width*height buffer to do it, and a layout pass that wants to know how tall a line is throws all of
// that away. Asking for the box instead skips the fill, skips the allocation, and is what makes measuring
// a paragraph cheap enough to do for every candidate width.
//
// The numbers are the same ones rasterize_glyph would report, and provably so rather than approximately:
// both call the same flattening and the same floor/ceil in text.raster, so the box a caller measures with
// is the box the fill lands in. A non-default variation instance measures the instanced outline
// instead, so instanced composites measure varied; CBDT/sbix/COLR callers keep their own boxes.
@[manualfree]
pub fn (f &Face) box_only(gid u16, em_px f64) raster.GlyphBitmap {
	if f.is_cff2() {
		return f.cff2_box(gid, em_px, 0, 0)
	}
	if f.var_wants_instanced() {
		inst := f.var_instanced_box(gid, em_px, 0, 0)
		if !inst.is_empty() || f.instanced_glyph_points(gid) or { InstancedOutline{} }.xs.len == 0 {
			return inst
		}
	}
	mut out := raster.GlyphBitmap{}
	if !f.stb_ok {
		return out
	}
	scale := f.px_scale(em_px)
	if scale <= 0 {
		return out
	}
	mut ops := f.raster_ops(gid, f64(scale), 0, 0)
	box := raster.outline_box(ops, 0)
	raster.free_outline_ops(mut ops)
	return box
}
