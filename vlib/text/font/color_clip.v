module font

import math
import text.raster

// COLR v1 clip boxes (OpenType 1.9.1): ClipList plus ClipBox formats 1 and 2.
//
// A clip box is not a Paint table. Paint formats 12 and 13 already name
// PaintTransform and PaintVarTransform in font/color_paint.v, and the OpenType
// specification puts clip boxes in a separate ClipList table named by COLR
// header offset 22 (clipListOffset). fontTools 4.66.1 decompiles that layout as
// ClipList(format=1, clipCount, ClipRecord[start, end, Offset24 box]) and
// ClipBox(format=1: u8 + four FWORD edges; format=2: the same four edges plus a
// uint32 varIndexBase). The edges are signed design units, not F2Dot14, and
// there is no corner-radius field in this version of the format; a writer that
// emitted any of those other shapes would be refused by fontTools, so this
// file writes the measured byte layout rather than a guessed one.
//
// The module keeps its own graph types and never edits 14.7a/14.7b. The writer
// wraps build_colr_v1_paint and appends the ClipList, so every paint format the
// extended writer supports can carry a clip box. The renderer wraps
// render_colr_v1_paint and crops its result to the box: a new API, because the
// landed render_color contract has no clip parameter. With no box for a glyph
// the render is unchanged, since clip boxes are optional in the specification.
//
// Every refusal names its reason: an unknown format, a truncated or empty list,
// an overlapping or inverted glyph range, a degenerate box, or a variable box
// without a variation store/index. Nothing is clamped into a plausible shape.

pub const clip_list_format = u8(1)
pub const clip_box_static_format = u8(1)
pub const clip_box_var_format = u8(2)

// clip_no_var marks a box with no variation: the same 0xFFFFFFFF sentinel the
// DeltaSetIndexMap uses for an unset index in color_paint.v.
pub const clip_no_var = u32(0xffffffff)

// ClipSpec is one caller-owned ClipRecord with its ClipBox. A range of base
// glyph ids shares the box; ranges must be sorted and must not overlap.
// var_index is clip_no_var for a static (format 1) box; otherwise it is the
// DeltaSetIndexMap base for the four edge deltas (index + 0 .. + 3).
pub struct ClipSpec {
pub:
	start_gid u16
	end_gid   u16
	x_min     i16
	y_min     i16
	x_max     i16
	y_max     i16
	var_index u32
}

// clip_static returns a format-1 ClipSpec over an inclusive glyph range.
pub fn clip_static(start_gid u16, end_gid u16, x_min i16, y_min i16, x_max i16,
	y_max i16) ClipSpec {
	return ClipSpec{
		start_gid: start_gid
		end_gid:   end_gid
		x_min:     x_min
		y_min:     y_min
		x_max:     x_max
		y_max:     y_max
		var_index: clip_no_var
	}
}

// clip_var returns a format-2 ClipSpec whose four edges vary from var_index.
pub fn clip_var(start_gid u16, end_gid u16, x_min i16, y_min i16, x_max i16,
	y_max i16, var_index u32) ClipSpec {
	return ClipSpec{
		start_gid: start_gid
		end_gid:   end_gid
		x_min:     x_min
		y_min:     y_min
		x_max:     x_max
		y_max:     y_max
		var_index: var_index
	}
}

// ClipBox is one parsed ClipBox with the glyph range of its ClipRecord.
// var_index is clip_no_var for a static box.
pub struct ClipBox {
pub:
	start_gid u16
	end_gid   u16
	format    u8
	x_min     i16
	y_min     i16
	x_max     i16
	y_max     i16
	var_index u32
}

// ClipList is a parsed ClipList table in record order.
pub struct ClipList {
pub:
	boxes []ClipBox
}

// num_boxes answers how many ClipRecords the list carries.
pub fn (c &ClipList) num_boxes() int {
	return c.boxes.len
}

// box_for answers the box whose inclusive glyph range contains gid, or none
// when the font names no clip box for it.
pub fn (c &ClipList) box_for(gid u16) ?ClipBox {
	for b in c.boxes {
		if gid >= b.start_gid && gid <= b.end_gid {
			return b
		}
	}
	return none
}

// ---- writer ---------------------------------------------------------------

// build_colr_v1_clip writes a COLR v1 table whose v1 graph comes from the 14.7b
// writer and whose ClipList is appended after it. All offsets are measured from
// the start of their own table, as the specification requires.
pub fn build_colr_v1_clip(bases []CpBase, boxes []ClipSpec, variation ?CpVariation) ![]u8 {
	colr := build_colr_v1_paint(bases, variation) or { return err }
	return attach_colr_clip(colr, boxes)
}

// attach_colr_clip appends a ClipList to an already-built COLR v1 table and
// fills in its header's clipListOffset. A table that already has a clip list is
// refused rather than leaking the old one, and a variable box is checked
// against the store the table actually carries.
pub fn attach_colr_clip(colr []u8, boxes []ClipSpec) ![]u8 {
	parsed := parse_colr_paints(colr) or { return err }
	if boxes.len == 0 {
		return error('COLR clip: no ClipRecords to write')
	}
	if boxes.len > 0xffff {
		return error('COLR clip: ${boxes.len} records do not fit a sane count')
	}
	r := new_reader(colr)
	if int(r.u32_at(22)) != 0 {
		return error('COLR clip: table already has a ClipList at ${r.u32_at(22)}')
	}
	mut clip_len := 5 + boxes.len * 7
	for spec in boxes {
		clip_len += if spec.var_index == clip_no_var { 9 } else { 13 }
	}
	if clip_len > 0xffffff {
		return error('COLR clip: ClipList length ${clip_len} does not fit Offset24')
	}
	total := colr.len + clip_len
	if total > 0xffffffff {
		return error('COLR clip: table length ${total} overflows u32 offsets')
	}
	validate_clip_specs(parsed, boxes) or { return err }

	mut out := []u8{len: total}
	for i, b in colr {
		out[i] = b
	}
	build_w32(mut out, 22, u32(colr.len))
	out[colr.len] = clip_list_format
	build_w32(mut out, colr.len + 1, u32(boxes.len))
	mut at := colr.len + 5
	for spec in boxes {
		build_w16(mut out, at, spec.start_gid)
		build_w16(mut out, at + 2, spec.end_gid)
		offset := (at + 7) - colr.len
		out[at + 4] = u8((offset >> 16) & 0xff)
		out[at + 5] = u8((offset >> 8) & 0xff)
		out[at + 6] = u8(offset & 0xff)
		at += 7
	}
	for spec in boxes {
		if spec.var_index == clip_no_var {
			out[at] = clip_box_static_format
		} else {
			out[at] = clip_box_var_format
		}
		build_wi16(mut out, at + 1, spec.x_min)
		build_wi16(mut out, at + 3, spec.y_min)
		build_wi16(mut out, at + 5, spec.x_max)
		build_wi16(mut out, at + 7, spec.y_max)
		if spec.var_index != clip_no_var {
			build_w32(mut out, at + 9, spec.var_index)
			at += 13
		} else {
			at += 9
		}
	}
	return out
}

fn validate_clip_specs(c &CpColr, boxes []ClipSpec) ! {
	mut prev_end := -1
	for spec in boxes {
		if int(spec.start_gid) > int(spec.end_gid) {
			return error('COLR clip: glyph range [${spec.start_gid}, ${spec.end_gid}] is empty')
		}
		if int(spec.start_gid) <= prev_end {
			return error('COLR clip: glyph range [${spec.start_gid}, ${spec.end_gid}] overlaps a previous record')
		}
		prev_end = int(spec.end_gid)
		if spec.x_min >= spec.x_max || spec.y_min >= spec.y_max {
			return error('COLR clip: box [${spec.x_min}, ${spec.y_min}, ${spec.x_max}, ${spec.y_max}] is degenerate')
		}
		if spec.var_index == clip_no_var {
			continue
		}
		if spec.var_index > 0xfffffffc || c.index_map.len == 0 || c.deltas.len == 0 {
			return error('COLR clip: variable box has no variation store/index at ${spec.var_index}')
		}
		if int(spec.var_index) + 3 >= c.index_map.len {
			return error('COLR clip: variable box needs four deltas at ${spec.var_index}')
		}
		for k in 0 .. 4 {
			mapped := c.index_map[int(spec.var_index) + k]
			if (mapped >> 16) != 0 || int(mapped & 0xffff) >= c.deltas.len {
				return error('COLR clip: variable box delta ${int(spec.var_index) + k} has no store entry')
			}
		}
	}
}

// ---- reader ---------------------------------------------------------------

// parse_colr_clip reads the ClipList named by a COLR v1 header. A zero
// clipListOffset answers an empty list: clip boxes are optional. An offset
// outside the table, an unknown format, a bad range, a degenerate box or a
// variable box with no usable store answers its reason instead of a box.
pub fn parse_colr_clip(data []u8) !ClipList {
	r := new_reader(data)
	if !r.has(0, 34) {
		return error('COLR clip: table shorter than the 34-byte v1 header')
	}
	if r.u16_at(0) != 1 {
		return error('COLR clip: version ${r.u16_at(0)} is not supported, want 1')
	}
	off := int(r.u32_at(22))
	if off == 0 {
		return ClipList{ boxes: [] }
	}
	if !r.has(off, 5) {
		return error('COLR clip: ClipList at ${off} runs past the table')
	}
	fmt := r.u8_at(off)
	if fmt != clip_list_format {
		return error('COLR clip: ClipList format ${fmt} is not supported, want 1')
	}
	count := int(r.u32_at(off + 1))
	if count == 0 {
		return error('COLR clip: ClipList has no ClipRecords')
	}
	if count > 0xffff {
		return error('COLR clip: ${count} ClipRecords do not fit a sane count')
	}
	if !r.has(off + 5, count * 7) {
		return error('COLR clip: ClipRecord array runs past the table')
	}
	mut boxes := []ClipBox{cap: count}
	mut prev_end := -1
	mut has_var := false
	for i in 0 .. count {
		at := off + 5 + i * 7
		start := r.u16_at(at)
		end_gid := r.u16_at(at + 2)
		delta := int(r.u24_at(at + 4))
		if int(start) > int(end_gid) {
			return error('COLR clip: record ${i} range [${start}, ${end_gid}] is empty')
		}
		if int(start) <= prev_end {
			return error('COLR clip: record ${i} range [${start}, ${end_gid}] overlaps a previous record')
		}
		prev_end = int(end_gid)
		if delta < 5 + count * 7 {
			return error('COLR clip: record ${i} box offset ${delta} is inside the ClipRecords')
		}
		box_at := off + delta
		box_fmt := r.u8_at(box_at)
		need := if box_fmt == clip_box_static_format {
			9
		} else if box_fmt == clip_box_var_format {
			13
		} else {
			return error('COLR clip: record ${i} box format ${box_fmt} is not supported, want 1 or 2')
		}
		if !r.has(box_at, need) {
			return error('COLR clip: record ${i} ClipBox runs past the table')
		}
		x_min := r.i16_at(box_at + 1)
		y_min := r.i16_at(box_at + 3)
		x_max := r.i16_at(box_at + 5)
		y_max := r.i16_at(box_at + 7)
		if x_min >= x_max || y_min >= y_max {
			return error('COLR clip: record ${i} box [${x_min}, ${y_min}, ${x_max}, ${y_max}] is degenerate')
		}
		mut var_index := clip_no_var
		if box_fmt == clip_box_var_format {
			var_index = r.u32_at(box_at + 9)
			has_var = true
		}
		boxes << ClipBox{
			start_gid: start
			end_gid:   end_gid
			format:    box_fmt
			x_min:     x_min
			y_min:     y_min
			x_max:     x_max
			y_max:     y_max
			var_index: var_index
		}
	}
	if has_var {
		c := parse_colr_paints(data) or { return err }
		for b in boxes {
			if b.format != clip_box_var_format {
				continue
			}
			for k in 0 .. 4 {
				clip_var_edge(c, 0.0, b.x_min, b.var_index + u32(k), false) or { return err }
			}
		}
	}
	return ClipList{ boxes: boxes }
}

// ---- variation ------------------------------------------------------------

fn clip_i16(v f64) i16 {
	if v < -32768.0 {
		return i16(-32768)
	}
	if v > 32767.0 {
		return i16(32767)
	}
	return i16(v)
}

// clip_var_edge resolves one edge at coord. Deltas are added in floating point
// and then rounded outward (min down, max up), the rule the specification gives
// for variable clip boxes. A missing store entry is an error, never a default
// edge that would silently widen or narrow the clip.
fn clip_var_edge(c &CpColr, coord f64, base i16, index u32, is_max bool) !f64 {
	if index == clip_no_var || index > 0xfffffffc || c.index_map.len == 0 || c.deltas.len == 0 {
		return error('COLR clip: variation index ${index} has no DeltaSetIndexMap/store')
	}
	if int(index) >= c.index_map.len {
		return error('COLR clip: variation index ${index} is outside ${c.index_map.len} map entries')
	}
	mapped := c.index_map[index]
	if (mapped >> 16) != 0 {
		return error('COLR clip: variation index ${index} uses unsupported VarData')
	}
	inner := int(mapped & 0xffff)
	if inner >= c.deltas.len {
		return error('COLR clip: variation index ${index} maps past ${c.deltas.len} deltas')
	}
	v := f64(base) + cp_scalar(coord, c.region_peak) * f64(c.deltas[inner])
	if is_max {
		return math.ceil(v)
	}
	return math.floor(v)
}

// resolve_clip_box answers the box at coord: a static box passes through, a
// variable box gets its four outward-rounded edges. A box that degenerates at
// this instance is refused rather than painting nothing with a misleading box.
pub fn resolve_clip_box(c &CpColr, b ClipBox, coord f64) !ClipBox {
	if b.format == clip_box_static_format {
		return b
	}
	if b.format != clip_box_var_format {
		return error('COLR clip: box format ${b.format} is not variable')
	}
	x_min := clip_i16(clip_var_edge(c, coord, b.x_min, b.var_index, false) or { return err })
	y_min := clip_i16(clip_var_edge(c, coord, b.y_min, b.var_index + 1, false) or { return err })
	x_max := clip_i16(clip_var_edge(c, coord, b.x_max, b.var_index + 2, true) or { return err })
	y_max := clip_i16(clip_var_edge(c, coord, b.y_max, b.var_index + 3, true) or { return err })
	if x_min >= x_max || y_min >= y_max {
		return error('COLR clip: varied box [${x_min}, ${y_min}, ${x_max}, ${y_max}] is degenerate at ${coord}')
	}
	return ClipBox{
		start_gid: b.start_gid
		end_gid:   b.end_gid
		format:    b.format
		x_min:     x_min
		y_min:     y_min
		x_max:     x_max
		y_max:     y_max
		var_index: b.var_index
	}
}

// ---- rendering ------------------------------------------------------------

// clip_color_bitmap crops src to the pixels whose centers lie inside box,
// measured in design units at the caller's scale. It keeps src's row-major
// RGBA bytes and left/top convention, shifting the origin to the cropped box.
// A box with no overlap answers an empty bitmap.
pub fn clip_color_bitmap(src raster.ColorBitmap, box ClipBox, scale f64) raster.ColorBitmap {
	if src.is_empty() || src.pixels.len < src.width * src.height * 4 || scale <= 0 {
		return raster.ColorBitmap{}
	}
	mut x0 := int(math.ceil(f64(box.x_min) * scale + f64(src.left) - 0.5))
	mut x1 := int(math.floor(f64(box.x_max) * scale + f64(src.left) - 0.5))
	mut y0 := int(math.ceil(f64(src.top) - 0.5 - f64(box.y_max) * scale))
	mut y1 := int(math.floor(f64(src.top) - 0.5 - f64(box.y_min) * scale))
	x0 = imax(x0, 0)
	y0 = imax(y0, 0)
	x1 = imin(x1, src.width - 1)
	y1 = imin(y1, src.height - 1)
	if x1 < x0 || y1 < y0 {
		return raster.ColorBitmap{}
	}
	w := x1 - x0 + 1
	h := y1 - y0 + 1
	mut out := []u8{len: w * h * 4}
	for y in 0 .. h {
		sy := y0 + y
		for x in 0 .. w {
			sx := x0 + x
			from := (sy * src.width + sx) * 4
			to := (y * w + x) * 4
			for k in 0 .. 4 {
				out[to + k] = src.pixels[from + k]
			}
		}
	}
	return raster.ColorBitmap{
		pixels: out
		width:  w
		height: h
		left:   src.left - x0
		top:    src.top - y0
	}
}

// (f &Face).render_colr_v1_clipped draws gid through the 14.7b painter and
// crops it to its ClipList box. coord is the normalized variation coordinate
// used by both the paints and a variable box. A glyph with no clip box is
// rendered unchanged; a malformed list or degenerate box answers its reason.
pub fn (f &Face) render_colr_v1_clipped(gid u16, em_px f64, sub_x i32, sub_y i32,
	palette u16, fg raster.Rgba, coord f64) !raster.ColorBitmap {
	if !f.sfnt.has(tag_colr) {
		return error('COLR clip: face has no COLR table')
	}
	data := f.sfnt.table_data(tag_colr)
	clips := parse_colr_clip(data) or { return err }
	src := f.render_colr_v1_paint(gid, em_px, sub_x, sub_y, palette, fg, coord) or { return err }
	raw := clips.box_for(gid) or { return src }
	c := parse_colr_paints(data) or { return err }
	box := resolve_clip_box(&c, raw, coord) or { return err }
	if f.units_per_em <= 0 {
		return error('COLR clip: face has no usable unitsPerEm')
	}
	scale := em_px / f64(f.units_per_em)
	if scale <= 0 {
		return error('COLR clip: em_px ${em_px} has no usable scale')
	}
	return clip_color_bitmap(src, box, scale)
}
