module font

import text.raster
import math

// COLR v1 gradient, variation and transform paints.
//
// Slice 14.7a landed the compact half of the v1 paint graph in color.v:
// PaintColrLayers (1), PaintSolid (2), PaintGlyph (10) and PaintColrGlyph (11).
// This file adds the next coherent, spec-numbered set and keeps its own graph
// so the landed writer and reader stay untouched:
//
//   3  PaintVarSolid          (variable alpha through the COLR variation store)
//   4  PaintLinearGradient    (ColorLine + ColorStop)
//   5  PaintVarLinearGradient (VarColorLine + VarColorStop)
//   6  PaintRadialGradient
//   7  PaintVarRadialGradient
//   8  PaintSweepGradient
//   9  PaintVarSweepGradient
//   12 PaintTransform         (Affine2x3, Fixed 16.16 values)
//
// The paint-format numbers are the OpenType 1.9.1 values, which fontTools
// 4.66.1 decompiles. They are not 10/11/12/13: 10 already names PaintGlyph and
// 11 PaintColrGlyph in the landed table, 12 is PaintTransform and 13 is
// PaintVarTransform. A caller that passes a wrong number cannot get a wrong
// paint: every reader and renderer path refuses an unknown format with its
// number in the reason.
//
// The variable path uses the current OpenType base/sequence scheme --
// VarIndexBase into a DeltaSetIndexMap into a single-region
// ItemVariationStore. The older VarColorStore draft is gone from OpenType
// 1.9.1 and fontTools 4.66.1, so a 0xFFFF palette index in a color stop still
// means the foreground and is never mistaken for a store index.
//
// Byte layout, variation encoding and pixel pins are recorded in the comment
// block at the top of color_paint_test.v (fontTools 4.66.1). Every number
// there was measured, not guessed. This file never guesses: a truncated
// subtable, a degenerate gradient, a singular matrix, a stop with no palette
// entry, a var paint without a store and an unknown format all answer errors
// naming the cause.

pub const cp_layers_format = u8(1)
pub const cp_solid_format = u8(2)
pub const cp_var_solid_format = u8(3)
pub const cp_linear_format = u8(4)
pub const cp_var_linear_format = u8(5)
pub const cp_radial_format = u8(6)
pub const cp_var_radial_format = u8(7)
pub const cp_sweep_format = u8(8)
pub const cp_var_sweep_format = u8(9)
pub const cp_glyph_format = u8(10)
pub const cp_colr_glyph_format = u8(11)
pub const cp_transform_format = u8(12)

// cp_no_var marks a field with no variation index. Zero is a valid index.
pub const cp_no_var = u32(0xffffffff)

// CpKind is the caller-facing kind of one paint node.
pub enum CpKind {
	solid
	var_solid
	linear
	var_linear
	radial
	var_radial
	sweep
	var_sweep
	glyph
	colr_glyph
	layers
	transform
}

// CpStop is one ColorStop / VarColorStop. stop_offset and alpha are F2Dot14;
// alpha multiplies the CPAL entry's own alpha. A VarColorStop varies offset
// (var_index + 0) and alpha (var_index + 1).
pub struct CpStop {
pub:
	stop_offset   i16
	palette_index u16
	alpha         i16
}

// CpLine is a ColorLine or VarColorLine. is_var selects the record width: 6
// bytes for ColorStop, 10 for VarColorStop.
pub struct CpLine {
pub:
	extend    u8
	stops     []CpStop
	is_var    bool
	var_index u32
}

// CpAffine is one Affine2x3 matrix, six OpenType Fixed 16.16 values where
// 0x00010000 is 1.0. The transform is x' = xx*x + yx*y + dx, y' = xy*x + yy*y + dy.
pub struct CpAffine {
pub:
	xx i32
	xy i32
	yx i32
	yy i32
	dx i32
	dy i32
}

// CpPaint is one caller-owned paint node. Only fields its kind uses are
// meaningful; children holds a PaintGlyph fill, a PaintTransform sub-graph or
// PaintColrLayers' bottom-to-top layers.
pub struct CpPaint {
pub:
	kind          CpKind
	glyph_id      u16
	palette_index u16
	alpha         i16
	var_index     u32
	line          CpLine
	affine        CpAffine
	x0            i16
	y0            i16
	x1            i16
	y1            i16
	x2            i16
	y2            i16
	r0            u16
	r1            u16
	start_angle   i16
	end_angle     i16
	children      []CpPaint
}

// CpBase is one base glyph and the root of its paint graph.
pub struct CpBase {
pub:
	base_gid u16
	paint    CpPaint
}

// CpVariation describes the single-region store the writer emits. deltas has
// one i16 per DeltaSetIndexMap entry; peak is the region's F2Dot14 peak. A
// positive coordinate scales the deltas by coord / peak clamped to 0..1.
pub struct CpVariation {
pub:
	deltas []i16
	peak   i16
}

// ---- constructors ---------------------------------------------------------

pub fn cp_solid(palette_index u16, alpha i16) CpPaint {
	return CpPaint{
		kind:          .solid
		palette_index: palette_index
		alpha:         alpha
	}
}

pub fn cp_var_solid(palette_index u16, alpha i16, var_index u32) CpPaint {
	return CpPaint{
		kind:          .var_solid
		palette_index: palette_index
		alpha:         alpha
		var_index:     var_index
	}
}

pub fn cp_glyph(glyph_id u16, fill CpPaint) CpPaint {
	return CpPaint{
		kind:     .glyph
		glyph_id: glyph_id
		children: [fill]
	}
}

pub fn cp_colr_glyph(base_gid u16) CpPaint {
	return CpPaint{
		kind:     .colr_glyph
		glyph_id: base_gid
	}
}

pub fn cp_layers(layers []CpPaint) CpPaint {
	return CpPaint{
		kind:     .layers
		children: layers.clone()
	}
}

pub fn cp_transform(child CpPaint, affine CpAffine) CpPaint {
	return CpPaint{
		kind:     .transform
		affine:   affine
		children: [child]
	}
}

pub fn cp_linear(line CpLine, x0 i16, y0 i16, x1 i16, y1 i16, x2 i16, y2 i16) CpPaint {
	return CpPaint{
		kind: .linear
		line: line
		x0:   x0
		y0:   y0
		x1:   x1
		y1:   y1
		x2:   x2
		y2:   y2
	}
}

pub fn cp_var_linear(line CpLine, x0 i16, y0 i16, x1 i16, y1 i16, x2 i16,
	y2 i16, var_index u32) CpPaint {
	return CpPaint{
		kind:      .var_linear
		line:      line
		x0:        x0
		y0:        y0
		x1:        x1
		y1:        y1
		x2:        x2
		y2:        y2
		var_index: var_index
	}
}

pub fn cp_radial(line CpLine, x0 i16, y0 i16, r0 u16, x1 i16, y1 i16, r1 u16) CpPaint {
	return CpPaint{
		kind: .radial
		line: line
		x0:   x0
		y0:   y0
		r0:   r0
		x1:   x1
		y1:   y1
		r1:   r1
	}
}

pub fn cp_var_radial(line CpLine, x0 i16, y0 i16, r0 u16, x1 i16, y1 i16,
	r1 u16, var_index u32) CpPaint {
	return CpPaint{
		kind:      .var_radial
		line:      line
		x0:        x0
		y0:        y0
		r0:        r0
		x1:        x1
		y1:        y1
		r1:        r1
		var_index: var_index
	}
}

pub fn cp_sweep(line CpLine, center_x i16, center_y i16, start_angle i16,
	end_angle i16) CpPaint {
	return CpPaint{
		kind:        .sweep
		line:        line
		x0:          center_x
		y0:          center_y
		start_angle: start_angle
		end_angle:   end_angle
	}
}

pub fn cp_var_sweep(line CpLine, center_x i16, center_y i16, start_angle i16,
	end_angle i16, var_index u32) CpPaint {
	return CpPaint{
		kind:        .var_sweep
		line:        line
		x0:          center_x
		y0:          center_y
		start_angle: start_angle
		end_angle:   end_angle
		var_index:   var_index
	}
}

// ---- writer ---------------------------------------------------------------

struct CpPlan {
	format        u8
	glyph         u16
	palette_index u16
	alpha         i16
	var_index     u32
	x0            i16
	y0            i16
	x1            i16
	y1            i16
	x2            i16
	y2            i16
	r0            u16
	r1            u16
	start_angle   i16
	end_angle     i16
mut:
	child       int
	line        int
	xform       int
	num_layers  u8
	first_layer u32
	abs         int
}

struct CpWriter {
mut:
	plans     []CpPlan
	lines     [][]u8
	xforms    [][]u8
	layers    []int
	var_count int
}

fn cp_kind_format(kind CpKind) u8 {
	return match kind {
		.layers { cp_layers_format }
		.solid { cp_solid_format }
		.var_solid { cp_var_solid_format }
		.linear { cp_linear_format }
		.var_linear { cp_var_linear_format }
		.radial { cp_radial_format }
		.var_radial { cp_var_radial_format }
		.sweep { cp_sweep_format }
		.var_sweep { cp_var_sweep_format }
		.glyph { cp_glyph_format }
		.colr_glyph { cp_colr_glyph_format }
		.transform { cp_transform_format }
	}
}

fn cp_plan_size(format u8) int {
	return match format {
		1 { 6 }
		2 { 5 }
		3 { 9 }
		4, 6 { 16 }
		5, 7 { 20 }
		8 { 12 }
		9 { 16 }
		10 { 6 }
		11 { 3 }
		12 { 7 }
		else { 0 }
	}
}

fn cp_is_gradient(format u8) bool {
	return format >= 4 && format <= 9
}

fn cp_is_var_gradient(format u8) bool {
	return format == 5 || format == 7 || format == 9
}

fn cp_line_bytes(line CpLine, count int) ![]u8 {
	if line.stops.len == 0 || line.stops.len > 0xffff {
		return error('COLR paint: color line has ${line.stops.len} stops, want 1..65535')
	}
	if line.extend > 2 {
		return error('COLR paint: extend mode ${line.extend} is not defined')
	}
	stride := if line.is_var { 10 } else { 6 }
	if line.is_var && (line.var_index == cp_no_var || int(line.var_index) + line.stops.len * 2 > count) {
		return error('COLR paint: color line needs ${line.stops.len * 2} deltas at ${line.var_index}')
	}
	mut out := []u8{len: 3 + line.stops.len * stride}
	out[0] = line.extend
	build_w16(mut out, 1, u16(line.stops.len))
	for i, stop in line.stops {
		at := 3 + i * stride
		build_wi16(mut out, at, stop.stop_offset)
		build_w16(mut out, at + 2, stop.palette_index)
		build_wi16(mut out, at + 4, stop.alpha)
		if line.is_var {
			build_w32(mut out, at + 6, line.var_index + u32(i) * 2)
		}
	}
	return out
}

fn cp_affine_bytes(affine CpAffine) []u8 {
	mut out := []u8{len: 24}
	build_w32(mut out, 0, u32(affine.xx))
	build_w32(mut out, 4, u32(affine.xy))
	build_w32(mut out, 8, u32(affine.yx))
	build_w32(mut out, 12, u32(affine.yy))
	build_w32(mut out, 16, u32(affine.dx))
	build_w32(mut out, 20, u32(affine.dy))
	return out
}

// cp_add flattens one paint into the plan arrays. Referenced sub-tables are
// appended after the plan, so every Offset24 is forward and positive.
fn (mut w CpWriter) cp_add(p CpPaint, depth int) !int {
	if depth > 32 {
		return error('COLR paint: paint graph is deeper than 32 nodes')
	}
	idx := w.plans.len
	w.plans << CpPlan{}
	format := cp_kind_format(p.kind)
	mut plan := CpPlan{
		format:        format
		glyph:         p.glyph_id
		palette_index: p.palette_index
		alpha:         p.alpha
		var_index:     p.var_index
		x0:            p.x0
		y0:            p.y0
		x1:            p.x1
		y1:            p.y1
		x2:            p.x2
		y2:            p.y2
		r0:            p.r0
		r1:            p.r1
		start_angle:   p.start_angle
		end_angle:     p.end_angle
		child:         -1
		line:          -1
		xform:         -1
	}
	if cp_is_gradient(format) {
		w.lines << cp_line_bytes(p.line, w.var_count) or { return err }
		plan.line = w.lines.len - 1
	}
	if format == 12 {
		w.xforms << cp_affine_bytes(p.affine)
		plan.xform = w.xforms.len - 1
	}
	if format == 3 || cp_is_var_gradient(format) {
		if p.var_index == cp_no_var || int(p.var_index) >= w.var_count {
			return error('COLR paint: var paint has no delta at index ${p.var_index}')
		}
	}
	if format == 10 || format == 12 {
		if p.children.len != 1 {
			return error('COLR paint: format ${format} needs exactly one child, got ${p.children.len}')
		}
		plan.child = w.cp_add(p.children[0], depth + 1) or { return err }
	} else if format == 1 {
		if p.children.len == 0 || p.children.len > 255 {
			return error('COLR paint: ${p.children.len} layers, want 1..255')
		}
		plan.num_layers = u8(p.children.len)
		plan.first_layer = u32(w.layers.len)
		for child in p.children {
			child_idx := w.cp_add(child, depth + 1) or { return err }
			w.layers << child_idx
		}
	} else if format != 2 && format != 3 && format != 11 && !cp_is_gradient(format) {
		return error('COLR paint: format ${format} is not writable')
	}
	w.plans[idx] = plan
	return idx
}

fn cp_delta_bytes(deltas []i16, peak i16) ![]u8 {
	if deltas.len == 0 || deltas.len > 0x3fff {
		return error('COLR paint: ${deltas.len} deltas do not fit one short VarData')
	}
	if peak <= 0 || peak > 0x4000 {
		return error('COLR paint: variation peak ${peak} is outside 1..0x4000')
	}
	// ItemVariationStore: 12-byte header, region list at 12 (14 bytes),
	// VarData at 26. One axis, one region with peak `peak`, one short delta
	// per item. fontTools compiles the same layout for this model.
	mut out := []u8{len: 34 + deltas.len * 2}
	build_w16(mut out, 0, 1)
	build_w32(mut out, 2, 12)
	build_w16(mut out, 6, 1)
	build_w32(mut out, 8, 26)
	build_w16(mut out, 12, 1) // VariationRegionList.axisCount
	build_w16(mut out, 14, 1) // regionCount
	build_w16(mut out, 16, 1) // VariationRegion.regionAxisCount
	build_w16(mut out, 18, 0) // startCoord
	build_wi16(mut out, 20, peak)
	build_wi16(mut out, 22, peak) // endCoord
	build_w16(mut out, 26, u16(deltas.len)) // VarData.itemCount
	build_w16(mut out, 28, 1) // NumShorts = short deltas per item, not item count
	build_w16(mut out, 30, 1) // VarRegionCount
	build_w16(mut out, 32, 0) // VarRegionIndex[0]
	for i, delta in deltas {
		build_wi16(mut out, 34 + i * 2, delta)
	}
	return out
}

fn cp_index_map_bytes(count int) []u8 {
	mut inner_bits := 1
	for (1 << inner_bits) < count {
		inner_bits++
	}
	mut entry_format := u8(inner_bits - 1)
	mut entry_size := 1
	if inner_bits > 7 {
		entry_format = u8(0x10 | (inner_bits - 1))
		entry_size = 2
	}
	mut out := []u8{len: 4 + count * entry_size}
	out[0] = 0 // DeltaSetIndexMap format 0
	out[1] = entry_format
	build_w16(mut out, 2, u16(count))
	// Mapping i -> (outer 0, inner i); outer 0 means VarData[0].
	for i in 0 .. count {
		if entry_size == 1 {
			out[4 + i] = u8(i)
		} else {
			build_w16(mut out, 4 + i * 2, u16(i))
		}
	}
	return out
}

// build_colr_v1_paint writes one COLR version-1 table with the extended graph.
// The 34-byte header keeps the v0 arrays empty, as the landed writer does;
// BaseGlyphList and LayerList keep their v1 layout. Paints are contiguous after
// the LayerList, followed by color lines, affine matrices, the optional
// ItemVariationStore and DeltaSetIndexMap. Offsets are checked against
// Offset24 before any byte is written.
pub fn build_colr_v1_paint(bases []CpBase, variation ?CpVariation) ![]u8 {
	if bases.len == 0 || bases.len > 0xffff {
		return error('COLR paint: ${bases.len} bases do not fit BaseGlyphList')
	}
	mut var_count := 0
	mut peak := i16(0x4000)
	mut var_deltas := []i16{}
	if v := variation {
		var_count = v.deltas.len
		peak = v.peak
		var_deltas = v.deltas.clone()
	}
	mut w := CpWriter{
		plans:     []
		lines:     []
		xforms:    []
		layers:    []
		var_count: var_count
	}
	mut root := []int{cap: bases.len}
	mut prev := -1
	for i, base in bases {
		if int(base.base_gid) <= prev {
			return error('COLR paint: base ${base.base_gid} at ${i} is not strictly increasing')
		}
		prev = int(base.base_gid)
		root << w.cp_add(base.paint, 0) or { return err }
	}
	base_list_abs := 34
	base_records_end := 34 + 4 + bases.len * 6
	has_layers := w.layers.len > 0
	layer_list_abs := if has_layers { base_records_end } else { 0 }
	paint_abs := if has_layers { base_records_end + 4 + w.layers.len * 4 } else { base_records_end }
	mut pos := paint_abs
	for i in 0 .. w.plans.len {
		w.plans[i].abs = pos
		pos += cp_plan_size(w.plans[i].format)
	}
	mut line_pos := []int{len: w.lines.len}
	for i in 0 .. w.lines.len {
		line_pos[i] = pos
		pos += w.lines[i].len
	}
	mut xform_pos := []int{len: w.xforms.len}
	for i in 0 .. w.xforms.len {
		xform_pos[i] = pos
		pos += w.xforms[i].len
	}
	mut var_store_abs := 0
	mut var_map_abs := 0
	mut store_bytes := []u8{}
	mut map_bytes := []u8{}
	if var_count > 0 {
		var_store_abs = pos
		store_bytes = cp_delta_bytes(var_deltas, peak) or { return err }
		pos += store_bytes.len
		var_map_abs = pos
		map_bytes = cp_index_map_bytes(var_count)
		pos += map_bytes.len
	}
	if pos > 0xffffffff {
		return error('COLR paint: table length ${pos} overflows u32 offsets')
	}
	mut out := []u8{len: pos}
	build_w16(mut out, 0, 1)
	build_w32(mut out, 14, u32(base_list_abs))
	build_w32(mut out, 18, u32(layer_list_abs))
	build_w32(mut out, 26, u32(var_map_abs))
	build_w32(mut out, 30, u32(var_store_abs))
	build_w32(mut out, base_list_abs, u32(bases.len))
	for i, base in bases {
		at := base_list_abs + 4 + i * 6
		build_w16(mut out, at, base.base_gid)
		delta := w.plans[root[i]].abs - base_list_abs
		if delta < 4 + bases.len * 6 || delta > 0xffffff {
			return error('COLR paint: base ${base.base_gid} paint offset ${delta} is invalid')
		}
		build_w32(mut out, at + 2, u32(delta))
	}
	if has_layers {
		build_w32(mut out, layer_list_abs, u32(w.layers.len))
		for i, plan_idx in w.layers {
			delta := w.plans[plan_idx].abs - layer_list_abs
			if delta < 4 + w.layers.len * 4 || delta > 0xffffff {
				return error('COLR paint: layer ${i} paint offset ${delta} is invalid')
			}
			build_w32(mut out, layer_list_abs + 4 + i * 4, u32(delta))
		}
	}
	for plan in w.plans {
		cp_write_plan(mut out, plan, w.plans, line_pos, xform_pos) or { return err }
	}
	for i, bytes in w.lines {
		for j, b in bytes {
			out[line_pos[i] + j] = b
		}
	}
	for i, bytes in w.xforms {
		for j, b in bytes {
			out[xform_pos[i] + j] = b
		}
	}
	for i, b in store_bytes {
		out[var_store_abs + i] = b
	}
	for i, b in map_bytes {
		out[var_map_abs + i] = b
	}
	return out
}

fn cp_offset24(mut out []u8, at int, delta int, what string) ! {
	if delta < 0 || delta > 0xffffff {
		return error('COLR paint: ${what} offset ${delta} does not fit Offset24')
	}
	out[at] = u8((delta >> 16) & 0xff)
	out[at + 1] = u8((delta >> 8) & 0xff)
	out[at + 2] = u8(delta & 0xff)
}

fn cp_write_plan(mut out []u8, plan CpPlan, plans []CpPlan, line_pos []int,
	xform_pos []int) ! {
	at := plan.abs
	format := plan.format
	out[at] = format
	if format == 1 {
		out[at + 1] = plan.num_layers
		build_w32(mut out, at + 2, plan.first_layer)
	} else if format == 2 {
		build_w16(mut out, at + 1, plan.palette_index)
		build_wi16(mut out, at + 3, plan.alpha)
	} else if format == 3 {
		build_w16(mut out, at + 1, plan.palette_index)
		build_wi16(mut out, at + 3, plan.alpha)
		build_w32(mut out, at + 5, plan.var_index)
	} else if cp_is_gradient(format) {
		cp_offset24(mut out, at + 1, line_pos[plan.line] - at, 'color line') or { return err }
		build_wi16(mut out, at + 4, plan.x0)
		build_wi16(mut out, at + 6, plan.y0)
		if format == 8 || format == 9 {
			build_wi16(mut out, at + 8, plan.start_angle)
			build_wi16(mut out, at + 10, plan.end_angle)
			if format == 9 {
				build_w32(mut out, at + 12, plan.var_index)
			}
		} else if format == 6 || format == 7 {
			build_w16(mut out, at + 8, plan.r0)
			build_wi16(mut out, at + 10, plan.x1)
			build_wi16(mut out, at + 12, plan.y1)
			build_w16(mut out, at + 14, plan.r1)
			if format == 7 {
				build_w32(mut out, at + 16, plan.var_index)
			}
		} else {
			build_wi16(mut out, at + 8, plan.x1)
			build_wi16(mut out, at + 10, plan.y1)
			build_wi16(mut out, at + 12, plan.x2)
			build_wi16(mut out, at + 14, plan.y2)
			if format == 5 {
				build_w32(mut out, at + 16, plan.var_index)
			}
		}
	} else if format == 10 || format == 12 {
		cp_offset24(mut out, at + 1, plans[plan.child].abs - at, 'child paint') or {
			return err
		}
		if format == 10 {
			build_w16(mut out, at + 4, plan.glyph)
		} else {
			cp_offset24(mut out, at + 4, xform_pos[plan.xform] - at, 'transform') or {
				return err
			}
		}
	} else if format == 11 {
		build_w16(mut out, at + 1, plan.glyph)
	} else {
		return error('COLR paint: format ${format} is not writable')
	}
}

// ---- parsed graph ---------------------------------------------------------

pub struct CpNode {
pub mut:
	format        u8
	glyph         u16
	palette_index u16
	alpha         i16
	var_index     u32
	line          CpLine
	affine        CpAffine
	x0            i16
	y0            i16
	x1            i16
	y1            i16
	x2            i16
	y2            i16
	r0            u16
	r1            u16
	start_angle   i16
	end_angle     i16
	num_layers    u8
	first_layer   u32
	child         int
}

// CpColr is a parsed extended COLR table. paints maps base gid to a node index;
// layers lists the LayerList paints in index order. index_map holds decoded
// DeltaSetIndexMap entries (outer in the high 16 bits).
pub struct CpColr {
pub:
	nodes       []CpNode
	paints      map[u16]int
	layers      []int
	index_map   []u32
	deltas      []i16
	region_peak i16
}

struct CpParse {
mut:
	nodes     []CpNode
	paints    map[u16]int
	layers    []int
	index_map []u32
	deltas    []i16
	peak      i16
}

fn cp_i32_of(v u32) i32 {
	if v >= 0x80000000 {
		return i32(int(v) - 0x100000000)
	}
	return i32(v)
}

fn cp_parse_line(r &Reader, at int, is_var bool) !CpLine {
	if !r.has(at, 3) {
		return error('COLR paint: color line at ${at} runs past the table')
	}
	extend := r.u8_at(at)
	if extend > 2 {
		return error('COLR paint: extend mode ${extend} is not defined')
	}
	count := int(r.u16_at(at + 1))
	if count == 0 || count > 0xffff {
		return error('COLR paint: color line at ${at} has ${count} stops')
	}
	stride := if is_var { 10 } else { 6 }
	if !r.has(at + 3, count * stride) {
		return error('COLR paint: color stop array at ${at} runs past the table')
	}
	mut stops := []CpStop{cap: count}
	mut var_index := cp_no_var
	for i in 0 .. count {
		stop_at := at + 3 + i * stride
		stops << CpStop{
			stop_offset:   r.i16_at(stop_at)
			palette_index: r.u16_at(stop_at + 2)
			alpha:         r.i16_at(stop_at + 4)
		}
		if is_var {
			vi := r.u32_at(stop_at + 6)
			if i == 0 {
				var_index = vi
			} else if vi != var_index + u32(i) * 2 {
				return error('COLR paint: var color stops at ${at} use a non-sequential var index')
			}
		}
	}
	return CpLine{
		extend:    extend
		stops:     stops
		is_var:    is_var
		var_index: var_index
	}
}

fn cp_parse_affine(r &Reader, at int) !CpAffine {
	if !r.has(at, 24) {
		return error('COLR paint: affine table at ${at} runs past the table')
	}
	return CpAffine{
		xx: cp_i32_of(r.u32_at(at))
		xy: cp_i32_of(r.u32_at(at + 4))
		yx: cp_i32_of(r.u32_at(at + 8))
		yy: cp_i32_of(r.u32_at(at + 12))
		dx: cp_i32_of(r.u32_at(at + 16))
		dy: cp_i32_of(r.u32_at(at + 20))
	}
}

fn cp_parse_node(mut b CpParse, r &Reader, at int, depth int, mut seen map[int]int) !int {
	if depth > 32 {
		return error('COLR paint: paint graph is deeper than 32 nodes')
	}
	if !r.has(at, 1) {
		return error('COLR paint: paint at ${at} is outside the table')
	}
	if at in seen {
		return seen[at]
	}
	format := int(r.u8_at(at))
	idx := b.nodes.len
	b.nodes << CpNode{}
	seen[at] = idx
	mut node := CpNode{
		format: u8(format)
		child:  -1
	}
	if format == 1 {
		if !r.has(at, 6) {
			return error('COLR paint: PaintColrLayers at ${at} runs past the table')
		}
		node.num_layers = r.u8_at(at + 1)
		node.first_layer = r.u32_at(at + 2)
	} else if format == 2 || format == 3 {
		need := if format == 2 { 5 } else { 9 }
		if !r.has(at, need) {
			return error('COLR paint: paint format ${format} at ${at} runs past the table')
		}
		node.palette_index = r.u16_at(at + 1)
		node.alpha = r.i16_at(at + 3)
		if format == 3 {
			node.var_index = r.u32_at(at + 5)
		}
	} else if cp_is_gradient(u8(format)) {
		need := match format {
			4, 6 { 16 }
			5, 7 { 20 }
			8 { 12 }
			9 { 16 }
			else { 0 }
		}
		if !r.has(at, need) {
			return error('COLR paint: paint format ${format} at ${at} runs past the table')
		}
		delta := int(r.u24_at(at + 1))
		if delta < need || !r.has(at + delta, 3) {
			return error('COLR paint: color line offset ${delta} at ${at} is outside the table')
		}
		node.line = cp_parse_line(r, at + delta, cp_is_var_gradient(u8(format))) or { return err }
		node.x0 = r.i16_at(at + 4)
		node.y0 = r.i16_at(at + 6)
		if format == 8 || format == 9 {
			node.start_angle = r.i16_at(at + 8)
			node.end_angle = r.i16_at(at + 10)
			if format == 9 {
				node.var_index = r.u32_at(at + 12)
			}
		} else if format == 6 || format == 7 {
			node.r0 = r.u16_at(at + 8)
			node.x1 = r.i16_at(at + 10)
			node.y1 = r.i16_at(at + 12)
			node.r1 = r.u16_at(at + 14)
			if format == 7 {
				node.var_index = r.u32_at(at + 16)
			}
		} else {
			node.x1 = r.i16_at(at + 8)
			node.y1 = r.i16_at(at + 10)
			node.x2 = r.i16_at(at + 12)
			node.y2 = r.i16_at(at + 14)
			if format == 5 {
				node.var_index = r.u32_at(at + 16)
			}
		}
	} else if format == 10 || format == 11 || format == 12 {
		need := if format == 11 {
			3
		} else if format == 12 {
			7
		} else {
			6
		}
		if !r.has(at, need) {
			return error('COLR paint: paint format ${format} at ${at} runs past the table')
		}
		if format == 11 {
			node.glyph = r.u16_at(at + 1)
		} else {
			delta := int(r.u24_at(at + 1))
			if delta < need || !r.has(at + delta, 1) {
				return error('COLR paint: child paint offset ${delta} at ${at} is outside the table')
			}
			node.child = cp_parse_node(mut b, r, at + delta, depth + 1, mut seen) or { return err }
			if format == 10 {
				node.glyph = r.u16_at(at + 4)
			} else {
				xd := int(r.u24_at(at + 4))
				if xd + 24 > r.len() {
					return error('COLR paint: affine offset ${xd} at ${at} is outside the table')
				}
				node.affine = cp_parse_affine(r, at + xd) or { return err }
			}
		}
	} else {
		return error('COLR paint: paint format ${format} is not supported')
	}
	b.nodes[idx] = node
	return idx
}

fn cp_parse_index_map(r &Reader, at int) ![]u32 {
	if !r.has(at, 4) {
		return error('COLR paint: DeltaSetIndexMap at ${at} runs past the table')
	}
	format := r.u8_at(at)
	entry_format := r.u8_at(at + 1)
	if (entry_format & 0xc0) != 0 {
		return error('COLR paint: DeltaSetIndexMap entry format 0x${entry_format:02x} is reserved')
	}
	entry_size := int((entry_format >> 4) & 3) + 1
	inner_bits := int(entry_format & 0xf) + 1
	mut count := 0
	if format == 0 {
		count = int(r.u16_at(at + 2))
	} else if format == 1 {
		count = int(r.u32_at(at + 2))
	} else {
		return error('COLR paint: DeltaSetIndexMap format ${format} is not supported')
	}
	if count < 0 || count > 0xffff || !r.has(at + 4, count * entry_size) {
		return error('COLR paint: DeltaSetIndexMap entries run past the table')
	}
	mut out := []u32{cap: count}
	mask := u32((1 << inner_bits) - 1)
	for i in 0 .. count {
		mut v := u32(0)
		p := at + 4 + i * entry_size
		for k in 0 .. entry_size {
			v = (v << 8) | u32(r.u8_at(p + k))
		}
		outer := v >> u32(inner_bits)
		if outer != 0 {
			return error('COLR paint: DeltaSetIndexMap entry ${i} uses unsupported VarData ${outer}')
		}
		out << v & mask
	}
	return out
}

fn cp_parse_var_store(r &Reader, at int) !([]i16, i16) {
	if !r.has(at, 12) {
		return error('COLR paint: ItemVariationStore at ${at} runs past the table')
	}
	if r.u16_at(at) != 1 {
		return error('COLR paint: ItemVariationStore format ${r.u16_at(at)} is not supported')
	}
	region_off := int(r.u32_at(at + 2))
	data_count := int(r.u16_at(at + 6))
	if data_count != 1 || !r.has(at + 8, 4) {
		return error('COLR paint: ItemVariationStore has ${data_count} VarData tables, want 1')
	}
	data_off := int(r.u32_at(at + 8))
	if region_off < 12 || data_off < 12 || !r.has(at + region_off, 6) || !r.has(at + data_off, 6) {
		return error('COLR paint: ItemVariationStore offsets are outside the table')
	}
	region_axis_count := int(r.u16_at(at + region_off))
	region_count := int(r.u16_at(at + region_off + 2))
	if region_axis_count != 1 || region_count != 1 {
		return error('COLR paint: variation store has ${region_axis_count} axes / ${region_count} regions, want 1/1')
	}
	region_at := at + region_off + 6
	if !r.has(region_at, 8) {
		return error('COLR paint: VariationRegion runs past the table')
	}
	peak := r.i16_at(region_at + 2)
	if peak <= 0 {
		return error('COLR paint: variation region peak ${peak} is not positive')
	}
	item_count := int(r.u16_at(at + data_off))
	num_shorts := int(r.u16_at(at + data_off + 2))
	region_index_count := int(r.u16_at(at + data_off + 4))
	if (num_shorts & 0xc000) != 0 || num_shorts != 1 || region_index_count != 1 {
		return error('COLR paint: VarData encoding is not one short delta per item')
	}
	deltas_at := at + data_off + 6 + region_index_count * 2
	if !r.has(deltas_at, item_count * 2) {
		return error('COLR paint: VarData deltas run past the table')
	}
	mut deltas := []i16{cap: item_count}
	for i in 0 .. item_count {
		deltas << r.i16_at(deltas_at + i * 2)
	}
	return deltas, peak
}

// parse_colr_paints reads the v1 paint graph and its variation data. It does
// not touch the v0 layer records: a table carrying only them answers an empty
// graph. Version 0, a truncated list or an unsupported paint is an error.
pub fn parse_colr_paints(data []u8) !CpColr {
	r := new_reader(data)
	if !r.has(0, 34) {
		return error('COLR paint: table shorter than the 34-byte v1 header')
	}
	if r.u16_at(0) != 1 {
		return error('COLR paint: version ${r.u16_at(0)} is not supported, want 1')
	}
	base_off := int(r.u32_at(14))
	layer_off := int(r.u32_at(18))
	map_off := int(r.u32_at(26))
	store_off := int(r.u32_at(30))
	mut b := CpParse{
		nodes:     []
		paints:    map[u16]int{}
		layers:    []
		index_map: []
		deltas:    []
		peak:      0x4000
	}
	if store_off != 0 {
		b.deltas, b.peak = cp_parse_var_store(r, store_off) or { return err }
	}
	if map_off != 0 {
		b.index_map = cp_parse_index_map(r, map_off) or { return err }
	}
	mut seen := map[int]int{}
	if layer_off != 0 {
		if !r.has(layer_off, 4) {
			return error('COLR paint: LayerList runs past the table')
		}
		count := int(r.u32_at(layer_off))
		if count < 0 || count > 0xffff || !r.has(layer_off + 4, count * 4) {
			return error('COLR paint: LayerList offset array runs past the table')
		}
		for i in 0 .. count {
			delta := int(r.u32_at(layer_off + 4 + i * 4))
			at := layer_off + delta
			if delta < 4 + count * 4 || !r.has(at, 1) {
				return error('COLR paint: layer ${i} offset ${delta} is outside the table')
			}
			idx := cp_parse_node(mut b, r, at, 0, mut seen) or { return err }
			b.layers << idx
		}
	}
	if base_off == 0 {
		return CpColr{
			nodes:       b.nodes
			paints:      b.paints
			layers:      b.layers
			index_map:   b.index_map
			deltas:      b.deltas
			region_peak: b.peak
		}
	}
	if !r.has(base_off, 4) {
		return error('COLR paint: BaseGlyphList runs past the table')
	}
	count := int(r.u32_at(base_off))
	if count < 0 || count > 0xffff || !r.has(base_off + 4, count * 6) {
		return error('COLR paint: BaseGlyphList records run past the table')
	}
	records_end := base_off + 4 + count * 6
	for i in 0 .. count {
		at := base_off + 4 + i * 6
		gid := r.u16_at(at)
		delta := int(r.u32_at(at + 2))
		paint_at := base_off + delta
		if delta < records_end - base_off || !r.has(paint_at, 1) {
			return error('COLR paint: base glyph ${gid} paint offset ${delta} is outside the table')
		}
		idx := cp_parse_node(mut b, r, paint_at, 0, mut seen) or { return err }
		b.paints[gid] = idx
	}
	return CpColr{
		nodes:       b.nodes
		paints:      b.paints
		layers:      b.layers
		index_map:   b.index_map
		deltas:      b.deltas
		region_peak: b.peak
	}
}

// ---- variation and color --------------------------------------------------

fn cp_round(x f64) int {
	if x >= 0 {
		return int(x + 0.5)
	}
	return -int(-x + 0.5)
}

pub fn cp_scalar(coord f64, peak i16) f64 {
	if coord <= 0 || peak <= 0 {
		return 0.0
	}
	s := coord / (f64(peak) / 16384.0)
	if s < 0 {
		return 0.0
	}
	if s > 1 {
		return 1.0
	}
	return s
}

// cp_delta applies one variation index at coord. A var paint with no store,
// an index outside the map or a missing delta is an error: painting the
// default value would silently ignore the font's variation.
pub fn cp_delta(c &CpColr, coord f64, index u32) !i16 {
	if index == cp_no_var {
		return i16(0)
	}
	if int(index) >= c.index_map.len || c.deltas.len == 0 {
		return error('COLR paint: variation index ${index} has no DeltaSetIndexMap/store')
	}
	mapped := c.index_map[index]
	inner := int(mapped & 0xffff)
	if inner >= c.deltas.len {
		return error('COLR paint: variation index ${index} maps past ${c.deltas.len} deltas')
	}
	s := cp_scalar(coord, c.region_peak)
	if s == 0 {
		return i16(0)
	}
	return i16(cp_round(s * f64(c.deltas[inner])))
}

fn cp_f2dot14(v i16) f64 {
	return f64(v) / 16384.0
}

fn cp_fixed(v i32) f64 {
	return f64(v) / 65536.0
}

fn cp_clamp_alpha(v f64) i16 {
	if v > 1.0 {
		return 0x4000
	}
	if v < 0.0 {
		return 0
	}
	return i16(cp_round(v * 16384.0))
}

fn cp_color(f &Face, palette u16, node_alpha i16, fg raster.Rgba, c &CpColr,
	coord f64, var_index u32, palette_index u16) !raster.Rgba {
	mut base := fg
	if palette_index != 0xffff {
		if !f.sfnt.has(tag_cpal) {
			return error('COLR paint: palette index ${palette_index} has no CPAL table')
		}
		cpal := parse_cpal(f.sfnt.table_data(tag_cpal)) or { return err }
		entry := cpal.color(palette, palette_index) or {
			return error('COLR paint: palette index ${palette_index} is outside palette ${palette}')
		}
		base = raster.Rgba{entry.r, entry.g, entry.b, entry.a}
	}
	delta := cp_delta(c, coord, var_index) or { return err }
	alpha := cp_clamp_alpha(cp_f2dot14(node_alpha) + cp_f2dot14(delta))
	a := int(alpha)
	mut out_alpha := 0
	if a > 0 {
		out_alpha = (a * 255 + 0x2000) / 0x4000
	}
	if out_alpha > 255 {
		out_alpha = 255
	}
	return raster.Rgba{
		r: base.r
		g: base.g
		b: base.b
		a: u8((int(base.a) * out_alpha + 127) / 255)
	}
}

struct CpResolvedStop {
	offset f64
	color  raster.Rgba
}

fn cp_extend(t f64, extend u8, lo f64, hi f64) !f64 {
	if extend == 0 {
		if t <= lo {
			return lo
		}
		if t >= hi {
			return hi
		}
		return t
	}
	if hi <= lo {
		return error('COLR paint: ${extend} extend mode with a zero-width color line')
	}
	u := (t - lo) / (hi - lo)
	k := int(math.floor(u))
	frac := u - f64(k)
	if extend == 1 {
		return lo + frac * (hi - lo)
	}
	if extend == 2 {
		if k & 1 == 0 {
			return lo + frac * (hi - lo)
		}
		return hi - frac * (hi - lo)
	}
	return error('COLR paint: extend mode ${extend} is not defined')
}

fn cp_mix(a u8, b u8, frac f64) u8 {
	return u8(cp_round(f64(a) * (1.0 - frac) + f64(b) * frac))
}

// cp_sample_line resolves the color at t on a sorted stop list. Alpha is
// interpolated in straight space with round-half-up, the arithmetic the
// source-over twin in color_paint_test.v also uses.
fn cp_sample_line(stops []CpResolvedStop, t f64, extend u8) !raster.Rgba {
	if stops.len == 0 {
		return raster.Rgba{}
	}
	if stops.len == 1 {
		return stops[0].color
	}
	lo := stops[0].offset
	hi := stops[stops.len - 1].offset
	v := cp_extend(t, extend, lo, hi) or { return err }
	mut i := 0
	for j in 1 .. stops.len {
		if stops[j].offset <= v {
			i = j
		}
	}
	if i >= stops.len - 1 {
		return stops[stops.len - 1].color
	}
	a := stops[i]
	b := stops[i + 1]
	span := b.offset - a.offset
	if span <= 0 {
		return b.color
	}
	frac := (v - a.offset) / span
	return raster.Rgba{
		r: cp_mix(a.color.r, b.color.r, frac)
		g: cp_mix(a.color.g, b.color.g, frac)
		b: cp_mix(a.color.b, b.color.b, frac)
		a: cp_mix(a.color.a, b.color.a, frac)
	}
}

fn cp_tint(coverage u8, color raster.Rgba) raster.Rgba {
	return raster.Rgba{
		r: color.r
		g: color.g
		b: color.b
		a: u8((int(coverage) * int(color.a) + 127) / 255)
	}
}

// ---- rendering ------------------------------------------------------------

pub struct CpRenderContext {
pub:
	em_px   f64
	sub_x   i32
	sub_y   i32
	palette u16
	fg      raster.Rgba
	coord   f64
}

fn cp_resolve_stops(f &Face, c &CpColr, line CpLine, ctx CpRenderContext) ![]CpResolvedStop {
	mut out := []CpResolvedStop{cap: line.stops.len}
	for i, stop in line.stops {
		mut off := cp_f2dot14(stop.stop_offset)
		mut alpha := stop.alpha
		if line.is_var {
			if line.var_index == cp_no_var {
				return error('COLR paint: var color line has no variation index')
			}
			off += cp_f2dot14(cp_delta(c, ctx.coord, line.var_index + u32(i) * 2) or { return err })
			alpha += cp_delta(c, ctx.coord, line.var_index + u32(i) * 2 + 1) or { return err }
		}
		col := cp_color(f, ctx.palette, alpha, ctx.fg, c, ctx.coord, cp_no_var,
			stop.palette_index) or { return err }
		out << CpResolvedStop{
			offset: off
			color:  col
		}
	}
	// Stable insertion sort keeps the first/last rule for equal offsets.
	for i in 1 .. out.len {
		key := out[i]
		mut j := i - 1
		for j >= 0 && out[j].offset > key.offset {
			out[j + 1] = out[j]
			j--
		}
		out[j + 1] = key
	}
	return out
}

fn cp_param_linear(px f64, py f64, x0 f64, y0 f64, x1 f64, y1 f64, x2 f64, y2 f64) !f64 {
	vx := x1 - x0
	vy := y1 - y0
	wx := x2 - x0
	wy := y2 - y0
	den := vx * wy - vy * wx
	if math.abs(den) < 1e-9 {
		return error('COLR paint: linear gradient has parallel p0p1 and p0p2')
	}
	return ((px - x0) * wy - (py - y0) * wx) / den
}

fn cp_param_radial(px f64, py f64, x0 f64, y0 f64, r0 f64, x1 f64, y1 f64, r1 f64) ?f64 {
	dx := x1 - x0
	dy := y1 - y0
	dr := r1 - r0
	qx := px - x0
	qy := py - y0
	a := dx * dx + dy * dy - dr * dr
	b := -2.0 * (qx * dx + qy * dy + r0 * dr)
	c0 := qx * qx + qy * qy - r0 * r0
	if math.abs(a) < 1e-12 {
		if math.abs(b) < 1e-12 {
			return none
		}
		w := -c0 / b
		if w < 0 {
			return none
		}
		return w
	}
	disc := b * b - 4.0 * a * c0
	if disc < 0 {
		return none
	}
	root := math.sqrt(disc)
	w1 := (-b + root) / (2.0 * a)
	w2 := (-b - root) / (2.0 * a)
	// The spec paints from +infinity down and never repaints: the larger
	// root wins where the cone covers a pixel twice.
	return math.max(w1, w2)
}

fn cp_param_sweep(px f64, py f64, cx f64, cy f64, start i16, end i16) !f64 {
	mut angle := math.atan2(py - cy, px - cx) * 180.0 / math.pi
	if angle < 0 {
		angle += 360.0
	}
	// BiasedAngle adds one full F2Dot14 unit before scaling: stored 0 is
	// 180 degrees and stored 0x4000 is 360 degrees (fontTools' converter).
	s := (cp_f2dot14(start) + 1.0) * 180.0
	e := (cp_f2dot14(end) + 1.0) * 180.0
	if s == e {
		return error('COLR paint: sweep gradient has equal start and end angles')
	}
	// The arc spirals, so an angle has three nearby parameter values (one per
	// whole turn). Only angles in 0..360 are sampled; pick the closest turn,
	// which keeps an angle just below the start at a slightly negative t
	// (pad: first stop) instead of wrapping it past the end.
	mut best_t := f64(0)
	mut best_abs := math.inf(1)
	for turn in [-1.0, 0.0, 1.0] {
		a := angle + turn * 360.0
		t := if e > s { (a - s) / (e - s) } else { (s - a) / (s - e) }
		if math.abs(t) < best_abs {
			best_abs = math.abs(t)
			best_t = t
		}
	}
	return best_t
}

fn cp_gradient(f &Face, c &CpColr, node CpNode, box raster.GlyphBitmap,
	ctx CpRenderContext, coverage []u8) !raster.ColorBitmap {
	if box.is_empty() || box.width <= 0 || box.height <= 0 || box.width > 4096 || box.height > 4096 {
		return raster.ColorBitmap{}
	}
	if coverage.len < box.width * box.height {
		return raster.ColorBitmap{}
	}
	stops := cp_resolve_stops(f, c, node.line, ctx) or { return err }
	scale := ctx.em_px / f64(f.units_per_em)
	if scale <= 0 {
		return error('COLR paint: em_px ${ctx.em_px} has no usable scale')
	}
	mut out := []u8{len: box.width * box.height * 4}
	for y in 0 .. box.height {
		for x in 0 .. box.width {
			cov := coverage[y * box.width + x]
			if cov == 0 {
				continue
			}
			px := (f64(-box.left + x) + 0.5) / scale
			py := (f64(box.top - y) - 0.5) / scale
			mut t := f64(0)
			mut visible := true
			match node.format {
				4, 5 {
					t = cp_param_linear(px, py, f64(node.x0), f64(node.y0), f64(node.x1),
						f64(node.y1), f64(node.x2), f64(node.y2)) or { return err }
				}
				6, 7 {
					if w := cp_param_radial(px, py, f64(node.x0), f64(node.y0), f64(node.r0),
						f64(node.x1), f64(node.y1), f64(node.r1)) {
						t = w
					} else {
						visible = false
					}
				}
				8, 9 {
					t = cp_param_sweep(px, py, f64(node.x0), f64(node.y0),
						node.start_angle, node.end_angle) or { return err }
				}
				else {
					return error('COLR paint: format ${node.format} is not a gradient')
				}
			}
			if !visible {
				continue
			}
			col := cp_sample_line(stops, t, node.line.extend) or { return err }
			rgba := cp_tint(cov, col)
			at := (y * box.width + x) * 4
			out[at] = rgba.r
			out[at + 1] = rgba.g
			out[at + 2] = rgba.b
			out[at + 3] = rgba.a
		}
	}
	return raster.ColorBitmap{
		pixels: out
		width:  box.width
		height: box.height
		left:   box.left
		top:    box.top
	}
}

fn cp_transform_bitmap(src raster.ColorBitmap, affine CpAffine, scale f64) !raster.ColorBitmap {
	if src.is_empty() || src.pixels.len < src.width * src.height * 4 {
		return raster.ColorBitmap{}
	}
	xx := cp_fixed(affine.xx)
	xy := cp_fixed(affine.xy)
	yx := cp_fixed(affine.yx)
	yy := cp_fixed(affine.yy)
	dx := cp_fixed(affine.dx) * scale
	dy := cp_fixed(affine.dy) * scale
	det := xx * yy - xy * yx
	if math.abs(det) < 1e-9 {
		return error('COLR paint: transform matrix is singular')
	}
	inv_xx := yy / det
	inv_xy := -xy / det
	inv_yx := -yx / det
	inv_yy := xx / det
	inv_dx := (yx * dy - yy * dx) / det
	inv_dy := (xy * dx - xx * dy) / det
	left_x := f64(-src.left)
	right_x := f64(-src.left + src.width)
	bottom_y := f64(src.top - src.height)
	top_y := f64(src.top)
	q0x := xx * left_x + yx * bottom_y + dx
	q0y := xy * left_x + yy * bottom_y + dy
	mut x0 := cp_round(q0x)
	mut y0 := cp_round(q0y)
	mut x1 := x0
	mut y1 := y0
	for corner_x in [left_x, right_x] {
		for corner_y in [bottom_y, top_y] {
			qx := xx * corner_x + yx * corner_y + dx
			qy := xy * corner_x + yy * corner_y + dy
			x0 = imin(x0, cp_round(qx))
			y0 = imin(y0, cp_round(qy))
			x1 = imax(x1, cp_round(qx))
			y1 = imax(y1, cp_round(qy))
		}
	}
	w := x1 - x0
	h := y1 - y0
	if w <= 0 || h <= 0 || w > 4096 || h > 4096 {
		return raster.ColorBitmap{}
	}
	mut out := []u8{len: w * h * 4}
	for y in 0 .. h {
		for x in 0 .. w {
			qx := f64(x0 + x) + 0.5
			qy := f64(y1 - y) - 0.5
			sx := int(inv_xx * qx + inv_yx * qy + inv_dx + f64(src.left) - 0.5)
			sy := int(f64(src.top) - (inv_xy * qx + inv_yy * qy + inv_dy) - 0.5)
			if sx < 0 || sy < 0 || sx >= src.width || sy >= src.height {
				continue
			}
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
		left:   -x0
		top:    y1
	}
}

// cp_render_node paints one parsed node. PaintGlyph rasterizes its outline
// through the same stb path 14.7a uses and lets its fill paint every covered
// pixel; gradients sample the color line at that pixel's design coordinate.
// A transform resamples its child's bitmap with the inverse matrix, so it can
// wrap any sub-graph, not just a solid fill.
pub fn cp_render_node(f &Face, c &CpColr, idx int, ctx CpRenderContext,
	depth int) !raster.ColorBitmap {
	if depth > 32 {
		return error('COLR paint: render graph is deeper than 32 nodes')
	}
	if idx < 0 || idx >= c.nodes.len {
		return error('COLR paint: node ${idx} is outside ${c.nodes.len} nodes')
	}
	node := c.nodes[idx]
	format := node.format
	if format == 1 {
		first := int(node.first_layer)
		mut parts := []raster.ColorBitmap{cap: int(node.num_layers)}
		for i in first .. first + int(node.num_layers) {
			if i < 0 || i >= c.layers.len {
				return error('COLR paint: layer index ${i} is outside ${c.layers.len} layers')
			}
			parts << cp_render_node(f, c, c.layers[i], ctx, depth + 1) or { return err }
		}
		return raster.composite_layers(parts)
	}
	if format == 2 || format == 3 {
		return error('COLR paint: solid fill ${format} has no outline to rasterize')
	}
	if cp_is_gradient(format) {
		// A gradient alone has no shape to fill: claiming the whole surface
		// would invent ink the font never bounded.
		return error('COLR paint: gradient format ${format} has no glyph coverage')
	}
	if format == 10 {
		if node.child < 0 || node.child >= c.nodes.len {
			return error('COLR paint: PaintGlyph ${node.glyph} has no child')
		}
		child := c.nodes[node.child]
		if child.format < 2 || child.format > 9 {
			return error('COLR paint: PaintGlyph ${node.glyph} child is format ${child.format}, want a fill')
		}
		box := f.box_only(node.glyph, ctx.em_px)
		if box.is_empty() || box.width <= 0 || box.height <= 0 || box.width > 4096 || box.height > 4096 {
			return raster.ColorBitmap{}
		}
		mut buf := []u8{len: box.width * box.height}
		f.render_into(node.glyph, ctx.em_px, ctx.sub_x, ctx.sub_y, buf[0], box.width, box.height)
		if child.format == 2 || child.format == 3 {
			fill_var := if child.format == 3 { child.var_index } else { cp_no_var }
			col := cp_color(f, ctx.palette, child.alpha, ctx.fg, c, ctx.coord,
				fill_var, child.palette_index) or { return err }
			return raster.tint_bitmap(raster.GlyphBitmap{
				coverage: buf
				width:    box.width
				height:   box.height
				left:     box.left
				top:      box.top
			}, col)
		}
		return cp_gradient(f, c, child, box, ctx, buf) or { return err }
	}
	if format == 11 {
		next := c.paints[node.glyph] or {
			return error('COLR paint: PaintColrGlyph ${node.glyph} names no base')
		}
		return cp_render_node(f, c, next, ctx, depth + 1)
	}
	if format == 12 {
		if node.child < 0 || node.child >= c.nodes.len {
			return error('COLR paint: PaintTransform has no child')
		}
		src := cp_render_node(f, c, node.child, ctx, depth + 1) or { return err }
		scale := ctx.em_px / f64(f.units_per_em)
		return cp_transform_bitmap(src, node.affine, scale) or { return err }
	}
	return error('COLR paint: paint format ${format} is not supported')
}

// render_colr_v1_paint draws gid's extended v1 graph through the same Face
// rasterizer and compositor as 14.7a. coord is the normalized variation
// coordinate; empty means zero. A refusal answers its reason rather than
// falling back to a monochrome glyph.
pub fn (f &Face) render_colr_v1_paint(gid u16, em_px f64, sub_x i32, sub_y i32,
	palette u16, fg raster.Rgba, coord f64) !raster.ColorBitmap {
	if !f.sfnt.has(tag_colr) {
		return error('COLR paint: face has no COLR table')
	}
	colr := parse_colr_paints(f.sfnt.table_data(tag_colr)) or { return err }
	idx := colr.paints[gid] or {
		return error('COLR paint: glyph ${gid} has no paint graph')
	}
	return cp_render_node(f, &colr, idx, CpRenderContext{
		em_px:   em_px
		sub_x:   sub_x
		sub_y:   sub_y
		palette: palette
		fg:      fg
		coord:   coord
	}, 0)
}
