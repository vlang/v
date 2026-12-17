// Static instance builder: the 14.4a half that turns a scratch variable font
// into a static one. `build_gvar` writes the tuples and `var.v` applies them;
// this file is the small product side that bakes one chosen coordinate set into
// the outlines and metrics, then drops the variation tables.
//
// `instantiate_static(font_bytes, coords)` parses the sfnt, reads fvar axes,
// warps the coordinates through avar when present, instances every gid through
// the same `var_instance_glyph_blended` the live instancing path uses, and
// writes a new font with glyf/loca/hmtx rebuilt and fvar/gvar/avar/HVAR gone.
// `is_variable()` on the result is false because no fvar remains. HVAR, when a
// font carries it, is authoritative for advances; without it the advance shift
// comes from the two horizontal phantom points as in `_setCoordinates`.
//
// Every glyph is written back as a simple glyf outline. For a simple base glyph
// the on-curve bits are carried across from the base flags; a composite (or an
// empty glyph) has no per-point flags to carry, so its flattened instanced
// points are written all on-curve.
//
// The 14.4b half below, `instantiate_partial`, pins some axes and leaves the
// rest variable. It keeps the base glyf/loca/hmtx untouched and rewrites gvar
// so the pinned contribution lives in always-on ("gain") tuples and each
// surviving tuple keeps only the remaining axes, its deltas scaled by the
// pinned tent scalar. fvar and avar are reduced to the remaining axes. avar
// version 2.0 is read when its warp is per-axis (zero cross-axis offsets);
// a v2 table with a cross-axis variation store is refused with a scoped reason.
module font

import math

// instantiate_static bakes one design coordinate per fvar axis into a static
// font. coords are design units in fvar axis order; they are clamped and
// normalized exactly as the live instancing path does. The returned bytes are
// a canonical builder font: tag-sorted directory, recomputed checksums and head
// adjustment, with the four variation tables removed.
pub fn instantiate_static(font_bytes []u8, coords []f64) ![]u8 {
	sfnt := parse_sfnt(font_bytes) or { return err }
	if !sfnt.has(tag_fvar) {
		return error('instancer: font has no fvar table')
	}
	if !sfnt.has(tag_glyf) || !sfnt.has(tag_loca) {
		return error('instancer: static instancing needs glyf and loca outlines')
	}
	face := new_face(font_bytes) or { return err }
	axes := face.read_variable_axes()
	if axes.len == 0 {
		return error('instancer: fvar carries no usable axes')
	}
	if coords.len != axes.len {
		return error('instancer: ${coords.len} coords for ${axes.len} fvar axes')
	}
	blended := var_blend_coords(axes, sfnt.table_data(tag_avar), coords) or { return err }

	num := face.num_glyphs
	if num <= 0 || num > 0xffff {
		return error('instancer: glyph count ${num} is outside 1..65535')
	}
	head := sfnt.table_data(tag_head)
	if head.len < 52 {
		return error('instancer: head table is too short for indexToLocFormat')
	}
	long_loca := (u16(head[50]) << 8) | u16(head[51]) == 1
	glyf := sfnt.table_data(tag_glyf)
	loca := sfnt.table_data(tag_loca)
	gvar := sfnt.table_data(tag_gvar)

	mut hvar := HvarTable{}
	mut has_hvar := false
	if sfnt.has(tag_hvar) {
		hvar = hvar_parse(sfnt.table_data(tag_hvar)) or { return err }
		has_hvar = hvar.has_store
	}

	stride := if long_loca { 4 } else { 2 }
	mut new_glyf := []u8{}
	mut offsets := []int{len: num + 1}
	offsets[0] = 0
	mut shifts := []int{len: num}
	for gid in 0 .. num {
		inst := var_instance_glyph_blended(glyf, loca, gvar, axes, gid, blended, long_loca) or {
			return err
		}
		if inst.xs.len > 0 {
			on_curve := instancer_on_curve(glyf, loca, gid, long_loca) or { return err }
			body := instancer_write_glyph(inst, on_curve) or { return err }
			new_glyf << body
		}
		// A short loca stores each offset halved, so every glyph must start
		// at an even byte. The subset rebuild uses the same per-glyph pad.
		pad := (stride - new_glyf.len % stride) % stride
		for _ in 0 .. pad {
			new_glyf << u8(0)
		}
		offsets[gid + 1] = new_glyf.len
		if has_hvar {
			shifts[gid] = hvar_advance_delta(hvar, gid, blended) or { return err }
		} else {
			shifts[gid] = inst.advance_dx
		}
	}

	mut new_loca := []u8{}
	for off in offsets {
		if long_loca {
			instancer_w32(mut new_loca, u32(off))
		} else {
			instancer_w16(mut new_loca, u16(off / 2))
		}
	}

	mut advances := []u16{len: num}
	mut lsbs := []i16{len: num}
	for gid in 0 .. num {
		adv := i64(face.advances[gid]) + i64(shifts[gid])
		if adv < 0 || adv > 0xffff {
			return error('instancer: gid ${gid} advance ${adv} is outside u16 range')
		}
		advances[gid] = u16(adv)
		lsbs[gid] = face.lsbs[gid]
	}
	new_hmtx := build_hmtx(advances, lsbs, num) or { return err }
	mut hhea := sfnt.table_data(tag_hhea).clone()
	if hhea.len < 36 {
		return error('instancer: hhea table is too short for numberOfHMetrics')
	}
	// All-long hmtx records need a matching hhea count; a scratch font's hhea
	// already names every glyph, but a caller that supplied a split gets it
	// normalized here rather than writing metrics the directory disagrees with.
	build_w16(mut hhea, 34, u16(num))

	mut b := new_builder(sfnt.sfnt_version)
	for tag in sfnt.tables.keys() {
		if tag == tag_fvar || tag == tag_gvar || tag == tag_avar || tag == tag_hvar {
			continue
		}
		bytes := if tag == tag_glyf {
			new_glyf
		} else if tag == tag_loca {
			new_loca
		} else if tag == tag_hmtx {
			new_hmtx
		} else if tag == tag_hhea {
			hhea
		} else {
			sfnt.table_data(tag)
		}
		b.set(tag, bytes) or { return err }
	}
	return b.build()
}

// instancer_on_curve decodes the base glyph's flags the same way
// var_read_glyph_points does, so a simple outline keeps its on-curve bits when
// its coordinates are rewritten. A composite or empty base has no point flags
// to carry, so it answers empty and the caller writes all points on-curve.
fn instancer_on_curve(glyf []u8, loca []u8, gid int, long_loca bool) ![]bool {
	start, stop := var_loca_range(loca, glyf.len, gid, long_loca) or { return err }
	if start == stop {
		return []bool{}
	}
	r := new_reader(glyf)
	if start < 0 || start + 10 > stop || stop > glyf.len {
		return error('instancer: glyph ${gid} bytes [${start}..${stop}] outside glyf')
	}
	ncont := int(r.i16_at(start))
	if ncont <= 0 {
		return []bool{}
	}
	if !r.has(start + 10, ncont * 2 + 2) {
		return error('instancer: glyph ${gid} header overruns its bytes')
	}
	npoints := int(r.u16_at(start + 10 + (ncont - 1) * 2)) + 1
	ilen_at := start + 10 + ncont * 2
	ilen := int(r.u16_at(ilen_at))
	mut pos := ilen_at + 2 + ilen
	mut out := []bool{cap: npoints}
	for out.len < npoints {
		if !r.has(pos, 1) {
			return error('instancer: glyph ${gid} flags overrun the outline')
		}
		f := r.u8_at(pos)
		pos++
		out << f & 0x01 != 0
		if f & 0x08 != 0 {
			if !r.has(pos, 1) {
				return error('instancer: glyph ${gid} flag repeat overruns the outline')
			}
			rep := int(r.u8_at(pos))
			pos++
			for _ in 0 .. rep {
				out << f & 0x01 != 0
			}
		}
	}
	return out
}

// instancer_write_glyph encodes one instanced outline as a simple glyf glyph:
// 10-byte header, contour ends, instruction length 0, run-length-compressed
// flags, then the x and y coordinate streams. Coordinates use the short form
// when the delta from the previous point fits a u8 magnitude and the long form
// otherwise; a zero delta uses the "same as previous" bit and no payload.
fn instancer_write_glyph(inst InstancedOutline, on_curve []bool) ![]u8 {
	ncont := inst.end_pts.len
	if ncont == 0 {
		return []u8{}
	}
	npoints := inst.xs.len
	if inst.ys.len != npoints || npoints == 0 || npoints > 0xffff {
		return error('instancer: instanced glyph has ${npoints} points, y has ${inst.ys.len}')
	}
	if inst.end_pts[ncont - 1] != npoints - 1 {
		return error('instancer: contour end ${inst.end_pts[ncont - 1]} but ${npoints} points')
	}
	if on_curve.len != 0 && on_curve.len != npoints {
		return error('instancer: ${on_curve.len} on-curve bits for ${npoints} points')
	}
	xmin, xmax := instancer_bounds(inst.xs) or { return err }
	ymin, ymax := instancer_bounds(inst.ys) or { return err }

	mut out := []u8{}
	instancer_wi16(mut out, i16(ncont))
	instancer_wi16(mut out, i16(xmin))
	instancer_wi16(mut out, i16(ymin))
	instancer_wi16(mut out, i16(xmax))
	instancer_wi16(mut out, i16(ymax))
	for e in inst.end_pts {
		instancer_w16(mut out, u16(e))
	}
	instancer_w16(mut out, 0) // instructionLength

	mut flags := []u8{cap: npoints}
	mut xb := []u8{}
	mut yb := []u8{}
	for i in 0 .. npoints {
		mut f := u8(0)
		if on_curve.len != 0 && on_curve[i] {
			f |= 0x01
		}
		dx := if i == 0 { inst.xs[0] } else { inst.xs[i] - inst.xs[i - 1] }
		dy := if i == 0 { inst.ys[0] } else { inst.ys[i] - inst.ys[i - 1] }
		if dx == 0 {
			f |= 0x10
		} else if dx >= -255 && dx <= 255 {
			f |= 0x02
			if dx > 0 {
				f |= 0x10
			}
			mut mag := dx
			if mag < 0 {
				mag = -mag
			}
			xb << u8(mag)
		} else {
			instancer_wi16(mut xb, i16(dx))
		}
		if dy == 0 {
			f |= 0x20
		} else if dy >= -255 && dy <= 255 {
			f |= 0x04
			if dy > 0 {
				f |= 0x20
			}
			mut mag := dy
			if mag < 0 {
				mag = -mag
			}
			yb << u8(mag)
		} else {
			instancer_wi16(mut yb, i16(dy))
		}
		flags << f
	}

	mut i := 0
	for i < npoints {
		mut j := i + 1
		for j < npoints && flags[j] == flags[i] {
			j++
		}
		mut run := j - i
		for run > 0 {
			chunk := imin(256, run)
			if chunk == 1 {
				out << flags[i]
			} else {
				out << (flags[i] | 0x08)
				out << u8(chunk - 1)
			}
			run -= chunk
		}
		i = j
	}
	out << xb
	out << yb
	return out
}

// instancer_bounds answers the i16 extremes of one coordinate array, refusing
// an outline the simple glyf header cannot hold.
fn instancer_bounds(vals []int) !(int, int) {
	mut lo := vals[0]
	mut hi := vals[0]
	for v in vals {
		if v < lo {
			lo = v
		}
		if v > hi {
			hi = v
		}
	}
	if lo < -32768 || hi > 32767 {
		return error('instancer: outline coordinate ${lo}..${hi} is outside i16 range')
	}
	return lo, hi
}

fn instancer_w16(mut out []u8, v u16) {
	out << u8(v >> 8)
	out << u8(v & 0xff)
}

fn instancer_w32(mut out []u8, v u32) {
	out << u8((v >> 24) & 0xff)
	out << u8((v >> 16) & 0xff)
	out << u8((v >> 8) & 0xff)
	out << u8(v & 0xff)
}

fn instancer_wi16(mut out []u8, v i16) {
	instancer_w16(mut out, u16(v))
}

// AxisLimit pins one named axis of a variable font to a design coordinate.
// The tag is the four-byte fvar tag ('wght', 'wdth', ...); coord is in design
// units and must sit inside that axis's fvar min..max range. Axes not named
// stay variable.
pub struct AxisLimit {
pub:
	tag   string
	coord f64
}

// IpTuple is one transformed gvar tuple. peak/start/end carry one F2DOT14 per
// axis that SURVIVES the pin (there are no pinned columns); `intermediate`
// says start/end are explicit rather than the default 0..peak tent. `points`
// is the packed point-number list (empty means every outline plus phantom
// point), and dx/dy are the scaled, rounded deltas in that point order.
struct IpTuple {
	peak         []i16
	start        []i16
	end          []i16
	intermediate bool
	points       []int
	dx           []i16
	dy           []i16
}

// IpGlyph is one glyph's transformed tuple list, indexed by gid.
struct IpGlyph {
	tuples []IpTuple
}

// instantiate_partial pins the named axes to their design coordinates and
// leaves every other axis variable. The result is a smaller variable font:
// fvar/gvar/avar list only the surviving axes, and asking it for a coordinate
// on those axes reproduces the source font with the pinned axes held fixed.
//
// The base glyf/loca/hmtx are left alone. gvar is rebuilt so that a tuple
// which varied only along pinned axes becomes an always-on gain tuple (all
// surviving peaks zero), while a tuple that also spans surviving axes keeps
// those axes and has its deltas multiplied by the pinned tent scalar. This is
// the same transform varLib.instancer applies (`rebaseTent` collapses to a
// scalar times a gain when the axis pin is a single value), expressed in the
// engine's own gvar reader/writer so no Python runs at test time.
//
// When every axis is pinned there is no variable space left: the call folds
// to instantiate_static, which bakes the same coordinates into a static font.
// An avar 2.0 table whose cross-axis offsets are nonzero is refused: folding
// that warp into the remaining axes is the documented avar2 follow-up.
pub fn instantiate_partial(font_bytes []u8, axis_limits []AxisLimit) ![]u8 {
	sfnt := parse_sfnt(font_bytes) or { return err }
	if !sfnt.has(tag_fvar) {
		return error('instancer: font has no fvar table')
	}
	if !sfnt.has(tag_glyf) || !sfnt.has(tag_loca) {
		return error('instancer: partial instancing needs glyf and loca outlines')
	}
	face := new_face(font_bytes) or { return err }
	axes := face.read_variable_axes()
	if axes.len == 0 {
		return error('instancer: fvar carries no usable axes')
	}

	// Resolve every limit to an axis index, refusing an unknown or duplicate
	// tag before a single byte is rewritten. A coordinate outside the declared
	// range is refused rather than clamped: the caller asked for a specific
	// pin and a silent clamp would instance a different font.
	mut pin := []bool{len: axes.len}
	mut pin_coord := []f64{len: axes.len}
	for limit in axis_limits {
		if limit.tag.len != 4 {
			return error('instancer: axis tag "${limit.tag}" is not four bytes')
		}
		mut found := -1
		for i, axis in axes {
			if axis.tag == limit.tag {
				found = i
				break
			}
		}
		if found < 0 {
			return error('instancer: fvar has no axis "${limit.tag}"')
		}
		if pin[found] {
			return error('instancer: axis "${limit.tag}" pinned twice')
		}
		if !math.is_finite(limit.coord) || limit.coord < axes[found].minimum || limit.coord > axes[found].maximum {
			return error('instancer: coord ${limit.coord} is outside ${limit.tag} range ${axes[found].minimum}..${axes[found].maximum}')
		}
		pin[found] = true
		pin_coord[found] = limit.coord
	}
	mut keep := []int{}
	for i, is_pin in pin {
		if !is_pin {
			keep << i
		}
	}
	if keep.len == 0 {
		// No axes left to vary: the static builder is the right product. Its
		// design coordinates are the pins in fvar axis order.
		mut coords := []f64{len: axes.len}
		for i, is_pin in pin {
			coords[i] = if is_pin { pin_coord[i] } else { axes[i].deflt }
		}
		return instantiate_static(font_bytes, coords)
	}

	avar := sfnt.table_data(tag_avar)
	// Blend coordinates once: normalize each pin against its fvar range, then
	// warp through avar (v1 or plain v2). This is the same space the gvar tuple
	// peaks live in, so the pinned tent scalar is read straight from them.
	mut design := []f64{len: axes.len}
	for i, axis in axes {
		design[i] = if pin[i] { pin_coord[i] } else { axis.deflt }
	}
	blended := var_blend_coords(axes, avar, design) or { return err }
	mut scalar_at_pin := []f64{len: axes.len}
	for i, is_pin in pin {
		scalar_at_pin[i] = if is_pin { blended[i] } else { 0.0 }
	}

	head := sfnt.table_data(tag_head)
	if head.len < 52 {
		return error('instancer: head table is too short for indexToLocFormat')
	}
	long_loca := (u16(head[50]) << 8) | u16(head[51]) == 1
	glyf := sfnt.table_data(tag_glyf)
	loca := sfnt.table_data(tag_loca)
	gvar := sfnt.table_data(tag_gvar)
	num := face.num_glyphs
	if num <= 0 || num > 0xffff {
		return error('instancer: glyph count ${num} is outside 1..65535')
	}
	mut totals := []int{len: num}
	for gid in 0 .. num {
		start, stop := var_loca_range(loca, glyf.len, gid, long_loca) or { return err }
		if start == stop {
			totals[gid] = 4
			continue
		}
		mut npoints := 0
		if start + 10 <= stop {
			r := new_reader(glyf)
			ncont := int(r.i16_at(start))
			if ncont > 0 && r.has(start + 10, ncont * 2) {
				npoints = int(r.u16_at(start + 10 + (ncont - 1) * 2)) + 1
			} else if ncont < 0 {
				// A composite's gvar deltas name its components plus the four
				// phantoms, not outline points; the live reader uses the same
				// width when it instances one (see var_instance_recursive).
				comps := var_parse_composite(glyf, start, stop) or { return err }
				npoints = comps.len
			}
		}
		totals[gid] = npoints + 4
	}

	new_gvar := ip_transform_gvar(gvar, axes.len, pin, scalar_at_pin, keep, totals, num) or { return err }
	new_fvar := ip_fvar_keep(sfnt.table_data(tag_fvar), axes.len, keep) or { return err }
	mut new_avar := []u8{}
	if avar.len > 0 {
		new_avar = ip_avar_keep(avar, axes.len, keep) or { return err }
	}

	mut b := new_builder(sfnt.sfnt_version)
	for tag in sfnt.tables.keys() {
		bytes := if tag == tag_gvar {
			new_gvar
		} else if tag == tag_fvar {
			new_fvar
		} else if tag == tag_avar {
			new_avar
		} else if tag == tag_hvar {
			// HVAR is authoritative for advances in the source, but a partial
			// instance would need its item variation store rebased too. The
			// rebuilt gvar still carries phantom deltas for every tuple, so
			// dropping HVAR leaves advances derived the way the engine does
			// when a font has no HVAR: base hmtx plus phantom shift.
			continue
		} else {
			sfnt.table_data(tag)
		}
		b.set(tag, bytes) or { return err }
	}
	return b.build()
}

// ip_axis_scalar is the single-axis tent evaluation fontTools calls
// supportScalar (ot=True, no extrapolation). A pinned axis contributes its
// scalar at the pin to every tuple; a zero scalar drops the tuple entirely.
fn ip_axis_scalar(v f64, p f64, lo f64, hi f64) f64 {
	if p == 0.0 {
		return 1.0
	}
	if lo > p || p > hi {
		return 1.0
	}
	if lo < 0.0 && hi > 0.0 {
		return 1.0
	}
	if v == p {
		return 1.0
	}
	if v <= lo || hi <= v {
		return 0.0
	}
	if v < p {
		return (v - lo) / (p - lo)
	}
	return (v - hi) / (p - hi)
}

// ip_f2dot14 encodes a normalized peak/range value back to F2DOT14. The
// transformed tent values come straight from the source table's i16 fields,
// so this is only used for computed values and stays inside the format.
fn ip_f2dot14(v f64) !i16 {
	if !math.is_finite(v) || v < -2.0 || v > 2.0 {
		return error('instancer: F2DOT14 value ${v} outside -2..2')
	}
	return i16(math.round(v * 16384.0))
}

// ip_transform_gvar walks the source gvar and rebuilds it over the surviving
// axes only. Every glyph's tuples are decoded with the engine's own point and
// delta unpackers, scaled and trimmed, then re-emitted as embedded tuples.
fn ip_transform_gvar(gvar []u8, axis_count int, pin []bool, scalar_at_pin []f64, keep []int, totals []int, num_glyphs int) ![]u8 {
	r := new_reader(gvar)
	if !r.has(0, 20) {
		return error('instancer: gvar table too short (${gvar.len} bytes)')
	}
	if r.u16_at(0) != 1 {
		return error('instancer: unsupported gvar version ${r.u16_at(0)}')
	}
	if int(r.u16_at(4)) != axis_count {
		return error('instancer: gvar covers ${r.u16_at(4)} axes, fvar has ${axis_count}')
	}
	shared_count := int(r.u16_at(6))
	shared_off := int(r.u32_at(8))
	glyph_count := int(r.u16_at(12))
	long_offsets := int(r.u16_at(14)) & 1 == 1
	data_base := int(r.u32_at(16))
	if num_glyphs != glyph_count {
		return error('instancer: ${num_glyphs} loca glyphs but gvar names ${glyph_count}')
	}

	mut shared_peaks := [][]f64{len: shared_count}
	for s in 0 .. shared_count {
		at := shared_off + s * axis_count * 2
		if !r.has(at, axis_count * 2) {
			return error('instancer: shared tuple ${s} outside gvar table')
		}
		mut peak := []f64{len: axis_count}
		for a in 0 .. axis_count {
			peak[a] = var_f2dot14(r.i16_at(at + a * 2))
		}
		shared_peaks[s] = peak
	}

	off_size := if long_offsets { 4 } else { 2 }
	mut glyphs := []IpGlyph{len: num_glyphs}
	for gid in 0 .. num_glyphs {
		off_at := 20 + gid * off_size
		if !r.has(off_at, 2 * off_size) {
			return error('instancer: gvar offsets for gid ${gid} overrun the table')
		}
		mut gstart := 0
		mut gstop := 0
		if long_offsets {
			gstart = int(r.u32_at(off_at))
			gstop = int(r.u32_at(off_at + 4))
		} else {
			gstart = int(r.u16_at(off_at)) * 2
			gstop = int(r.u16_at(off_at + 2)) * 2
		}
		if gstart == gstop {
			glyphs[gid] = IpGlyph{ tuples: []IpTuple{} }
			continue
		}
		gbase := data_base + gstart
		gend := data_base + gstop
		if gbase < 0 || gend > gvar.len || gbase + 4 > gend {
			return error('instancer: gid ${gid} variation data outside gvar table')
		}
		whole := int(r.u16_at(gbase))
		tuple_count := whole & 0x0fff
		shares_points := whole & 0x8000 != 0
		mut apos := gbase + int(r.u16_at(gbase + 2))
		if apos < gbase || apos > gend {
			return error('instancer: gid ${gid} aux data outside its variation data')
		}
		mut shared_points := []int{}
		mut shared_all := false
		if shares_points {
			pts, next, all := var_unpack_points(gvar, apos, totals[gid]) or { return err }
			apos = next
			shared_points = pts.clone()
			shared_all = all
		}
		mut tuple_pos := gbase + 4
		mut out_tuples := []IpTuple{}
		for _ in 0 .. tuple_count {
			if !r.has(tuple_pos, 4) {
				return error('instancer: gid ${gid} tuple header overruns its variation data')
			}
			tuple_index := int(r.u16_at(tuple_pos + 2))
			tuple_pos += 4
			embedded := tuple_index & 0x8000 != 0
			intermediate := tuple_index & 0x4000 != 0
			private_pts := tuple_index & 0x2000 != 0
			mut peak := []f64{len: axis_count}
			if embedded {
				if !r.has(tuple_pos, axis_count * 2) {
					return error('instancer: gid ${gid} embedded peak overruns its variation data')
				}
				for a in 0 .. axis_count {
					peak[a] = var_f2dot14(r.i16_at(tuple_pos + a * 2))
				}
				tuple_pos += axis_count * 2
			} else {
				idx := tuple_index & 0x0fff
				if idx >= shared_peaks.len {
					return error('instancer: gid ${gid} names shared tuple ${idx} of ${shared_peaks.len}')
				}
				peak = shared_peaks[idx].clone()
			}
			mut start_r := []f64{len: axis_count}
			mut end_r := []f64{len: axis_count}
			if intermediate {
				if !r.has(tuple_pos, axis_count * 4) {
					return error('instancer: gid ${gid} intermediate range overruns its variation data')
				}
				for a in 0 .. axis_count {
					start_r[a] = var_f2dot14(r.i16_at(tuple_pos + a * 2))
				}
				tuple_pos += axis_count * 2
				for a in 0 .. axis_count {
					end_r[a] = var_f2dot14(r.i16_at(tuple_pos + a * 2))
				}
				tuple_pos += axis_count * 2
			} else {
				for a in 0 .. axis_count {
					p := peak[a]
					start_r[a] = if p < 0.0 { p } else { 0.0 }
					end_r[a] = if p > 0.0 { p } else { 0.0 }
				}
			}

			// The pinned axes collapse to one scalar. A zero scalar means the
			// tuple has no influence at this instance: skip it after stepping
			// over its point and delta streams so the next tuple stays aligned.
			mut scalar := 1.0
			for a in 0 .. axis_count {
				if pin[a] {
					s := ip_axis_scalar(scalar_at_pin[a], peak[a], start_r[a], end_r[a])
					if s == 0.0 {
						scalar = 0.0
						break
					}
					scalar *= s
				}
			}

			mut pts := shared_points.clone()
			mut all := shared_all
			if private_pts {
				p2, n2, a2 := var_unpack_points(gvar, apos, totals[gid]) or { return err }
				apos = n2
				pts = p2.clone()
				all = a2
			}
			n := if all { totals[gid] } else { pts.len }
			xd, next_x := var_unpack_deltas(gvar, apos, n) or { return err }
			apos = next_x
			yd, next_y := var_unpack_deltas(gvar, apos, n) or { return err }
			apos = next_y
			if scalar == 0.0 {
				continue
			}

			mut new_peak := []i16{len: keep.len}
			mut new_start := []i16{len: keep.len}
			mut new_end := []i16{len: keep.len}
			for k, a in keep {
				new_peak[k] = i16(math.round(peak[a] * 16384.0))
				new_start[k] = i16(math.round(start_r[a] * 16384.0))
				new_end[k] = i16(math.round(end_r[a] * 16384.0))
			}
			mut ndx := []i16{len: n}
			mut ndy := []i16{len: n}
			for k in 0 .. n {
				sv := var_ot_round(f64(xd[k]) * scalar)
				tv := var_ot_round(f64(yd[k]) * scalar)
				if sv < -32768 || sv > 32767 || tv < -32768 || tv > 32767 {
					return error('instancer: gid ${gid} scaled delta ${sv}/${tv} outside i16 range')
				}
				ndx[k] = i16(sv)
				ndy[k] = i16(tv)
			}
			// An all-points tuple in the source carries totals[gid] deltas;
			// an explicit-point tuple carries exactly its point count.
			tpts := if all { []int{} } else { pts.clone() }
			out_tuples << IpTuple{
				peak:         new_peak
				start:        new_start
				end:          new_end
				intermediate: intermediate
				points:       tpts
				dx:           ndx
				dy:           ndy
			}
		}
		glyphs[gid] = IpGlyph{ tuples: out_tuples }
	}

	return ip_write_gvar(keep.len, glyphs, num_glyphs)
}

// ip_write_gvar emits an embedded-tuple gvar over the surviving axes. Each
// tuple carries its own point set (private-points bit), so shared tuples and
// shared point runs from the source need no reconstruction; only the bytes the
// engine's reader actually interprets are written.
fn ip_write_gvar(axis_count int, glyphs []IpGlyph, num_glyphs int) ![]u8 {
	mut data := []u8{}
	mut offsets := []int{len: num_glyphs + 1}
	offsets[0] = 0
	for gid in 0 .. num_glyphs {
		tuples := glyphs[gid].tuples
		if tuples.len == 0 {
			offsets[gid + 1] = data.len
			continue
		}
		mut header_size := 4 // tupleVariationCount + dataOffsetToAux
		for t in tuples {
			header_size += 4 + axis_count * 2
			if t.intermediate {
				header_size += axis_count * 4
			}
		}
		instancer_w16(mut data, u16(tuples.len))
		instancer_w16(mut data, u16(header_size))
		for t in tuples {
			mut aux := ip_pack_points(t.points)
			aux << gvar_pack_deltas(t.dx)
			aux << gvar_pack_deltas(t.dy)
			instancer_w16(mut data, u16(aux.len))
			mut idx := u16(0x8000 | 0x2000) // embedded peak, private point set
			if t.intermediate {
				idx |= 0x4000
			}
			instancer_w16(mut data, idx)
			for v in t.peak {
				instancer_w16(mut data, u16(v))
			}
			if t.intermediate {
				for v in t.start {
					instancer_w16(mut data, u16(v))
				}
				for v in t.end {
					instancer_w16(mut data, u16(v))
				}
			}
		}
		for t in tuples {
			data << ip_pack_points(t.points)
			data << gvar_pack_deltas(t.dx)
			data << gvar_pack_deltas(t.dy)
		}
		for data.len % 2 != 0 {
			data << u8(0)
		}
		offsets[gid + 1] = data.len
	}
	if data.len > 0x1fffe {
		return error('instancer: ${data.len} bytes of gvar data do not fit short offsets')
	}

	data_base := 20 + 2 * (num_glyphs + 1)
	mut out := []u8{len: data_base + data.len}
	build_w16(mut out, 0, 1)
	build_w16(mut out, 2, 0)
	build_w16(mut out, 4, u16(axis_count))
	build_w16(mut out, 6, 0) // no shared tuples
	build_w32(mut out, 8, u32(data_base))
	build_w16(mut out, 12, u16(num_glyphs))
	build_w16(mut out, 14, 0) // short offsets
	build_w32(mut out, 16, u32(data_base))
	for i, off in offsets {
		build_w16(mut out, 20 + i * 2, u16(off / 2))
	}
	for i, b in data {
		out[data_base + i] = b
	}
	return out
}

// ip_pack_points encodes a point-number set the way var_unpack_points reads
// it: a count (one or two bytes), then one-byte or two-byte delta runs. Each
// point is its own one-value run; not the smallest encoding, but exact and
// simple, and it keeps IUP identical to the source tuple.
fn ip_pack_points(points []int) []u8 {
	if points.len == 0 {
		return [u8(0)]
	}
	mut out := []u8{}
	if points.len <= 0x7f {
		out << u8(points.len)
	} else {
		out << u8(0x80 | u8(points.len >> 8))
		out << u8(points.len & 0xff)
	}
	mut prev := 0
	for p in points {
		d := p - prev
		prev = p
		if d >= 0 && d <= 255 {
			out << u8(0)
			out << u8(d)
		} else {
			out << u8(0x80)
			out << u8((u16(d) >> 8) & 0xff)
			out << u8(u16(d) & 0xff)
		}
	}
	return out
}

// ip_fvar_keep copies the surviving 20-byte axis records and keeps the named
// instances, dropping the pinned coordinates from each instance record. The
// axis records are copied verbatim (flags and name IDs included); only the
// header counts and the instance widths change.
fn ip_fvar_keep(fvar []u8, axis_count int, keep []int) ![]u8 {
	r := new_reader(fvar)
	if !r.has(0, 16) {
		return error('instancer: fvar table too short (${fvar.len} bytes)')
	}
	axes_at := int(r.u16_at(4))
	if r.u16_at(10) != 20 || int(r.u16_at(8)) != axis_count {
		return error('instancer: fvar header disagrees with the axes read')
	}
	inst_count := int(r.u16_at(12))
	inst_size := int(r.u16_at(14))
	inst_at := axes_at + axis_count * 20
	if !r.has(inst_at, inst_count * inst_size) {
		return error('instancer: fvar instance records overrun the table')
	}
	has_ps := inst_size == 4 + axis_count * 4 + 2
	if !has_ps && inst_size != 4 + axis_count * 4 {
		return error('instancer: unsupported fvar instanceSize ${inst_size}')
	}
	new_inst_size := 4 + keep.len * 4 + if has_ps { 2 } else { 0 }
	mut out := []u8{len: 16 + keep.len * 20 + inst_count * new_inst_size}
	build_w16(mut out, 0, 1)
	build_w16(mut out, 2, 0)
	build_w16(mut out, 4, 16)
	build_w16(mut out, 6, 2)
	build_w16(mut out, 8, u16(keep.len))
	build_w16(mut out, 10, 20)
	build_w16(mut out, 12, u16(inst_count))
	build_w16(mut out, 14, u16(new_inst_size))
	for k, a in keep {
		at := axes_at + a * 20
		for j in 0 .. 20 {
			out[16 + k * 20 + j] = fvar[at + j]
		}
	}
	base := 16 + keep.len * 20
	for i in 0 .. inst_count {
		at := inst_at + i * inst_size
		dst := base + i * new_inst_size
		out[dst] = fvar[at]
		out[dst + 1] = fvar[at + 1]
		out[dst + 2] = fvar[at + 2]
		out[dst + 3] = fvar[at + 3]
		for k, a in keep {
			for j in 0 .. 4 {
				out[dst + 4 + k * 4 + j] = fvar[at + 4 + a * 4 + j]
			}
		}
		if has_ps {
			out[dst + new_inst_size - 2] = fvar[at + inst_size - 2]
			out[dst + new_inst_size - 1] = fvar[at + inst_size - 1]
		}
	}
	return out
}

// ip_avar_keep reduces an avar table to the surviving axes. v1 segment maps
// are copied one-for-one; v2 keeps the same per-axis maps and writes zero
// cross-axis offsets, which is only reached when the source offset were zero
// (var_read_avar refuses a source with a nonzero cross-axis store).
fn ip_avar_keep(avar []u8, axis_count int, keep []int) ![]u8 {
	segs := var_read_avar(avar, axis_count) or { return err }
	r := new_reader(avar)
	is_v2 := r.u32_at(0) == 0x00020000
	mut out := []u8{}
	instancer_w32(mut out, if is_v2 { u32(0x00020000) } else { u32(0x00010000) })
	instancer_w16(mut out, 0) // reserved
	instancer_w16(mut out, u16(keep.len))
	for a in keep {
		instancer_w16(mut out, u16(segs[a].len))
		for s in segs[a] {
			instancer_w16(mut out, u16(ip_f2dot14(s.from) or { return err }))
			instancer_w16(mut out, u16(ip_f2dot14(s.to) or { return err }))
		}
	}
	if is_v2 {
		instancer_w32(mut out, 0)
		instancer_w32(mut out, 0)
	}
	return out
}
