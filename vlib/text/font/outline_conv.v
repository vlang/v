// Outline/format conversion (14.5): simple glyf ↔ CFF/CFF2. 14.5a turns a
// TrueType face's flattened outlines into Type 2 charstrings and an 'OTTO' sfnt
// with no glyf or loca; 14.5b turns them back into simple glyf outlines and a
// 0x00010000 sfnt. The two directions share the same convention for implied
// on-curve points, but not byte equality: cubic → quadratic is approximate.
//
// What is written here is deliberately the narrowest CFF1 a reader can
// exercise. CFF 1.0 header with offSize 1, one Name INDEX entry, one Top DICT
// with CharStrings/charset/Private, an empty String INDEX and an empty Global
// Subrs INDEX (bias 107, no callsubr in the emitted bytes), a format-0 charset,
// and a CharStrings INDEX with exactly numGlyphs entries in gid order. Private
// carries nominalWidthX = defaultWidthX = 0: hmtx stays authoritative for
// advances, so no charstring names a width and no rmoveto needs its optional
// width operand. Every charstring number is a one-byte 32..246 value or a
// 28+int16 pair — 29 is callsubr in a charstring and is never emitted there.
//
// The curve conversion is the plain quadratic-to-cubic identity: an off-curve
// Q between on-curve P0 and P1 becomes C1 = P0 + 2/3(Q-P0) and
// C2 = P1 + 2/3(Q-P1). Runs of consecutive off-curve points first get implied
// on-curve midpoints, so one cubic is emitted per original quadratic. Points
// are rounded once, with var_ot_round (fontTools' otRound), before the relative
// deltas are taken — the order T2CharStringPen uses. Unlike fontTools'
// all_cubic pen this writer does not coalesce a collinear run of quadratics
// into one cubic; byte equality with the pen is therefore pinned on fixtures
// where both make the same segmentation choice, and the residual is recorded
// in tools/outline_convert_ref.py.
//
// The reverse direction walks a reader's absolute cubic ops with a port of
// fontTools' cu2qu fitter at one design unit of error. Each cubic becomes a
// spline of n quadratics (n found by trying 1, 2, 3 …), emitted as n off-curve
// controls and a final on-curve point; runs of off-curve controls carry the
// implied midpoints fontTools' glyf pen would compute, not stored midpoints.
// Contours, gids, advances, cmap and names are preserved; the result has maxp
// 1.0 and short loca when every byte offset fits, long loca otherwise. CFF2 is
// accepted at its default instance only — writing a VarStore is out of scope.
//
// What this file still does not do, each with its reason:
//   CID-keyed CFF — the readers refuse it because the CharStrings INDEX is not
//   GID-indexed, so there is no glyph order to preserve here;
//   seac-accented endchar — deprecated and refused by the readers;
//   CFF2 variable instances — single-axis VarStore conversion lives in
//   font/cff2var.v; the default-instance writer below stays as it is;
//   On the CFF side the charset carries SIDs 1..390 for the standard strings
//   and clamps larger gids to 390: the String INDEX is empty by design, so no
//   custom name is available, and glyph names affect neither outline nor raster.
module font

import math

// OcPt is one point of a contour during conversion. Coordinates stay floating
// until an op is emitted: an implied midpoint may be half-integral, and
// rounding it before the next control point is computed would move that
// control by a unit where fontTools does not.
struct OcPt {
	x  f64
	y  f64
	on bool
}

// quad_to_cubic converts one flattened glyf outline into absolute cubic path
// ops in the same shape the CFF reader returns: a move per contour, lines and
// curves between, and a close per contour. Empty glyphs (spaces) return no
// ops. end_pts must be nondecreasing and the last must name the final point;
// a contour with no on-curve point after implied midpoints is refused rather
// than guessed at.
pub fn quad_to_cubic(o &GlyfOutline) ![]CffOp {
	return glyf_quad_to_cubic(*o)
}

// glyf_quad_to_cubic is quad_to_cubic for an outline passed by value. A
// caller holding the outline in a local passes it as it is: taking its
// address would move the local to the heap, once per glyph.
@[manualfree]
fn glyf_quad_to_cubic(o GlyfOutline) ![]CffOp {
	if o.xs.len != o.ys.len || o.xs.len != o.on_curve.len {
		return error('outline_conv: ${o.xs.len} xs, ${o.ys.len} ys and ${o.on_curve.len} on-curve flags disagree')
	}
	n := o.xs.len
	// At most one op per point plus a move and a close per contour, so the
	// list never grows: without a garbage collector a grown buffer leaks.
	mut ops := []CffOp{cap: n + 2 * o.end_pts.len}
	mut begin := 0
	for end in o.end_pts {
		if end < begin || end >= n {
			return error('outline_conv: contour end ${end} is outside 0..${n}')
		}
		mut part := oc_contour(o, begin, end) or { return err }
		ops << part
		// The ops moved into ops with their points; only the list is left.
		unsafe { part.free() }
		begin = end + 1
	}
	if begin != n {
		return error('outline_conv: contour ends cover ${begin} of ${n} points')
	}
	return ops
}

// oc_contour converts one contour. The expanded ring interleaves an implied
// on-curve midpoint between every pair of consecutive off-curve points, so
// after expansion every off-curve point has an on-curve successor. The ring is
// rotated so its last point is the first on-curve point in glyf order — the
// start fontTools' TTGlyph.draw selects — and then walked once around.
@[manualfree]
fn oc_contour(o GlyfOutline, begin int, end int) ![]CffOp {
	count := end - begin + 1
	if count <= 0 {
		return []CffOp{}
	}
	mut ring := []OcPt{cap: count * 2}
	for i in 0 .. count {
		a := begin + i
		b_idx := begin + (i + 1) % count
		pa := OcPt{ x: f64(o.xs[a]), y: f64(o.ys[a]), on: o.on_curve[a] }
		pb := OcPt{ x: f64(o.xs[b_idx]), y: f64(o.ys[b_idx]), on: o.on_curve[b_idx] }
		ring << pa
		if !pa.on && !pb.on {
			ring << OcPt{ x: (pa.x + pb.x) / 2.0, y: (pa.y + pb.y) / 2.0, on: true }
		}
	}
	mut first := -1
	for i, p in ring {
		if p.on {
			first = i
			break
		}
	}
	if first < 0 {
		unsafe { ring.free() }
		return error('outline_conv: a contour has no on-curve point, implied or stored')
	}
	mut rot := []OcPt{cap: ring.len}
	for k in first + 1 .. ring.len {
		rot << ring[k]
	}
	for k in 0 .. first {
		rot << ring[k]
	}
	// The rotation ends at the first on-curve point; oc_walk treats that last
	// entry as the contour start and never draws it.
	rot << ring[first]
	unsafe { ring.free() }
	ops := oc_walk(rot) or {
		unsafe { rot.free() }
		return err
	}
	unsafe { rot.free() }
	return ops
}

// oc_walk emits one op per segment of a rotated ring whose last point is the
// contour start. The closing segment is implicit: the last point is never
// drawn, which is why a triangle emits two lines and not three.
fn oc_walk(ring []OcPt) ![]CffOp {
	last := ring.len - 1
	start := ring[last]
	// A move, at most one op per remaining point, and a close.
	mut ops := []CffOp{cap: ring.len + 2}
	ops << CffOp{
		kind: .move_to
		pts:  [f64(var_ot_round(start.x)), f64(var_ot_round(start.y))]
	}
	mut cur := start
	mut k := 0
	for k < last {
		p := ring[k]
		if p.on {
			ops << CffOp{
				kind: .line_to
				pts:  [f64(var_ot_round(p.x)), f64(var_ot_round(p.y))]
			}
			cur = p
			k++
			continue
		}
		if k + 1 > last || !ring[k + 1].on {
			return error('outline_conv: an off-curve point has no on-curve successor')
		}
		end := ring[k + 1]
		c1x := cur.x + (p.x - cur.x) * 2.0 / 3.0
		c1y := cur.y + (p.y - cur.y) * 2.0 / 3.0
		c2x := end.x + (p.x - end.x) * 2.0 / 3.0
		c2y := end.y + (p.y - end.y) * 2.0 / 3.0
		ops << CffOp{
			kind: .curve_to
			pts:  [
				f64(var_ot_round(c1x)),
				f64(var_ot_round(c1y)),
				f64(var_ot_round(c2x)),
				f64(var_ot_round(c2y)),
				f64(var_ot_round(end.x)),
				f64(var_ot_round(end.y)),
			]
		}
		cur = end
		k += 2
	}
	ops << CffOp{ kind: .close_path, pts: []f64{} }
	return ops
}

// encode_charstring turns absolute cubic ops into an unoptimized Type 2
// charstring: one rmoveto (21) per contour with exactly two operands, one
// rlineto (5) or rrcurveto (8) per segment, and a final endchar (14). close ops
// carry no bytes — Type 2 closes by position. No width operand is emitted,
// because nominalWidthX and defaultWidthX are both zero.
pub fn encode_charstring(ops []CffOp) ![]u8 {
	mut out := []u8{}
	mut x := 0.0
	mut y := 0.0
	for op in ops {
		if op.kind == .close_path {
			continue
		}
		want := if op.kind == .curve_to { 6 } else { 2 }
		if op.pts.len != want {
			return error('outline_conv: an op has ${op.pts.len} points, want ${want}')
		}
		mut deltas := []int{cap: want}
		for i in 0 .. want / 2 {
			px := var_ot_round(op.pts[i * 2])
			py := var_ot_round(op.pts[i * 2 + 1])
			deltas << px - var_ot_round(x)
			deltas << py - var_ot_round(y)
			x = f64(px)
			y = f64(py)
		}
		for d in deltas {
			oc_t2_num(mut out, d) or { return err }
		}
		match op.kind {
			.move_to {
				out << u8(21)
			}
			.line_to {
				out << u8(5)
			}
			.curve_to {
				out << u8(8)
			}
			else {}
		}
	}
	out << u8(14)
	return out
}

// oc_t2_num writes one Type 2 integer. 32..246 covers -107..107 in one byte;
// outside that, the 28+int16 form is used. The 29 long form is deliberately
// absent: in a charstring 29 is callsubr, not a number.
fn oc_t2_num(mut out []u8, v int) ! {
	if v >= -107 && v <= 107 {
		out << u8(v + 139)
		return
	}
	if v >= -32768 && v <= 32767 {
		out << u8(28)
		out << u8((v >> 8) & 0xff)
		out << u8(v & 0xff)
		return
	}
	return error('outline_conv: Type 2 number ${v} needs the 29 form, which is callsubr here')
}

// cff_dict_int appends one DICT integer: 32..246, or 28+int16, or 29+int32.
// Here the 29 form is a number, not callsubr — the two number spaces differ.
pub fn cff_dict_int(mut out []u8, v int) ! {
	if v >= -107 && v <= 107 {
		out << u8(v + 139)
		return
	}
	if v >= -32768 && v <= 32767 {
		out << u8(28)
		out << u8((v >> 8) & 0xff)
		out << u8(v & 0xff)
		return
	}
	if v >= -2147483648 && v <= 2147483647 {
		out << u8(29)
		out << u8((v >> 24) & 0xff)
		out << u8((v >> 16) & 0xff)
		out << u8((v >> 8) & 0xff)
		out << u8(v & 0xff)
		return
	}
	return error('outline_conv: DICT number ${v} does not fit an int32')
}

// oc_w16 and oc_w32 write big-endian fixed-width fields into a growing byte
// slice. They are local to this file so the readers elsewhere keep their own
// offset helpers.
fn oc_w16(mut out []u8, v u16) {
	out << u8((v >> 8) & 0xff)
	out << u8(v & 0xff)
}

fn oc_w32(mut out []u8, v u32) {
	out << u8((v >> 24) & 0xff)
	out << u8((v >> 16) & 0xff)
	out << u8((v >> 8) & 0xff)
	out << u8(v & 0xff)
}

// cff_write_index serialises one CFF INDEX. The count is a u16; a nonempty
// INDEX has an offSize chosen from its total byte length, offsets start at 1,
// and every offset is written in that same width. An empty INDEX is just the
// two count bytes, the form the reader accepts for the String and Global Subr
// INDEXes this writer emits.
pub fn cff_write_index(entries [][]u8) ![]u8 {
	if entries.len > 0xffff {
		return error('outline_conv: an INDEX with ${entries.len} entries does not fit a u16 count')
	}
	mut total := 0
	for e in entries {
		total += e.len
	}
	mut out := []u8{}
	oc_w16(mut out, u16(entries.len))
	if entries.len == 0 {
		return out
	}
	mut off_size := 1
	for total + 1 > 255 && off_size < 4 {
		off_size++
		if off_size == 2 && total + 1 <= 65535 {
			break
		}
		if off_size == 3 && total + 1 <= 16777215 {
			break
		}
	}
	out << u8(off_size)
	mut off := 1
	for e in entries {
		match off_size {
			1 {
				out << u8(off)
			}
			2 {
				oc_w16(mut out, u16(off))
			}
			3 {
				out << u8((off >> 16) & 0xff)
				oc_w16(mut out, u16(off))
			}
			else {
				oc_w32(mut out, u32(off))
			}
		}
		off += e.len
	}
	match off_size {
		1 {
			out << u8(off)
		}
		2 {
			oc_w16(mut out, u16(off))
		}
		3 {
			out << u8((off >> 16) & 0xff)
			oc_w16(mut out, u16(off))
		}
		else {
			oc_w32(mut out, u32(off))
		}
	}
	for e in entries {
		out << e
	}
	return out
}

// build_cff_table assembles one complete non-CID 'CFF ' table from one outline
// per gid. The Top DICT offsets settle over a few passes: its own byte length
// changes when an offset crosses a DICT-number encoding boundary, and the
// INDEX that holds it must be rebuilt each time. Six passes is well past the
// two boundaries any table can cross; a non-converging table is refused rather
// than emitted with stale offsets.
pub fn build_cff_table(outlines []GlyfOutline, num_glyphs int, ps_name string) ![]u8 {
	if num_glyphs < 1 || num_glyphs > 0xffff {
		return error('outline_conv: glyph count ${num_glyphs} is outside 1..65535')
	}
	if outlines.len != num_glyphs {
		return error('outline_conv: ${outlines.len} outlines for ${num_glyphs} glyphs')
	}
	mut entries := [][]u8{len: num_glyphs, init: []u8{}}
	for gid in 0 .. num_glyphs {
		ops := quad_to_cubic(&outlines[gid]) or { return err }
		entries[gid] = encode_charstring(ops) or { return err }
	}
	cs_index := cff_write_index(entries) or { return err }
	name := if ps_name.len == 0 { 'Harfara' } else { ps_name }
	name_index := cff_write_index([name.bytes()]) or { return err }
	// Format 0: one SID per glyph after .notdef. SIDs 1..390 are the standard
	// strings; higher gids clamp to the last standard string because the String
	// INDEX is empty and has no custom name to offer.
	mut charset := []u8{len: 1 + (num_glyphs - 1) * 2, init: u8(0)}
	for gid in 1 .. num_glyphs {
		sid := if gid < 391 { gid } else { 390 }
		charset[gid * 2 - 1] = u8((sid >> 8) & 0xff)
		charset[gid * 2] = u8(sid & 0xff)
	}
	// Private DICT: both width defaults explicit at zero. Without a Local
	// Subrs entry, its offset operand would be absent and the reader answers
	// bias 107 for the empty Global Subrs INDEX.
	mut priv := []u8{}
	oc_dict_num(mut priv, 0) or { return err }
	priv << u8(20) // defaultWidthX
	oc_dict_num(mut priv, 0) or { return err }
	priv << u8(21) // nominalWidthX

	mut top := []u8{}
	mut top_index := []u8{}
	for _ in 0 .. 6 {
		top_index = cff_write_index([top]) or { return err }
		charset_at := 4 + name_index.len + top_index.len + 2 + 2
		cs_at := charset_at + charset.len
		priv_at := cs_at + cs_index.len
		mut next := []u8{}
		oc_dict_num(mut next, cs_at) or { return err }
		next << u8(17) // CharStrings
		oc_dict_num(mut next, charset_at) or { return err }
		next << u8(15) // charset
		oc_dict_num(mut next, priv.len) or { return err }
		oc_dict_num(mut next, priv_at) or { return err }
		next << u8(18) // Private (size, offset)
		if next == top {
			break
		}
		top = next.clone()
	}
	top_index = cff_write_index([top]) or { return err }
	charset_at := 4 + name_index.len + top_index.len + 2 + 2
	cs_at := charset_at + charset.len
	priv_at := cs_at + cs_index.len
	if priv_at + priv.len > 0xffffff {
		return error('outline_conv: CFF offsets do not fit the 24-bit INDEX limit')
	}
	// Re-verify the settled DICT names the final layout.
	mut check := []u8{}
	oc_dict_num(mut check, cs_at) or { return err }
	check << u8(17)
	oc_dict_num(mut check, charset_at) or { return err }
	check << u8(15)
	oc_dict_num(mut check, priv.len) or { return err }
	oc_dict_num(mut check, priv_at) or { return err }
	check << u8(18)
	if check != top {
		return error('outline_conv: Top DICT offsets did not settle')
	}
	mut out := []u8{len: 4}
	out[0] = u8(1) // major
	out[1] = u8(0) // minor
	out[2] = u8(4) // hdrSize
	out[3] = u8(1) // offSize
	out << name_index
	out << top_index
	out << u8(0) // String INDEX count
	out << u8(0)
	out << u8(0) // Global Subrs INDEX count
	out << u8(0)
	out << charset
	out << cs_index
	out << priv
	return out
}

// oc_dict_num is the internal DICT-number writer used by build_cff_table.
fn oc_dict_num(mut out []u8, v int) ! {
	cff_dict_int(mut out, v) or { return err }
}

// glyf_to_cff converts one sfnt with TrueType outlines into an 'OTTO' font:
// head/hhea/maxp(0.5)/hmtx/cmap/name/CFF via Builder, with no glyf or loca.
// Metrics and cmap are carried from the source; outlines are read through
// Face.glyph_outline so composites arrive flattened and transformed.
pub fn glyf_to_cff(font_bytes []u8) ![]u8 {
	sfnt := parse_sfnt(font_bytes) or { return err }
	// Name the format first: a CFF font also has no glyf/loca, and saying
	// "no outlines" about a font that has CFF outlines would be misleading.
	if sfnt.has(tag_cff) || sfnt.has(tag_cff2) {
		return error('outline_conv: the font already has CFF outlines')
	}
	if !sfnt.has(tag_glyf) || !sfnt.has(tag_loca) {
		return error('outline_conv: the font has no TrueType outlines to convert')
	}
	face := new_face(font_bytes) or { return err }
	num := face.num_glyphs
	if num < 1 || num > 0xffff {
		return error('outline_conv: glyph count ${num} is outside 1..65535')
	}
	head_src := sfnt.table_data(tag_head)
	hhea_src := sfnt.table_data(tag_hhea)
	if head_src.len < 52 {
		return error('outline_conv: head is shorter than 52 bytes')
	}
	if hhea_src.len < 36 {
		return error('outline_conv: hhea is shorter than 36 bytes')
	}
	hr := new_reader(head_src)
	hh := new_reader(hhea_src)
	mut bbox := [4]int{}
	bbox[0] = int(hr.i16_at(36))
	bbox[1] = int(hr.i16_at(38))
	bbox[2] = int(hr.i16_at(40))
	bbox[3] = int(hr.i16_at(42))
	asc := int(hh.i16_at(4))
	desc := int(hh.i16_at(6))
	gap := int(hh.i16_at(8))
	mut nhm := int(hh.u16_at(34))
	if nhm < 1 || nhm > num {
		nhm = num
	}

	mut outlines := []GlyfOutline{len: num, init: GlyfOutline{}}
	for gid in 0 .. num {
		outlines[gid] = face.glyph_outline(u16(gid)) or { return err }
	}

	mut mappings := []CmapMapping{}
	for cp in 1 .. 0xffff {
		gid := face.glyph_index(rune(cp))
		if gid != 0 {
			mappings << CmapMapping{ cp: u32(cp), gid: gid }
		}
	}

	family, style := oc_names(sfnt.table_data(tag_name))
	new_head := build_head(face.units_per_em, bbox, false) or { return err }
	new_maxp := build_maxp_05(num) or { return err }
	new_hhea := build_hhea(asc, desc, gap, num) or { return err }
	new_hmtx := build_hmtx(face.advances, face.lsbs, num) or { return err }
	new_cmap := build_cmap4(mappings) or { return err }
	new_name := build_name_minimal(family, style) or { return err }
	new_cff := build_cff_table(outlines, num, oc_ps_name(family, style)) or { return err }

	mut b := new_builder(0x4f54544f) // 'OTTO'
	b.set(tag_head, new_head) or { return err }
	b.set(tag_hhea, new_hhea) or { return err }
	b.set(tag_maxp, new_maxp) or { return err }
	b.set(tag_hmtx, new_hmtx) or { return err }
	b.set(tag_cmap, new_cmap) or { return err }
	b.set(tag_name, new_name) or { return err }
	b.set(tag_cff, new_cff) or { return err }
	return b.build()
}

// oc_ps_name derives the CFF PostScript name from the name table's family and
// style, the same whitespace-free join build_name_minimal uses for name ID 6.
fn oc_ps_name(family string, style string) string {
	f := family.replace(' ', '')
	s := style.replace(' ', '')
	return if s.len == 0 { f } else { '${f}-${s}' }
}

// oc_names reads family (ID 1) and style (ID 2) from a format-0 name table.
// Windows Unicode records are preferred; any other platform is a fallback.
// Only ASCII code units are kept: the minimal name writer re-encodes UTF-16BE,
// and a non-ASCII name falls back to the synthetic family/style below.
fn oc_names(data []u8) (string, string) {
	mut family := ''
	mut style := ''
	if data.len < 6 {
		return 'Harfara', 'Regular'
	}
	count := int(u16_be(data, 2))
	strings_at := int(u16_be(data, 4))
	if strings_at < 6 || strings_at > data.len {
		return 'Harfara', 'Regular'
	}
	for pass in 0 .. 2 {
		for i in 0 .. count {
			rec := 6 + i * 12
			if rec + 12 > data.len {
				break
			}
			plat := int(u16_be(data, rec))
			if (pass == 0 && plat != 3) || (pass == 1 && plat == 3) {
				continue
			}
			id := int(u16_be(data, rec + 6))
			if id != 1 && id != 2 {
				continue
			}
			nlen := int(u16_be(data, rec + 8))
			// A name record's offset is from stringOffset, not from the
			// start of the table — the one offset in the name format that
			// is relative to something other than the table.
			off := strings_at + int(u16_be(data, rec + 10))
			if off + nlen > data.len {
				continue
			}
			s := oc_ascii_utf16(data[off..off + nlen])
			if s.len == 0 {
				continue
			}
			if id == 1 && family == '' {
				family = s
			}
			if id == 2 && style == '' {
				style = s
			}
		}
		if family != '' && style != '' {
			break
		}
	}
	if family == '' {
		family = 'Harfara'
	}
	if style == '' {
		style = 'Regular'
	}
	return family, style
}

// oc_ascii_utf16 takes the low byte of each UTF-16BE code unit when it is a
// printable ASCII character, and skips everything else. Non-ASCII names are
// deliberately not transcribed: inventing a replacement would be worse than
// using the synthetic fallback.
fn oc_ascii_utf16(data []u8) string {
	mut out := []u8{}
	for i in 0 .. data.len / 2 {
		hi := int(data[i * 2])
		lo := int(data[i * 2 + 1])
		if hi == 0 && lo >= 32 && lo <= 126 {
			out << u8(lo)
		}
	}
	return out.bytestr()
}

// --- 14.5b: CFF/CFF2 cubic outlines → simple glyf -------------------------
//
// CqVec is one point while a cubic is being fitted. It stays floating through
// the split: fontTools' fitter compares midpoints before otRound, and rounding
// earlier would move a control by a unit at exactly the boundary cases.
pub struct CqVec {
pub:
	x f64
	y f64
}

fn cq_add(a CqVec, b CqVec) CqVec {
	return CqVec{a.x + b.x, a.y + b.y}
}

fn cq_sub(a CqVec, b CqVec) CqVec {
	return CqVec{a.x - b.x, a.y - b.y}
}

fn cq_scale(a CqVec, s f64) CqVec {
	return CqVec{a.x * s, a.y * s}
}

fn cq_eq(a CqVec, b CqVec) bool {
	return a.x == b.x && a.y == b.y
}

fn cq_abs(a CqVec) f64 {
	return math.sqrt(a.x * a.x + a.y * a.y)
}

// cq_dot is the real part of v1 * conj(v2). fontTools normalises values below
// 1e-15 to zero: without that, a near-perpendicular denominator becomes a
// huge finite h instead of the specified "no intersection" answer.
fn cq_dot(a CqVec, b CqVec) f64 {
	d := a.x * b.x + a.y * b.y
	if math.abs(d) < 1e-15 {
		return 0.0
	}
	return d
}

// cq_intersect finds where the handle lines p0→p1 and p2→p3 meet. The zero
// denominator case keeps fontTools' one special answer (three or four equal
// points still intersect) and answers none everywhere else, which makes the
// fitter try a split rather than emit a control at infinity.
fn cq_intersect(a CqVec, b CqVec, c CqVec, d CqVec) ?CqVec {
	ab := cq_sub(b, a)
	cd := cq_sub(d, c)
	p := CqVec{-ab.y, ab.x} // ab * 1j
	den := cq_dot(p, cd)
	if den == 0.0 {
		if cq_eq(b, c) && (cq_eq(a, b) || cq_eq(c, d)) {
			return b
		}
		return none
	}
	h := cq_dot(p, cq_sub(a, c)) / den
	return cq_add(c, cq_scale(cd, h))
}

// cq_fit_inside checks that the cubic between p0 and p3 stays within tol of
// the origin, which is how the fitter measures a candidate quadratic against
// the cubic it replaces. The depth cap is a corruption guard: fontTools
// recurses without one, but a fitter must not hang on a pathological curve.
fn cq_fit_inside(p0 CqVec, p1 CqVec, p2 CqVec, p3 CqVec, tol f64, depth int) bool {
	if cq_abs(p2) <= tol && cq_abs(p1) <= tol {
		return true
	}
	if depth > 64 {
		return false
	}
	mid := cq_scale(cq_add(cq_add(p0, cq_scale(cq_add(p1, p2), 3.0)), p3), 0.125)
	if cq_abs(mid) > tol {
		return false
	}
	deriv3 := cq_scale(cq_sub(cq_sub(cq_add(p3, p2), p1), p0), 0.125)
	left := cq_fit_inside(p0, cq_scale(cq_add(p0, p1), 0.5), cq_sub(mid, deriv3), mid, tol, depth + 1)
	if !left {
		return false
	}
	return cq_fit_inside(mid, cq_add(mid, deriv3), cq_scale(cq_add(p2, p3), 0.5), p3, tol, depth + 1)
}

// cq_approx_quadratic is the n = 1 case: the control is the intersection of
// the two handle lines, accepted only when the residual cubic fits the tol.
fn cq_approx_quadratic(c []CqVec, tol f64) ?[]CqVec {
	q1 := cq_intersect(c[0], c[1], c[2], c[3]) or { return none }
	two_thirds := 2.0 / 3.0
	c1 := cq_add(c[0], cq_scale(cq_sub(q1, c[0]), two_thirds))
	c2 := cq_add(c[3], cq_scale(cq_sub(q1, c[3]), two_thirds))
	zero := CqVec{0.0, 0.0}
	if !cq_fit_inside(zero, cq_sub(c1, c[1]), cq_sub(c2, c[2]), zero, tol, 0) {
		return none
	}
	return [c[0], q1, c[3]]
}

// cq_approx_control projects a split cubic's handles onto the line between
// the two pseudo-controls, at position t. Consecutive controls then carry an
// implied on-curve midpoint at their average, exactly where a glyf pen puts it.
fn cq_approx_control(t f64, c []CqVec) CqVec {
	p1 := cq_add(c[0], cq_scale(cq_sub(c[1], c[0]), 1.5))
	p2 := cq_add(c[3], cq_scale(cq_sub(c[2], c[3]), 1.5))
	return cq_add(p1, cq_scale(cq_sub(p2, p1), t))
}

fn cq_split_two(c []CqVec) [][]CqVec {
	mid := cq_scale(cq_add(cq_add(c[0], cq_scale(cq_add(c[1], c[2]), 3.0)), c[3]), 0.125)
	deriv3 := cq_scale(cq_sub(cq_sub(cq_add(c[3], c[2]), c[1]), c[0]), 0.125)
	return [
		[c[0], cq_scale(cq_add(c[0], c[1]), 0.5), cq_sub(mid, deriv3), mid],
		[mid, cq_add(mid, deriv3), cq_scale(cq_add(c[2], c[3]), 0.5), c[3]],
	]
}

fn cq_split_three(c []CqVec) [][]CqVec {
	third := 1.0 / 27.0
	mid1 := cq_scale(cq_add(cq_add(cq_add(cq_scale(c[0], 8.0), cq_scale(c[1], 12.0)), cq_scale(c[2], 6.0)), c[3]), third)
	deriv1 := cq_scale(cq_sub(cq_add(c[3], cq_scale(c[2], 3.0)), cq_scale(c[0], 4.0)), third)
	mid2 := cq_scale(cq_add(cq_add(cq_add(c[0], cq_scale(c[1], 6.0)), cq_scale(c[2], 12.0)), cq_scale(c[3], 8.0)), third)
	deriv2 := cq_scale(cq_sub(cq_sub(cq_scale(c[3], 4.0), cq_scale(c[1], 3.0)), c[0]), third)
	return [
		[c[0], cq_scale(cq_add(cq_scale(c[0], 2.0), c[1]), 1.0 / 3.0), cq_sub(mid1, deriv1), mid1],
		[mid1, cq_add(mid1, deriv1), cq_sub(mid2, deriv2), mid2],
		[mid2, cq_add(mid2, deriv2), cq_scale(cq_add(c[2], cq_scale(c[3], 2.0)), 1.0 / 3.0), c[3]],
	]
}

// cq_cubic_points rebuilds a cubic from its power-basis coefficients. It is
// only used for split counts without a hand-coded de Casteljau form.
fn cq_cubic_points(a CqVec, b CqVec, c CqVec, d CqVec) []CqVec {
	one := d
	two := cq_add(cq_scale(c, 1.0 / 3.0), d)
	three := cq_add(cq_scale(cq_add(b, c), 1.0 / 3.0), two)
	four := cq_add(cq_add(cq_add(a, d), c), b)
	return [one, two, three, four]
}

// cq_split_n splits a cubic into n equal-time pieces. The 2/3/4/6 cases are
// the ones fontTools hand-codes; using the same forms keeps the pin stable at
// the last bit, which matters when otRound sits near a half-unit boundary.
fn cq_split_n(c []CqVec, n int) [][]CqVec {
	if n == 2 {
		return cq_split_two(c)
	}
	if n == 3 {
		return cq_split_three(c)
	}
	if n == 4 || n == 6 {
		two := cq_split_two(c)
		mut out := [][]CqVec{}
		for part in two {
			if n == 4 {
				out << cq_split_two(part)[0]
				out << cq_split_two(part)[1]
			} else {
				out << cq_split_three(part)[0]
				out << cq_split_three(part)[1]
				out << cq_split_three(part)[2]
			}
		}
		return out
	}
	cpar := cq_scale(cq_sub(c[1], c[0]), 3.0)
	bpar := cq_sub(cq_scale(cq_sub(c[2], c[1]), 3.0), cpar)
	dpar := c[0]
	apar := cq_sub(cq_sub(cq_sub(c[3], dpar), cpar), bpar)
	dt := 1.0 / f64(n)
	delta_2 := dt * dt
	delta_3 := dt * delta_2
	mut out := [][]CqVec{}
	for i in 0 .. n {
		t1 := f64(i) * dt
		t1_2 := t1 * t1
		a1 := cq_scale(apar, delta_3)
		b1 := cq_scale(cq_add(cq_scale(apar, 3.0 * t1), bpar), delta_2)
		c1 := cq_scale(cq_add(cq_add(cq_scale(bpar, 2.0 * t1), cpar), cq_scale(apar, 3.0 * t1_2)), dt)
		d1 := cq_add(cq_add(cq_scale(apar, t1 * t1_2), cq_scale(bpar, t1_2)), cq_add(cq_scale(cpar, t1), dpar))
		out << cq_cubic_points(a1, b1, c1, d1)
	}
	return out
}

// cq_approx_spline returns n+2 explicit points: the start, n off-curve
// controls, and the end. The implied on-curve points between controls are
// deliberately not stored — a glyf reader derives them the same way.
fn cq_approx_spline(c []CqVec, n int, tol f64) ?[]CqVec {
	if n == 1 {
		return cq_approx_quadratic(c, tol)
	}
	subs := cq_split_n(c, n)
	mut next_q1 := cq_approx_control(0.0, subs[0])
	mut q2 := c[0]
	mut d1 := CqVec{0.0, 0.0}
	mut spline := [c[0], next_q1]
	two_thirds := 2.0 / 3.0
	for i := 1; i <= n; i++ {
		sc := subs[i - 1]
		q0 := q2
		q1 := next_q1
		if i < n {
			next_q1 = cq_approx_control(f64(i) / f64(n - 1), subs[i])
			spline << next_q1
			q2 = cq_scale(cq_add(q1, next_q1), 0.5)
		} else {
			q2 = sc[3]
		}
		d0 := d1
		d1 = cq_sub(q2, sc[3])
		ctrl1 := cq_add(q0, cq_scale(cq_sub(q1, q0), two_thirds))
		ctrl2 := cq_add(q2, cq_scale(cq_sub(q1, q2), two_thirds))
		if cq_abs(d1) > tol || !cq_fit_inside(d0, cq_sub(ctrl1, sc[1]), cq_sub(ctrl2, sc[2]), d1, tol, 0) {
			return none
		}
	}
	spline << c[3]
	return spline
}

// cq_curve_to_quad is fontTools' curve_to_quadratic with all_quadratic = true:
// try one quadratic, then two, and so on up to the same 100-piece ceiling.
pub fn cq_curve_to_quad(c []CqVec, max_err f64) ![]CqVec {
	for n in 1 .. 101 {
		if spline := cq_approx_spline(c, n, max_err) {
			return spline
		}
	}
	return error('outline_conv: no quadratic spline fits ${max_err} units in 100 pieces')
}

// cubic_to_quad walks one reader outline and answers the glyf points a Cu2QuPen
// would hand TTGlyphPen at max_err design units. A move starts a contour, a
// line appends an on-curve point, a curve appends its spline's controls as
// off-curve points plus its end as on-curve, and a close drops a repeated last
// point the way TTGlyphPen.closePath does before recording the contour end.
pub fn cubic_to_quad(out &CffOutline, max_err f64) !GlyfOutline {
	mut pts := []CqVec{}
	mut ons := []bool{}
	mut ends := []int{}
	mut cur := CqVec{0.0, 0.0}
	mut start := -1
	for op in out.ops {
		match op.kind {
			.move_to {
				if start >= 0 {
					pts, ons, ends = close_cq_contour(pts, ons, ends, start)
					start = -1
				}
				if op.pts.len != 2 {
					return error('outline_conv: move_to has ${op.pts.len} values, want 2')
				}
				cur = CqVec{op.pts[0], op.pts[1]}
				pts << cur
				ons << true
				start = pts.len - 1
			}
			.line_to {
				if start < 0 || op.pts.len != 2 {
					return error('outline_conv: line_to outside a contour or with ${op.pts.len} values')
				}
				cur = CqVec{op.pts[0], op.pts[1]}
				pts << cur
				ons << true
			}
			.curve_to {
				if start < 0 || op.pts.len != 6 {
					return error('outline_conv: curve_to outside a contour or with ${op.pts.len} values')
				}
				c := [
					cur,
					CqVec{op.pts[0], op.pts[1]},
					CqVec{op.pts[2], op.pts[3]},
					CqVec{op.pts[4], op.pts[5]},
				]
				spline := cq_curve_to_quad(c, max_err) or { return err }
				for i in 1 .. spline.len - 1 {
					pts << spline[i]
					ons << false
				}
				cur = spline[spline.len - 1]
				pts << cur
				ons << true
			}
			.close_path {
				if start >= 0 {
					pts, ons, ends = close_cq_contour(pts, ons, ends, start)
					start = -1
				}
			}
		}
	}
	if start >= 0 {
		pts, ons, ends = close_cq_contour(pts, ons, ends, start)
	}
	mut g := GlyfOutline{ end_pts: ends }
	for p in pts {
		g.xs << var_ot_round(p.x)
		g.ys << var_ot_round(p.y)
	}
	g.on_curve = ons
	return g
}

// close_cq_contour records one contour end. Slices are values in V, so the
// three grown slices are returned rather than mutated in the caller's header.
fn close_cq_contour(pts []CqVec, ons []bool, ends []int, start int) ([]CqVec, []bool, []int) {
	mut p := pts.clone()
	mut o := ons.clone()
	mut e := ends.clone()
	if p.len == start + 1 {
		p.pop()
		o.pop()
		return p, o, e
	}
	if p.len > start && cq_eq(p[p.len - 1], p[start]) {
		p.pop()
		o.pop()
	}
	if p.len > start {
		e << p.len - 1
	}
	return p, o, e
}

// write_simple_glyph encodes a converted outline with the instancer's glyf
// writer: 10-byte header, contour ends, instructionLength 0, RLE flags, then
// x and y deltas with even-offset padding applied by the loca builder.
pub fn write_simple_glyph(o &GlyfOutline) ![]u8 {
	return instancer_write_glyph(InstancedOutline{ xs: o.xs, ys: o.ys, end_pts: o.end_pts }, o.on_curve)
}

// build_glyf_loca concatenates the glyph bodies and answers their loca table
// and format. Short loca stores half the byte offset in a u16, so its largest
// representable byte offset is 0x1fffe; one larger offset promotes the whole
// table to 32-bit offsets. Odd glyph bodies get one zero byte of padding so
// every glyph starts on an even byte, as short loca requires.
pub fn build_glyf_loca(glyphs [][]u8) !([]u8, []u8, bool) {
	mut offsets := []int{len: glyphs.len + 1, init: 0}
	mut at := 0
	for i, g in glyphs {
		at += g.len
		if at % 2 != 0 {
			at++
		}
		offsets[i + 1] = at
	}
	mut long := false
	for off in offsets {
		if off > 0x1fffe {
			long = true
		}
	}
	mut glyf := []u8{}
	for g in glyphs {
		glyf << g
		if g.len % 2 != 0 {
			glyf << u8(0)
		}
	}
	mut loca := []u8{}
	for off in offsets {
		if long {
			oc_w32(mut loca, u32(off))
		} else {
			oc_w16(mut loca, u16(off / 2))
		}
	}
	return glyf, loca, long
}

// cff_to_glyf converts an 'OTTO' font with non-CID CFF outlines, or a CFF2
// font at its default instance, into a TrueType-outline sfnt. Glyph ids are
// kept: each CharStrings entry becomes the same gid, hmtx/cmap/name survive,
// and maxp becomes version 1.0. The two cases share the walk and differ only
// in which reader answers a glyph's cubic ops.
pub fn cff_to_glyf(font_bytes []u8) ![]u8 {
	sfnt := parse_sfnt(font_bytes) or { return err }
	if sfnt.has(tag_glyf) || sfnt.has(tag_loca) {
		return error('outline_conv: the font already has TrueType outlines')
	}
	if !sfnt.has(tag_cff) && !sfnt.has(tag_cff2) {
		return error('outline_conv: the font has no CFF outlines to convert')
	}
	face := new_face(font_bytes) or { return err }
	num := face.num_glyphs
	if num < 1 || num > 0xffff {
		return error('outline_conv: glyph count ${num} is outside 1..65535')
	}
	head_src := sfnt.table_data(tag_head)
	hhea_src := sfnt.table_data(tag_hhea)
	if head_src.len < 52 {
		return error('outline_conv: head is shorter than 52 bytes')
	}
	if hhea_src.len < 36 {
		return error('outline_conv: hhea is shorter than 36 bytes')
	}
	hr := new_reader(head_src)
	hh := new_reader(hhea_src)
	mut bbox := [4]int{}
	bbox[0] = int(hr.i16_at(36))
	bbox[1] = int(hr.i16_at(38))
	bbox[2] = int(hr.i16_at(40))
	bbox[3] = int(hr.i16_at(42))
	asc := int(hh.i16_at(4))
	desc := int(hh.i16_at(6))
	gap := int(hh.i16_at(8))

	mut glyphs := [][]u8{len: num, init: []u8{}}
	if sfnt.has(tag_cff) {
		c := parse_cff(sfnt.table_data(tag_cff)) or { return err }
		if c.num_charstrings != num {
			return error('outline_conv: ${c.num_charstrings} charstrings for ${num} glyphs')
		}
		for gid in 0 .. num {
			o := c.outline(gid) or { return err }
			q := cubic_to_quad(&o, 1.0) or { return err }
			glyphs[gid] = write_simple_glyph(&q) or { return err }
		}
	} else {
		c := parse_cff2(sfnt.table_data(tag_cff2)) or { return err }
		if c.num_charstrings != num {
			return error('outline_conv: ${c.num_charstrings} charstrings for ${num} glyphs')
		}
		for gid in 0 .. num {
			o := c.outline(gid) or { return err }
			q := cubic_to_quad(&o, 1.0) or { return err }
			glyphs[gid] = write_simple_glyph(&q) or { return err }
		}
	}
	new_glyf, new_loca, long := build_glyf_loca(glyphs) or { return err }

	mut mappings := []CmapMapping{}
	for cp in 1 .. 0xffff {
		gid := face.glyph_index(rune(cp))
		if gid != 0 {
			mappings << CmapMapping{ cp: u32(cp), gid: gid }
		}
	}
	family, style := oc_names(sfnt.table_data(tag_name))
	new_head := build_head(face.units_per_em, bbox, long) or { return err }
	new_maxp := build_maxp(num) or { return err }
	new_hhea := build_hhea(asc, desc, gap, num) or { return err }
	new_hmtx := build_hmtx(face.advances, face.lsbs, num) or { return err }
	new_cmap := build_cmap4(mappings) or { return err }
	new_name := build_name_minimal(family, style) or { return err }

	mut b := new_builder(sfnt_version_truetype)
	b.set(tag_head, new_head) or { return err }
	b.set(tag_hhea, new_hhea) or { return err }
	b.set(tag_maxp, new_maxp) or { return err }
	b.set(tag_hmtx, new_hmtx) or { return err }
	b.set(tag_cmap, new_cmap) or { return err }
	b.set(tag_name, new_name) or { return err }
	b.set(tag_glyf, new_glyf) or { return err }
	b.set(tag_loca, new_loca) or { return err }
	return b.build()
}
