module font

// Face is a loaded font: its sfnt directory, parsed metrics tables and a
// rasteriser handle. Everything the shaper needs to place a glyph comes from
// here; outlines stay inside stb_truetype.
//
// Fields are mutable because they are filled in once during construction; the
// accessors below are the intended read path.
pub struct Face {
pub mut:
	sfnt  &Sfnt
	cmaps []Cmap
	// cff2 is the parsed CFF2 table of a CFF2 face, populated in new_face so
	// the raster backend has outlines to draw. stb_truetype parses CFF1 but
	// not CFF2; without this table a CFF2 face loads and shapes but has no
	// ink. Inspection callers keep using parse_cff2/parse_cff2_from_sfnt on
	// the table bytes directly.
	cff2 ?&Cff2
	// gsub is the font's glyph substitution table, when it has a usable one. It is how a
	// letter's Arabic shape is found, for a font that keeps its shapes in GSUB rather than
	// in the cmap.
	gsub ?&Gsub
	// gpos is the font's positioning table and gdef its glyph definition table, when it has
	// them. Together they say where a mark goes on the letter it belongs to.
	gpos ?&Gpos
	gdef ?&Gdef
	// kern is the font's legacy kerning table, when it carries a usable
	// one: horizontal format-0 pairs (see new_kern for what usable means).
	// It is read but not applied unless the caller asks: by default the
	// engine kerns from GPOS alone, which is where every font worth
	// using puts it.
	kern ?&KernTable
	// glyphs is retained for source compatibility but is no longer populated:
	// read_hmtx writes advances and lsbs directly, which is where every metric
	// accessor reads. Use those two arrays instead.
	glyphs       []GlyphMetrics
	units_per_em int
	num_glyphs   int
	// Vertical metrics, in design units.
	ascender  f64
	descender f64
	line_gap  f64
	// Typographic metrics from OS/2, preferred over hhea when present.
	typo_ascender  f64
	typo_descender f64
	typo_line_gap  f64
	has_typo       bool
	// Windows metrics: a fallback, and the box that clips the ink.
	win_ascent  f64
	win_descent f64
	// Global bounding box of the font, in design units.
	x_min f64
	y_min f64
	x_max f64
	y_max f64
	// post table: underline placement, italic angle, monospaced flag.
	underline_position  f64
	underline_thickness f64
	italic_angle        f64
	is_fixed_pitch      bool
	// OS/2 typographic extras.
	cap_height f64
	x_height   f64
	weight     int
	width      int
	// name table, filled in lazily.
	family_name string
	style_name  string
	advances    []u16
	lsbs        []i16
	// Vertical metrics from vhea/vmtx, read the same way as the horizontal ones:
	// advances and top side bearings per glyph, sharing the monospaced-tail rule.
	v_advances []u16
	v_tsbs     []i16
	// The vertical em box from vhea. Zero when the font has no vhea, which is
	// how has_vertical_metrics knows there is nothing vertical to report.
	v_ascender  f64
	v_descender f64
	v_line_gap  f64
	// vorg_default_y is the vertical origin when VORG names none explicitly for
	// a glyph, and vorg_y holds the ones it does name. With no VORG table the
	// default is the top of the vertical em box.
	vorg_default_y int
	vorg_y         map[u16]int
	stb_ok         bool
	units_per_em_f f64
	// var_coords holds the caller-chosen design coordinates, one per fvar
	// axis, the way an FT_Face holds what FT_Set_Var_Design_Coordinates
	// stored. Empty means the default instance. It is the only new state on
	// the face, and nothing already here reads it.
	var_coords []f64
	// Prepared variable state, computed once in set_var_coords instead of
	// re-parsing fvar/avar/HVAR on every instanced glyph. Best-effort: if any
	// parse fails, var_cache_ready stays false and the caller takes the old
	// per-glyph path.
	var_cache_ready bool
	var_cache_axes  []VariableAxis
	var_cache_blend []f64
	var_cache_hvar  ?HvarTable
}

// GlyphMetrics is the per-glyph part of 'hmtx'.
pub struct GlyphMetrics {
pub mut:
	advance u16
	lsb     i16
}

// VMetrics is a face's vertical metrics, in design units.
pub struct VMetrics {
pub mut:
	ascent   f64
	descent  f64
	line_gap f64
}

// VariableAxis is one axis of a variable font: its tag, its range, and its default.
pub struct VariableAxis {
pub mut:
	// tag is the four character axis tag: 'wght' for weight, 'wdth' for width, 'ital', 'slnt', 'opsz'.
	tag string
	// minimum, deflt and maximum are the axis's range in design units. A font's named instances are points
	// inside this range, and its variation store is indexed by how far along the range a point is.
	minimum f64
	deflt   f64
	maximum f64
}

// cff2_of parses the CFF2 table of an sfnt that carries one, or answers
// none when there is no table or it is corrupt. new_face uses it so a CFF2
// face that loads today keeps loading however its table parses; only the
// CFF2 raster stays empty on a corrupt table.
fn cff2_of(sfnt &Sfnt) ?&Cff2 {
	if !sfnt.has(tag_cff2) {
		return none
	}
	c := parse_cff2_from_sfnt(sfnt) or { return none }
	return &c
}

// new_face parses data as a font face. It rejects CFF1 outlines that the
// rasterizer cannot read, including CID-keyed CFF fonts.
pub fn new_face(data []u8) !&Face {
	mut sfnt := parse_sfnt(data) or { return err }
	// Follow the rasterizer's outline selection. Do not report a face with
	// unreadable CFF outlines as drawable, since every glyph would be empty.
	if sfnt.has(tag_cff) && !(sfnt.has(tag_glyf) && sfnt.has(tag_loca)) {
		parse_cff_from_sfnt(sfnt) or { return err }
	}
	mut face := &Face{
		sfnt: &sfnt
	}
	face.read_head()
	face.read_hhea_maxp()
	face.read_hmtx()
	face.read_vhea()
	face.read_vmtx()
	face.read_vorg()
	face.read_os2()
	face.read_post()
	face.cmaps = parse_cmap(sfnt.table_data(tag_cmap))
	// A CFF2 face parses its CFF2 table here so the raster backend below has
	// outlines to draw: stb_truetype parses CFF1 but not CFF2, and without
	// the table the face loads and shapes but has no ink. Best-effort none
	// on a corrupt table: a face that loads today keeps loading, and only
	// its CFF2 raster stays empty. The eager parse costs ~1% on CFF2 loads
	// (measured when it was removed as dead work); now that the raster
	// backend reads it, the cost buys the ink.
	face.cff2 = cff2_of(sfnt)
	// Substitution and positioning are both optional, and a font without them still loads, so
	// a missing or unparsable table is left as none rather than failing the face.
	//
	// GDEF comes first because the substitution lookups are written in terms of it: a lookup's
	// flags say which glyphs a rule applies to by asking the glyph class table which is which,
	// so a font's substitution is not interpretable until its glyph definitions have been read.
	face.gdef = new_gdef(sfnt.table_data(tag_gdef))
	face.gsub = new_gsub(sfnt.table_data(tag_gsub), face.gdef)
	face.gpos = new_gpos(sfnt.table_data(tag_gpos))
	// The legacy kern table is optional the same way: a font without one
	// loads exactly as before, and new_kern answers none for an absent,
	// corrupt or unusable table rather than failing the face.
	face.kern = new_kern(sfnt.table_data(tag_kern))
	// The mark filtering sets live in GDEF but gate GPOS lookups, so the
	// face carries them across: a gated mark lookup in a font with no sets
	// matches nothing, which the gate reads as absent membership.
	if gdef := face.gdef {
		if mut gpos := face.gpos {
			gpos.mark_sets = gdef.mark_sets.clone()
		}
	}
	face.units_per_em_f = if face.units_per_em > 0 {
		f64(face.units_per_em)
	} else {
		1000.0
	}
	face.init_stb(data)
	return face
}

// read_head fills the metrics the head table owns: units per em and the
// global ink box. A missing table or a bad magic keeps the defaults; the
// line-height fallback is decided where the metrics are read.
pub fn (mut f Face) read_head() {
	rec := f.sfnt.record(tag_head) or { return }
	if !f.sfnt.has_magic_at(rec.offset + 12, 0x5F0F3CF5) {
		return // bad magic; keep defaults
	}
	r := new_reader(f.sfnt.data)
	f.units_per_em = int(r.u16_at(rec.offset + 18))
	f.x_min = f64(r.i16_at(rec.offset + 36))
	f.y_min = f64(r.i16_at(rec.offset + 38))
	f.x_max = f64(r.i16_at(rec.offset + 40))
	f.y_max = f64(r.i16_at(rec.offset + 42))
}

// read_hhea_maxp fills the horizontal metrics header: ascender, descender,
// line gap and the glyph count maxp reports. Either table missing leaves
// the matching field at its zero value, which the fallback below repairs.
pub fn (mut f Face) read_hhea_maxp() {
	if rec := f.sfnt.record(tag_hhea) {
		r := new_reader(f.sfnt.data)
		f.ascender = f64(r.i16_at(rec.offset + 4))
		f.descender = f64(r.i16_at(rec.offset + 6))
		f.line_gap = f64(r.i16_at(rec.offset + 8))
	}
	if rec := f.sfnt.record(tag_maxp) {
		r := new_reader(f.sfnt.data)
		f.num_glyphs = int(r.u16_at(rec.offset + 4))
	}
	// Guarantee a usable line height even if hhea is missing.
	if f.ascender == 0 && f.descender == 0 {
		upem := if f.units_per_em > 0 { f64(f.units_per_em) } else { 1000.0 }
		f.ascender = upem * 0.8
		f.descender = upem * -0.2
	}
}

// read_hmtx reads the horizontal metrics into advances and lsbs. It used to
// fill a third `glyphs` array first and copy each field out of it; that array
// was never read outside this function, so the values are written straight to
// the two live arrays now — one fewer allocation and two fewer copies per glyph.
// The truncation, tail-advance and LSB-default rules are unchanged.
pub fn (mut f Face) read_hmtx() {
	hhea := f.sfnt.record(tag_hhea) or { return }
	hmtx := f.sfnt.record(tag_hmtx) or { return }
	r := new_reader(f.sfnt.data)
	mut num_h := int(r.u16_at(hhea.offset + 34))
	if num_h <= 0 {
		num_h = if f.num_glyphs > 0 { f.num_glyphs } else { 1 }
	}
	if f.num_glyphs <= 0 {
		f.num_glyphs = num_h
	}
	f.advances = []u16{len: f.num_glyphs}
	f.lsbs = []i16{len: f.num_glyphs}
	mut last_advance := u16(0)
	for i in 0 .. f.num_glyphs {
		if i < num_h {
			off := hmtx.offset + i * 4
			if !r.has(off, 4) {
				break
			}
			last_advance = r.u16_at(off)
			f.advances[i] = last_advance
			f.lsbs[i] = r.i16_at(off + 2)
		} else {
			// Monospaced tail: the advance repeats, lsb is a separate array.
			off := hmtx.offset + num_h * 4 + (i - num_h) * 2
			f.advances[i] = last_advance
			f.lsbs[i] = if r.has(off, 2) { r.i16_at(off) } else { 0 }
		}
	}
}

// read_vhea reads the vertical em box. No fallback is set here: the horizontal
// metrics already guarantee a usable line height, and vertical presence is what
// has_vertical_metrics reports.
pub fn (mut f Face) read_vhea() {
	if rec := f.sfnt.record(tag_vhea) {
		r := new_reader(f.sfnt.data)
		f.v_ascender = f64(r.i16_at(rec.offset + 4))
		f.v_descender = f64(r.i16_at(rec.offset + 6))
		f.v_line_gap = f64(r.i16_at(rec.offset + 8))
	}
}

// read_vmtx reads vertical advances and top side bearings the way read_hmtx
// reads the horizontal ones: numOfLongVerMetrics long records, then a tail of
// bearings sharing the last advance.
pub fn (mut f Face) read_vmtx() {
	vhea := f.sfnt.record(tag_vhea) or { return }
	vmtx := f.sfnt.record(tag_vmtx) or { return }
	r := new_reader(f.sfnt.data)
	mut num_v := int(r.u16_at(vhea.offset + 34))
	if num_v <= 0 {
		num_v = if f.num_glyphs > 0 { f.num_glyphs } else { 1 }
	}
	if f.num_glyphs <= 0 {
		f.num_glyphs = num_v
	}
	f.v_advances = []u16{len: f.num_glyphs}
	f.v_tsbs = []i16{len: f.num_glyphs}
	mut last_advance := u16(0)
	for i in 0 .. f.num_glyphs {
		if i < num_v {
			off := vmtx.offset + i * 4
			if !r.has(off, 4) {
				break
			}
			last_advance = r.u16_at(off)
			f.v_advances[i] = last_advance
			f.v_tsbs[i] = r.i16_at(off + 2)
		} else {
			// Monospaced tail: the advance repeats, tsb is a separate array.
			off := vmtx.offset + num_v * 4 + (i - num_v) * 2
			f.v_advances[i] = last_advance
			f.v_tsbs[i] = if r.has(off, 2) { r.i16_at(off) } else { 0 }
		}
	}
}

// read_vorg reads the vertical origins: an explicit y per glyph where the font
// names one, and a default for the rest. With no VORG table the default is the
// top of the vertical em box — the vertical ascender when the font names one,
// the horizontal ascender otherwise, which read_hhea_maxp guarantees is usable.
pub fn (mut f Face) read_vorg() {
	f.vorg_y = map[u16]int{}
	f.vorg_default_y = int(if f.v_ascender != 0 { f.v_ascender } else { f.ascender })
	if rec := f.sfnt.record(tag_vorg) {
		r := new_reader(f.sfnt.data)
		if r.u16_at(rec.offset) != 1 {
			return // unknown version; keep the default
		}
		f.vorg_default_y = int(r.i16_at(rec.offset + 4))
		n := int(r.u16_at(rec.offset + 6))
		for i in 0 .. n {
			off := rec.offset + 8 + i * 4
			if !r.has(off, 4) {
				break
			}
			f.vorg_y[r.u16_at(off)] = int(r.i16_at(off + 2))
		}
	}
}

// read_os2 fills the typographic extras: weight, width, the typo and win
// metrics, cap/x heights on OS/2 version 2 and up. A missing table leaves
// has_typo false, which is what prefers hhea in vmetrics.
pub fn (mut f Face) read_os2() {
	rec := f.sfnt.record(tag_os2) or { return }
	r := new_reader(f.sfnt.data)
	version := int(r.u16_at(rec.offset))
	f.weight = int(r.u16_at(rec.offset + 4))
	f.width = int(r.u16_at(rec.offset + 6))
	f.typo_ascender = f64(r.i16_at(rec.offset + 68))
	f.typo_descender = f64(r.i16_at(rec.offset + 70))
	f.typo_line_gap = f64(r.i16_at(rec.offset + 72))
	f.win_ascent = f64(r.u16_at(rec.offset + 74))
	f.win_descent = f64(r.u16_at(rec.offset + 76))
	// sTypoAscender/Descender of 0 mean "unset" in older OS/2 revisions.
	f.has_typo = f.typo_ascender != 0 || f.typo_descender != 0
	if version >= 2 {
		f.x_height = f64(r.i16_at(rec.offset + 86))
		f.cap_height = f64(r.i16_at(rec.offset + 88))
	}
}

// read_post fills the underline placement, italic angle and the monospace
// flag. A missing table keeps zeros, which rasterize as no slant and no
// underline rather than as a guess.
pub fn (mut f Face) read_post() {
	rec := f.sfnt.record(tag_post) or { return }
	r := new_reader(f.sfnt.data)
	f.italic_angle = f64(r.i32_at(rec.offset + 4)) / 65536.0
	f.underline_position = f64(r.i16_at(rec.offset + 8))
	f.underline_thickness = f64(r.i16_at(rec.offset + 10))
	f.is_fixed_pitch = r.u32_at(rec.offset + 12) != 0
}

// read_variable_axes reads the axis records out of an `fvar` table.
//
// This is a report about the font rather than an ability to act on it. Nothing else in the engine reads
// `fvar`, so a caller that reads the axes and then asks for a weight gets the default instance and no
// error, which is exactly the case worth being able to see coming. Reading the ranges costs nothing and is
// the difference between a program that knows it cannot vary and one that finds out after drawing.
//
// The table is:
//	uint16 majorVersion
//	uint16 minorVersion
//	Offset16 axesArray      measured from the beginning of the table
//	uint16 reserved         always 2
//	uint16 axisCount
//	uint16 axisSize         always 20
//	uint16 instanceCount
//	uint16 instanceSize
// then the axis records, and the named instances after them, which are not read here.
//
// The axis size is checked rather than assumed. A table claiming records that are not twenty bytes long is
// one whose axes are not the shape this reader knows, and reading them anyway would produce plausible
// numbers that are not the font's.
pub fn (f &Face) read_variable_axes() []VariableAxis {
	rec := f.sfnt.record(tag_fvar) or { return []VariableAxis{} }
	r := new_reader(f.sfnt.data)
	if !r.has(rec.offset + 16, 2) {
		return []VariableAxis{}
	}
	if r.u16_at(rec.offset + 10) != 20 {
		return []VariableAxis{}
	}
	axes_at := rec.offset + int(r.u16_at(rec.offset + 4))
	count := int(r.u16_at(rec.offset + 8))
	mut out := []VariableAxis{cap: count}
	for i in 0 .. count {
		at := axes_at + i * 20
		if !r.has(at, 20) {
			break
		}
		out << VariableAxis{
			// The tag is four bytes, and a short tag is padded rather than shortened, so the trailing
			// space is kept: trimming it would name a tag the font does not use.
			tag:     r.tag_at(at)
			// The range is written as Fixed, a 16.16 number, so a weight of 400 comes out as exactly 400.0
			// and a 400.5 as exactly 400.5 rather than as something rounded.
			minimum: f64(r.i32_at(at + 4)) / 65536.0
			deflt:   f64(r.i32_at(at + 8)) / 65536.0
			maximum: f64(r.i32_at(at + 12)) / 65536.0
		}
	}
	return out
}

// is_cff2 reports whether the face rasterizes through the CFF2 backend:
// the table parsed and populated in new_face. A CFF2 face has no glyf and
// stb cannot parse CFF2, so without this branch it would have no ink.
pub fn (f &Face) is_cff2() bool {
	if _ := f.cff2 {
		return true
	}
	return false
}

// init_stb validates that the same bytes are an sfnt the rasteriser can read.
pub fn (mut f Face) init_stb(data []u8) {
	offset := stbtt_get_font_offset_for_index(data, 0)
	if offset < 0 {
		return
	}
	if stbtt_init_font(data, offset) == 0 {
		return
	}
	f.stb_ok = true
}

// glyph_index maps a codepoint to a glyph index via 'cmap'.
pub fn (f &Face) glyph_index(cp rune) u16 {
	return glyph_index_for(f.cmaps, u32(cp))
}

// has_glyph reports whether the font maps cp to something other than .notdef.
pub fn (f &Face) has_glyph(cp rune) bool {
	return f.glyph_index(cp) != 0
}

// codepoint_for maps a glyph index back to a character, or none when the font does not say which.
//
// The forward direction is a table and this is a search, because a font may map several codepoints to one
// glyph and the table does not record which came first. The lowest is returned, so a glyph is named the
// same way everywhere in this library.
pub fn (f &Face) codepoint_for(gid u16) ?rune {
	cp := codepoint_for(f.cmaps, gid) or { return none }
	return rune(cp)
}

// glyph_index_variation maps a base codepoint with variation selectors after it.
//
// selectors is the list that followed the base in the text, in order, and it is a list rather than one
// selector because the specification allows several and because a caller that has lost track of them
// should get the base's plain glyph rather than a guess about which one mattered.
//
// With no selectors this is exactly glyph_index, which is the property that makes the rest of the
// pipeline able to ignore variation sequences entirely: a caller that never passes one gets the old
// answer.
pub fn (f &Face) glyph_index_variation(cp rune, selectors []rune) u16 {
	for sel in selectors {
		if f.has_variation_sequence(cp, sel) {
			return glyph_index_variation_for(f.cmaps, u32(cp), u32(sel))
		}
	}
	return f.glyph_index(cp)
}

// has_variation_sequence reports whether the font has anything to say about this base and selector
// together, as opposed to what it says about the base on its own.
pub fn (f &Face) has_variation_sequence(cp rune, selector rune) bool {
	return has_variation_sequence(f.cmaps, u32(cp), u32(selector))
}

// glyph_advance_units returns the horizontal advance in design units.
pub fn (f &Face) glyph_advance_units(gid u16) u16 {
	if int(gid) < f.advances.len {
		return f.advances[gid]
	}
	return 0
}

// glyph_lsb returns the left side bearing in design units.
pub fn (f &Face) glyph_lsb(gid u16) i16 {
	if int(gid) < f.lsbs.len {
		return f.lsbs[gid]
	}
	return 0
}

// has_vertical_metrics reports whether the font carries vhea/vmtx: CJK fonts
// do, and it is what a vertical line is measured with.
pub fn (f &Face) has_vertical_metrics() bool {
	return f.v_advances.len > 0
}

// vertical_advance_units returns the vertical advance in design units: how far
// the pen moves down past this glyph in a vertical line.
pub fn (f &Face) vertical_advance_units(gid u16) u16 {
	if int(gid) < f.v_advances.len {
		return f.v_advances[gid]
	}
	return 0
}

// vertical_tsb returns the top side bearing in design units: how far the ink
// reaches down from the vertical origin.
pub fn (f &Face) vertical_tsb(gid u16) i16 {
	if int(gid) < f.v_tsbs.len {
		return f.v_tsbs[gid]
	}
	return 0
}

// vertical_origin_units returns the y of the vertical origin in design units:
// the VORG entry when the font names one for this glyph, else the default.
pub fn (f &Face) vertical_origin_units(gid u16) int {
	return f.vorg_y[gid] or { f.vorg_default_y }
}

// scale converts design units to pixels at the given em size.
pub fn (f &Face) scale(units f64, em_px f64) f64 {
	return units / f.units_per_em_f * em_px
}

// glyph_advance returns the horizontal advance in pixels.
pub fn (f &Face) glyph_advance(gid u16, em_px f64) f64 {
	return f.scale(f64(f.glyph_advance_units(gid)), em_px)
}

// vmetrics returns vertical metrics in design units. Typographic metrics win
// when the font provides them; hhea is the fallback.
pub fn (f &Face) vmetrics() VMetrics {
	if f.has_typo {
		return VMetrics{
			ascent:   f.typo_ascender
			descent:  f.typo_descender
			line_gap: f.typo_line_gap
		}
	}
	return VMetrics{
		ascent:   f.ascender
		descent:  f.descender
		line_gap: f.line_gap
	}
}

// line_height returns the distance between successive baselines in pixels.
pub fn (f &Face) line_height(em_px f64) f64 {
	m := f.vmetrics()
	return f.scale(m.ascent - m.descent + m.line_gap, em_px)
}

// ascent returns the ascent above the baseline, in pixels.
pub fn (f &Face) ascent(em_px f64) f64 {
	return f.scale(f.vmetrics().ascent, em_px)
}

// descent returns the positive distance below the baseline, in pixels.
pub fn (f &Face) descent(em_px f64) f64 {
	return f.scale(-f.vmetrics().descent, em_px)
}

// set_var_coords stores caller-chosen design coordinates, one per fvar axis,
// in design units. It is the FT_Set_Var_Design_Coordinates half of the pair:
// the coordinates sit on the face, and instanced_glyph_points reads them.
// A count that does not match the axis count is an error, the same call
// FreeType rejects. An empty list on a static font stores empty, which reads
// back as nothing to instance.
pub fn (mut f Face) set_var_coords(coords []f64) ! {
	axes := f.read_variable_axes()
	if axes.len == 0 && coords.len == 0 {
		f.var_coords = []f64{}
		return
	}
	if coords.len != axes.len {
		return error('var: coordinate count does not match the fvar axis count')
	}
	f.var_coords = coords.clone()
	f.prepare_var_cache() or {
		// Best effort: a malformed avar/HVAR leaves the old per-glyph path.
		f.var_cache_ready = false
	}
}

// prepare_var_cache decodes the immutable variable tables once for the
// coordinates just stored: fvar axes, the avar-warped normalized blend, and
// HVAR when present. It is the per-face counterpart of the per-glyph parses
// in instanced_glyph_points; the blend is warped, not merely normalized.
fn (mut f Face) prepare_var_cache() ! {
	axes := f.read_variable_axes()
	if axes.len == 0 || axes.len != f.var_coords.len {
		return error('var: no axes for the stored coordinates')
	}
	blended := var_blend_coords(axes, f.sfnt.table_data(tag_avar), f.var_coords) or {
		return err
	}
	if blended.len != axes.len {
		return error('var: the avar blend has the wrong length')
	}
	mut have_hvar := false
	mut hvar := HvarTable{}
	hvar_bytes := f.sfnt.table_data(tag_hvar)
	if hvar_bytes.len > 0 {
		if parsed := hvar_parse(hvar_bytes) {
			hvar = parsed
			have_hvar = true
		}
	}
	f.var_cache_axes = axes
	f.var_cache_blend = blended
	f.var_cache_hvar = if have_hvar { hvar } else { none }
	f.var_cache_ready = true
}

// var_coords answers the effective design coordinates: what the caller
// stored, or the fvar defaults when nothing was stored. A static font
// answers empty, which is how the caller tells there is nothing to instance.
pub fn (f &Face) var_coords() []f64 {
	if f.var_coords.len > 0 {
		return f.var_coords.clone()
	}
	axes := f.read_variable_axes()
	mut out := []f64{len: axes.len}
	for i, a in axes {
		out[i] = a.deflt
	}
	return out
}

// loca_is_long says whether loca stores full offsets rather than halves,
// which is head indexToLocFormat of 1: CJK faces with more than a few
// thousand glyphs need it, and the instancing path reads loca the same way
// the offsets were written.
fn (f &Face) loca_is_long() bool {
	rec := f.sfnt.record(tag_head) or { return false }
	return new_reader(f.sfnt.data).i16_at(rec.offset + 50) == 1
}

// instanced_glyph_points instances one glyph at the stored design
// coordinates: the default instance when the caller stored nothing, the
// chosen one once set_var_coords ran. A font with no fvar table, or with
// fvar but no gvar, is an error rather than a silent default: instancing a
// font that cannot vary would pretend a choice was applied. Simple and
// composite `glyf` outlines instance alike; when the font carries `HVAR`
// that table overrides the phantom-derived advance.
pub fn (f &Face) instanced_glyph_points(gid u16) !InstancedOutline {
	axes := f.read_variable_axes()
	if axes.len == 0 {
		return error('var: font has no fvar table, so no coordinates to instance')
	}
	gvar := f.sfnt.table_data(tag_gvar)
	if gvar.len == 0 {
		return error('var: font has no gvar table, so no outlines to instance')
	}
	glyf := f.sfnt.table_data(tag_glyf)
	loca := f.sfnt.table_data(tag_loca)
	long_loca := f.loca_is_long()
	if f.var_cache_ready && f.var_cache_axes.len == axes.len {
		// The tables and the avar-warped blend were decoded once in
		// set_var_coords; only the per-glyph delta math remains.
		mut out := var_instance_glyph_blended(glyf, loca, gvar, f.var_cache_axes, int(gid),
			f.var_cache_blend, long_loca) or { return err }
		if h := f.var_cache_hvar {
			if adv := hvar_advance_delta(h, int(gid), f.var_cache_blend) {
				out.advance_dx = adv
			}
		}
		return out
	}
	mut out := var_instance_glyph(glyf, loca, gvar, f.sfnt.table_data(tag_avar), axes, int(gid),
		f.var_coords(), long_loca) or {
		return err
	}
	hvar_bytes := f.sfnt.table_data(tag_hvar)
	if hvar_bytes.len > 0 {
		if h := hvar_parse(hvar_bytes) {
			blended := var_blend_coords(axes, f.sfnt.table_data(tag_avar), f.var_coords()) or {
				[]f64{}
			}
			if blended.len == axes.len {
				if adv := hvar_advance_delta(h, int(gid), blended) {
					out.advance_dx = adv
				}
			}
		}
	}
	return out
}
