module font

// Graphite (SIL) table reader: Silf, Glat, Gloc, Feat and Sill.
//
// The format is the one published by SIL for graphite2. Every read below is
// bounds-checked through Reader, so a truncated table parses to none rather
// than to plausible numbers. Two of the five tables carry an LZ4-compressed
// payload in fonts written by recent compilers (the committed
// AwamiNastaliq-Regular.ttf is one): the first four bytes are the version, the
// next four a header whose top five bits select the scheme (1 = LZ4) and whose
// low 27 bits give the uncompressed size. Only that scheme is accepted; any
// other scheme is refused rather than guessed at.
//
// HONESTY NOTE. There is no graphite2-class engine (a "grengine" oracle) in
// this repository or in CI. Structural parsing is pinned against the committed
// font: the version numbers, counts, offsets, feature ids and language tags
// asserted in graphite_test.v were measured from those bytes. The rule pass
// in graphite_shape.v is deliberately narrow; it is self-consistent, but no
// claim is made here that its output equals graphite2's for a whole document.
// What cannot be verified without an oracle is recorded there and in the
// tests rather than papered over with a guessed answer.

// Table tags, spelled as the sfnt directory spells them.
pub const tag_silf = 'Silf'
pub const tag_glat = 'Glat'
pub const tag_gloc = 'Gloc'
pub const tag_feat = 'Feat'
pub const tag_sill = 'Sill'

// lz4_scheme is the only compression scheme this reader implements.
const lz4_scheme = u32(1)

// graphite_lz4_decompress decodes one raw LZ4 block. `expected` is the size
// the table header claims; when it is non-zero the decoder refuses both a
// short and an over-long result. None means the block is malformed.
fn graphite_lz4_decompress(data []u8, expected int) ?[]u8 {
	mut out := []u8{cap: if expected > 0 { expected } else { 64 }}
	mut i := 0
	for i < data.len {
		token := data[i]
		i++
		mut lit_len := int(token >> 4)
		if lit_len == 15 {
			for {
				if i >= data.len {
					return none
				}
				b := data[i]
				i++
				lit_len += int(b)
				if b != 0xff {
					break
				}
			}
		}
		if i + lit_len > data.len {
			return none
		}
		for j in 0 .. lit_len {
			out << data[i + j]
		}
		i += lit_len
		if i >= data.len {
			break
		}
		if i + 2 > data.len {
			return none
		}
		off := int(data[i]) | (int(data[i + 1]) << 8)
		i += 2
		if off <= 0 || off > out.len {
			return none
		}
		mut match_len := int(token & 0x0f)
		if match_len == 15 {
			for {
				if i >= data.len {
					return none
				}
				b := data[i]
				i++
				match_len += int(b)
				if b != 0xff {
					break
				}
			}
		}
		match_len += 4
		if expected > 0 && out.len + match_len > expected {
			return none
		}
		start := out.len - off
		for j in 0 .. match_len {
			out << out[start + j]
		}
	}
	if expected > 0 && out.len != expected {
		return none
	}
	return out
}

// graphite_table_bytes returns the usable bytes of one Graphite table. When
// the table version is at or above `decompress_at` the payload is LZ4 and is
// decompressed first; the decompressed block must begin with the same version
// the directory entry did, exactly as graphite2 checks.
fn graphite_table_bytes(data []u8, off int, size int, decompress_at u32) ?[]u8 {
	if off < 0 || size < 4 || off > data.len || size > data.len - off {
		return none
	}
	raw := data[off..off + size]
	version := u32_be(raw, 0)
	if version >= decompress_at {
		if size < 8 {
			return none
		}
		hdr := u32_be(raw, 4)
		if hdr >> 27 != lz4_scheme {
			return none
		}
		expected := int(hdr & 0x07ffffff)
		if expected < 4 {
			return none
		}
		plain := graphite_lz4_decompress(raw[8..], expected) or { return none }
		if u32_be(plain, 0) != version {
			return none
		}
		return plain
	}
	return raw
}

// GraphitePseudo is one Unicode-to-glyph pseudo mapping in Silf.
pub struct GraphitePseudo {
pub mut:
	uid u32
	gid u16
}

// GraphiteClassMap is the class subtable of Silf. Linear classes store glyph
// ids directly; lookup classes store sorted (gid, index) pairs after a
// four-word binary-search header.
pub struct GraphiteClassMap {
pub mut:
	n_class  int
	n_linear int
	// offsets[i] is an index into data, not a byte offset: the byte offsets
	// in the font are converted to uint16 units while parsing.
	offsets []int
	data    []u16
}

// glyph returns the gid at `index` of a linear output class, or none.
pub fn (m &GraphiteClassMap) glyph(class_id int, index int) ?u16 {
	if class_id < 0 || class_id >= m.n_class || class_id >= m.offsets.len - 1 {
		return none
	}
	start := m.offsets[class_id]
	end := m.offsets[class_id + 1]
	if class_id < m.n_linear {
		if index < 0 || start + index >= end || start + index >= m.data.len {
			return none
		}
		return m.data[start + index]
	}
	// A lookup class stores sorted (gid, index) pairs after its four-word
	// header; output by class index means finding the pair with that index.
	if start + 4 > end || start + 4 > m.data.len {
		return none
	}
	for i := start + 4; i + 1 < end && i + 1 < m.data.len; i += 2 {
		if m.data[i + 1] == u16(index) {
			return m.data[i]
		}
	}
	return none
}

// index returns the class index of `gid` in a class. Linear classes are
// searched directly; lookup classes are binary searched over their pairs.
pub fn (m &GraphiteClassMap) index(class_id int, gid u16) ?int {
	if class_id < 0 || class_id >= m.n_class || class_id >= m.offsets.len - 1 {
		return none
	}
	start := m.offsets[class_id]
	end := m.offsets[class_id + 1]
	if class_id < m.n_linear {
		for i in start .. end {
			if i < m.data.len && m.data[i] == gid {
				return i - start
			}
		}
		return none
	}
	if start + 4 > end || start + 4 > m.data.len {
		return none
	}
	count := int(m.data[start])
	mut lo := start + 4
	mut hi := lo + count * 2
	if hi > end || hi > m.data.len {
		return none
	}
	for hi - lo > 2 {
		step := ((hi - lo) / 2) & -2
		p := lo + step
		if m.data[p] > gid {
			hi = p
		} else {
			lo = p
		}
	}
	if m.data[lo] == gid {
		return int(m.data[lo + 1])
	}
	return none
}

// GraphiteRule is one rule of a pass. The constraint and action are the raw
// graphite2 VM bytecode; the narrow interpreter in graphite_shape.v decides
// whether it can run them and refuses with a reason when it cannot.
pub struct GraphiteRule {
pub mut:
	index       int
	sort        int
	pre_context int
	constraint  []u8
	action      []u8
}

// GraphitePass is one parsed pass of Silf. Code offsets and rule offsets in
// the font are absolute from the Silf subtable; they are resolved to slices
// here so the interpreter never has to do unchecked arithmetic.
pub struct GraphitePass {
pub mut:
	index           int
	flags           u8
	max_loop        int
	collision_runs  int
	kern_collisions int
	is_reverse      bool
	num_rules       int
	num_states      int
	num_transitions int
	num_success     int
	num_columns     int
	num_ranges      int
	min_pre         int
	max_pre         int
	col_threshold   u8
	columns         []int // per glyph column, -1 when the glyph is unmapped
	start_states    []int
	transitions     []int // row-major, num_transitions * num_columns
	rules           []GraphiteRule
	// success_rules[i] lists the rule indices accepted by the i-th success
	// state, in the order the state's rule-map window gives them.
	success_rules   [][]int
	pass_constraint []u8
}

// GraphiteSilf is the parsed Silf table: one Silf subtable with its classes,
// pseudos and passes.
pub struct GraphiteSilf {
pub mut:
	version          u32
	compiler_version u32
	max_glyph        u16
	extra_ascent     u16
	extra_descent    u16
	num_passes       int
	s_pass           int
	p_pass           int
	j_pass           int
	b_pass           int
	flags            u8
	a_pseudo         u8
	a_break          u8
	a_bidi           u8
	a_mirror         u8
	a_pass_bits      u8
	num_just         int
	a_lig            u16
	a_user           u8
	max_comp         u8
	direction        u8
	a_collision      u8
	end_line_glyph   u16
	classes          GraphiteClassMap
	pseudos          []GraphitePseudo
	passes           []GraphitePass
}

// GraphiteGlatAttr is one (attribute id, value) pair of a glyph's attributes.
pub struct GraphiteGlatAttr {
pub mut:
	key   u16
	value u16
}

// GraphiteGlat is the parsed Glat table. Version 3 carries box data before
// the attributes; it is skipped with length guards but not interpreted, since
// collision resolution is outside the narrow pass.
pub struct GraphiteGlat {
pub mut:
	version   u32
	flags     u32
	has_boxes bool
	// data is the usable table bytes. Attributes are read per glyph through
	// Gloc, because Glat slices are addressed by glyph instead of by array.
	data []u8
}

// GraphiteGloc maps glyph ids to their slice of Glat attributes.
pub struct GraphiteGloc {
pub mut:
	version   u32
	flags     u16
	num_attrs int
	long_fmt  bool
	attr_ids  []u16
	starts    []int
	ends      []int
}

// GraphiteFeatureSetting is one named value of a feature.
pub struct GraphiteFeatureSetting {
pub mut:
	value   i16
	name_id u16
}

// GraphiteFeature is one feature definition from Feat.
pub struct GraphiteFeature {
pub mut:
	id            u32
	num_settings  int
	settings      []GraphiteFeatureSetting
	flags         u16
	ui_name       u16
	default_value int
}

// GraphiteFeat is the parsed Feat table: feature definitions and their
// default values, in table order.
pub struct GraphiteFeat {
pub mut:
	version  u32
	features []GraphiteFeature
}

// GraphiteLanguageSetting is one feature override of a Sill language.
pub struct GraphiteLanguageSetting {
pub mut:
	id    u32
	value u16
}

// GraphiteLanguage is one language entry from Sill.
pub struct GraphiteLanguage {
pub mut:
	id       u32
	settings []GraphiteLanguageSetting
}

// GraphiteSill is the parsed Sill table: language ids and their feature
// overrides.
pub struct GraphiteSill {
pub mut:
	version   u32
	languages []GraphiteLanguage
}

// GraphiteFont bundles the five Graphite tables of one sfnt font. A table
// that is absent stays as none rather than being invented: callers must not
// mistake a zero-valued table for a real one.
pub struct GraphiteFont {
pub mut:
	silf ?GraphiteSilf
	glat ?GraphiteGlat
	gloc ?GraphiteGloc
	feat ?GraphiteFeat
	sill ?GraphiteSill
}

// parse_graphite parses the five Graphite tables of the sfnt container in
// `data`. A font with none of them returns none. Individual malformed tables
// are left as none; a malformed Silf is refused outright because the shaper
// cannot run without it.
pub fn parse_graphite(data []u8) ?GraphiteFont {
	sfnt := parse_sfnt(data) or { return none }
	return parse_graphite_tables(sfnt)
}

// parse_graphite_tables is the directory half of parse_graphite, for callers
// that have already parsed the sfnt container.
pub fn parse_graphite_tables(sfnt &Sfnt) ?GraphiteFont {
	mut font_ := GraphiteFont{}
	mut found := false
	if rec := sfnt.record(tag_silf) {
		bytes := graphite_table_bytes(sfnt.data, rec.offset, rec.length, u32(0x00050000)) or {
			return none
		}
		font_.silf = parse_silf(bytes) or { return none }
		found = true
	}
	if rec := sfnt.record(tag_glat) {
		bytes := graphite_table_bytes(sfnt.data, rec.offset, rec.length, u32(0x00030000)) or {
			return none
		}
		if table := parse_glat(bytes) {
			font_.glat = table
			found = true
		}
	}
	if rec := sfnt.record(tag_gloc) {
		bytes := graphite_table_bytes(sfnt.data, rec.offset, rec.length, u32(0xffffffff)) or {
			return none
		}
		if table := parse_gloc(bytes) {
			font_.gloc = table
			found = true
		}
	}
	if rec := sfnt.record(tag_feat) {
		bytes := graphite_table_bytes(sfnt.data, rec.offset, rec.length, u32(0xffffffff)) or {
			return none
		}
		if table := parse_feat(bytes) {
			font_.feat = table
			found = true
		}
	}
	if rec := sfnt.record(tag_sill) {
		bytes := graphite_table_bytes(sfnt.data, rec.offset, rec.length, u32(0xffffffff)) or {
			return none
		}
		if table := parse_sill(bytes) {
			font_.sill = table
			found = true
		}
	}
	if !found {
		return none
	}
	return font_
}

// has_graphite reports whether the font carries a usable Silf table.
pub fn (f &GraphiteFont) has_graphite() bool {
	return f.silf != none
}

// parse_silf reads the Silf table, including its class map and every pass.
fn parse_silf(data []u8) ?GraphiteSilf {
	if data.len < 12 {
		return none
	}
	r := new_reader(data)
	version := r.u32_at(0)
	if version < 0x00020000 || version >= 0x00060000 {
		return none
	}
	mut pos := 4
	if version >= 0x00030000 {
		if data.len < 12 {
			return none
		}
		pos += 4 // compiler version
	}
	compiler := if version >= 0x00030000 { r.u32_at(4) } else { u32(0) }
	num_silf := int(r.u16_at(pos))
	pos += 4 // count and reserved
	if num_silf != 1 || pos + 4 * num_silf > data.len {
		return none
	}
	// Only the first subtable is read. Fonts in the corpus carry exactly one;
	// a multi-Silf font is refused rather than silently shaping with the wrong
	// script.
	sub := int(r.u32_at(pos))
	if sub < pos + 4 * num_silf || sub + 20 > data.len {
		return none
	}
	mut p := sub
	if version >= 0x00030000 {
		if sub + 8 > data.len {
			return none
		}
		p += 8 // rule version, pass and pseudo offsets
	}
	if p + 23 > data.len {
		return none
	}
	mut table := GraphiteSilf{
		version:          version
		compiler_version: compiler
		max_glyph:        r.u16_at(p)
		extra_ascent:     r.u16_at(p + 2)
		extra_descent:    r.u16_at(p + 4)
		num_passes:       int(r.u8_at(p + 6))
		s_pass:           int(r.u8_at(p + 7))
		p_pass:           int(r.u8_at(p + 8))
		j_pass:           int(r.u8_at(p + 9))
		b_pass:           int(r.u8_at(p + 10))
		flags:            r.u8_at(p + 11)
		a_pseudo:         r.u8_at(p + 14)
		a_break:          r.u8_at(p + 15)
		a_bidi:           r.u8_at(p + 16)
		a_mirror:         r.u8_at(p + 17)
		a_pass_bits:      r.u8_at(p + 18)
	}
	p += 19
	if p >= data.len {
		return none
	}
	table.num_just = int(r.u8_at(p))
	p += 1
	if table.num_just > 0 && p + table.num_just * 8 > data.len {
		return none
	}
	p += table.num_just * 8
	if p + 15 > data.len {
		return none
	}
	table.a_lig = r.u16_at(p)
	table.a_user = r.u8_at(p + 2)
	table.max_comp = r.u8_at(p + 3)
	table.direction = r.u8_at(p + 4)
	table.a_collision = r.u8_at(p + 5)
	p += 9 // aLig(2) + aUser + iMaxComp + dir + aCollision + 3 reserved
	n_crit := int(r.u8_at(p))
	p += 1
	if p + n_crit * 2 + 1 > data.len {
		return none
	}
	p += n_crit * 2 + 1
	if p >= data.len {
		return none
	}
	n_script := int(r.u8_at(p))
	p += 1 + n_script * 4
	if p + 6 > data.len {
		return none
	}
	table.end_line_glyph = r.u16_at(p)
	passes_start := int(r.u32_at(p + 2))
	p += 6
	// passes_start is relative to the Silf subtable, not to the table start.
	passes_end := sub + passes_start
	if passes_end < p || passes_end > data.len {
		return none
	}
	if table.num_passes < 0 || table.num_passes > 128 || p + table.num_passes * 4 + 2 > data.len {
		return none
	}
	// The pass boundary array begins at the passes_start slot and holds
	// num_passes + 1 boundaries. The header skips num_passes of them after
	// that first one.
	mut boundaries := []int{cap: table.num_passes + 1}
	boundaries << passes_end
	for i in 0 .. table.num_passes {
		v := r.u32_at(p + i * 4)
		if v < u32(passes_start) || sub + int(v) > data.len {
			return none
		}
		boundaries << sub + int(v)
	}
	p += table.num_passes * 4
	n_pseudo := int(r.u16_at(p))
	p += 8
	if n_pseudo < 0 || p + n_pseudo * 6 > passes_end {
		return none
	}
	for i in 0 .. n_pseudo {
		table.pseudos << GraphitePseudo{
			uid: r.u32_at(p + i * 6)
			gid: r.u16_at(p + i * 6 + 4)
		}
	}
	p += n_pseudo * 6
	class_start := p
	classes := parse_class_map(r, class_start, passes_end - class_start, version) or { return none }
	table.classes = classes
	for i in 0 .. table.num_passes {
		begin := boundaries[i]
		end := boundaries[i + 1]
		if begin > end || end > data.len {
			return none
		}
		pass := parse_pass(r, sub, begin, end, i) or { return none }
		table.passes << pass
	}
	return table
}

// parse_class_map reads the Silf class subtable. Byte offsets in the font are
// absolute from the Silf subtable; here they become uint16 indices into data.
fn parse_class_map(r &Reader, at int, avail int, version u32) ?GraphiteClassMap {
	if avail < 4 {
		return none
	}
	mut m := GraphiteClassMap{
		n_class:  int(r.u16_at(at))
		n_linear: int(r.u16_at(at + 2))
	}
	if m.n_class <= 0 || m.n_linear > m.n_class {
		return none
	}
	width := if version >= 0x00040000 { 4 } else { 2 }
	header := 4 + width * (m.n_class + 1)
	if header > avail {
		return none
	}
	cl_off := 4 + width * (m.n_class + 1)
	mut max_off := u32(0)
	for i in 0 .. m.n_class + 1 {
		raw := if width == 4 { r.u32_at(at + 4 + i * 4) } else { u32(r.u16_at(at + 4 + i * 2)) }
		if i == 0 && int(raw) != cl_off {
			return none
		}
		if raw < u32(cl_off) || raw > u32(cl_off) + u32(avail - header) {
			return none
		}
		off := int((raw - u32(cl_off)) / 2)
		if i > 0 && off < m.offsets[i - 1] {
			return none
		}
		if off > max_off {
			max_off = u32(off)
		}
		m.offsets << off
	}
	if int(max_off) * 2 + header > avail {
		return none
	}
	data_at := at + header
	for i in 0 .. int(max_off) {
		if !r.has(data_at + i * 2, 2) {
			return none
		}
		m.data << r.u16_at(data_at + i * 2)
	}
	if m.n_linear > m.n_class {
		return none
	}
	return m
}

// parse_pass reads one pass subtable. All arrays are bounded by the pass end
// before they are read.
fn parse_pass(r &Reader, sub int, begin int, end int, index int) ?GraphitePass {
	size := end - begin
	if size < 40 || begin < sub {
		return none
	}
	flags := r.u8_at(begin)
	mut pass := GraphitePass{
		index:           index
		flags:           flags
		max_loop:        int(r.u8_at(begin + 1))
		collision_runs:  int(flags & 0x07)
		kern_collisions: int((flags >> 3) & 0x03)
		is_reverse:      (flags >> 5) & 1 == 1
		num_rules:       int(r.u16_at(begin + 4))
		num_states:      int(r.u16_at(begin + 24))
		num_transitions: int(r.u16_at(begin + 26))
		num_success:     int(r.u16_at(begin + 28))
		num_columns:     int(r.u16_at(begin + 30))
		num_ranges:      int(r.u16_at(begin + 32))
	}
	if pass.max_loop < 1 {
		pass.max_loop = 1
	}
	if pass.num_transitions > pass.num_states || pass.num_success > pass.num_states
		|| pass.num_states > pass.num_transitions + pass.num_success
		|| pass.num_columns > 0x7fff {
		return none
	}
	pc_at := sub + int(r.u32_at(begin + 8))
	rc_at := sub + int(r.u32_at(begin + 12))
	ac_at := sub + int(r.u32_at(begin + 16))
	if pc_at < begin || rc_at < begin || ac_at < begin || ac_at > end || rc_at > end || pc_at > end {
		return none
	}
	if pass.num_rules == 0 {
		// graphite2 does not load states or rules for an empty pass, and the
		// small placeholder passes in shipped fonts carry no usable
		// constraint. Keep the header, leave the arrays empty, and never feed
		// such a pass to the interpreter.
		return pass
	}
	mut q := begin + 40
	if q + pass.num_ranges * 6 > end {
		return none
	}
	// Columns are built from (first glyph, last glyph, column) triples. A
	// glyph that appears twice is corrupt; graphite2 refuses it too.
	num_glyphs := int(r.u16_at(q + pass.num_ranges * 6 - 4)) + 1
	if num_glyphs > 0x10000 {
		return none
	}
	pass.columns = []int{len: num_glyphs, init: -1}
	for i in 0 .. pass.num_ranges {
		base := q + i * 6
		first := int(r.u16_at(base))
		last := int(r.u16_at(base + 2))
		col := int(r.u16_at(base + 4))
		if first > last || last >= num_glyphs || col >= pass.num_columns {
			return none
		}
		for g := first; g <= last; g++ {
			if pass.columns[g] != -1 {
				return none
			}
			pass.columns[g] = col
		}
	}
	q += pass.num_ranges * 6
	o_rule := q
	if q + (pass.num_success + 1) * 2 > end {
		return none
	}
	q += (pass.num_success + 1) * 2
	num_entries := int(r.u16_at(o_rule + pass.num_success * 2))
	if q + num_entries * 2 > end {
		return none
	}
	mut rule_map := []int{cap: num_entries}
	for i in 0 .. num_entries {
		rule_map << int(r.u16_at(q + i * 2))
	}
	q += num_entries * 2
	if q + 2 > end {
		return none
	}
	pass.min_pre = int(r.u8_at(q))
	pass.max_pre = int(r.u8_at(q + 1))
	if pass.min_pre > pass.max_pre {
		return none
	}
	q += 2
	n_starts := pass.max_pre - pass.min_pre + 1
	if q + n_starts * 2 > end {
		return none
	}
	for i in 0 .. n_starts {
		v := int(r.u16_at(q + i * 2))
		if v >= pass.num_states {
			return none
		}
		pass.start_states << v
	}
	q += n_starts * 2
	if q + pass.num_rules * 3 + 3 > end {
		return none
	}
	mut sorts := []int{cap: pass.num_rules}
	mut precontext := []int{cap: pass.num_rules}
	for i in 0 .. pass.num_rules {
		sorts << int(r.u16_at(q + i * 2))
		precontext << int(r.u8_at(q + pass.num_rules * 2 + i))
	}
	q += pass.num_rules * 3
	if q + 3 + (pass.num_rules + 1) * 4 > end {
		return none
	}
	pass.col_threshold = r.u8_at(q)
	constraint_len := int(r.u16_at(q + 1))
	q += 3
	o_con := q
	q += (pass.num_rules + 1) * 2
	o_act := q
	q += (pass.num_rules + 1) * 2
	if q + pass.num_transitions * pass.num_columns * 2 + 1 > end {
		return none
	}
	for i in 0 .. pass.num_transitions * pass.num_columns {
		v := int(r.u16_at(q + i * 2))
		if v >= pass.num_states {
			return none
		}
		pass.transitions << v
	}
	q += pass.num_transitions * pass.num_columns * 2 + 1
	if q + constraint_len > end || q + constraint_len > rc_at || rc_at > end {
		return none
	}
	if constraint_len > 0 {
		pass.pass_constraint = r.data[q..q + constraint_len]
	}
	con_total := int(r.u16_at(o_con + pass.num_rules * 2))
	act_total := int(r.u16_at(o_act + pass.num_rules * 2))
	if con_total > end - rc_at || act_total > end - ac_at {
		return none
	}
	// graphite2 walks the rule offsets backwards. A zero constraint offset
	// means "same end as the next rule", i.e. an empty constraint; it does not
	// reset the running end. Reading the arrays forwards as pairs would invent
	// failures on perfectly valid fonts.
	mut c_ends := []int{len: pass.num_rules}
	mut a_ends := []int{len: pass.num_rules}
	mut c_starts := []int{len: pass.num_rules}
	mut a_starts := []int{len: pass.num_rules}
	mut c_end := con_total
	mut a_end := act_total
	for k := pass.num_rules - 1; k >= 0; k-- {
		raw := int(r.u16_at(o_con + k * 2))
		c_start := if raw != 0 { raw } else { c_end }
		a_start := int(r.u16_at(o_act + k * 2))
		if c_start > c_end || a_start > a_end {
			return none
		}
		c_starts[k] = c_start
		c_ends[k] = c_end
		a_starts[k] = a_start
		a_ends[k] = a_end
		c_end = c_start
		a_end = a_start
	}
	for i in 0 .. pass.num_rules {
		sort := sorts[i]
		pre := precontext[i]
		if sort > 63 || pre >= sort {
			return none
		}
		mut rule := GraphiteRule{
			index:       i
			sort:        sort
			pre_context: pre
		}
		if c_ends[i] > c_starts[i] {
			rule.constraint = r.data[rc_at + c_starts[i]..rc_at + c_ends[i]]
		}
		if a_ends[i] > a_starts[i] {
			rule.action = r.data[ac_at + a_starts[i]..ac_at + a_ends[i]]
		}
		pass.rules << rule
	}
	// Success states map into the rule map in order; earlier states are
	// non-accepting.
	for i in 0 .. pass.num_states {
		if i >= pass.num_states - pass.num_success {
			b := int(r.u16_at(o_rule + (i - (pass.num_states - pass.num_success)) * 2))
			e := int(r.u16_at(o_rule + (i - (pass.num_states - pass.num_success) + 1) * 2))
			if b > e || e > rule_map.len {
				return none
			}
			mut accepted := []int{cap: e - b}
			for k in b .. e {
				if rule_map[k] >= pass.rules.len {
					return none
				}
				accepted << rule_map[k]
			}
			pass.success_rules << accepted
		}
	}
	return pass
}

// parse_glat validates a Glat header and keeps the bytes. Version 3 prepends
// a box record to every glyph's attributes; it is skipped with guards in
// glyph_attributes but not interpreted, because collision resolution is
// outside the narrow pass.
fn parse_glat(data []u8) ?GraphiteGlat {
	if data.len < 4 {
		return none
	}
	r := new_reader(data)
	version := r.u32_at(0)
	if version >= 0x00040000 || data.len < 8 {
		return none
	}
	mut table := GraphiteGlat{ version: version, data: data }
	if version >= 0x00030000 {
		table.flags = r.u32_at(4)
		table.has_boxes = true // graphite2 forces this for v3
	}
	return table
}

// glyph_attributes reads one glyph's (id, value) pairs from Glat through
// Gloc. An unmapped glyph answers an empty slice. Box bytes, when present,
// are skipped with the same 6 + 8*bitmap-count arithmetic graphite2 uses.
pub fn (f &GraphiteFont) glyph_attributes(gid u16) []GraphiteGlatAttr {
	glat := f.glat or { return []GraphiteGlatAttr{} }
	gloc := f.gloc or { return []GraphiteGlatAttr{} }
	if int(gid) >= gloc.starts.len || int(gid) >= gloc.ends.len {
		return []GraphiteGlatAttr{}
	}
	start := gloc.starts[gid]
	end := gloc.ends[gid]
	if start < 0 || end > glat.data.len || start > end {
		return []GraphiteGlatAttr{}
	}
	if glat.version >= 0x00030000 {
		if end - start < 6 {
			return []GraphiteGlatAttr{}
		}
		r := new_reader(glat.data)
		bmap := int(r.u16_at(start))
		mut num := 0
		for bit in 0 .. 16 {
			if bmap & (1 << bit) != 0 {
				num++
			}
		}
		start_at := start + 6 + 8 * num
		if start_at > end {
			return []GraphiteGlatAttr{}
		}
		mut out2 := []GraphiteGlatAttr{}
		r2 := new_reader(glat.data)
		for at := start_at; at + 4 <= end; at += 4 {
			out2 << GraphiteGlatAttr{
				key:   r2.u16_at(at)
				value: r2.u16_at(at + 2)
			}
		}
		return out2
	}
	mut out := []GraphiteGlatAttr{}
	r := new_reader(glat.data)
	for at := start; at + 4 <= end; at += 4 {
		out << GraphiteGlatAttr{
			key:   r.u16_at(at)
			value: r.u16_at(at + 2)
		}
	}
	return out
}

// parse_gloc reads the Gloc table. Offsets are uint16 or uint32 according to
// flag bit 0; flag bit 1 adds an array of attribute ids.
fn parse_gloc(data []u8) ?GraphiteGloc {
	if data.len < 8 {
		return none
	}
	r := new_reader(data)
	version := r.u32_at(0)
	if version >= 0x00020000 {
		return none
	}
	mut table := GraphiteGloc{
		version:   version
		flags:     r.u16_at(4)
		num_attrs: int(r.u16_at(6))
		long_fmt:  r.u16_at(4) & 1 == 1
	}
	if table.num_attrs <= 0 || table.num_attrs > 0x3000 {
		return none
	}
	width := if table.long_fmt { 4 } else { 2 }
	mut base := 8
	if table.flags & 2 != 0 {
		if base + table.num_attrs * 2 > data.len {
			return none
		}
		for i in 0 .. table.num_attrs {
			table.attr_ids << r.u16_at(base + i * 2)
		}
		base += table.num_attrs * 2
	}
	if base + width > data.len {
		return none
	}
	// The array holds num_glyphs + 1 offsets; the last one is the end of the
	// final glyph's slice, not the start of another glyph.
	count := (data.len - base) / width - 1
	if count < 1 || count > 0x10000 {
		return none
	}
	for i in 0 .. count {
		at := base + i * width
		start := if table.long_fmt { int(r.u32_at(at)) } else { int(r.u16_at(at)) }
		end := if table.long_fmt { int(r.u32_at(at + width)) } else { int(r.u16_at(at + width)) }
		table.starts << start
		table.ends << end
	}
	return table
}

// parse_feat reads the Feat table and records each feature's default value
// (its first setting, or zero when it has none).
fn parse_feat(data []u8) ?GraphiteFeat {
	if data.len < 12 {
		return none
	}
	r := new_reader(data)
	version := r.u32_at(0)
	if version < 0x00010000 {
		return none
	}
	mut table := GraphiteFeat{ version: version }
	count := int(r.u16_at(4))
	if count == 0 {
		return table
	}
	size := if version >= 0x00020000 { 16 } else { 12 }
	if 12 + count * size > data.len {
		return none
	}
	for i in 0 .. count {
		at := 12 + i * size
		id := if version >= 0x00020000 { r.u32_at(at) } else { u32(r.u16_at(at)) }
		mut q := at + if version >= 0x00020000 { 4 } else { 2 }
		n_settings := int(r.u16_at(q))
		q += 2
		if version >= 0x00020000 {
			q += 2 // reserved
		}
		settings_at := int(r.u32_at(q))
		flags := r.u16_at(q + 4)
		ui_name := r.u16_at(q + 6)
		if settings_at > data.len || settings_at + n_settings * 4 > data.len {
			return none
		}
		mut feature := GraphiteFeature{
			id:           id
			num_settings: n_settings
			flags:        flags
			ui_name:      ui_name
		}
		for j in 0 .. n_settings {
			sat := settings_at + j * 4
			feature.settings << GraphiteFeatureSetting{
				value:   r.i16_at(sat)
				name_id: r.u16_at(sat + 2)
			}
		}
		if n_settings > 0 {
			feature.default_value = int(feature.settings[0].value)
		}
		table.features << feature
	}
	return table
}

// parse_sill reads the Sill table. The six bytes after the language count are
// a fast-search array; settings live at per-language byte offsets.
fn parse_sill(data []u8) ?GraphiteSill {
	if data.len < 12 || u32_be(data, 0) != 0x00010000 {
		return none
	}
	r := new_reader(data)
	count := int(r.u16_at(4))
	if count < 0 || 12 + count * 8 > data.len {
		return none
	}
	mut table := GraphiteSill{ version: r.u32_at(0) }
	for i in 0 .. count {
		at := 12 + i * 8
		id := r.u32_at(at)
		n_settings := int(r.u16_at(at + 4))
		settings_at := int(r.u16_at(at + 6))
		if settings_at > data.len || settings_at + n_settings * 8 > data.len {
			return none
		}
		mut lang := GraphiteLanguage{ id: id }
		for j in 0 .. n_settings {
			sat := settings_at + j * 8
			lang.settings << GraphiteLanguageSetting{
				id:    r.u32_at(sat)
				value: r.u16_at(sat + 4)
			}
		}
		table.languages << lang
	}
	return table
}

// feature_default returns the default value of a feature id, or 0 when the
// font does not define it.
pub fn (f &GraphiteFont) feature_default(id u32) int {
	feat := f.feat or { return 0 }
	for feature in feat.features {
		if feature.id == id {
			return feature.default_value
		}
	}
	return 0
}

// attribute_ids lists the attribute indices Gloc supplies for a glyph, or an
// empty slice when the table has no explicit ids.
pub fn (f &GraphiteFont) attribute_ids() []u16 {
	gloc := f.gloc or { return []u16{} }
	return gloc.attr_ids.clone()
}
