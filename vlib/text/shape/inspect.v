module shape

import text.font

// Reading what a font contains, for the programs that want to know rather than to draw.
//
// Everything here is a report about a font the engine has already read. None of it changes what the engine
// does with the font, and none of it guesses: a number is the number in the font's tables, and a list is
// the list those tables hold. That is the distinction worth keeping. `Font.kerns` answers whether the font
// kerns, which is a report about the font. `Font.kern_offset` answers what it does to a pair, which is the
// engine acting. A caller that wants to know what a font can do asks here, and a caller that wants to know
// what the engine did with a string asks the layout.
//
// This is what `tools/fontdump`, `tools/fontcheck` and `tools/shapetrace` are written against, and it is
// public because a library that cannot be inspected cannot be diagnosed from outside itself.

// TableInfo is one table a font carries: its tag, where it is, and how long it is.
pub struct TableInfo {
pub:
	// tag is the four character tag, which is not always four characters: 'OS/2' is three with a slash,
	// and the last table's tag is padded with a space rather than shortened.
	tag string
	// offset is where the table's bytes begin in the file. In a collection that is inside the file of the
	// whole collection rather than of the member, which is what a caller slicing the file wants.
	offset int
	// length is how many bytes the table has. A table's bytes are padded to a four byte boundary in the
	// file, and this counts the bytes rather than the padding.
	length int
}

// glyph_class_names are GDEF's five glyph classes, indexed by the class number.
//
// GDEF says what a glyph is with a number from 1 to 4, and every table that reads it uses those numbers,
// so a report that said "class 3" would be a report in the font's language rather than the reader's. Index
// zero is the class a glyph is in when no table says, which is not the same as being a base: it is the
// absence of a claim.
pub const glyph_class_names = ['unclassified', 'base', 'ligature', 'mark', 'component']

// tables lists the font's tables, sorted by tag.
//
// The directory carries no order of its own, and it is read into a map, so sorting here is what makes two
// reports of the same font comparable. A report that came out in a different order each time would be one
// nobody could read twice.
pub fn (f &Font) tables() []TableInfo {
	mut out := []TableInfo{cap: f.face.sfnt.tables.len}
	for tag, rec in f.face.sfnt.tables {
		out << TableInfo{
			tag:    tag
			offset: rec.offset
			length: rec.length
		}
	}
	return sort_table_info(out)
}

// has_table reports whether the font carries a table with this tag.
//
// This is the question "can this engine use the font's colouring", answered without trying to: COLR and
// CPAL are there, sbix and CBDT are there, and none of them is read. The engine draws outlines, so a
// colour table it cannot use is a fact about the font and not a promise about the output.
pub fn (f &Font) has_table(tag string) bool {
	return f.face.sfnt.has(tag)
}

// table_length is how many bytes a table has, or zero when the font has no such table.
//
// The zero is a choice worth naming. A table that is absent and a table that is empty mean different things
// to a font, so a caller asking for the length of a table it may not have needs to tell them apart, and
// `has_table` is how. Reporting minus one for absent would be tidier and would hide the difference from
// everyone who used the zero.
pub fn (f &Font) table_length(tag string) int {
	rec := f.face.sfnt.record(tag) or { return 0 }
	return rec.length
}

// outlines says which kind the font draws with: 'glyf' for TrueType outlines,
// 'CFF ' for PostScript outlines, 'CFF2' for variable PostScript outlines, and
// an empty string for neither, which is a font that draws nothing at all.
pub fn (f &Font) outlines() string {
	sfnt := f.face.sfnt
	if sfnt.has(font.tag_glyf) && sfnt.has(font.tag_loca) {
		return 'glyf'
	}
	if sfnt.has('CFF ') {
		return 'CFF '
	}
	if sfnt.has('CFF2') {
		return 'CFF2'
	}
	return ''
}

// num_lookups says how many lookups a table has, or zero when the font has no such table.
//
// The number is the lookup count in the table's own list, which is what a font's size is made of. It is not
// the number the engine did anything with: a lookup the engine did not read is counted here and nowhere
// else, which is exactly what makes the difference between a font that has a feature and a font this
// engine can use that feature from.
pub fn (f &Font) num_lookups(table string) int {
	match table {
		'GSUB' {
			gsub := f.face.gsub or { return 0 }
			return gsub.lookups.len
		}
		'GPOS' {
			gpos := f.face.gpos or { return 0 }
			return gpos.lookups.len
		}
		else {
			return 0
		}
	}
}

// features lists the feature tags a table offers, sorted.
//
// This is a report about the table rather than about anything the engine does with it. A feature named
// under a script the engine never selects is still one the font offers, so it is listed. What the engine
// can reach with a feature is asked through `lookups_for`, which answers for one script at a time and says
// nothing when the answer is nothing.
//
// The same tag under two scripts appears once. The count of tags is not the count of places a tag is
// named, and a font that names 'kern' under both arab and latn offers one kerning feature.
pub fn (f &Font) features(table string) []string {
	mut tags := []string{}
	match table {
		'GSUB' {
			gsub := f.face.gsub or { return []string{} }
			tags = gsub.feature_tags()
		}
		'GPOS' {
			gpos := f.face.gpos or { return []string{} }
			tags = gpos.feature_tags()
		}
		else {
			return []string{}
		}
	}
	return sort_tags(tags)
}

// num_features says how many distinct feature tags a table offers, across every script and language it
// declares. It is `features(tag).len`, named on its own because a report line that had to spell the whole
// call out to count something would not get written.
pub fn (f &Font) num_features(table string) int {
	return f.features(table).len
}

// scripts lists the script tags a table declares, sorted.
//
// This is the table's own list of scripts, which is not the same as the scripts the text in it needs. A font
// can declare 'arab' and carry nothing the engine can reach with it, which is Dubai's case for its mark
// attachment rules, and the difference between what is declared and what is usable is the reason to ask.
// A font that names DFLT rather than a real script tag is reported as naming DFLT.
pub fn (f &Font) scripts(table string) []string {
	mut tags := []string{}
	match table {
		'GSUB' {
			gsub := f.face.gsub or { return []string{} }
			tags = gsub.script_tags()
		}
		'GPOS' {
			gpos := f.face.gpos or { return []string{} }
			tags = gpos.script_tags()
		}
		else {
			return []string{}
		}
	}
	return sort_tags(tags)
}

// cmap_counts says how many codepoints each of the font's cmap subtables maps, in the same order as
// `Font.num_cmap_subtables` counts subtables and `cmap_formats` lists their formats.
//
// Every subtable is listed, including the ones the engine does not pick, because the engine picking one
// and a reader knowing that it picked are different questions. A font with one subtable of 94 mappings and
// another of 9472 is a font whose coverage depends on which one is read, and that is worth seeing.
//
// The count is a walk of the codepoints rather than a field in the table, because no cmap format stores
// one: format 4 has a segment count and format 12 has a group count, and neither is the number of mappings.
// The walk covers the Basic Multilingual Plane, which is every mapping any font on this machine has. A font
// that maps something above it is counted short, which is stated here rather than left to be discovered by
// a count that did not add up.
pub fn (f &Font) cmap_counts() []int {
	mut out := []int{cap: f.face.cmaps.len}
	for c in f.face.cmaps {
		out << c.mapped_count()
	}
	return out
}

// cmap_formats lists the format number of each cmap subtable the engine parsed,
// in the same order as `cmap_counts`.
//
// The format is the first field of a subtable and the count above it is not, so the two together say more
// than either: a format 4 with 94 mappings and a format 12 with 9472 are one font's coverage written twice,
// and a format 0 with 256 mappings is a byte table that no modern character is in.
pub fn (f &Font) cmap_formats() []int {
	mut out := []int{cap: f.face.cmaps.len}
	for c in f.face.cmaps {
		out << c.format
	}
	return out
}

// cmap_table_formats lists the format of every cmap subtable in the font's own
// bytes, in directory order, including the ones the engine cannot parse.
//
// cmap_formats lists what the engine reads; this lists what the font carries.
// A format here that parses to nothing is coverage the engine silently drops,
// which is what fontcheck reports. An empty list means the font has no cmap
// table at all rather than one the engine disliked.
pub fn (f &Font) cmap_table_formats() []int {
	return font.raw_cmap_formats(f.face.sfnt.table_data(font.tag_cmap))
}

// feature_lookups says how many lookups a script's feature names in a table, or zero when the script
// does not declare that feature.
//
// This is the number that separates a font that offers a feature and implements it from a font that
// offers the name and leaves it empty. Both print the same feature tag, so a report that stops at the
// tag cannot tell them apart, and a caller chasing "the feature is there but nothing happens" needs to
// know which of the two they are looking at before they go looking anywhere else.
//
// It counts the lookups for one script rather than for the whole table. The same feature under two
// scripts can have different lookup lists, and a sum over scripts would be a number about neither.
pub fn (f &Font) feature_lookups(table string, script string, feature string) int {
	match table {
		'GSUB' {
			gsub := f.face.gsub or { return 0 }
			return gsub.lookups_for(script, feature).len
		}
		'GPOS' {
			gpos := f.face.gpos or { return 0 }
			return gpos.lookups_for(script, feature).len
		}
		else {
			return 0
		}
	}
}

// lookup_type_counts says how many lookups of each type a table holds, keyed by the type number.
//
// This is the question behind every "can this engine use the font" answer. A font's lookup list holds every
// rule it implements, and the engine reads a subset of the kinds; a lookup of a kind it does not read is
// still in the list, still counted here, and does nothing when a feature reaches it. The difference between
// those two facts is invisible from the feature list alone, because a feature that names nothing reachable
// and a feature that names rules this engine skips look identical from outside.
//
// Keyed by number rather than by name because the numbers are what the specification defines and what a
// caller comparing against another implementation will have. Type 5 in GSUB is ContextualSubst and type 6
// is ChainingContextSubst, and the two are not the same rule at all: one matches a run and the other reads
// what is around it. A report that named them by their role in this engine would hide that.
pub fn (f &Font) lookup_type_counts(table string) map[int]int {
	mut out := map[int]int{}
	match table {
		'GSUB' {
			gsub := f.face.gsub or { return out }
			for l in gsub.lookups {
				out[int(l.kind)]++
			}
		}
		'GPOS' {
			gpos := f.face.gpos or { return out }
			for l in gpos.lookups {
				out[int(l.kind)]++
			}
		}
		else {
			return out
		}
	}
	return out
}

// glyph_class_counts counts the font's glyphs by what GDEF says each one is, in the order of
// `glyph_class_names`.
//
// A font with no GDEF puts every glyph in "unclassified", which is what GDEF's absence means rather than a
// claim that the font has no bases and no marks: the table is where the classes come from, and without it
// there are none to count. The counts therefore add up to the glyph count either way, which is what makes
// a report of them worth printing.
pub fn (f &Font) glyph_class_counts() [5]int {
	mut out := [5]int{}
	gdef := f.face.gdef or {
		// Every glyph goes in the first bucket, which is "no table says". Returning here instead would
		// report that a font without GDEF has no glyphs at all, and the counts would not add up to
		// anything: a caller summing them to check the reader had not dropped a class would be told the
		// reader had dropped all of them.
		out[0] = f.num_glyphs()
		return out
	}
	for gid in 0 .. f.num_glyphs() {
		class := int(gdef.glyph_class(u16(gid)))
		if class >= 0 && class < 5 {
			out[class]++
		}
	}
	return out
}

// is_variable says whether the font carries an `fvar` table, which is what makes it variable.
//
// It does not say whether this engine reads one, and it does not: a variable font whose GPOS kerning has no
// variation index kerns identically at every weight, and the six variable fonts on this machine are all
// like that. So this is a fact about the font, and the engine's lack of variation support is a fact about
// the engine, and neither is dressed up as the other.
pub fn (f &Font) is_variable() bool {
	return f.face.sfnt.has(font.tag_fvar)
}

// variable_axes lists a variable font's axes, or nothing when the font is not variable.
//
// The list is read from `fvar` whether or not this engine can act on a variation, because a caller laying
// out with a variable font wants to know it has axes before it draws. Finding out afterwards that the weight
// it asked for did nothing is worse than knowing in advance that nothing would happen, and this is the
// cheapest way to know.
//
// An empty list here and an empty list from a font with no `fvar` are told apart by `is_variable`.
pub fn (f &Font) variable_axes() []font.VariableAxis {
	return f.face.read_variable_axes()
}

// NamedInstance is one named point in a variable font's design space: the name
// a UI shows, and where it sits along each axis.
pub struct NamedInstance {
pub:
	// name_id is the fvar record's subfamily name ID: the number the `name`
	// table was asked for, kept so a caller comparing against another reader
	// has the raw record as well as the resolved string.
	name_id int
	// name is the resolved string, or empty when the font names no entry for
	// the ID. The records carry only the number, so an empty name here is what
	// a dropped name-table join looks like.
	name string
	// coords holds one coordinate per axis, in the order `variable_axes`
	// reports them. A UI offering the instances as a list reads the name; one
	// offering them as positions reads these.
	coords []f64
}

// variable_instances lists a variable font's named instances in fvar order.
//
// The header is read here rather than through the axis reader, because the
// two answer different shapes: axes are the design space, instances are named
// points inside it. The axis records themselves are the same twenty-byte shape
// both readers use, and the coordinates below run in fvar axis order. A font
// with no `fvar` answers nothing, told apart from a variable font with no
// named instances by `is_variable`.
pub fn (f &Font) variable_instances() []NamedInstance {
	return fvar_named_instances(f.face.sfnt)
}

// variable_instance_names lists just the names of a variable font's instances,
// in fvar order. A UI showing a weight menu reads this; one positioning the
// instances in the design space reads `variable_instances`.
pub fn (f &Font) variable_instance_names() []string {
	mut out := []string{}
	for inst in f.variable_instances() {
		out << inst.name
	}
	return out
}

// fvar_named_instances reads the instance records out of an `fvar` table:
// instanceCount, instanceSize, then one record of subfamilyNameID, flags and
// one Fixed coordinate per axis, the axis array starting where the header's
// axes offset says. The axis size is checked rather than assumed, the way the
// axis reader checks it: a table whose records are not the shape this reader
// knows is refused rather than read as plausible numbers that are not the
// font's. A trailing postscript name ID, when the instance size carries one,
// is left unread: the UI name is the subfamily ID.
fn fvar_named_instances(sfnt &font.Sfnt) []NamedInstance {
	r := font.new_reader(sfnt.table_data(font.tag_fvar))
	if !r.has(0, 16) {
		return []NamedInstance{}
	}
	if int(r.u16_at(10)) != 20 {
		return []NamedInstance{}
	}
	axis_count := int(r.u16_at(8))
	count := int(r.u16_at(12))
	size := int(r.u16_at(14))
	base := int(r.u16_at(4)) + axis_count * 20
	if axis_count <= 0 || count <= 0 || size < 4 + axis_count * 4 {
		return []NamedInstance{}
	}
	name_data := sfnt.table_data(font.tag_name)
	mut out := []NamedInstance{cap: count}
	for i in 0 .. count {
		at := base + i * size
		if !r.has(at, size) {
			break
		}
		id := int(r.u16_at(at))
		mut coords := []f64{cap: axis_count}
		for a in 0 .. axis_count {
			coords << f64(r.i32_at(at + 4 + a * 4)) / 65536.0
		}
		out << NamedInstance{
			name_id: id
			name:    name_string_for(name_data, id)
			coords:  coords
		}
	}
	return out
}

// name_string_for resolves a name ID through the font's `name` table,
// preferring the Windows English entry and falling back to any Windows or
// Unicode one. Mac-encoded entries are skipped: the variable fonts here name
// every instance in Windows Unicode, and a MacRoman decoder no font needs
// would be untested code. No entry at all answers empty, which is how a caller
// tells an unnamed instance from a named one.
fn name_string_for(data []u8, name_id int) string {
	r := font.new_reader(data)
	if !r.has(0, 6) {
		return ''
	}
	count := int(r.u16_at(2))
	storage := int(r.u16_at(4))
	mut best := ''
	mut best_score := -1
	for i in 0 .. count {
		at := 6 + i * 12
		if !r.has(at, 12) {
			break
		}
		platform := int(r.u16_at(at))
		encoding := int(r.u16_at(at + 2))
		lang := int(r.u16_at(at + 4))
		id := int(r.u16_at(at + 6))
		length := int(r.u16_at(at + 8))
		off := int(r.u16_at(at + 10))
		if id != name_id || length <= 0 {
			continue
		}
		score := name_record_score(platform, encoding, lang)
		if score < 0 || score <= best_score {
			continue
		}
		if storage + off < 0 || length < 0 || storage + off + length > data.len {
			continue
		}
		best = decode_utf16be(data, storage + off, length)
		best_score = score
		if best_score == 4 {
			break
		}
	}
	return best
}

// name_record_score ranks a `name` record: Windows Unicode BMP in English
// first, then any Windows Unicode BMP entry, then Windows symbol, then any
// Unicode entry. Anything else is refused with -1.
fn name_record_score(platform int, encoding int, lang int) int {
	if platform == 3 && encoding == 1 {
		if lang == 0x0409 {
			return 4
		}
		return 3
	}
	if platform == 3 && encoding == 0 {
		return 2
	}
	if platform == 0 {
		return 1
	}
	return -1
}

// decode_utf16be reads UTF-16BE bytes as a string. A split surrogate and a
// lone trailing half answer U+FFFD rather than a wrong rune or a panic,
// because a name table is untrusted file input and not every entry in one is
// well-formed.
fn decode_utf16be(data []u8, off int, n int) string {
	mut out := []rune{}
	mut i := 0
	for i + 1 < n {
		if off + i + 1 >= data.len {
			break
		}
		hi := (u16(data[off + i]) << 8) | u16(data[off + i + 1])
		i += 2
		if hi >= 0xD800 && hi <= 0xDBFF {
			if i + 1 < n && off + i + 1 < data.len {
				lo := (u16(data[off + i]) << 8) | u16(data[off + i + 1])
				if lo >= 0xDC00 && lo <= 0xDFFF {
					out << rune(u32(0x10000) + (u32(hi - 0xD800) << 10) + u32(lo - 0xDC00))
					i += 2
					continue
				}
			}
			out << rune(0xFFFD)
		} else if hi >= 0xDC00 && hi <= 0xDFFF {
			out << rune(0xFFFD)
		} else {
			out << rune(hi)
		}
	}
	return out.string()
}

// sort_table_info orders a table list by tag.
//
// The sort is written out rather than reached for because this V has no sort_with on a slice of a struct,
// and these lists are short enough that the straightforward version is also the readable one.
//
// The list is sorted into a copy rather than in place. The caller's list belongs to the caller, and a
// report function that reordered what it was handed would be a surprise with a number in it.
pub fn sort_table_info(list []TableInfo) []TableInfo {
	mut out := list.clone()
	for i in 1 .. out.len {
		mut k := i
		for k > 0 && out[k].tag < out[k - 1].tag {
			out[k], out[k - 1] = out[k - 1], out[k]
			k--
		}
	}
	return out
}

// sort_tags orders a list of tags, for the same reason sort_table_info orders a table list.
pub fn sort_tags(list []string) []string {
	mut out := list.clone()
	for i in 1 .. out.len {
		mut k := i
		for k > 0 && out[k] < out[k - 1] {
			out[k], out[k - 1] = out[k - 1], out[k]
			k--
		}
	}
	return out
}
