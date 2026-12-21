module shape

// inspect_test reads the bundled font through the inspection API: the
// numbers are what its tables hold, and the helpers are pinned on synthetic
// input where the font gives no case to read.

const inspect_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn inspect_test_font() &Font {
	f := load_font_file(inspect_test_font_path) or { panic('cannot load test font: ${err}') }
	return f
}

fn test_tables_are_sorted_and_queryable() {
	f := inspect_test_font()
	tables := f.tables()
	assert tables.len == 16
	for i in 1 .. tables.len {
		assert tables[i - 1].tag < tables[i].tag
	}
	assert tables[0].tag == 'GDEF'
	assert tables[tables.len - 1].tag == 'prep'
	// Every listed table is has_table true and has its directory length.
	for t in tables {
		assert f.has_table(t.tag)
		assert f.table_length(t.tag) == t.length
		assert t.length > 0
	}
	assert f.has_table('cmap')
	assert !f.has_table('ZZZZ')
	assert f.table_length('cmap') == 2154
	assert f.table_length('ZZZZ') == 0
}

fn test_outlines() {
	f := inspect_test_font()
	assert f.outlines() == 'glyf'
}

fn test_lookups_and_features() {
	f := inspect_test_font()
	assert f.num_lookups('GSUB') == 1
	assert f.num_lookups('GPOS') == 0
	assert f.num_lookups('XXXX') == 0
	assert f.features('GSUB') == ['smcp']
	assert f.features('GPOS') == []
	assert f.features('XXXX') == []
	assert f.scripts('GSUB') == ['DFLT']
	assert f.scripts('GPOS') == []
	assert f.scripts('XXXX') == []
	assert f.num_features('GSUB') == 1
	assert f.num_features('GPOS') == 0
	// No lookup is reachable for a feature the script does not name.
	assert f.feature_lookups('GSUB', 'DFLT', 'nope') == 0
	assert f.feature_lookups('GPOS', 'DFLT', 'kern') == 0
	assert f.feature_lookups('XXXX', 'DFLT', 'kern') == 0
}

fn test_lookup_type_counts() {
	f := inspect_test_font()
	gsub := f.lookup_type_counts('GSUB')
	// One lookup, of type 1 (single substitution).
	assert gsub.len == 1
	assert gsub[1] == 1
	assert f.lookup_type_counts('GPOS').len == 0
	assert f.lookup_type_counts('XXXX').len == 0
}

fn test_cmap_counts_and_formats() {
	f := inspect_test_font()
	counts := f.cmap_counts()
	formats := f.cmap_formats()
	raw := f.cmap_table_formats()
	assert counts.len == f.num_cmap_subtables()
	assert counts == [878, 878, 225]
	assert formats == [4, 4, 6]
	// What the font carries, in directory order, including unparsed ones.
	assert raw == [4, 6, 4]
}

fn test_glyph_class_counts() {
	f := inspect_test_font()
	counts := f.glyph_class_counts()
	// 1013 unclassified, 28 bases, and no ligatures, marks or components.
	assert counts == [1013, 28, 0, 0, 0]
	mut sum := 0
	for c in counts {
		sum += c
	}
	assert sum == f.num_glyphs()
	assert glyph_class_names == ['unclassified', 'base', 'ligature', 'mark', 'component']
}

fn test_variable_font_queries_on_static_font() {
	f := inspect_test_font()
	assert !f.is_variable()
	assert f.variable_axes().len == 0
	assert f.variable_instances().len == 0
	assert f.variable_instance_names().len == 0
}

fn test_sort_table_info() {
	list := [
		TableInfo{
			tag:    'b'
			offset: 2
			length: 20
		},
		TableInfo{
			tag:    'a'
			offset: 1
			length: 10
		},
		TableInfo{
			tag:    'c'
			offset: 3
			length: 30
		},
	]
	sorted := sort_table_info(list)
	assert sorted.len == 3
	assert sorted[0].tag == 'a'
	assert sorted[1].tag == 'b'
	assert sorted[2].tag == 'c'
	// The caller's list is not reordered.
	assert list[0].tag == 'b'
}

fn test_sort_tags() {
	input := ['z', 'a', 'm']
	assert sort_tags(input) == ['a', 'm', 'z']
	assert input[0] == 'z'
	assert sort_tags([]string{}).len == 0
}

fn test_name_record_score() {
	// Windows Unicode BMP English wins, then any Windows Unicode BMP.
	assert name_record_score(3, 1, 0x0409) == 4
	assert name_record_score(3, 1, 0) == 3
	assert name_record_score(3, 0, 0) == 2
	assert name_record_score(0, 3, 0) == 1
	// Mac and other platforms are refused.
	assert name_record_score(1, 0, 0) == -1
}

fn test_decode_utf16be() {
	// A BMP character.
	assert decode_utf16be([u8(0x00), 0x41], 0, 2) == 'A'
	// A surrogate pair is one astral rune.
	pair := [u8(0xD8), 0x3D, 0xDE, 0x00]
	assert decode_utf16be(pair, 0, 4) == '${rune(0x1F600)}'
	// A lone half answers the replacement character.
	assert decode_utf16be([u8(0xD8), 0x3D], 0, 2) == '${rune(0xFFFD)}'
	assert decode_utf16be([u8(0xDC), 0x00], 0, 2) == '${rune(0xFFFD)}'
	// An odd trailing byte is not read.
	assert decode_utf16be([u8(0x00), 0x41, 0x00], 0, 3) == 'A'
	// A surrogate whose low half is cut off answers the replacement character.
	assert decode_utf16be(pair, 0, 3) == '${rune(0xFFFD)}'
	// An offset past the bytes stops without a panic.
	assert decode_utf16be([u8(0x00), 0x41], 5, 2) == ''
}
