module ucd

fn test_bidi_class_helpers() {
	assert BidiClass.r.is_rtl()
	assert BidiClass.al.is_rtl()
	assert !BidiClass.l.is_rtl()
	assert BidiClass.on.is_neutral_or_isolate()
	assert BidiClass.pdi.is_neutral_or_isolate()
	assert !BidiClass.l.is_neutral_or_isolate()
	assert BidiClass.bn.is_removed_by_x9()
	assert BidiClass.pdf.is_removed_by_x9()
	assert !BidiClass.on.is_removed_by_x9()
	assert BidiClass.l.str() == 'L'
	assert BidiClass.al.str() == 'AL'
	// The non-UCD sentinels sit past the generated name table.
	assert BidiClass.class_none.str() == ''
	assert BidiClass.x9_removed.str() == ''
}

fn test_joining_type_helpers() {
	assert JoiningType.d.name() == 'dual-joining'
	assert JoiningType.u.name() == 'non-joining'
	assert JoiningType.r.name() == 'right-joining'
	assert JoiningType.c.joins_to_previous()
	assert JoiningType.r.joins_to_previous()
	assert !JoiningType.l.joins_to_previous()
	assert JoiningType.l.joins_to_next()
	assert JoiningType.d.joins_to_next()
	assert !JoiningType.r.joins_to_next()
	assert JoiningType.l.takes_a_shape()
	assert JoiningType.c.takes_a_shape()
	assert !JoiningType.u.takes_a_shape()
	assert JoiningType.t.is_transparent()
	assert !JoiningType.d.is_transparent()
}

fn test_line_break_class_names() {
	assert LineBreakClass.al.str() == 'AL'
	assert LineBreakClass.sp.str() == 'SP'
	assert LineBreakClass.bk.str() == 'BK'
	assert LineBreakClass.cr.str() == 'CR'
	assert LineBreakClass.lf.str() == 'LF'
	assert LineBreakClass.nu.str() == 'NU'
	assert LineBreakClass.op.str() == 'OP'
	assert LineBreakClass.cp.str() == 'CP'
	// The inseparable numeric infix is a real enum member, not a cast.
	assert infx == LineBreakClass.infx
}

fn test_value_enum_name_tables_cover_every_member() {
	for w in [EastAsianWidth.n, .a, .f, .h, .na, .w] {
		assert w.str() != '', 'unnamed EastAsianWidth ${int(w)}'
	}
	for m in [SaMark.none, .mark] {
		assert m.str() != '', 'unnamed SaMark ${int(m)}'
	}
	for r in [QuoteRole.none, .pi, .pf, .both] {
		assert r.str() != '', 'unnamed QuoteRole ${int(r)}'
	}
}

fn test_bidi_class_of() {
	p := new_properties()
	assert p.bidi_class_of(`A`) == .l
	assert p.bidi_class_of(rune(0x05D0)) == .r // HEBREW LETTER ALEF
	assert p.bidi_class_of(rune(0x0628)) == .al // ARABIC LETTER BEH
	assert p.bidi_class_of(`0`) == .en
	assert p.bidi_class_of(` `) == .ws
	assert p.bidi_class_of(`\n`) == .b
	assert p.bidi_class_of(rune(0x2066)) == .lri // LEFT-TO-RIGHT ISOLATE
	// Unassigned codepoints get the UCD @missing value, L.
	assert p.bidi_class_of(rune(0x0378)) == .l
	assert p.bidi_class_name(rune(0x05D0)) == 'R'
	assert p.bidi_class_name(rune(0x0628)) == 'AL'
	assert p.bidi_class_name(`0`) == 'EN'
}

fn test_joining_type_of() {
	p := new_properties()
	assert p.joining_type_of(rune(0x0628)) == .d // BEH
	assert p.joining_type_of(rune(0x0627)) == .r // ALEF
	assert p.joining_type_of(rune(0x064E)) == .t // FATHA
	assert p.joining_type_of(`A`) == .u
	assert p.joining_type_name(rune(0x0628)) == 'dual-joining'
	assert p.joining_group_name(rune(0x0628)).len > 0
	// Alef and beh take different contextual shapes, so they are in
	// different joining groups; a Latin letter has no group at all.
	assert p.joining_group_of(rune(0x0627)) != p.joining_group_of(rune(0x0628))
	assert p.joining_group_of(`A`) == 0
	assert p.joining_group_name(`A`) == ''
}

fn test_combining_classes() {
	p := new_properties()
	assert p.combining_class_of(rune(0x0301)) == 230 // COMBINING ACUTE ACCENT
	assert p.combining_class_of(`a`) == 0
	assert p.is_mark(rune(0x0301))
	assert !p.is_mark(`a`)
}

fn test_script_lookup() {
	p := new_properties()
	assert p.script_tag_of(`A`) == 'Latn'
	assert p.script_tag_of(rune(0x05D0)) == 'Hebr'
	assert p.script_tag_of(rune(0x0628)) == 'Arab'
	assert p.script_tag_of(` `) == 'Zyyy' // Common
	assert p.script_tag_of(rune(0x0301)) == 'Zinh' // Inherited
	assert p.is_arabic_script(rune(0x0628))
	assert !p.is_arabic_script(`A`)
}

fn test_grapheme_class_of() {
	p := new_properties()
	assert p.grapheme_class_of(`\r`) == .cr
	assert p.grapheme_class_of(`\n`) == .lf
	assert p.grapheme_class_of(rune(0x0301)) == .extend
	assert p.grapheme_class_of(rune(0x200D)) == .zwj
	assert p.grapheme_class_of(`a`) == .other
	assert p.grapheme_class_of(rune(0x1F1E6)) == .regional_indicator
	assert p.grapheme_class_of(rune(0x1100)) == .l
	assert p.grapheme_class_of(rune(0x1161)) == .v
	assert p.grapheme_class_of(rune(0x11A8)) == .t
	assert p.grapheme_class_of(rune(0xAC00)) == .lv
	assert p.grapheme_class_of(rune(0xAC01)) == .lvt
	// Unassigned codepoints are Other.
	assert p.grapheme_class_of(rune(0x0378)) == .other
}

fn test_line_break_of() {
	p := new_properties()
	assert p.line_break_of(`a`) == .al
	assert p.line_break_of(` `) == .sp
	assert p.line_break_of(`\n`) == .lf
	assert p.line_break_of(`!`) == .ex
	assert p.line_break_of(`0`) == .nu
	assert p.line_break_of(`(`) == .op
	assert p.line_break_of(`)`) == .cp
	// U+2026 HORIZONTAL ELLIPSIS is the inseparable numeric infix.
	assert p.line_break_of(rune(0x2026)) == .infx
	assert p.line_break_name(`a`) == 'AL'
}

fn test_quote_roles() {
	ranges := quote_ranges()
	assert quote_role_of(ranges, rune(0x00AB)) == .pi // LEFT-POINTING DOUBLE ANGLE QUOTATION MARK
	assert quote_role_of(ranges, rune(0x00BB)) == .pf // RIGHT-POINTING DOUBLE ANGLE QUOTATION MARK
	assert quote_role_of(ranges, rune(0x0022)) == .both // QUOTATION MARK
	assert quote_role_of(ranges, `a`) == .none
}

fn test_white_space_and_format_tables() {
	ws := white_space_ranges()
	assert is_white_space(ws, ` `)
	assert is_white_space(ws, `\t`)
	assert is_white_space(ws, `\n`)
	assert is_white_space(ws, rune(0x00A0))
	assert !is_white_space(ws, `a`)
	assert !is_white_space(ws, rune(0x200B))
	fm := format_ranges()
	assert is_format_char(fm, rune(0x00AD)) // SOFT HYPHEN
	assert is_format_char(fm, rune(0x200D)) // ZERO WIDTH JOINER
	assert is_format_char(fm, rune(0x200E)) // LEFT-TO-RIGHT MARK
	assert is_format_char(fm, rune(0x061C)) // ARABIC LETTER MARK
	assert !is_format_char(fm, `a`)
	assert !is_format_char(fm, ` `)
}

fn test_sa_marks() {
	ranges := sa_mark_ranges()
	assert sa_mark_of(ranges, rune(0x0E31)) == .mark // THAI CHARACTER MAI HAN-AKAT
	assert sa_mark_of(ranges, rune(0x102C)) == .mark // MYANMAR VOWEL SIGN AA
	assert sa_mark_of(ranges, rune(0x0E01)) == .none // THAI CHARACTER KO KAI
	assert sa_mark_of(ranges, `a`) == .none
}

fn test_east_asian_widths() {
	ranges := east_asian_ranges()
	assert is_east_asian(ranges, rune(0x2329)) // LEFT-POINTING ANGLE BRACKET, Wide
	assert is_east_asian(ranges, rune(0x4E00)) // CJK UNIFIED IDEOGRAPH, Wide
	assert !is_east_asian(ranges, rune(0x0028)) // LEFT PARENTHESIS, Narrow
	assert !is_east_asian(ranges, `a`)
}

fn test_ep_unassigned_ranges_are_consistent() {
	ranges := ep_unassigned_ranges()
	assert ranges.len > 0
	assert is_ep_unassigned(ranges, rune(ranges[0].lo))
	assert !is_ep_unassigned(ranges, `a`)
}

fn test_variation_selectors() {
	p := new_properties()
	assert p.is_variation_selector(rune(0xFE0F))
	assert p.is_variation_selector(rune(0xE0100))
	assert !p.is_variation_selector(rune(0xFE10))
	assert !p.is_variation_selector(`a`)
}

fn test_enum_ordinal_degrades_out_of_range_ordinals() {
	// The generated name table and the hand written enum are kept in step,
	// but a stale generated file can still carry an ordinal past the enum;
	// the accessors must degrade to the default rather than produce an
	// out-of-range enum value.
	assert enum_ordinal(0, 3, 7) == 0
	assert enum_ordinal(2, 3, 7) == 2
	assert enum_ordinal(3, 3, 7) == 7
	assert enum_ordinal(200, 3, 7) == 7
}
