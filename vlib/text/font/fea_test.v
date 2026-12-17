module font

// The feature-file compiler is tested through its one public entry point:
// small FEA sources are compiled and the emitted GSUB/GPOS tables are parsed
// back with the library's own readers, so a rule is verified by the same
// structures a shaper would see. Error cases assert the refusal, because a
// source the compiler cannot express must never become a shorter rule.

const fea_test_glyphs = ['.notdef', 'A', 'B', 'C', 'D', 'E', 'F', 'G', 'H', 'I', 'J', 'K', 'L',
	'M', 'N', 'O', 'P', 'Q', 'R', 'S', 'T', 'U', 'V', 'W', 'X', 'Y', 'Z', 'a', 'b', 'c', 'd', 'e',
	'f', 'g', 'h', 'i', 'j', 'k', 'l', 'm', 'n', 'o', 'p', 'q', 'r', 's', 't', 'u', 'v', 'w', 'x',
	'y', 'z', 'fi', 'ffi']

// fea_test_gid names one glyph of the order above, so a test can say which
// glyph it means without counting indices.
fn fea_test_gid(name string) u16 {
	for i, g in fea_test_glyphs {
		if g == name {
			return u16(i)
		}
	}
	panic('glyph ${name} is not in the test order')
}

fn fea_test_gsub(text string) &Gsub {
	res := compile_fea(text, fea_test_glyphs) or { panic('compile_fea: ${err}') }
	raw := res.gsub or { panic('compile_fea produced no GSUB') }
	return new_gsub(raw, none) or { panic('emitted GSUB does not parse') }
}

fn fea_test_gpos(text string) &Gpos {
	res := compile_fea(text, fea_test_glyphs) or { panic('compile_fea: ${err}') }
	raw := res.gpos or { panic('compile_fea produced no GPOS') }
	return new_gpos(raw) or { panic('emitted GPOS does not parse') }
}

fn test_compile_fea_single_subst_format1() {
	g := fea_test_gsub('languagesystem DFLT dflt;
feature liga {
  sub A by B;
  sub B by C;
} liga;')
	assert g.lookups.len == 1
	assert g.lookups[0].kind == gsub_lookup_single
	assert g.lookups[0].singles.len == 1
	assert g.lookups[0].singles[0].delta == 1
	assert g.lookups[0].singles[0].ranges.len == 2
	assert g.feature_tags() == ['liga']
	assert 'dflt' in g.script_tags()
	lookups := g.lookups_for('DFLT', 'liga')
	assert lookups.len == 1
	assert g.apply(lookups, fea_test_gid('A')) == fea_test_gid('B')
	assert g.apply(lookups, fea_test_gid('B')) == fea_test_gid('C')
}

fn test_compile_fea_single_subst_format2() {
	g := fea_test_gsub('feature liga { sub A by C; sub B by A; } liga;')
	sub := g.lookups[0].singles[0]
	assert sub.delta == 0
	assert sub.subs == [u16(3), u16(1)]
	assert g.apply([u16(0)], fea_test_gid('A')) == fea_test_gid('C')
	assert g.apply([u16(0)], fea_test_gid('B')) == fea_test_gid('A')
}

fn test_compile_fea_class_rules() {
	// Every source glyph maps to the same target: a format 2 list of C's.
	g := fea_test_gsub('@upper = [A B C];
feature liga { sub @upper by D; } liga;')
	sub := g.lookups[0].singles[0]
	assert sub.subs == [u16(4), u16(4), u16(4)]
	for name in ['A', 'B', 'C'] {
		assert g.apply([u16(0)], fea_test_gid(name)) == fea_test_gid('D')
	}
	// Equal deltas fold back into format 1.
	h := fea_test_gsub('feature liga { sub [A B] by [C D]; } liga;')
	assert h.lookups[0].singles[0].delta == 2
	assert h.apply([u16(0)], fea_test_gid('A')) == fea_test_gid('C')
	assert h.apply([u16(0)], fea_test_gid('B')) == fea_test_gid('D')
}

fn test_compile_fea_ligature() {
	g := fea_test_gsub('feature liga {
  sub A B by C;
  sub A B C by D;
} liga;')
	lookup := g.lookups[0]
	assert lookup.kind == gsub_lookup_ligature
	assert lookup.ligatures.len == 1
	assert lookup.ligatures[0].first == fea_test_gid('A')
	assert lookup.ligatures[0].rules.len == 2
	// Longest first: the two-component rule precedes the one-component rule.
	assert lookup.ligatures[0].rules[0].components.len == 2
	assert lookup.ligatures[0].rules[1].components.len == 1
	assert lookup.longest_ligature == 2
}

fn test_compile_fea_chain_context() {
	g := fea_test_gsub("lookup L1 { sub A by B; } L1;
feature calt { sub A' lookup L1 C; } calt;")
	assert g.lookups.len == 2
	chain := g.lookups[1]
	assert chain.kind == gsub_lookup_chain_context
	assert chain.chains.len == 1
	assert chain.chains[0].backtrack.len == 0
	assert chain.chains[0].input.len == 1
	assert chain.chains[0].input[0][0].first == fea_test_gid('A')
	assert chain.chains[0].lookahead.len == 1
	assert chain.chains[0].lookahead[0][0].first == fea_test_gid('C')
	assert chain.chains[0].records.len == 1
	assert chain.chains[0].records[0].lookup == 0
	assert chain.chains[0].records[0].position == 0
	// The same rule with the mark after the context glyph becomes a backtrack.
	h := fea_test_gsub("lookup L1 { sub A by B; } L1;
feature calt { sub C A' lookup L1; } calt;")
	assert h.lookups[1].chains[0].backtrack[0][0].first == fea_test_gid('C')
	assert h.lookups[1].chains[0].lookahead.len == 0
}

fn test_compile_fea_pos_single() {
	g := fea_test_gpos('feature kern { pos A 50; } kern;')
	assert g.lookups.len == 1
	assert g.lookups[0].kind == gpos_lookup_single_position
	single := g.lookups[0].singles[0]
	assert single.format == 0x0004
	assert single.values.len == 1
	assert single.values[0].x_advance == 50
	assert single.values[0].has_x_advance()
	assert g.feature_tags() == ['kern']
	// The angle-bracket form names all four slots.
	h := fea_test_gpos('feature kern { pos A <10 20 30 40>; } kern;')
	rec := h.lookups[0].singles[0]
	assert rec.format == 0x000f
	assert rec.values[0].x_placement == 10
	assert rec.values[0].y_placement == 20
	assert rec.values[0].x_advance == 30
	assert rec.values[0].y_advance == 40
}

fn test_compile_fea_pair_pos() {
	g := fea_test_gpos('feature kern { pos A B 50; pos A C -20; } kern;')
	assert g.lookups.len == 1
	assert g.lookups[0].kind == gpos_lookup_pair
	assert g.lookups[0].pairs.len == 1
	pair := g.lookups[0].pairs[0]
	assert pair.value_format1 == 0x0004
	assert pair.value_format2 == 0
	assert pair.first_ranges.len == 1
	assert pair.first_ranges[0].first == fea_test_gid('A')
	assert pair.pair_sets.len == 1
	assert pair.pair_sets[0].seconds == [fea_test_gid('B'), fea_test_gid('C')]
	assert pair.pair_sets[0].records[0][0].x_advance == 50
	assert pair.pair_sets[0].records[1][0].x_advance == -20
}

fn test_compile_fea_no_rules_writes_noop_scaffold() {
	res := compile_fea('feature liga { } liga;', fea_test_glyphs) or {
		panic('compile_fea: ${err}')
	}
	g := new_gsub(res.gsub or { panic('no GSUB') }, none) or { panic('GSUB does not parse') }
	assert g.lookups.len == 1
	assert g.lookups[0].kind == gsub_lookup_single
	assert g.lookups[0].singles[0].delta == 0
	assert g.lookups[0].singles[0].ranges[0].first == 0
	p := new_gpos(res.gpos or { panic('no GPOS') }) or { panic('GPOS does not parse') }
	assert p.lookups.len == 1
	assert p.lookups[0].kind == gpos_lookup_single_position
}

fn test_compile_fea_languagesystem_tags() {
	g := fea_test_gsub('languagesystem latn TRK;
lookup L1 { sub A by B; } L1;
feature liga { lookup L1; } liga;')
	assert 'latn' in g.script_tags()
	// A tagged language resolves under the tag the font spells, and the
	// default language system of that script has no feature.
	assert g.lookups_for_lang('latn', 'TRK', 'liga') == [u16(0)]
	assert g.lookups_for_lang('latn', '', 'liga').len == 0
	// A DFLT declaration is stored lowercased, which is what callers ask for.
	h := fea_test_gsub('languagesystem DFLT dflt;
feature liga { sub A by B; } liga;')
	assert 'dflt' in h.script_tags()
	assert h.lookups_for('DFLT', 'liga').len == 1
}

fn test_fea_tokenize_splits_names_punctuation_and_comments() {
	tokens := fea_tokenize('sub A#x\nby B;')
	assert tokens.len == 5
	assert tokens[0].text == 'sub'
	assert tokens[0].at == 0
	assert tokens[1].text == 'A'
	assert tokens[1].at == 4
	assert tokens[2].text == 'by'
	assert tokens[2].at == 8
	assert tokens[3].text == 'B'
	assert tokens[3].at == 11
	assert tokens[4].text == ';'
	assert tokens[4].at == 12
}

fn test_fea_lexical_helpers() {
	assert fea_is_punct(`{`)
	assert fea_is_punct(`'`)
	assert fea_is_punct(`<`)
	assert !fea_is_punct(`a`)
	assert fea_is_number('12')
	assert fea_is_number('-3')
	assert fea_is_number('+3')
	assert !fea_is_number('')
	assert !fea_is_number('-')
	assert !fea_is_number('1a')
	assert fea_is_rule_word('by')
	assert fea_is_rule_word('lookup')
	assert !fea_is_rule_word('A')
}

struct FeaErrorCase {
	source string
	want   string
}

fn test_compile_fea_refuses_bad_sources() {
	cases := [
		FeaErrorCase{'feature lig { } lig;', 'tag "lig" is 3 bytes'},
		FeaErrorCase{'xyz;', 'unexpected token "xyz"'},
		FeaErrorCase{'feature liga { } kern;', 'feature liga closed by kern'},
		FeaErrorCase{'lookup L { } L; lookup L { } L;', 'duplicate lookup name L'},
		FeaErrorCase{'lookup L { } M;', 'lookup L closed by M'},
		FeaErrorCase{'feature liga { lookup L; } liga;', 'unknown lookup L'},
		FeaErrorCase{'@c = [A Zzz];', 'unknown glyph name "Zzz" in class'},
		FeaErrorCase{'@c = [A]; @c = [B];', 'duplicate class @c'},
		FeaErrorCase{'@c = [@nope];', 'unknown class @nope'},
		FeaErrorCase{'feature liga { sub @nope by B; } liga;', 'unknown class @nope in rule'},
		FeaErrorCase{'feature liga { sub Zzz by B; } liga;', 'unknown glyph name "Zzz" in rule'},
		FeaErrorCase{'feature liga { sub A by B; pos C 10; } liga;', 'mixed GSUB/GPOS rule kinds'},
		FeaErrorCase{'feature liga { ignore sub A B; } liga;', 'unsupported ignore rule'},
		FeaErrorCase{'feature liga { something A; } liga;', 'rule kind not yet supported'},
		FeaErrorCase{'feature liga { sub A by B', 'unterminated rule at end of source'},
		FeaErrorCase{'feature liga { sub A by B } liga;', 'malformed rule'},
		FeaErrorCase{'feature liga { ; } liga;', 'empty rule at'},
		FeaErrorCase{'feature liga { sub by A; } liga;', 'unsupported sub rule form'},
		FeaErrorCase{'feature liga { sub A by [B C]; } liga;', 'class vs single mismatch'},
		FeaErrorCase{'feature liga { sub [A B] by [C]; } liga;', 'unequal list lengths'},
		FeaErrorCase{'feature liga { sub [A B] C by D; } liga;', 'class operand in ligature rule'},
		FeaErrorCase{'feature liga { sub A B by [C D]; } liga;', 'single glyph RHS required'},
		FeaErrorCase{'feature liga { sub A by B; sub A by C; } liga;', 'conflicting substitutions for the same glyph'},
		FeaErrorCase{'lookup L { sub A by B; } L; feature calt { sub A lookup L; } calt;', 'contextual rule has no marked glyph'},
		FeaErrorCase{"lookup L { sub A by B; } L; feature calt { sub A' B' lookup L; } calt;", 'multiple marked glyphs'},
		FeaErrorCase{"lookup L { sub A by B; } L; feature calt { sub A' B lookup L; } calt;", 'lookup must follow the marked glyph'},
		FeaErrorCase{"lookup L { sub A by B; } L; feature calt { sub A' lookup Nope B; } calt;", 'unknown lookup Nope'},
		FeaErrorCase{"lookup L { sub A by B; } L; feature calt { sub A' lookup L [C D]; } calt;", 'class operand in contextual rule'},
		FeaErrorCase{"lookup L { sub A by B; } L; feature calt { sub A' lookup L; } calt;", 'exactly one context glyph'},
		FeaErrorCase{'feature kern { pos [A B] 10; } kern;', 'class operands in pos rules are not supported'},
		FeaErrorCase{'feature kern { pos Zzz 10; } kern;', 'unknown glyph name "Zzz" in rule'},
		FeaErrorCase{'feature kern { pos A 40000; } kern;', 'value out of i16 range'},
		FeaErrorCase{'feature kern { pos A <10 20>; } kern;', 'value record needs four slots'},
		FeaErrorCase{'feature kern { pos A B C 10; } kern;', 'unsupported pos rule form'},
		FeaErrorCase{'feature kern { pos A 50; pos B 60; } kern;', 'conflicting single positioning rules'},
		FeaErrorCase{'feature kern { pos A 50; pos B C 60; } kern;', 'mixed single and pair positioning'},
		FeaErrorCase{'feature kern { pos A B 50; pos A C <1 2 3 4>; } kern;', 'conflicting pair positioning value formats'},
		FeaErrorCase{'feature kern { pos A B 50; pos A B 60; } kern;', 'conflicting pair positioning rules'},
		FeaErrorCase{'lookup L { sub A by B; sub C D by E; } L;', 'mixed single and ligature rules'},
		FeaErrorCase{"lookup L { sub A by B; sub C' lookup L D; } L;", 'mixed contextual and other rules'},
		FeaErrorCase{"lookup L2 { sub A by B; } L2; lookup L1 { sub A' lookup L2 B; sub C' lookup L2 D; } L1;", 'multiple contextual rules in one lookup'},
	]
	for c in cases {
		if _ := compile_fea(c.source, fea_test_glyphs) {
			assert false, 'expected an error for: ${c.source}'
		} else {
			assert err.msg().contains(c.want), 'for "${c.source}": got "${err.msg()}", want "${c.want}"'
		}
	}
}

fn test_compile_fea_refuses_bad_glyph_orders() {
	if _ := compile_fea('feature liga { } liga;', []string{}) {
		assert false, 'an empty glyph order must not compile'
	} else {
		assert err.msg().contains('glyph order is empty')
	}
	if _ := compile_fea('feature liga { } liga;', ['A', 'A']) {
		assert false, 'a duplicate glyph name must not compile'
	} else {
		assert err.msg().contains('duplicate glyph name')
	}
	if _ := compile_fea('feature liga { } liga;', ['A', '']) {
		assert false, 'an empty glyph name must not compile'
	} else {
		assert err.msg().contains('empty name at 1')
	}
}
