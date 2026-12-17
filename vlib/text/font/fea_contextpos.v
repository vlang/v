module font

// FEA contextual positioning (14.3g): `pos A' lookup L1 B;` and the
// backtrack form `pos A B' lookup L1;`.
//
// The compiler in fea.v writes SinglePos and PairPos but refuses a marked
// glyph in a pos rule. This file is the writer half of the feature: it reads
// the same token stream with the same parser, emits the nested lookup as its
// own GPOS subtable, and emits the context as a ChainContextPos format 3
// subtable naming that lookup. ChainContextPos and ChainContextSubst format 3
// have identical bytes — format, three coverage arrays of one glyph each, and
// one lookup record — so the chain writer in fea.v is reused verbatim. The
// only thing that changes is the lookup type in the LookupList, which is
// patched from 6 (substitution) to 8 (positioning) after the table is built.
//
// The two tables a caller installs are the same pair compile_fea returns: a
// GPOS with the real rules and a GSUB no-op scaffold of the same lookup count.

// fea_pos_chain flattens a contextual pos rule into one format-3 chain. The
// grammar is the narrow one the substitution compiler already accepts: two
// glyphs, exactly one apostrophe and one lookup reference, the lookup written
// immediately after the marked glyph. The mark decides whether the other glyph
// is a lookahead (it follows) or a backtrack (it precedes). Longer contexts,
// classes and several marks are refused rather than shortened into a rule
// that means something else.
fn fea_pos_chain(p &FeaParser, toks []string, by_name map[string]int) !FeaChainRule {
	mut marks := 0
	mut mark_at := -1
	mut lookups := 0
	for i, tok in toks {
		if tok == "'" {
			marks++
			mark_at = i
		} else if tok == 'lookup' {
			lookups++
		}
	}
	if marks == 0 {
		return error('fea: contextual pos rule has no marked glyph')
	}
	if marks != 1 {
		return error('fea: multiple marked glyphs in contextual pos rule')
	}
	if lookups != 1 {
		return error('fea: contextual pos rule needs exactly one lookup reference')
	}
	if mark_at < 2 || mark_at + 2 >= toks.len || toks[mark_at + 1] != 'lookup' {
		return error('fea: lookup must follow the marked glyph')
	}
	name := toks[mark_at + 2]
	if name !in by_name {
		return error('fea: unknown lookup ${name}')
	}
	mut gids := []u16{}
	mut position := -1
	for i := 1; i < toks.len; i++ {
		if i == mark_at || i == mark_at + 1 || i == mark_at + 2 {
			continue
		}
		tok := toks[i]
		if tok.starts_with('@') || tok == '[' || tok == ']' {
			return error('fea: class operand in contextual pos rule')
		}
		if tok !in p.glyphs {
			return error('fea: unknown glyph name "${tok}" in contextual pos rule')
		}
		gids << p.glyphs[tok]
		if i + 1 == mark_at {
			position = gids.len - 1
		}
	}
	if gids.len != 2 {
		return error('fea: exactly one context glyph required in contextual pos rule')
	}
	if position < 0 {
		return error('fea: marked glyph is missing from the context')
	}
	mut rule := FeaChainRule{
		input:    [gids[position]]
		position: 0
		lookup:   u16(by_name[name])
	}
	if position == 0 {
		rule.lookahead << gids[1]
	} else {
		rule.backtrack << gids[0]
	}
	return rule
}

// compile_fea_contextpos compiles the positioning subset that includes a
// contextual `pos`. It follows compile_fea's lookup ordering: named lookups
// keep their declaration indices and a feature's own rules are appended after
// them, so the chain's record names the nested lookup by its declared index.
pub fn compile_fea_contextpos(text string, glyph_order []string) !FeaResult {
	if glyph_order.len == 0 {
		return error('fea: glyph order is empty')
	}
	mut glyphs := map[string]u16{}
	for i, name in glyph_order {
		if name.len == 0 {
			return error('fea: glyph order has an empty name at ${i}')
		}
		if i > 0xffff {
			return error('fea: glyph order has more than 65535 entries')
		}
		if name in glyphs {
			return error('fea: duplicate glyph name "${name}" in glyph order')
		}
		glyphs[name] = u16(i)
	}
	mut p := FeaParser{
		tokens: fea_tokenize(text)
		glyphs: glyphs
	}
	p.parse()!
	for s in p.statements {
		if s.kind == 'sub' {
			return error('fea: mixed GSUB/GPOS rule kinds')
		}
	}
	mut by_name := map[string]int{}
	for i, name in p.lookups {
		by_name[name] = i
	}
	mut lookup_pos := map[int][]FeaPosRule{}
	mut lookup_pair := map[int][]FeaPairRule{}
	mut lookup_chains := map[int]FeaChainRule{}
	mut feature_pos := map[int][]FeaPosRule{}
	mut feature_pair := map[int][]FeaPairRule{}
	mut feature_chains := map[int]FeaChainRule{}
	mut lookup_kinds := map[int]string{}
	mut feature_kinds := map[int]string{}
	mut feature_refs := map[int][]u16{}
	for s in p.statements {
		if s.kind == 'pos' {
			if fea_is_chain_rule(s.tokens) {
				chain := fea_pos_chain(&p, s.tokens, by_name)!
				if s.scope == 'lookup' {
					idx := by_name[p.lookups[s.scope_index]]
					fea_check_kind(lookup_kinds, idx, 'chain')!
					if idx in lookup_chains {
						return error('fea: multiple contextual rules in one lookup')
					}
					lookup_kinds[idx] = 'chain'
					lookup_chains[idx] = chain
				} else {
					idx := s.scope_index
					fea_check_kind(feature_kinds, idx, 'chain')!
					if idx in feature_chains {
						return error('fea: multiple contextual rules in one lookup')
					}
					feature_kinds[idx] = 'chain'
					feature_chains[idx] = chain
				}
				continue
			}
			item := fea_pos_record(&p, s.tokens)!
			want := if item.is_pair { 'pair' } else { 'position' }
			if s.scope == 'lookup' {
				idx := by_name[p.lookups[s.scope_index]]
				fea_check_kind(lookup_kinds, idx, want)!
				lookup_kinds[idx] = want
				if item.is_pair {
					lookup_pair[idx] << item.pair
				} else {
					lookup_pos[idx] << item.single
				}
			} else {
				idx := s.scope_index
				fea_check_kind(feature_kinds, idx, want)!
				feature_kinds[idx] = want
				if item.is_pair {
					feature_pair[idx] << item.pair
				} else {
					feature_pos[idx] << item.single
				}
			}
		} else if s.kind == 'lookup' {
			if s.scope != 'feature' {
				return error('fea: rule kind not yet supported')
			}
			name := s.tokens[1]
			if name !in by_name {
				return error('fea: unknown lookup ${name}')
			}
			idx := u16(by_name[name])
			if idx !in feature_refs[s.scope_index] {
				feature_refs[s.scope_index] << idx
			}
		} else {
			return error('fea: rule kind not yet supported')
		}
	}

	mut gpos_tables := []FeaSubtable{}
	// The chain writer in fea_build keys on lookup type 6, so the tables go in
	// with that type and the recorded indices are patched to type 8 below.
	mut chain_indices := []int{}
	for i in 0 .. p.lookups.len {
		if i in lookup_chains {
			gpos_tables << fea_make_chain_subtable(lookup_chains[i], glyph_order.len)!
			chain_indices << gpos_tables.len - 1
		} else if lookup_kinds[i] == 'pair' {
			gpos_tables << fea_make_pair_pos_subtable(lookup_pair[i], glyph_order.len)!
		} else {
			gpos_tables << fea_make_pos_subtable(lookup_pos[i], glyph_order.len)!
		}
	}
	mut gpos_feature_lookup := map[int][]u16{}
	for j in 0 .. p.features.len {
		if feature_pos[j].len > 0 || feature_pair[j].len > 0 {
			gpos_feature_lookup[j] << u16(gpos_tables.len)
			if feature_kinds[j] == 'pair' {
				gpos_tables << fea_make_pair_pos_subtable(feature_pair[j], glyph_order.len)!
			} else {
				gpos_tables << fea_make_pos_subtable(feature_pos[j], glyph_order.len)!
			}
		}
		if j in feature_chains {
			gpos_feature_lookup[j] << u16(gpos_tables.len)
			gpos_tables << fea_make_chain_subtable(feature_chains[j], glyph_order.len)!
			chain_indices << gpos_tables.len - 1
		}
	}
	if gpos_tables.len == 0 {
		gpos_tables << fea_noop_subtable()
	}
	mut gpos_feature_lookups := [][]u16{len: p.features.len}
	for j in 0 .. p.features.len {
		mut refs := []u16{}
		for li in feature_refs[j] {
			refs << li
		}
		if j in gpos_feature_lookup {
			for li in gpos_feature_lookup[j] {
				refs << li
			}
		}
		if refs.len == 0 {
			for i in 0 .. gpos_tables.len {
				refs << u16(i)
			}
		}
		gpos_feature_lookups[j] = refs
	}

	mut tables := []FeaSubtable{}
	for _ in gpos_tables {
		tables << fea_noop_subtable()
	}
	mut gsub_feature_lookups := [][]u16{len: p.features.len}
	for j in 0 .. p.features.len {
		mut refs := []u16{}
		for i in 0 .. tables.len {
			refs << u16(i)
		}
		gsub_feature_lookups[j] = refs
	}
	gsub := fea_build(p.lang_systems, p.features, tables, gsub_feature_lookups)
	mut gpos := fea_build(p.lang_systems, p.features, gpos_tables, gpos_feature_lookups)
	ll := int(gpos[8]) * 256 + int(gpos[9])
	for ci in chain_indices {
		if ci < 0 || ci >= int(gpos[ll]) * 256 + int(gpos[ll + 1]) {
			continue
		}
		lookup_at := ll + int(gpos[ll + 2 + 2 * ci]) * 256 + int(gpos[ll + 3 + 2 * ci])
		gpos[lookup_at] = 0
		gpos[lookup_at + 1] = 8
	}
	return FeaResult{
		gsub: gsub
		gpos: gpos
	}
}
