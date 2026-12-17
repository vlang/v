module shape

// shaper_test covers the script-shaper registry and the script-specific
// reorder/split hooks it dispatches to.

fn shaper_test_registered(script string) bool {
	_ := shaper_for_script(script) or { return false }
	return true
}

fn shaper_test_claims_content(cps []rune) bool {
	_ := shaper_for_content(cps) or { return false }
	return true
}

fn test_shaper_registry_by_script() {
	// The script argument is the UCD script tag the pipeline reads off a
	// character, not the script's English name.
	assert shaper_test_registered('Khmr')
	assert shaper_test_registered('Mymr')
	assert shaper_test_registered('Deva')
	assert shaper_test_registered('Beng')
	assert shaper_test_registered('Tibt')
	assert !shaper_test_registered('Latn')
}

fn test_shaper_default_features() {
	khmer := shaper_for_script('Khmr') or {
		assert false, 'no Khmer shaper'
		return
	}
	assert khmer.default_features() == ['pref', 'blwf', 'pstf', 'pres', 'abvs', 'blws', 'psts',
		'abvf']
	myanmar := shaper_for_script('Mymr') or {
		assert false, 'no Myanmar shaper'
		return
	}
	assert myanmar.default_features() == ['abvs', 'blws']
	indic := shaper_for_script('Deva') or {
		assert false, 'no Indic shaper'
		return
	}
	assert indic.default_features() == ['nukt', 'akhn', 'rphf', 'half', 'blwf', 'pstf', 'vatu',
		'cjct', 'pres', 'abvs', 'blws', 'psts']
	tibetan := shaper_for_script('Tibt') or {
		assert false, 'no Tibetan shaper'
		return
	}
	assert tibetan.default_features() == ['abvs', 'blws']
}

fn test_feature_plan_for() {
	khmer := feature_plan_for('Khmr', [])
	assert khmer.pre_ccmp.len == 0
	assert khmer.defaults.len == 8
	myanmar := feature_plan_for('Mymr', ['+blwf'])
	// The asked blwf runs before ccmp for Myanmar.
	assert myanmar.pre_ccmp == ['blwf']
	assert myanmar.defaults == ['abvs', 'blws']
	plain := feature_plan_for('Latn', ['liga'])
	assert plain.pre_ccmp.len == 0
	assert plain.defaults.len == 0
}

fn test_myanmar_pre_ccmp_only_for_asked_blwf() {
	s := MyanmarShaper{}
	assert s.pre_ccmp_features(['+blwf']) == ['blwf']
	assert s.pre_ccmp_features(['blwf']) == ['blwf']
	assert s.pre_ccmp_features(['-blwf']).len == 0
	assert s.pre_ccmp_features(['liga', '+blwf']) == ['blwf']
	assert s.pre_ccmp_features([]).len == 0
}

fn test_claims_by_block() {
	assert KhmerShaper{}.claims([rune(0x1780)])
	assert KhmerShaper{}.claims([rune(0x41), rune(0x17FF)])
	assert !KhmerShaper{}.claims([rune(0x1800)])
	assert MyanmarShaper{}.claims([rune(0x1000)])
	assert !MyanmarShaper{}.claims([rune(0x41)])
	assert IndicShaper{}.claims([rune(0x915)])
	assert IndicShaper{}.claims([rune(0x9B0)])
	assert !IndicShaper{}.claims([rune(0x41)])
	assert TibetanShaper{}.claims([rune(0xF00)])
	assert !TibetanShaper{}.claims([rune(0x41)])
}

fn test_shaper_for_content_dispatch() {
	khmer := shaper_for_content([rune(0x41), rune(0x1780)]) or {
		assert false, 'Khmer content not claimed'
		return
	}
	assert khmer.default_features()[0] == 'pref'
	// Khmer is asked first when a run holds several claimed blocks.
	assert shaper_test_claims_content([rune(0x1780), rune(0x1000)])
	assert shaper_test_claims_content([rune(0x1000)])
	assert shaper_test_claims_content([rune(0x915)])
	assert shaper_test_claims_content([rune(0xF00)])
	assert !shaper_test_claims_content([rune(0x41), rune(0x20)])
}

fn test_khmer_split_run() {
	s := KhmerShaper{}
	// SRA OE after a base splits into SRA E before the base plus the vowel.
	out, map_ := s.split_run([rune(0x179F), rune(0x17BE)])
	assert out == [rune(0x17C1), rune(0x179F), rune(0x17BE)]
	// Both halves report the base's index, the right part keeps the vowel's.
	assert map_ == [0, 0, 1]
}

fn test_khmer_split_run_two_vowels() {
	s := KhmerShaper{}
	out, map_ := s.split_run([rune(0x179F), rune(0x17BE), rune(0x17C4)])
	assert out == [rune(0x17C1), rune(0x17C1), rune(0x179F), rune(0x17BE), rune(0x17C4)]
	assert map_ == [0, 0, 0, 1, 2]
}

fn test_khmer_split_run_without_base_unchanged() {
	s := KhmerShaper{}
	out, map_ := s.split_run([rune(0x17BE)])
	assert out == [rune(0x17BE)]
	assert map_ == [0]
}

fn test_khmer_split_run_without_vowels_unchanged() {
	s := KhmerShaper{}
	out, map_ := s.split_run([rune(0x179F), rune(0x179A)])
	assert out == [rune(0x179F), rune(0x179A)]
	assert map_ == [0, 1]
	empty, empty_map := s.split_run([]rune{})
	assert empty.len == 0 && empty_map.len == 0
}

fn test_khmer_reorder_tail_preposes_coeng_ro() {
	s := KhmerShaper{}
	// COENG (17D2) + RO (179A) moves to the syllable front.
	out, map_ := s.reorder_tail([rune(0x179A), rune(0x17D2), rune(0x179A)], [0, 1, 2])
	assert out == [rune(0x17D2), rune(0x179A), rune(0x179A)]
	assert map_ == [1, 2, 0]
}

fn test_khmer_reorder_tail_multiple_pairs_keep_order() {
	s := KhmerShaper{}
	out, map_ := s.reorder_tail([rune(0x179A), rune(0x17D2), rune(0x179A), rune(0x179F), rune(0x17D2),
		rune(0x179A)], [0, 1, 2, 3, 4, 5])
	assert out == [rune(0x17D2), rune(0x179A), rune(0x17D2), rune(0x179A), rune(0x179A), rune(0x179F)]
	assert map_ == [1, 2, 4, 5, 0, 3]
}

fn test_khmer_reorder_tail_without_pair_unchanged() {
	s := KhmerShaper{}
	out, map_ := s.reorder_tail([rune(0x179A), rune(0x179F)], [0, 1])
	assert out == [rune(0x179A), rune(0x179F)]
	assert map_ == [0, 1]
	short, short_map := s.reorder_tail([rune(0x17D2)], [7])
	assert short == [rune(0x17D2)]
	assert short_map == [7]
}

fn test_myanmar_reorder_tail_preposes_base() {
	s := MyanmarShaper{}
	// NGA ASAT VIRAMA KA: the KA moves ahead of the kinzi trio.
	out, map_ := s.reorder_tail([rune(0x1004), rune(0x103A), rune(0x1039), rune(0x1000)],
		[0, 1, 2, 3])
	assert out == [rune(0x1000), rune(0x1004), rune(0x103A), rune(0x1039)]
	assert map_ == [3, 0, 1, 2]
}

fn test_myanmar_reorder_tail_ra_variant() {
	s := MyanmarShaper{}
	out, map_ := s.reorder_tail([rune(0x101B), rune(0x103A), rune(0x1039), rune(0x1000)],
		[0, 1, 2, 3])
	assert out == [rune(0x1000), rune(0x101B), rune(0x103A), rune(0x1039)]
	assert map_ == [3, 0, 1, 2]
}

fn test_myanmar_reorder_tail_unmatched() {
	s := MyanmarShaper{}
	// A fourth character that is not a consonant does not prepose.
	out, map_ := s.reorder_tail([rune(0x1004), rune(0x103A), rune(0x1039), rune(0x41)],
		[0, 1, 2, 3])
	assert out == [rune(0x1004), rune(0x103A), rune(0x1039), rune(0x41)]
	assert map_ == [0, 1, 2, 3]
	short, short_map := s.reorder_tail([rune(0x1004), rune(0x103A)], [0, 1])
	assert short == [rune(0x1004), rune(0x103A)]
	assert short_map == [0, 1]
}

fn test_indic_and_tibetan_pre_ccmp_empty() {
	// Neither script has a feature that must run before ccmp.
	assert IndicShaper{}.pre_ccmp_features(['x']).len == 0
	assert TibetanShaper{}.pre_ccmp_features(['x']).len == 0
}

fn test_identity_hooks() {
	// Myanmar, Indic and Tibetan have no split vowels and no tail reorder:
	// both hooks return the input and its identity map.
	m := MyanmarShaper{}
	m_out, m_map := m.split_run([rune(0x41), rune(0x42)])
	assert m_out == [rune(0x41), rune(0x42)] && m_map == [0, 1]
	m_out2, m_map2 := m.reorder_tail([rune(0x41), rune(0x42)], [0, 1])
	assert m_out2 == [rune(0x41), rune(0x42)] && m_map2 == [0, 1]

	i := IndicShaper{}
	i_out, i_map := i.split_run([rune(0x41), rune(0x42)])
	assert i_out == [rune(0x41), rune(0x42)] && i_map == [0, 1]
	i_out2, i_map2 := i.reorder_tail([rune(0x41), rune(0x42)], [0, 1])
	assert i_out2 == [rune(0x41), rune(0x42)] && i_map2 == [0, 1]

	t := TibetanShaper{}
	t_out, t_map := t.split_run([rune(0x41), rune(0x42)])
	assert t_out == [rune(0x41), rune(0x42)] && t_map == [0, 1]
	t_out2, t_map2 := t.reorder_tail([rune(0x41), rune(0x42)], [0, 1])
	assert t_out2 == [rune(0x41), rune(0x42)] && t_map2 == [0, 1]
}
