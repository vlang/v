module lsh

fn test_lsh_index_rejects_bad_configuration() {
	if _ := new_lsh_index(16, 0) {
		assert false, 'bands=0 must be rejected'
	} else {
		assert err.msg().contains('bands')
	}
	if _ := new_lsh_index(0, 4) {
		assert false, 'num_perm=0 must be rejected'
	} else {
		assert err.msg().contains('num_perm')
	}
	if _ := new_lsh_index(10, 3) {
		assert false, 'non-divisible layout must be rejected'
	} else {
		assert err.msg().contains('divisible')
	}
}

fn test_lsh_index_rejects_mismatched_signature_length() {
	mut idx := new_lsh_index(16, 4)!
	if _ := idx.insert('bad', []u64{len: 3}) {
		assert false, 'short signature must be rejected on insert'
	} else {
		assert err.msg().contains('signature length')
	}
	if _ := idx.query([]u64{len: 15}, 0.0) {
		assert false, 'short signature must be rejected on query'
	} else {
		assert err.msg().contains('signature length')
	}
}

fn test_lsh_index_query_dedupes_and_filters_by_threshold() {
	mut idx := new_lsh_index(8, 2)!
	idx.insert('same', []u64{len: 8, init: 7})!
	idx.insert('partial', [u64(7), u64(7), u64(7), u64(7), u64(0), u64(0), u64(0), u64(0)])!
	idx.insert('far', []u64{len: 8, init: 1})!
	assert idx.len() == 3
	probe := []u64{len: 8, init: 7}
	all := idx.query(probe, 0.0)!
	mut ids := all.map(it.id)
	ids.sort()
	// 'same' collides in both bands but is reported once.
	assert ids == ['partial', 'same']
	strict := idx.query(probe, 1.0)!
	assert strict.len == 1
	assert strict[0].id == 'same'
	assert strict[0].score == 1.0
	empty := new_lsh_index(4, 2)!
	assert empty.query([]u64{len: 4}, 0.0)!.len == 0
}

fn test_banding_probability_edges() {
	assert banding_probability(0.5, 0, 5) == 0.0
	assert banding_probability(0.5, 5, 0) == 0.0
	assert banding_probability(-1.0, 10, 5) == 0.0
	assert banding_probability(2.0, 10, 5) == banding_probability(1.0, 10, 5)
	assert banding_probability(0.2, 10, 5) < banding_probability(0.8, 10, 5)
}

fn test_optimal_bands_edges() {
	if _, _ := optimal_bands(0, 0.5) {
		assert false, 'num_perm=0 must be rejected'
	} else {
		assert err.msg().contains('num_perm')
	}
	low_bands, low_rows := optimal_bands(64, 0.2)!
	high_bands, high_rows := optimal_bands(64, 0.9)!
	assert low_bands * low_rows == 64
	assert high_bands * high_rows == 64
	assert high_bands < low_bands
}

fn test_jaccard_estimate_edge_cases() {
	assert jaccard_estimate([u64(1)], []) == 0.0
	assert jaccard_estimate([u64(1), u64(2)], [u64(1)]) == 0.0
	empty_sig := []u64{len: 4, init: max_u64()}
	other_empty := []u64{len: 4, init: max_u64()}
	assert jaccard_estimate(empty_sig, other_empty) == 1.0
	assert jaccard_estimate(empty_sig, [u64(1), u64(2), u64(3), u64(4)]) == 0.0
}

fn test_jaccard_strings_dedupes_and_handles_empty() {
	assert jaccard_strings([], []) == 1.0
	assert jaccard_strings(['a', 'a'], ['a']) == 1.0
	assert jaccard_strings(['a', 'b'], ['c']) == 0.0
	assert jaccard_strings(['a', 'b'], ['b', 'c']) == 1.0 / 3.0
}

fn test_weighted_jaccard_edges() {
	assert weighted_jaccard([1.0], []) == 0.0
	assert weighted_jaccard([-1.0, 2.0], [1.0, 2.0]) == 2.0 / 3.0
	assert weighted_jaccard([0.0], [0.0]) == 1.0
}

fn test_cosine_similarity_edges() {
	assert cosine_similarity([], []) == 0.0
	assert cosine_similarity([1.0], []) == 0.0
	assert cosine_similarity([1.0, 0.0], [0.0, 1.0]) == 0.0
	assert cosine_similarity([1.0, 0.0], [-1.0, 0.0]) == -1.0
}

fn test_bbit_out_of_range_bits_leave_signature_unmodified() {
	sig := [u64(0xff), u64(0x01)]
	assert bbit_signature(sig, 0) == sig
	assert bbit_signature(sig, 64) == sig
	assert bbit_jaccard(sig, sig, 0) == 1.0
	assert bbit_jaccard(sig, sig, 64) == 1.0
}

fn test_bbit_jaccard_clamps_corrected_estimate() {
	// With one bit the false collision rate is 0.5, so p=0.5 corrects to 0.
	assert bbit_jaccard([u64(1), u64(0)], [u64(1), u64(1)], 1) == 0.0
	assert bbit_jaccard([u64(1), u64(0)], [u64(1), u64(0)], 1) == 1.0
}

fn test_one_permutation_signature_k_bounds() {
	hash_fn := fn (s string) u64 {
		return string_hash(s)
	}
	all := one_permutation_signature[string](['a', 'b', 'c'], MinHashConfig{ seed: 1 },
		hash_fn, 0)
	assert all.len == 3
	huge := one_permutation_signature[string](['a', 'b', 'c'], MinHashConfig{ seed: 1 },
		hash_fn, 99)
	assert huge == all
	dup := one_permutation_signature[string](['a', 'b'], MinHashConfig{ seed: 1 },
		fn (s string) u64 {
			return u64(5)
		}, 0)
	assert dup.len == 1
}

fn test_document_index_accessors_and_errors() {
	docs := ['alpha beta gamma', 'alpha beta delta']
	idx := new_document_index(docs, DocumentConfig{ num_perm: 32, bands: 8, seed: 5 })!
	assert idx.len() == 2
	assert idx.shingle_set(0)! == ['alpha', 'beta', 'gamma']
	assert idx.signature(0)!.len == 32
	assert idx.exact(0, 0)! == 1.0
	assert idx.estimate(0, 0)! == 1.0
	if _ := idx.signature(2) {
		assert false, 'signature must reject an out of range index'
	} else {
		assert err.msg().contains('out of range')
	}
	if _ := idx.shingle_set(-1) {
		assert false, 'shingle_set must reject an out of range index'
	} else {
		assert err.msg().contains('out of range')
	}
	if _ := idx.estimate(0, 2) {
		assert false, 'estimate must reject an out of range index'
	} else {
		assert err.msg().contains('out of range')
	}
	if _ := idx.exact(2, 0) {
		assert false, 'exact must reject an out of range index'
	} else {
		assert err.msg().contains('out of range')
	}
}

fn test_document_index_rejects_incompatible_layout() {
	if _ := new_document_index(['a'], DocumentConfig{ num_perm: 10, bands: 3 }) {
		assert false, 'num_perm must be divisible by bands'
	} else {
		assert err.msg().contains('divisible')
	}
}

fn test_document_index_candidates_and_similar() {
	docs := [
		'the quick brown fox',
		'the quick brown fox',
		'completely different words here',
	]
	idx := new_document_index(docs, DocumentConfig{ num_perm: 64, bands: 16, seed: 2 })!
	pairs := idx.candidates()
	mut has_01 := false
	for p in pairs {
		assert p.i < p.j
		if p.i == 0 && p.j == 1 {
			has_01 = true
		}
	}
	assert has_01, 'identical documents must be candidates'
	sim := idx.similar(0.5)
	assert sim.len >= 1
	assert sim[0].i == 0 && sim[0].j == 1
	for k in 1 .. sim.len {
		assert sim[k - 1].score >= sim[k].score
	}
	assert idx.similar(1.1).len == 0
}

fn test_euclidean_index_configuration_errors() {
	if _ := new_euclidean_index(0, 1.0, .l2, 1) {
		assert false, 'num_tables=0 must be rejected'
	} else {
		assert err.msg().contains('num_tables')
	}
	if _ := new_euclidean_index(2, 0.0, .l2, 1) {
		assert false, 'bucket_width=0 must be rejected'
	} else {
		assert err.msg().contains('bucket_width')
	}
}

fn test_euclidean_index_dedupes_ids_across_tables() {
	mut index := new_euclidean_index(4, 2.0, .l1, 7)!
	index.insert('only', [3.0, 4.0])
	res := index.query([3.0, 4.0])!
	assert res.len == 1
	assert res[0] == 'only'
	assert index.query([100.0, -50.0])!.len == 0
}

fn test_stable_hash_non_positive_width_is_zero() {
	assert stable_hash([1.0, 2.0], .l2, 1, 0.0) == 0
	assert stable_hash([1.0, 2.0], .l1, 1, -1.0) == 0
}

fn test_simhash_parameter_bounds() {
	v := [1.0, 2.0]
	assert simhash_with_projections(v, 1, 0, 512) == 0
	assert simhash_with_projections(v, 1, 65, 512) == 0
	assert simhash_with_projections(v, 1, 64, 0) == simhash(v, 1)
	assert simhash_similarity_bits(0xff, 0xf0, 0) == simhash_similarity(0xff, 0xf0)
	assert simhash_similarity_bits(0xff, 0xf0, 65) == simhash_similarity(0xff, 0xf0)
}

fn test_shingles_options() {
	assert shingles('A a', ShingleConfig{ lower: false }) == ['A', 'a']
	assert shingles('', ShingleConfig{}) == []
	assert char_shingles('abcdef', 0) == char_shingles('abcdef', 5)
	assert word_shingles('a1 _b') == ['a1', '_b']
}

fn test_floor_i64_preserves_large_buckets() {
	assert floor_i64(4294967296.25) == i64(4294967296)
	assert floor_i64(-4294967296.25) == i64(-4294967297)
	assert floor_i64(-4294967296.0) == i64(-4294967296)
}
