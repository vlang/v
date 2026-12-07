// Regression for the P0 `v_realloc` over-read in map metadata growth.
//
// Under -prealloc, `v_realloc` cannot know the old block size and copies the
// whole new size from the old block. `reserve_metas` used to call it when a
// rehash crossed a hashbit boundary, reading past the old `metas` buffer.
// This test grows a map large enough to force several full rehashes; it is a
// crash/ASAN regression on the -prealloc CI lane and a normal correctness
// test elsewhere.

fn grow_map_for_metas_rehash(count int) map[int]int {
	// No reserve(): incremental growth forces repeated metas reallocation,
	// including the full rehash path when cached hashbits run out.
	mut m := map[int]int{}
	for i in 0 .. count {
		m[i] = i * 2
	}
	return m
}

fn test_map_rehash_growth_under_prealloc_reads_only_old_metas() {
	count := 200_000
	m := grow_map_for_metas_rehash(count)
	assert m.len == count
	for i in 0 .. count {
		assert m[i] == i * 2
	}
	unsafe { m.free() }
}
