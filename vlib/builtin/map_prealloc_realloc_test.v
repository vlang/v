// Regression for the P0 `v_realloc` over-read in map metadata growth.
//
// Under -prealloc, `v_realloc` cannot know the old block size and copies the
// whole new size from the old block. `reserve_metas` used it when a rehash
// crossed a hashbit boundary, reading past the old `metas` buffer.

fn test_map_reserve_full_rehash_keeps_entries() {
	mut m := map[int]int{}
	for i in 0 .. 1000 {
		m[i] = i * 2
	}
	// Reserving this much crosses several cached-hash-bit generations, so the
	// metadata table is resized by a full rehash, not just a cached one.
	m.reserve(1_000_000)
	assert m.len == 1000
	for i in 0 .. 1000 {
		assert m[i] == i * 2
	}
	unsafe { m.free() }
}

fn test_map_full_rehash_resizes_existing_metas() {
	$if v3_backend ? {
		mut m := map[int]int{}
		for i in 0 .. 1000 {
			m[i] = i * 2
		}
		assert m.data.metas != unsafe { nil }
		// Exhaust the cached hash bits so the next expansion performs a full
		// rehash with a live metadata block, resizing it through reserve_metas.
		m.data.cached_hashbits = 0
		m.data.expand()
		assert m.len == 1000
		for i in 0 .. 1000 {
			assert m[i] == i * 2
		}
		unsafe { m.free() }
	}
}
