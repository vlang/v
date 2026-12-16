module builtin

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

fn test_map_full_rehash_replaces_existing_metas() {
	$if v3_backend ? {
		mut m := map[int]int{}
		for i in 0 .. 1000 {
			m[i] = i * 2
		}
		assert m.data.metas != unsafe { nil }
		// Exhaust the cached hash bits so the next expansion performs a full
		// rehash without invalidating the live table during reconstruction.
		m.data.cached_hashbits = 0
		m.data.expand()
		assert m.len == 1000
		for i in 0 .. 1000 {
			assert m[i] == i * 2
		}
		unsafe { m.free() }
	}
}

$if v3_backend ? {
	fn panic_during_map_rehash(_ voidptr) u64 {
		panic('rehash interrupted')
	}

	fn interrupt_map_expansion(mut values map[int]int, mut messages []string) {
		defer {
			if msg := recover() {
				messages << msg
			}
		}
		values.data.expand()
	}
}

fn test_failed_full_rehash_preserves_live_metadata() {
	$if v3_backend ? {
		mut values := map[int]int{}
		for i in 0 .. 32 {
			values[i] = i + 1
		}
		mut messages := []string{}
		hash_kind := values.data.hash_kind
		hash_fn := values.data.hash_fn
		values.data.hash_kind = 0
		values.data.hash_fn = panic_during_map_rehash
		values.data.cached_hashbits = 0
		interrupt_map_expansion(mut values, mut messages)
		values.data.hash_fn = hash_fn
		values.data.hash_kind = hash_kind
		assert messages == ['rehash interrupted']
		for i in 0 .. 32 {
			assert values[i] == i + 1
		}
	}
}

fn test_growing_rehash_with_live_metadata() {
	$if v3_backend ? {
		mut values := map[int]int{}
		for i in 0 .. 100 {
			values[i] = i + 1
		}
		assert values.data.metas != unsafe { nil }
		old_bytes := sizeof(u32) * (values.data.even_index + 2 + values.data.extra_metas)
		// expand() stages fresh storage. Exercise the existing-buffer path directly.
		values.data.even_index = ((values.data.even_index + 2) << 1) - 2
		new_bytes := sizeof(u32) * (values.data.even_index + 2 + values.data.extra_metas)
		assert old_bytes < new_bytes
		values.data.rehash(old_bytes)
		for i in 0 .. 100 {
			assert values[i] == i + 1
		}
	}
}
