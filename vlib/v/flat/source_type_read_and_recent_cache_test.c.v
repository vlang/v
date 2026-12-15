module flat

import hash

fn test_source_type_read_cache_rechecks_ids_on_collision() {
	left_text := '&read_cache.Left'
	left := source_type_id(left_text)
	right_text := '[]read_cache.Right'
	right := source_type_id(right_text)
	left_entry := source_type_entry(source_type_table_load(), left)
	right_entry := source_type_entry(source_type_table_load(), right)
	slot := int(left & u32(source_type_read_cache_size - 1))
	// A fully published entry for another ID must never answer a colliding query.
	$if x32 {
		C.atomic_store_u32(voidptr(&g_source_type_read_entries[slot]), u32(voidptr(right_entry)))
	} $else {
		C.atomic_store_u64(voidptr(&g_source_type_read_entries[slot]), u64(voidptr(right_entry)))
	}
	assert source_type_name(left) == left_text
	assert source_type_shape(left) == left_entry.shape
	assert source_type_read_entry(left) == left_entry
	assert source_type_name(right) == right_text
	assert source_type_shape(right) == right_entry.shape
}

fn test_source_type_read_cache_preserves_empty_sentinels() {
	assert source_type_name(0) == ''
	assert source_type_shape(0) == unsafe { SourceTypeShape(0) }
}

fn test_source_type_read_cache_keeps_canonical_borrowed_spelling() {
	mut bytes := 'read_cache.Borrowed'.bytes()
	view := unsafe { tos(bytes.data, bytes.len) }
	id := source_type_id(view)
	assert source_type_name(id) == 'read_cache.Borrowed'
	shape := source_type_shape(id)
	bytes[0] = `R`
	changed := source_type_id(view)
	assert changed != id
	assert source_type_name(id) == 'read_cache.Borrowed'
	assert source_type_shape(id) == shape
	assert source_type_name(changed) == 'Read_cache.Borrowed'
}

fn test_source_type_read_cache_retains_entry_across_growth() {
	text := '[]read_cache.BeforeGrowth'
	id := source_type_id(text)
	assert source_type_name(id) == text
	entry := source_type_read_entry(id)
	table := source_type_table_load()
	shard := source_type_shard_of(u32(hash.sum64_string(text, 0)))
	source_type_shard_lock(shard)
	source_type_grow_index(table, shard)
	source_type_shard_unlock(shard)
	for i in 0 .. source_type_read_cache_size + 1 {
		source_type_id('read_cache.Growth_${i}')
	}
	assert source_type_name(id) == text
	assert source_type_shape(id) == entry.shape
	assert source_type_read_entry(id) == entry
}

fn cache_source_type_in_disposable_scope() u32 {
	$if prealloc {
		scope := unsafe { prealloc_scope_begin() }
		id := source_type_id('[]read_cache.Disposable'.clone())
		assert source_type_name(id) == '[]read_cache.Disposable'
		assert source_type_shape(id).has(.array_type)
		unsafe {
			prealloc_scope_leave(scope)
			prealloc_scope_free_after(scope)
			prealloc_thread_cleanup()
		}
		return id
	} $else {
		id := source_type_id('[]read_cache.Disposable'.clone())
		assert source_type_name(id) == '[]read_cache.Disposable'
		assert source_type_shape(id).has(.array_type)
		return id
	}
}

fn test_source_type_read_cache_outlives_publishing_worker_arena() {
	handle := spawn cache_source_type_in_disposable_scope()
	id := handle.wait()
	assert source_type_name(id) == '[]read_cache.Disposable'
	assert source_type_shape(id).has(.array_type)
}

fn test_source_type_recent_ids_do_not_retain_or_trust_borrowed_input_bytes() {
	mut bytes := 'recent_original'.bytes()
	view := unsafe { tos(bytes.data, bytes.len) }
	original := source_type_id(view)
	assert source_type_name(original) == 'recent_original'
	bytes[0] = `R`
	changed := source_type_id(view)
	assert changed != original
	assert source_type_name(changed) == 'Recent_original'
	bytes[0] = `r`
	assert source_type_id(view) == original
	assert source_type_id('') == 0
}

fn test_source_type_recent_id_collisions_recheck_the_owned_spelling() {
	text := 'recent_collision_left'
	left := source_type_id(text)
	right := source_type_id('recent_collision_rite')
	assert left != right
	// A valid owned entry for another spelling is a cache collision, never an answer.
	g_source_type_recent_entries[source_type_recent_slot(text)] = source_type_entry(source_type_table_load(), right)
	assert source_type_id(text) == left
	assert source_type_name(right) == 'recent_collision_rite'
}

fn test_source_type_recent_ids_accept_bounded_unaligned_views() {
	for length in 1 .. 81 {
		for offset in 0 .. 16 {
			mut bytes := []u8{len: offset + length, init: `a` + u8(index % 23)}
			view := unsafe { tos(&u8(bytes.data) + offset, length) }
			text := view.clone()
			id := source_type_id(view)
			assert source_type_name(id) == text
			assert source_type_id(text) == id
			bytes[offset + length - 1] = `Z`
			assert source_type_id(view) != id
			assert source_type_name(id) == text
		}
	}
}
