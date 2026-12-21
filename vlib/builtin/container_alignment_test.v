module builtin

fn test_array_alignment_does_not_overlap_retained_storage_flags() {
	for alignment in [uint(16), 32, 64, 128, 4096] {
		mut value := array{}
		value.set_data_alignment(alignment)
		value.mark_aligned_fixed_array_buffer()
		assert value.data_alignment() == alignment
		assert value.buffer_has_slices()
		value.set_data_alignment(64)
		assert value.data_alignment() == 64
		assert value.flags.has(array_flag_retained_aligned_fixed)
	}
}

fn test_aligned_array_header_initializes_retained_views() {
	mut value := __new_array_aligned(0, 4, int(sizeof(u64)), 64)
	assert uint(value.data) % 64 == 0
	assert !value.buffer_has_retained_fixed_views()
	assert !value.buffer_has_slices()
	unsafe { value.free() }
}

fn test_managed_array_alignment_does_not_depend_on_allocation_alignment() {
	assert sizeof(ArrayDataHeader) <= uint(array_data_header_size())
	assert sizeof(ArrayGrowLink) <= uint(array_grow_link_size()) || !array_grow_links_enabled()
	// Model allocators with weaker alignment by testing every possible low nibble.
	allocation := unsafe { malloc(128) }
	for offset in 0 .. 16 {
		raw := unsafe { allocation + offset }
		data := init_array_data(raw)
		assert uint(data) % 16 == 0
		// -autofree without a GC also reserves an ArrayGrowLink before the header.
		prefix := uint(array_data_header_size() + array_grow_link_size())
		assert uint(data) - uint(raw) >= prefix
		assert uint(data) - uint(raw) <= prefix + 15
		a := array{
			data:         data
			len:          1
			cap:          1
			element_size: 16
			flags:        .managed
		}
		header := unsafe { a.data_header() }
		assert header.allocation == raw
		assert !header.has_slices
	}
	unsafe { free(allocation) }
}

fn test_managed_array_header_survives_slice_offsets() {
	mut owner := []u64{len: 8, cap: 16, init: u64(index)}
	header := unsafe { owner.data_header() }
	allocation := header.allocation
	mut view := unsafe { owner[1..5] }
	assert view.offset == int(sizeof(u64))
	assert view.flags.has(.is_slice)
	assert unsafe { owner.data_header() } == header
	assert header.has_slices
	// Freeing a borrowed slice must leave its owner's allocation alive.
	unsafe { view.free() }
	assert owner[1] == 1
	view << u64(99)
	assert view.data != owner.data
	assert uint(view.data) % 16 == 0
	assert unsafe { view.data_header().allocation } != allocation
	assert view == [u64(1), 2, 3, 4, 99]
	assert owner[5] == 5
	unsafe {
		view.free()
		owner.free()
	}
}

fn test_managed_array_offset_and_noslices_growth_free_original_allocation() {
	mut values := []u64{len: 2, cap: 2, init: u64(index)}
	unsafe { values.flags.set(.noslices) }
	header := unsafe { values.data_header() }
	assert values.pop_left() == 0
	assert unsafe { values.data_header() } == header
	for n in 2 .. 128 {
		values << u64(n)
		assert uint(values.data) % 16 == 0
	}
	assert values[0] == 1
	assert values.last() == 127
	unsafe { values.free() }
	assert values.data == unsafe { nil }
	assert values.offset == 0
	assert values.len == 0
}

fn test_noscan_array_allocations_use_the_same_alignment_and_ownership() {
	$if gcboehm_opt ? {
		for initialized in [false, true] {
			data := if initialized {
				alloc_array_data_noscan(32)
			} else {
				alloc_array_data_noscan_uninit(32)
			}
			assert uint(data) % 16 == 0
			mut values := array{
				data:         data
				len:          2
				cap:          2
				element_size: 16
				flags:        .managed | .noscan_data
			}
			header := unsafe { values.data_header() }
			assert header.allocation != unsafe { nil }
			assert !header.has_slices
			values.ensure_cap_noscan(128)
			assert uint(values.data) % 16 == 0
			assert values.flags.has(.noscan_data)
			assert !values.buffer_has_slices()
			unsafe { values.free() }
		}
	}
}

@[aligned: 64]
struct AlignedCloneCell {
	value u64
}

fn clone_aligned_map_key(destination voidptr, source voidptr) {
	// The raw map callback copies the complete aligned key, including its padding.
	unsafe { vmemcpy(destination, source, int(sizeof(AlignedCloneCell))) }
}

fn assert_aligned_map_clone_storage(value &map) {
	assert value.data.key_values.key_alignment == 6
	assert value.data.key_values.value_alignment == 6
	if value.data.count == 0 {
		return
	}
	assert uint(value.data.key_values.keys) % 64 == 0
	assert uint(value.data.key_values.values) % 64 == 0
	keys := value.keys()
	values := value.values()
	assert keys.data_alignment() == 64
	assert values.data_alignment() == 64
	assert uint(keys.data) % 64 == 0
	assert uint(values.data) % 64 == 0
	for i in 0 .. keys.len {
		// Raw map exports have the same aligned element layout as the input cells.
		key := unsafe { &AlignedCloneCell(&u8(keys.data) + i * int(sizeof(AlignedCloneCell))) }
		item := unsafe { &AlignedCloneCell(&u8(values.data) + i * int(sizeof(AlignedCloneCell))) }
		assert uint(key) % 64 == 0
		assert uint(item) % 64 == 0
		assert key.value == u64(i + 1)
		assert item.value == key.value * 10
		zero := AlignedCloneCell{}
		stored := unsafe { &AlignedCloneCell(value.get(key, &zero)) }
		assert uint(stored) % 64 == 0
		assert stored.value == item.value
	}
	unsafe {
		keys.free()
		values.free()
	}
}

fn test_map_clones_preserve_key_and_value_alignment_in_every_storage_path() {
	assert sizeof(AlignedCloneCell) == 64
	for reservation in [u32(0), 256]! {
		mut original := new_map_aligned(int(sizeof(AlignedCloneCell)),
			int(sizeof(AlignedCloneCell)), map_hash_int_8, map_eq_int_8,
			clone_aligned_map_key, map_free_nop, 64, 64)
		original.reserve(reservation)
		mut empty := unsafe { original.clone() }
		assert_aligned_map_clone_storage(&empty)
		for n in 1 .. 4 {
			key := AlignedCloneCell{ value: u64(n) }
			item := AlignedCloneCell{ value: u64(n * 10) }
			original.set(&key, &item)
		}
		mut copied := unsafe { original.clone() }
		if reservation == 256 {
			assert original.data.even_index >= 128
			assert copied.data.even_index < original.data.even_index
		}
		assert_aligned_map_clone_storage(&copied)
		mut moved := original.move()
		assert_aligned_map_clone_storage(&moved)
		assert_aligned_map_clone_storage(&original)
		key := AlignedCloneCell{ value: 1 }
		item := AlignedCloneCell{ value: 10 }
		original.set(&key, &item)
		assert_aligned_map_clone_storage(&original)
		unsafe {
			empty.free()
			copied.free()
			moved.free()
			original.free()
		}
	}
}

fn test_sparse_typed_map_clone_keeps_aligned_values() {
	mut original := map[string]AlignedCloneCell{}
	original.reserve(256)
	original['only'] = AlignedCloneCell{ value: 42 }
	mut copied := original.clone()
	assert copied['only'].value == 42
	// Inspect each map element's address before any subsequent map mutation.
	first_address := unsafe { voidptr(&copied['only']) }
	assert uint(first_address) % 64 == 0
	values := copied.values()
	assert uint(values.data) % 64 == 0
	assert values[0].value == 42
	copied['next'] = AlignedCloneCell{ value: 99 }
	next_address := unsafe { voidptr(&copied['next']) }
	assert uint(next_address) % 64 == 0
	assert 'next' !in original
	unsafe {
		values.free()
		copied.free()
		original.free()
	}
}

fn test_memcpy_preserves_unaligned_spans_and_surrounding_bytes() {
	for size in 0 .. 66 {
		for src_offset in 0 .. 16 {
			for dst_offset in 0 .. 16 {
				source := []u8{len: size + src_offset, init: u8(index * 37 + 1)}
				mut target := []u8{len: size + dst_offset + 16, init: 0xa5}
				unsafe {
					dst := &u8(target.data) + dst_offset
					src := &u8(source.data) + src_offset
					assert vmemcpy(dst, src, size) == dst
				}
				for i, value in target {
					assert value == if i >= dst_offset && i < dst_offset + size {
						source[src_offset + i - dst_offset]
					} else {
						u8(0xa5)
					}
				}
			}
		}
	}
}

fn test_memmove_preserves_overlapping_spans_and_surrounding_bytes() {
	for size in 0 .. 66 {
		for src_offset in 0 .. 66 {
			for dst_offset in 0 .. 66 {
				mut target := []u8{len: 132, init: u8(index * 37 + 1)}
				original := target.clone()
				unsafe {
					dst := &u8(target.data) + dst_offset
					src := &u8(target.data) + src_offset
					assert vmemmove(dst, src, size) == dst
				}
				for i, value in target {
					assert value == if i >= dst_offset && i < dst_offset + size {
						original[src_offset + i - dst_offset]
					} else {
						original[i]
					}
				}
			}
		}
	}
}

fn test_platform_uint_preserves_unsigned_range() {
	assert sizeof(uint) == sizeof(int)
	assert sizeof(uint) == sizeof(voidptr)
	maximum := ~uint(0)
	assert maximum > uint(max_int)
	assert maximum >> (sizeof(uint) * 8 - 1) == 1
	assert maximum + uint(1) == 0
	$if x64 || arm64 {
		assert maximum.str() == '18446744073709551615'
		assert uint(1) << 40 == u64(1099511627776)
	} $else $if x32 || arm32 {
		assert maximum.str() == '4294967295'
	}
	mut values := map[uint]int{}
	values[maximum] = -1
	assert values[maximum] == -1
}

fn test_platform_uint_pointer_round_trip() {
	value := 42
	address := uint(&value)
	// Recover and dereference the pointer from its integer address.
	unsafe {
		assert &int(address) == &value
		assert *(&int(address)) == value
	}
}
