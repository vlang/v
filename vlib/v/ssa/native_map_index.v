module ssa

// The index stores dense key positions, so growing the key/value vectors keeps
// aliases and iteration order unchanged. A lookup indexes only new entries.
fn (mut b Builder) register_native_map_index_helpers() {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_state := b.m.type_store.get_ptr(b.map_state_type)
	if b.m.target.uses_native_ssa() && 'map_hash_string' in b.runtime_fn_ids {
		params := if b.map_string_in_registers() { [ptr_i8, b.i64_type] } else { [ptr_i8] }
		id := b.register_synthetic_function('v_map_string_hash', b.i64_type, params)
		b.generate_map_string_hash(id)
	}
	hash_id := b.register_synthetic_function('v_native_map_hash_key', b.i64_type,
		[ptr_state, ptr_i8])
	b.generate_native_map_hash_body(hash_id)
	index_id := b.register_synthetic_function('v_native_map_index', b.void_type, [ptr_state])
	b.generate_native_map_index_body(index_id)
}

// invalidate_native_map_index rebuilds the index of a map whose dense
// positions changed. Writers keep the index current so that lookups only read
// the map, like the C runtime's map and Go's runtime/map.go: other threads may
// look up a map concurrently once its writer is done with it.
fn (mut b Builder) invalidate_native_map_index(block BlockID, state ValueID) {
	indexed_len_ptr := b.map_state_field_ptr(block, state, 8)
	invalid := b.m.get_or_add_const(b.i64_type, '-1')
	b.block_instr2(.store, block, b.void_type, invalid, indexed_len_ptr)
	b.update_native_map_index(block, state)
}

// update_native_map_index indexes the entries a writer added since the last update.
fn (mut b Builder) update_native_map_index(block BlockID, state ValueID) {
	index_ref := b.m.add_value(.func_ref, b.void_type, 'v_native_map_index',
		b.fn_ids['v_native_map_index'])
	b.block_instr2(.call, block, b.void_type, index_ref, state)
}

fn (mut b Builder) native_map_key_hash(block BlockID, state ValueID, key ValueID) ValueID {
	ref := b.m.add_value(.func_ref, b.i64_type, 'v_native_map_hash_key',
		b.fn_ids['v_native_map_hash_key'])
	return b.block_instr3(.call, block, b.i64_type, ref, state, key)
}

// ARM64 can load both words directly into x0 and x1 with one LDP.
// Only the private helper uses this convention. Callbacks still take a key pointer.
fn (b &Builder) map_string_in_registers() bool {
	return b.m.target.arch == 'arm64' && b.m.struct_field_size(b.str_type, 1) == 8
}

// Use the production map_hash_bytes algorithm for native string maps.
// Both native targets can load unaligned words directly. The two end loads overlap on
// short keys but never read outside the string.
fn (mut b Builder) generate_map_string_hash(id int) {
	ptr := b.m.type_store.get_ptr(b.i8_type)
	entry := b.m.add_block(id, 'hash_entry')
	key_arg := b.func_add_argument(id, ptr, 'key')
	split := b.map_string_in_registers()
	data := if split {
		key_arg
	} else {
		b.block_instr1(.load, entry, ptr, b.block_struct_field_ptr(entry, key_arg, b.str_type, 0))
	}
	n := if split {
		b.func_add_argument(id, b.i64_type, 'length')
	} else {
		length := b.block_load_native_int(entry, b.block_struct_field_ptr(entry, key_arg, b.str_type, 1))
		b.block_instr1(.zext, entry, b.i64_type, length)
	}
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	four := b.m.get_or_add_const(b.i64_type, '4')
	eight := b.m.get_or_add_const(b.i64_type, '8')
	sixteen := b.m.get_or_add_const(b.i64_type, '16')
	k0 := b.m.get_or_add_const(b.i64_type, '3257665815644502181')
	k1 := b.m.get_or_add_const(b.i64_type, '10067880064238660809')
	k2 := b.m.get_or_add_const(b.i64_type, '5418857496715711651')
	seed := b.block_instr2(.xor, entry, b.i64_type, b.block_instr2(.mul, entry, b.i64_type, n, k2), k0)
	slot := b.m.type_store.get_ptr(b.i64_type)
	idx := b.block_instr0(.alloca, entry, slot)
	acc := b.block_instr0(.alloca, entry, slot)
	words := b.m.add_block(id, 'hash_words')
	medium := b.m.add_block(id, 'hash_medium')
	short := b.m.add_block(id, 'hash_short')
	halves := b.m.add_block(id, 'hash_halves')
	tiny := b.m.add_block(id, 'hash_tiny')
	bytes := b.m.add_block(id, 'hash_bytes')
	empty := b.m.add_block(id, 'hash_empty')
	long := b.m.add_block(id, 'hash_long')
	loop := b.m.add_block(id, 'hash_loop')
	tail := b.m.add_block(id, 'hash_tail')
	b.block_instr3(.br, entry, b.void_type, b.block_instr2(.ge, entry, b.i1_type, n, eight), ValueID(words), ValueID(short))
	fits := b.block_instr2(.le, words, b.i1_type, n, sixteen)
	b.block_instr3(.br, words, b.void_type, fits, ValueID(medium), ValueID(long))
	first_word := b.block_instr1(.load, medium, b.i64_type, data)
	end_offset := b.block_instr2(.sub, medium, b.i64_type, n, eight)
	last_word := b.block_instr1(.load, medium, b.i64_type, b.block_instr2(.add, medium, ptr, data, end_offset))
	b.block_instr1(.ret, medium, b.void_type, b.map_mix(medium, first_word, last_word, k1, seed))
	// Keys longer than 16 bytes always mix the first chunk. For 17..32
	// bytes, jump straight to the final chunk at length - 16.
	offset := b.block_instr2(.sub, long, b.i64_type, n, sixteen)
	initial := b.map_hash_chunk(long, data, eight, k1, seed)
	b.block_instr2(.store, long, b.void_type, initial, acc)
	b.block_instr2(.store, long, b.void_type, sixteen, idx)
	has_middle := b.block_instr2(.ugt, long, b.i1_type, offset, sixteen)
	b.block_instr3(.br, long, b.void_type, has_middle, ValueID(loop), ValueID(tail))
	i := b.block_instr1(.load, loop, b.i64_type, idx)
	pos := b.block_instr2(.add, loop, ptr, data, i)
	mixed := b.map_hash_chunk(loop, pos, eight, k1, b.block_instr1(.load, loop, b.i64_type, acc))
	b.block_instr2(.store, loop, b.void_type, mixed, acc)
	next := b.block_instr2(.add, loop, b.i64_type, i, sixteen)
	b.block_instr2(.store, loop, b.void_type, next, idx)
	more := b.block_instr2(.ult, loop, b.i1_type, next, offset)
	b.block_instr3(.br, loop, b.void_type, more, ValueID(loop), ValueID(tail))
	final := b.block_instr2(.add, tail, ptr, data, offset)
	hash := b.map_hash_chunk(tail, final, eight, k1, b.block_instr1(.load, tail, b.i64_type, acc))
	b.block_instr1(.ret, tail, b.void_type, hash)
	b.block_instr3(.br, short, b.void_type, b.block_instr2(.ge, short, b.i1_type, n, four), ValueID(halves), ValueID(tiny))
	a := b.block_instr1(.load, halves, b.u32_type, data)
	last_offset := b.block_instr2(.sub, halves, b.i64_type, n, four)
	z := b.block_instr1(.load, halves, b.u32_type, b.block_instr2(.add, halves, ptr, data, last_offset))
	first := b.block_instr1(.zext, halves, b.i64_type, a)
	last := b.block_instr1(.zext, halves, b.i64_type, z)
	b.block_instr1(.ret, halves, b.void_type, b.map_mix(halves, first, last, k1, seed))
	b.block_instr3(.br, tiny, b.void_type, b.block_instr2(.gt, tiny, b.i1_type, n, zero), ValueID(bytes), ValueID(empty))
	b.block_instr1(.ret, empty, b.void_type, b.wymix_inline(empty, k1, seed))
	mid := b.block_instr2(.lshr, bytes, b.i64_type, n, one)
	end := b.block_instr2(.sub, bytes, b.i64_type, n, one)
	mut packed := zero
	for byte_offset in [zero, mid, end] {
		addr := if byte_offset == zero {
			data
		} else {
			b.block_instr2(.add, bytes, ptr, data, byte_offset)
		}
		ch := b.block_instr1(.load, bytes, b.u8_type, addr)
		// Put the shift next to its consumer so ARM64 can use ORR with LSL.
		wide := b.block_instr1(.zext, bytes, b.i64_type, ch)
		shifted := b.block_instr2(.shl, bytes, b.i64_type, packed, eight)
		packed = b.block_instr2(.or_, bytes, b.i64_type, wide, shifted)
	}
	b.block_instr1(.ret, bytes, b.void_type, b.map_mix(bytes, packed, zero, k1, seed))
}

// A fixed field offset lets ARM64 load the two words as a pair.
fn (mut b Builder) map_hash_chunk(block BlockID, data ValueID, eight ValueID, k1 ValueID, seed ValueID) ValueID {
	first := b.block_instr1(.load, block, b.i64_type, data)
	end := b.block_instr2(.get_element_ptr, block, b.m.type_store.get_ptr(b.i64_type), data, eight)
	last := b.block_instr1(.load, block, b.i64_type, end)
	return b.map_mix(block, first, last, k1, seed)
}

fn (mut b Builder) map_mix(block BlockID, left ValueID, right ValueID, k1 ValueID, seed ValueID) ValueID {
	a := b.block_instr2(.xor, block, b.i64_type, left, k1)
	c := b.block_instr2(.xor, block, b.i64_type, right, seed)
	return b.wymix_inline(block, a, c)
}

fn (mut b Builder) map_string_hash(block BlockID, key ValueID) ValueID {
	ref := b.m.add_value(.func_ref, b.i64_type, 'v_map_string_hash', b.fn_ids['v_map_string_hash'])
	if b.map_string_in_registers() {
		ptr := b.m.type_store.get_ptr(b.i8_type)
		data := b.block_instr1(.load, block, ptr, b.block_struct_field_ptr(block, key, b.str_type, 0))
		length := b.block_load_native_int(block, b.block_struct_field_ptr(block, key, b.str_type, 1))
		return b.block_instr3(.call, block, b.i64_type, ref, data, length)
	}
	return b.block_instr2(.call, block, b.i64_type, ref, key)
}

fn (mut b Builder) generate_native_map_hash_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	entry := b.m.add_block(func_id, 'map_hash_entry')
	state := b.func_add_argument(func_id, b.m.type_store.get_ptr(b.map_state_type), 'state')
	key := b.func_add_argument(func_id, ptr_i8, 'key')
	hash_fn_ptr := b.map_state_field_ptr(entry, state, 9)
	hash_fn := b.block_instr1(.load, entry, b.i64_type, hash_fn_ptr)
	has_hash_fn := b.block_instr2(.ne, entry, b.i1_type, hash_fn,
		b.m.get_or_add_const(b.i64_type, '0'))
	custom := b.m.add_block(func_id, 'map_hash_custom')
	default := b.m.add_block(func_id, 'map_hash_default')
	b.block_instr3(.br, entry, b.void_type, has_hash_fn, ValueID(custom), ValueID(default))
	hash_fn_type := b.m.type_store.register(Type{
		kind:     .func_t
		params:   [ptr_i8]
		ret_type: b.i64_type
	})
	mut indirect := custom
	if b.m.target.uses_native_ssa() && 'map_hash_string' in b.runtime_fn_ids {
		standard := b.m.add_block(func_id, 'hash_standard_string')
		indirect = b.m.add_block(func_id, 'hash_indirect')
		fn_ref := b.m.add_value(.func_ref, b.i64_type, 'map_hash_string', b.runtime_fn_ids['map_hash_string'])
		builtin := b.block_instr2(.eq, custom, b.i1_type, hash_fn, fn_ref)
		b.block_instr3(.br, custom, b.void_type, builtin, ValueID(standard), ValueID(indirect))
		b.block_instr1(.ret, standard, b.void_type, b.map_string_hash(standard, key))
	}
	hash_callable := b.block_instr1(.bitcast, indirect, hash_fn_type, hash_fn)
	custom_hash := b.block_instr2(.call_indirect, indirect, b.i64_type, hash_callable, key)
	b.block_instr1(.ret, indirect, b.void_type, custom_hash)

	size := b.map_state_load_i64(default, state, 4)
	is_string := b.native_map_key_is_string(default, state, size)
	string_block := b.m.add_block(func_id, 'map_hash_string')
	mut bytes_block := b.m.add_block(func_id, 'map_hash_bytes')
	b.block_instr3(.br, default, b.void_type, is_string, ValueID(string_block),
		ValueID(bytes_block))
	ref := b.m.add_value(.func_ref, b.i64_type, 'wyhash', b.fn_ids['wyhash'])
	zero := b.m.get_or_add_const(b.i64_type, '0')
	secret := b.m.get_or_add_const(b.m.type_store.get_ptr(b.u64_type), '0')
	if b.m.target.uses_native_ssa() && 'map_hash_string' in b.runtime_fn_ids {
		b.block_instr1(.ret, string_block, b.void_type, b.map_string_hash(string_block, key))
	} else {
		string_ptr := b.block_instr1(.bitcast, string_block, b.m.type_store.get_ptr(b.str_type),
			key)
		data_ptr := b.block_struct_field_ptr(string_block, string_ptr, b.str_type, 0)
		len_ptr := b.block_struct_field_ptr(string_block, string_ptr, b.str_type, 1)
		data := b.block_instr1(.load, string_block, ptr_i8, data_ptr)
		len32 := b.block_load_native_int(string_block, len_ptr)
		len := b.block_instr1(.zext, string_block, b.i64_type, len32)
		string_hash := b.m.add_instr(.call, string_block, b.i64_type, [ref, data, len, zero, secret])
		b.block_instr1(.ret, string_block, b.void_type, string_hash)
	}
	if b.m.target.uses_native_ssa() {
		bytes_block = b.native_map_word_hashes(func_id, bytes_block, size, key, ValueID(0), BlockID(0))
	}
	bytes_hash := b.m.add_instr(.call, bytes_block, b.i64_type, [ref, key, size, zero, secret])
	b.block_instr1(.ret, bytes_block, b.void_type, bytes_hash)
}

// Without a callback, index construction and lookup must mix the same
// unaligned word. Return the block for all other byte widths.
fn (mut b Builder) native_map_word_hashes(func_id int, start BlockID, size ValueID, key ValueID, result ValueID, lookup BlockID) BlockID {
	mut bytes_block := start
	for width in [4, 8] {
		word := b.m.add_block(func_id, 'map_hash_word_${width}')
		next := b.m.add_block(func_id, 'map_hash_other_${width}')
		fits := b.block_instr2(.eq, bytes_block, b.i1_type, size, b.m.get_or_add_const(b.i64_type, width.str()))
		b.block_instr3(.br, bytes_block, b.void_type, fits, ValueID(word), ValueID(next))
		value := if width == 4 {
			b.block_instr1(.zext, word, b.i64_type, b.block_instr1(.load, word, b.u32_type, key))
		} else {
			b.block_instr1(.load, word, b.i64_type, key)
		}
		mixed := b.wymix_inline(word, value, b.m.get_or_add_const(b.i64_type, '10067880064238660809'))
		if result == 0 {
			b.block_instr1(.ret, word, b.void_type, mixed)
		} else {
			b.block_instr2(.store, word, b.void_type, mixed, result)
			b.block_instr1(.jmp, word, b.void_type, ValueID(lookup))
		}
		bytes_block = next
	}
	return bytes_block
}

// Move occupied slots without reading dense keys. The low hash word suffices
// for every power-of-two capacity needed by a signed 32-bit entry count.
fn (mut b Builder) grow_native_map_slots(id int, start BlockID, state ValueID, old ValueID,
	cap ValueID, indexed ValueID, slots ValueID, capacity ValueID, indexed_ptr ValueID) BlockID {
	scan := b.m.add_block(id, 'map_grow_scan')
	advance := b.m.add_block(id, 'map_grow_advance')
	place := b.m.add_block(id, 'map_grow_place')
	probe := b.m.add_block(id, 'map_grow_probe')
	next := b.m.add_block(id, 'map_grow_next')
	store := b.m.add_block(id, 'map_grow_store')
	done := b.m.add_block(id, 'map_grow_done')
	release := b.m.add_block(id, 'map_grow_release')
	ptr := b.m.type_store.get_ptr(b.i64_type)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	eight := b.m.get_or_add_const(b.i64_type, '8')
	cursor := b.block_instr0(.alloca, start, ptr)
	bucket := b.block_instr0(.alloca, start, ptr)
	b.block_instr2(.store, start, b.void_type, zero, cursor)
	mask := b.block_instr2(.sub, start, b.i64_type, capacity, one)
	// Invalidated positions and custom callbacks require the original rebuild.
	valid := b.block_instr2(.gt, start, b.i1_type, indexed, zero)
	callback := b.block_instr1(.load, start, b.i64_type, b.map_state_field_ptr(start, state, 9))
	mut builtin := b.block_instr2(.eq, start, b.i1_type, callback, zero)
	if hash_id := b.runtime_fn_ids['map_hash_string'] {
		ref := b.m.add_value(.func_ref, b.i64_type, 'map_hash_string', hash_id)
		standard := b.block_instr2(.eq, start, b.i1_type, callback, ref)
		builtin = b.block_instr2(.or_, start, b.i1_type, builtin, standard)
	}
	move := b.block_instr2(.and_, start, b.i1_type, valid, builtin)
	b.block_instr3(.br, start, b.void_type, move, ValueID(scan), ValueID(release))
	i := b.block_instr1(.load, scan, b.i64_type, cursor)
	offset := b.block_instr2(.mul, scan, b.i64_type, i, eight)
	word := b.block_instr1(.load, scan, b.i64_type, b.block_instr2(.add, scan, ptr, old, offset))
	empty := b.block_instr2(.eq, scan, b.i1_type, word, zero)
	b.block_instr3(.br, scan, b.void_type, empty, ValueID(advance), ValueID(place))
	initial := b.block_instr2(.and_, place, b.i64_type, word, mask)
	b.block_instr2(.store, place, b.void_type, initial, bucket)
	b.block_instr1(.jmp, place, b.void_type, ValueID(probe))
	slot := b.block_instr1(.load, probe, b.i64_type, bucket)
	pos := b.block_instr2(.mul, probe, b.i64_type, slot, eight)
	dest := b.block_instr2(.add, probe, ptr, slots, pos)
	current := b.block_instr1(.load, probe, b.i64_type, dest)
	free := b.block_instr2(.eq, probe, b.i1_type, current, zero)
	b.block_instr3(.br, probe, b.void_type, free, ValueID(store), ValueID(next))
	step := b.block_instr2(.add, next, b.i64_type, slot, one)
	b.block_instr2(.store, next, b.void_type, b.block_instr2(.and_, next, b.i64_type, step, mask), bucket)
	b.block_instr1(.jmp, next, b.void_type, ValueID(probe))
	b.block_instr2(.store, store, b.void_type, word, dest)
	b.block_instr1(.jmp, store, b.void_type, ValueID(advance))
	j := b.block_instr2(.add, advance, b.i64_type, i, one)
	b.block_instr2(.store, advance, b.void_type, j, cursor)
	more := b.block_instr2(.ult, advance, b.i1_type, j, cap)
	b.block_instr3(.br, advance, b.void_type, more, ValueID(scan), ValueID(done))
	b.block_instr2(.store, done, b.void_type, indexed, indexed_ptr)
	b.block_instr1(.jmp, done, b.void_type, ValueID(release))
	return release
}

// The dense length is a signed 32-bit field, so a zero-based position fits
// in bits 33..63. Set bit 32 to keep position zero distinct from an empty word
// even when the cached low hash word is zero.
fn (mut b Builder) native_map_slot(block BlockID, position ValueID, tag ValueID) ValueID {
	occupied := b.block_instr2(.or_, block, b.i64_type, tag, b.m.get_or_add_const(b.i64_type, '4294967296'))
	upper := b.block_instr2(.shl, block, b.i64_type, position, b.m.get_or_add_const(b.i64_type, '33'))
	return b.block_instr2(.or_, block, b.i64_type, occupied, upper)
}

fn (mut b Builder) generate_native_map_index_body(func_id int) {
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_i64 := b.m.type_store.get_ptr(b.i64_type)
	entry := b.m.add_block(func_id, 'map_index_entry')
	state := b.func_add_argument(func_id, b.m.type_store.get_ptr(b.map_state_type), 'state')
	keys_ptr := b.map_state_field_ptr(entry, state, 0)
	slots_ptr := b.map_state_field_ptr(entry, state, 6)
	cap_ptr := b.map_state_field_ptr(entry, state, 7)
	indexed_len_ptr := b.map_state_field_ptr(entry, state, 8)
	len := b.map_state_load_i64(entry, state, 3)
	cap := b.block_instr1(.load, entry, b.i64_type, cap_ptr)
	indexed_len := b.block_instr1(.load, entry, b.i64_type, indexed_len_ptr)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	two := b.m.get_or_add_const(b.i64_type, '2')
	eight := b.m.get_or_add_const(b.i64_type, '8')
	sixteen := b.m.get_or_add_const(b.i64_type, '16')
	capacity_needed := b.block_instr2(.mul, entry, b.i64_type, len, two)
	has_capacity := b.block_instr2(.ge, entry, b.i1_type, cap, capacity_needed)
	has_table := b.block_instr2(.gt, entry, b.i1_type, cap, zero)
	valid := b.block_instr2(.ge, entry, b.i1_type, indexed_len, zero)
	sized := b.block_instr2(.and_, entry, b.i1_type, has_table, has_capacity)
	reuse := b.block_instr2(.and_, entry, b.i1_type, sized, valid)
	capacity_slot := b.block_instr0(.alloca, entry, ptr_i64)
	i_slot := b.block_instr0(.alloca, entry, ptr_i64)
	slot_slot := b.block_instr0(.alloca, entry, ptr_i64)
	rebuild := b.m.add_block(func_id, 'map_index_rebuild')
	capacity_loop := b.m.add_block(func_id, 'map_index_capacity_loop')
	capacity_grow := b.m.add_block(func_id, 'map_index_capacity_grow')
	allocate := b.m.add_block(func_id, 'map_index_allocate')
	prepare := b.m.add_block(func_id, 'map_index_prepare')
	loop := b.m.add_block(func_id, 'map_index_loop')
	body := b.m.add_block(func_id, 'map_index_body')
	probe := b.m.add_block(func_id, 'map_index_probe')
	probe_next := b.m.add_block(func_id, 'map_index_probe_next')
	store := b.m.add_block(func_id, 'map_index_store')
	finish := b.m.add_block(func_id, 'map_index_finish')
	b.block_instr3(.br, entry, b.void_type, reuse, ValueID(prepare), ValueID(rebuild))
	b.block_instr2(.store, rebuild, b.void_type, sixteen, capacity_slot)
	b.block_instr1(.jmp, rebuild, b.void_type, ValueID(capacity_loop))
	candidate := b.block_instr1(.load, capacity_loop, b.i64_type, capacity_slot)
	fits := b.block_instr2(.ge, capacity_loop, b.i1_type, candidate, capacity_needed)
	b.block_instr3(.br, capacity_loop, b.void_type, fits, ValueID(allocate),
		ValueID(capacity_grow))
	doubled := b.block_instr2(.mul, capacity_grow, b.i64_type, candidate, two)
	b.block_instr2(.store, capacity_grow, b.void_type, doubled, capacity_slot)
	b.block_instr1(.jmp, capacity_grow, b.void_type, ValueID(capacity_loop))
	calloc_ref := b.m.add_value(.func_ref, ptr_i8, 'calloc', b.fn_ids['calloc'])
	new_slots := b.block_instr3(.call, allocate, ptr_i8, calloc_ref, candidate, eight)
	old_slots := b.block_instr1(.load, allocate, ptr_i8, slots_ptr)
	b.block_instr2(.store, allocate, b.void_type, zero, indexed_len_ptr)
	release := if b.m.target.uses_native_ssa() {
		b.grow_native_map_slots(func_id, allocate, state, old_slots, cap, indexed_len, new_slots,
			candidate, indexed_len_ptr)
	} else {
		allocate
	}
	free_ref := b.m.add_value(.func_ref, b.void_type, 'free', b.fn_ids['free'])
	b.block_instr2(.call, release, b.void_type, free_ref, old_slots)
	b.block_instr2(.store, release, b.void_type, new_slots, slots_ptr)
	b.block_instr2(.store, release, b.void_type, candidate, cap_ptr)
	b.block_instr1(.jmp, release, b.void_type, ValueID(prepare))
	first := b.block_instr1(.load, prepare, b.i64_type, indexed_len_ptr)
	current_cap := b.block_instr1(.load, prepare, b.i64_type, cap_ptr)
	mask := b.block_instr2(.sub, prepare, b.i64_type, current_cap, one)
	slots := b.block_instr1(.load, prepare, ptr_i8, slots_ptr)
	keys := b.block_instr1(.load, prepare, ptr_i8, keys_ptr)
	key_size := b.map_state_load_i64(prepare, state, 4)
	b.block_instr2(.store, prepare, b.void_type, first, i_slot)
	b.block_instr1(.jmp, prepare, b.void_type, ValueID(loop))
	i := b.block_instr1(.load, loop, b.i64_type, i_slot)
	more := b.block_instr2(.lt, loop, b.i1_type, i, len)
	b.block_instr3(.br, loop, b.void_type, more, ValueID(body), ValueID(finish))
	key_offset := b.block_instr2(.mul, body, b.i64_type, i, key_size)
	key := b.block_instr2(.add, body, ptr_i8, keys, key_offset)
	hash := b.native_map_key_hash(body, state, key)
	initial_slot := b.block_instr2(.and_, body, b.i64_type, hash, mask)
	b.block_instr2(.store, body, b.void_type, initial_slot, slot_slot)
	b.block_instr1(.jmp, body, b.void_type, ValueID(probe))
	slot := b.block_instr1(.load, probe, b.i64_type, slot_slot)
	slot_offset := b.block_instr2(.mul, probe, b.i64_type, slot, eight)
	slot_ptr := b.block_instr2(.add, probe, ptr_i64, slots, slot_offset)
	position := b.block_instr1(.load, probe, b.i64_type, slot_ptr)
	empty := b.block_instr2(.eq, probe, b.i1_type, position, zero)
	b.block_instr3(.br, probe, b.void_type, empty, ValueID(store), ValueID(probe_next))
	advanced := b.block_instr2(.add, probe_next, b.i64_type, slot, one)
	next_slot := b.block_instr2(.and_, probe_next, b.i64_type, advanced, mask)
	b.block_instr2(.store, probe_next, b.void_type, next_slot, slot_slot)
	b.block_instr1(.jmp, probe_next, b.void_type, ValueID(probe))
	next_index := b.block_instr2(.add, store, b.i64_type, i, one)
	entry_word := if b.m.target.uses_native_ssa() {
		tag := b.block_instr2(.and_, store, b.i64_type, hash, b.m.get_or_add_const(b.i64_type, '4294967295'))
		b.native_map_slot(store, i, tag)
	} else {
		next_index
	}
	b.block_instr2(.store, store, b.void_type, entry_word, slot_ptr)
	b.block_instr2(.store, store, b.void_type, next_index, i_slot)
	b.block_instr1(.jmp, store, b.void_type, ValueID(loop))
	b.block_instr2(.store, finish, b.void_type, len, indexed_len_ptr)
	b.block_instr0(.ret, finish, b.void_type)
}

// compare_map_strings compares short keys with up to two unaligned loads
// per string. The first and last words may overlap but never cross either end.
fn (mut b Builder) compare_map_strings(id int, entry BlockID, left ValueID, right ValueID,
	found BlockID, next BlockID) {
	ptr := b.m.type_store.get_ptr(b.i8_type)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	lhs := b.block_instr1(.load, entry, ptr, b.block_struct_field_ptr(entry, left, b.str_type, 0))
	length := b.block_load_native_int(entry, b.block_struct_field_ptr(entry, left, b.str_type, 1))
	rhs := b.block_instr1(.load, entry, ptr, b.block_struct_field_ptr(entry, right, b.str_type, 0))
	right_len := b.block_load_native_int(entry, b.block_struct_field_ptr(entry, right, b.str_type, 1))
	check := b.m.add_block(id, 'map_string_check')
	same_len := b.block_instr2(.eq, entry, b.i1_type, length, right_len)
	b.block_instr3(.br, entry, b.void_type, same_len, ValueID(check), ValueID(next))
	same_data := b.block_instr2(.eq, check, b.i1_type, lhs, rhs)
	short := b.m.add_block(id, 'map_string_short')
	b.block_instr3(.br, check, b.void_type, same_data, ValueID(found), ValueID(short))
	// Only keys of at least eight bytes need the upper bound for inline comparison.
	dispatch := b.m.add_block(id, 'map_string_dispatch')
	wide := b.m.add_block(id, 'map_string_word_8')
	mut small := short
	for width in [8, 4, 2] {
		word := if width == 8 { wide } else { b.m.add_block(id, 'map_string_word_${width}') }
		shorter := b.m.add_block(id, 'map_string_shorter_${width}')
		size := b.m.get_or_add_const(b.i64_type, width.str())
		too_short := b.block_instr2(.ult, small, b.i1_type, length, size)
		full := if width == 8 { dispatch } else { word }
		b.block_instr3(.br, small, b.void_type, too_short, ValueID(shorter), ValueID(full))
		typ := if width == 8 {
			b.i64_type
		} else if width == 4 {
			b.u32_type
		} else {
			b.u16_type
		}
		offset := b.block_instr2(.sub, word, b.i64_type, length, size)
		first_left := b.block_instr1(.load, word, typ, lhs)
		first_right := b.block_instr1(.load, word, typ, rhs)
		last_left := b.block_instr1(.load, word, typ, b.block_instr2(.add, word, ptr, lhs, offset))
		last_right := b.block_instr1(.load, word, typ, b.block_instr2(.add, word, ptr, rhs, offset))
		first := b.block_instr2(.xor, word, typ, first_left, first_right)
		last := b.block_instr2(.xor, word, typ, last_left, last_right)
		diff := b.block_instr2(.or_, word, typ, first, last)
		same := b.block_instr2(.eq, word, b.i1_type, diff, b.m.get_or_add_const(typ, '0'))
		b.block_instr3(.br, word, b.void_type, same, ValueID(found), ValueID(next))
		small = shorter
	}
	// Only zero or one byte remains. Never dereference an empty key.
	single := b.m.add_block(id, 'map_string_byte')
	empty := b.block_instr2(.eq, small, b.i1_type, length, zero)
	b.block_instr3(.br, small, b.void_type, empty, ValueID(found), ValueID(single))
	byte_left := b.block_instr1(.load, single, b.u8_type, lhs)
	byte_right := b.block_instr1(.load, single, b.u8_type, rhs)
	same_byte := b.block_instr2(.eq, single, b.i1_type, byte_left, byte_right)
	b.block_instr3(.br, single, b.void_type, same_byte, ValueID(found), ValueID(next))
	// Place the fallback last to keep the short-key operands out of saved registers.
	long := b.m.add_block(id, 'map_string_long')
	large := b.block_instr2(.ugt, dispatch, b.i1_type, length, b.m.get_or_add_const(b.i64_type, '16'))
	b.block_instr3(.br, dispatch, b.void_type, large, ValueID(long), ValueID(wide))
	ref := b.m.add_value(.func_ref, b.i64_type, 'memcmp', b.fn_ids['memcmp'])
	result := b.block_instr4(.call, long, b.i64_type, ref, lhs, rhs, length)
	match_long := b.block_instr2(.eq, long, b.i1_type, result, zero)
	b.block_instr3(.br, long, b.void_type, match_long, ValueID(found), ValueID(next))
}

enum NativeMapLookup {
	index
	exists
	insert
	get
	get_check
}

// A single dense slot can be compared without hashing. Keep the indexed
// path for callbacks and tombstones, even when the live count is one.
fn (mut b Builder) native_map_single_lookup(id int, mode NativeMapLookup, start BlockID,
	state ValueID, key ValueID, prepare BlockID, missing BlockID) {
	ptr := b.m.type_store.get_ptr(b.i8_type)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	compare := b.m.add_block(id, 'map_single_compare')
	bytes := b.m.add_block(id, 'map_single_bytes')
	strings := b.m.add_block(id, 'map_single_strings')
	hit := b.m.add_block(id, 'map_single_hit')
	hash := b.block_instr1(.load, start, b.i64_type, b.map_state_field_ptr(start, state, 9))
	eq := b.block_instr1(.load, start, b.i64_type, b.map_state_field_ptr(start, state, 10))
	callbacks := b.block_instr2(.or_, start, b.i64_type, hash, eq)
	deletes := b.block_instr1(.load, start, b.u32_type, b.map_dense_field_ptr(start, state, 4))
	flags := b.block_instr2(.or_, start, b.i64_type, callbacks, b.block_instr1(.zext, start,
		b.i64_type, deletes))
	indexed := b.block_instr2(.ne, start, b.i1_type, flags, zero)
	b.block_instr3(.br, start, b.void_type, indexed, ValueID(prepare), ValueID(compare))
	stored := b.block_instr1(.load, compare, ptr, b.map_state_field_ptr(compare, state, 0))
	flag := b.block_instr1(.load, compare, b.i8_type, b.map_has_string_keys_ptr(compare, state))
	is_string := b.block_instr2(.ne, compare, b.i1_type, flag, b.m.get_or_add_const(b.i8_type, '0'))
	b.block_instr3(.br, compare, b.void_type, is_string, ValueID(strings), ValueID(bytes))
	size := b.map_state_load_i64(bytes, state, 4)
	ref := b.m.add_value(.func_ref, b.i64_type, 'memcmp', b.fn_ids['memcmp'])
	diff := b.block_instr4(.call, bytes, b.i64_type, ref, stored, key, size)
	equal := b.block_instr2(.eq, bytes, b.i1_type, diff, zero)
	b.block_instr3(.br, bytes, b.void_type, equal, ValueID(hit), ValueID(missing))
	b.compare_map_strings(id, strings, stored, key, hit, missing)
	value := if mode == .exists {
		b.m.get_or_add_const(b.i1_type, '1')
	} else {
		b.block_instr1(.load, hit, ptr, b.map_state_field_ptr(hit, state, 1))
	}
	b.block_instr1(.ret, hit, b.void_type, value)
}

fn (mut b Builder) generate_native_map_find_body(func_id int, mode NativeMapLookup) {
	inserting := mode == .insert
	ptr_i8 := b.m.type_store.get_ptr(b.i8_type)
	ptr_i64 := b.m.type_store.get_ptr(b.i64_type)
	ptr_map := b.m.type_store.get_ptr(b.map_type)
	entry := b.m.add_block(func_id, 'map_find_entry')
	map_ptr := b.func_add_argument(func_id, ptr_map, 'map')
	key := b.func_add_argument(func_id, ptr_i8, 'key')
	fallback := if mode == .get {
		b.func_add_argument(func_id, ptr_i8, 'zero')
	} else {
		b.m.get_or_add_const(ptr_i8, '0')
	}
	tag_out := if inserting { b.func_add_argument(func_id, ptr_i64, 'tag') } else { ValueID(0) }
	slot_slot := b.block_instr0(.alloca, entry, ptr_i64)
	zero := b.m.get_or_add_const(b.i64_type, '0')
	one := b.m.get_or_add_const(b.i64_type, '1')
	eight := b.m.get_or_add_const(b.i64_type, '8')
	nil_map := b.m.get_or_add_const(ptr_map, '0')
	has_map := b.block_instr2(.ne, entry, b.i1_type, map_ptr, nil_map)
	check_state := b.m.add_block(func_id, 'map_find_state')
	check_len := b.m.add_block(func_id, 'map_find_len')
	prepare := b.m.add_block(func_id, 'map_find_prepare')
	tagged := b.m.target.uses_native_ssa()
	direct_hash := tagged && 'map_hash_string' in b.runtime_fn_ids
	direct_eq := tagged && 'map_eq_string' in b.runtime_fn_ids
	dispatch := b.m.add_block(func_id, 'map_find_dispatch')
	// Keep the hash callback live only through dispatch, before probing.
	check_hash := if direct_hash { b.m.add_block(func_id, 'map_find_check_hash') } else { dispatch }
	custom := if direct_hash { b.m.add_block(func_id, 'map_find_hash_custom') } else { dispatch }
	hash_string := if direct_hash {
		b.m.add_block(func_id, 'map_find_hash_string')
	} else {
		dispatch
	}
	lookup := if direct_hash { b.m.add_block(func_id, 'map_find_lookup') } else { dispatch }
	probe := b.m.add_block(func_id, 'map_find_probe')
	check := b.m.add_block(func_id, 'map_find_check')
	compare := if tagged { b.m.add_block(func_id, 'map_find_compare') } else { check }
	compare_live := b.m.add_block(func_id, 'map_find_compare_live')
	found := b.m.add_block(func_id, 'map_find_found')
	missing := b.m.add_block(func_id, 'map_find_missing')
	next := b.m.add_block(func_id, 'map_find_next')
	tombstone_check := b.m.add_block(func_id, 'map_find_tombstone')
	callback := if direct_eq { b.m.add_block(func_id, 'map_find_callback') } else { compare_live }
	custom_compare := b.m.add_block(func_id, 'map_find_custom_compare')
	typed_compare := b.m.add_block(func_id, 'map_find_typed_compare')
	mut bytes_compare := b.m.add_block(func_id, 'map_find_bytes')
	result := if direct_hash { b.block_instr0(.alloca, entry, ptr_i64) } else { ValueID(0) }
	b.block_instr3(.br, entry, b.void_type, has_map, ValueID(check_state), ValueID(missing))
	state := b.map_state_ptr(check_state, map_ptr)
	nil_state := b.m.get_or_add_const(b.m.type_store.get_ptr(b.map_state_type), '0')
	has_state := b.block_instr2(.ne, check_state, b.i1_type, state, nil_state)
	b.block_instr3(.br, check_state, b.void_type, has_state, ValueID(check_len),
		ValueID(missing))
	len := b.map_state_load_i64(check_len, state, 3)
	if b.m.target.arch == 'arm64' && tagged && mode in [.exists, .get, .get_check]
		&& b.m.struct_field_size(b.str_type, 1) == 8 {
		small := b.m.add_block(func_id, 'map_find_small')
		single := b.m.add_block(func_id, 'map_find_single')
		tiny := b.block_instr2(.ule, check_len, b.i1_type, len, one)
		b.block_instr3(.br, check_len, b.void_type, tiny, ValueID(small), ValueID(prepare))
		empty := b.block_instr2(.eq, small, b.i1_type, len, zero)
		b.block_instr3(.br, small, b.void_type, empty, ValueID(missing), ValueID(single))
		b.native_map_single_lookup(func_id, mode, single, state, key, prepare, missing)
	} else {
		has_entries := b.block_instr2(.ne, check_len, b.i1_type, len, zero)
		b.block_instr3(.br, check_len, b.void_type, has_entries, ValueID(prepare), ValueID(missing))
	}
	// Writers keep the index current, so a lookup normally does not write. Maps
	// filled by a path that does not index them are indexed here, on first use.
	indexed_len := b.block_instr1(.load, prepare, b.i64_type, b.map_state_field_ptr(prepare,
		state, 8))
	stale := b.block_instr2(.ne, prepare, b.i1_type, indexed_len, len)
	reindex := b.m.add_block(func_id, 'map_find_reindex')
	b.block_instr3(.br, prepare, b.void_type, stale, ValueID(reindex), ValueID(dispatch))
	b.update_native_map_index(reindex, state)
	b.block_instr1(.jmp, reindex, b.void_type, ValueID(dispatch))

	// Give the inliner a direct edge for the builtin string hasher.
	mut hash := ValueID(0)
	if direct_hash {
		// Avoid materializing the builtin address for callback-free maps.
		default := b.m.add_block(func_id, 'map_find_hash_default')
		hash_fn := b.block_instr1(.load, dispatch, b.i64_type, b.map_state_field_ptr(dispatch, state, 9))
		has_hash := b.block_instr2(.ne, dispatch, b.i1_type, hash_fn, zero)
		b.block_instr3(.br, dispatch, b.void_type, has_hash, ValueID(check_hash), ValueID(default))
		ref := b.m.add_value(.func_ref, b.i64_type, 'map_hash_string', b.runtime_fn_ids['map_hash_string'])
		builtin := b.block_instr2(.eq, check_hash, b.i1_type, hash_fn, ref)
		b.block_instr3(.br, check_hash, b.void_type, builtin, ValueID(hash_string), ValueID(custom))
		value := b.map_string_hash(hash_string, key)
		b.block_instr2(.store, hash_string, b.void_type, value, result)
		b.block_instr1(.jmp, hash_string, b.void_type, ValueID(lookup))
		hash_type := b.m.type_store.register(Type{
			kind:     .func_t
			params:   [ptr_i8]
			ret_type: b.i64_type
		})
		callable := b.block_instr1(.bitcast, custom, hash_type, hash_fn)
		custom_hash := b.block_instr2(.call_indirect, custom, b.i64_type, callable, key)
		b.block_instr2(.store, custom, b.void_type, custom_hash, result)
		b.block_instr1(.jmp, custom, b.void_type, ValueID(lookup))
		// The callback is known to be null. Share the direct string path
		// and avoid another dispatch through the generic hasher for word keys.
		byte_keys := b.m.add_block(func_id, 'map_find_hash_bytes')
		// The native map stores the string-key flag independently of the key size.
		// Only load the size when dispatching a byte key by width.
		flag := b.block_instr1(.load, default, b.i8_type, b.map_has_string_keys_ptr(default, state))
		// Keep the string hash and the start of the probe on the fallthrough path.
		byte_key := b.block_instr2(.eq, default, b.i1_type, flag, b.m.get_or_add_const(b.i8_type, '0'))
		b.block_instr3(.br, default, b.void_type, byte_key, ValueID(byte_keys), ValueID(hash_string))
		size := b.map_state_load_i64(byte_keys, state, 4)
		generic := b.native_map_word_hashes(func_id, byte_keys, size, key, result, lookup)
		other := b.native_map_key_hash(generic, state, key)
		b.block_instr2(.store, generic, b.void_type, other, result)
		b.block_instr1(.jmp, generic, b.void_type, ValueID(lookup))
		hash = b.block_instr1(.load, lookup, b.i64_type, result)
	} else {
		hash = b.native_map_key_hash(lookup, state, key)
	}
	// Reload the table pointer on collisions in two-argument probes
	// that retain a dense position. This frees a saved register pair.
	table := if tagged && mode in [.index, .get_check] { probe } else { lookup }
	slots_ptr := b.map_state_field_ptr(table, state, 6)
	cap_ptr := b.map_state_field_ptr(lookup, state, 7)
	slots := b.block_instr1(.load, table, ptr_i8, slots_ptr)
	cap := b.block_instr1(.load, lookup, b.i64_type, cap_ptr)
	mask := b.block_instr2(.sub, lookup, b.i64_type, cap, one)
	initial_slot := b.block_instr2(.and_, lookup, b.i64_type, hash, mask)
	b.block_instr2(.store, lookup, b.void_type, initial_slot, slot_slot)
	b.block_instr1(.jmp, lookup, b.void_type, ValueID(probe))
	slot := b.block_instr1(.load, probe, b.i64_type, slot_slot)
	slot_offset := b.block_instr2(.mul, probe, b.i64_type, slot, eight)
	slot_ptr := b.block_instr2(.add, probe, ptr_i64, slots, slot_offset)
	encoded_position := b.block_instr1(.load, probe, b.i64_type, slot_ptr)
	occupied := b.block_instr2(.ne, probe, b.i1_type, encoded_position, zero)
	// Only the setter can reuse a vacant slot. Its private probe returns
	// -2-slot and the hash tag, leaving -1 for the normal indexing path.
	vacant := if inserting { b.m.add_block(func_id, 'map_insert_vacant') } else { missing }
	b.block_instr3(.br, probe, b.void_type, occupied, ValueID(check), ValueID(vacant))
	if inserting {
		hint := b.m.add_block(func_id, 'map_insert_hint')
		// Preserve the second hash call for custom callbacks. The builtin
		// string hash is unchanged by cloning the key into dense storage.
		callback_fn := b.block_instr1(.load, vacant, b.i64_type, b.map_state_field_ptr(vacant, state, 9))
		mut reusable := b.block_instr2(.eq, vacant, b.i1_type, callback_fn, zero)
		if direct_hash {
			ref := b.m.add_value(.func_ref, b.i64_type, 'map_hash_string', b.runtime_fn_ids['map_hash_string'])
			standard := b.block_instr2(.eq, vacant, b.i1_type, callback_fn, ref)
			reusable = b.block_instr2(.or_, vacant, b.i1_type, reusable, standard)
		}
		// At half capacity the append needs a new table.
		twice := b.block_instr2(.add, vacant, b.i64_type, len, len)
		room := b.block_instr2(.lt, vacant, b.i1_type, twice, cap)
		can_reuse := b.block_instr2(.and_, vacant, b.i1_type, reusable, room)
		b.block_instr3(.br, vacant, b.void_type, can_reuse, ValueID(hint), ValueID(missing))
		tag := b.block_instr2(.and_, hint, b.i64_type, hash, b.m.get_or_add_const(b.i64_type, '4294967295'))
		b.block_instr2(.store, hint, b.void_type, tag, tag_out)
		code := b.block_instr2(.sub, hint, b.i64_type, b.m.get_or_add_const(b.i64_type, '-2'), slot)
		b.block_instr1(.ret, hint, b.void_type, code)
	}
	position := if tagged {
		// Compare the low 32-bit hash tags without masking both operands.
		diff := b.block_instr2(.xor, check, b.i64_type, hash, encoded_position)
		tag_diff := b.block_instr2(.and_, check, b.i64_type, diff, b.m.get_or_add_const(b.i64_type, '4294967295'))
		matches := b.block_instr2(.eq, check, b.i1_type, tag_diff, zero)
		b.block_instr3(.br, check, b.void_type, matches, ValueID(compare), ValueID(next))
		b.block_instr2(.lshr, compare, b.i64_type, encoded_position, b.m.get_or_add_const(b.i64_type, '33'))
	} else {
		b.block_instr2(.sub, compare, b.i64_type, encoded_position, one)
	}
	deletes_ptr := b.map_dense_field_ptr(compare, state, 4)
	deletes := b.block_instr1(.load, compare, b.u32_type, deletes_ptr)
	has_deletes := b.block_instr2(.ne, compare, b.i1_type, deletes,
		b.m.get_or_add_const(b.u32_type, '0'))
	b.block_instr3(.br, compare, b.void_type, has_deletes, ValueID(tombstone_check),
		ValueID(compare_live))
	bitmap_ptr := b.map_dense_field_ptr(tombstone_check, state, 7)
	bitmap := b.block_instr1(.load, tombstone_check, ptr_i8, bitmap_ptr)
	flag_ptr := b.block_instr2(.add, tombstone_check, ptr_i8, bitmap, position)
	flag := b.block_instr1(.load, tombstone_check, b.i8_type, flag_ptr)
	live := b.block_instr2(.eq, tombstone_check, b.i1_type, flag,
		b.m.get_or_add_const(b.i8_type, '0'))
	b.block_instr3(.br, tombstone_check, b.void_type, live, ValueID(compare_live),
		ValueID(next))
	keys_ptr := b.map_state_field_ptr(compare_live, state, 0)
	keys := b.block_instr1(.load, compare_live, ptr_i8, keys_ptr)
	key_size := b.map_state_load_i64(compare_live, state, 4)
	key_offset := b.block_instr2(.mul, compare_live, b.i64_type, position, key_size)
	stored_key := b.block_instr2(.add, compare_live, ptr_i8, keys, key_offset)
	eq_fn_ptr := b.map_state_field_ptr(compare_live, state, 10)
	eq_fn := b.block_instr1(.load, compare_live, b.i64_type, eq_fn_ptr)
	// Finish byte-key cases before creating the string blocks. The allocator
	// can then reuse the key-size register during string comparison.
	byte_entry := bytes_compare
	if tagged {
		// Unaligned integer comparison is exact for byte keys of these sizes.
		for width in [4, 8] {
			word := b.m.add_block(func_id, 'map_eq_word_${width}')
			other := b.m.add_block(func_id, 'map_eq_other_${width}')
			fits := b.block_instr2(.eq, bytes_compare, b.i1_type, key_size, b.m.get_or_add_const(b.i64_type, width.str()))
			b.block_instr3(.br, bytes_compare, b.void_type, fits, ValueID(word), ValueID(other))
			typ := if width == 4 { b.u32_type } else { b.i64_type }
			stored := b.block_instr1(.load, word, typ, stored_key)
			wanted := b.block_instr1(.load, word, typ, key)
			equal := b.block_instr2(.eq, word, b.i1_type, stored, wanted)
			b.block_instr3(.br, word, b.void_type, equal, ValueID(found), ValueID(next))
			bytes_compare = other
		}
	}
	memcmp_ref := b.m.add_value(.func_ref, b.i64_type, 'memcmp', b.fn_ids['memcmp'])
	comparison := b.block_instr4(.call, bytes_compare, b.i64_type, memcmp_ref, stored_key, key,
		key_size)
	equal_bytes := b.block_instr2(.eq, bytes_compare, b.i1_type, comparison, zero)
	b.block_instr3(.br, bytes_compare, b.void_type, equal_bytes, ValueID(found), ValueID(next))
	string_compare := b.m.add_block(func_id, 'map_find_string')
	has_eq_fn := b.block_instr2(.ne, compare_live, b.i1_type, eq_fn, zero)
	if direct_eq {
		b.block_instr3(.br, compare_live, b.void_type, has_eq_fn, ValueID(callback), ValueID(typed_compare))
		ref := b.m.add_value(.func_ref, b.i64_type, 'map_eq_string', b.runtime_fn_ids['map_eq_string'])
		builtin := b.block_instr2(.eq, callback, b.i1_type, eq_fn, ref)
		b.block_instr3(.br, callback, b.void_type, builtin, ValueID(string_compare), ValueID(custom_compare))
	} else {
		b.block_instr3(.br, compare_live, b.void_type, has_eq_fn, ValueID(custom_compare), ValueID(typed_compare))
	}
	eq_fn_type := b.m.type_store.register(Type{
		kind:     .func_t
		params:   [ptr_i8, ptr_i8]
		ret_type: b.i1_type
	})
	eq_callable := b.block_instr1(.bitcast, custom_compare, eq_fn_type, eq_fn)
	equal_custom := b.block_instr3(.call_indirect, custom_compare, b.i1_type, eq_callable,
		stored_key, key)
	b.block_instr3(.br, custom_compare, b.void_type, equal_custom, ValueID(found),
		ValueID(next))
	is_string := b.native_map_key_is_string(typed_compare, state, key_size)
	b.block_instr3(.br, typed_compare, b.void_type, is_string, ValueID(string_compare),
		ValueID(byte_entry))
	if tagged && b.m.struct_field_size(b.str_type, 1) == 8 {
		b.compare_map_strings(func_id, string_compare, stored_key, key, found, next)
	} else {
		ptr_string := b.m.type_store.get_ptr(b.str_type)
		stored_string_ptr := b.block_instr1(.bitcast, string_compare, ptr_string, stored_key)
		key_string_ptr := b.block_instr1(.bitcast, string_compare, ptr_string, key)
		stored_string := b.block_instr1(.load, string_compare, b.str_type, stored_string_ptr)
		key_string := b.block_instr1(.load, string_compare, b.str_type, key_string_ptr)
		eq_ref := b.m.add_value(.func_ref, b.i1_type, 'fast_string_eq', b.fn_ids['fast_string_eq'])
		equal_string := b.block_instr3(.call, string_compare, b.i1_type, eq_ref, stored_string,
			key_string)
		b.block_instr3(.br, string_compare, b.void_type, equal_string, ValueID(found), ValueID(next))
	}
	advanced := b.block_instr2(.add, next, b.i64_type, slot, one)
	next_slot := b.block_instr2(.and_, next, b.i64_type, advanced, mask)
	b.block_instr2(.store, next, b.void_type, next_slot, slot_slot)
	b.block_instr1(.jmp, next, b.void_type, ValueID(probe))
	if mode == .exists {
		// Membership needs no dense position after the key comparison.
		b.block_instr1(.ret, found, b.void_type, b.m.get_or_add_const(b.i1_type, '1'))
		b.block_instr1(.ret, missing, b.void_type, b.m.get_or_add_const(b.i1_type, '0'))
		return
	}
	if mode in [.get, .get_check] {
		// The probe already has the state and dense position. Return the value
		// address directly so callers need not retain the map across the call.
		values := b.block_instr1(.load, found, ptr_i8, b.map_state_field_ptr(found, state, 1))
		size := b.map_state_load_i64(found, state, 5)
		offset := b.block_instr2(.mul, found, b.i64_type, position, size)
		result_ptr := b.block_instr2(.add, found, ptr_i8, values, offset)
		b.block_instr1(.ret, found, b.void_type, result_ptr)
		b.block_instr1(.ret, missing, b.void_type, fallback)
		return
	}
	b.block_instr1(.ret, found, b.void_type, position)
	not_found := b.m.get_or_add_const(b.i64_type, '-1')
	b.block_instr1(.ret, missing, b.void_type, not_found)
}
