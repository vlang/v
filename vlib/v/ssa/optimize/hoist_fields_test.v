module optimize

import v.ssa

// immutable_param_loop builds a function whose by-value string parameter is
// stored to a slot once, then has its `len` field read inside a loop.
fn immutable_param_loop(arch string, overwrite bool) (&ssa.Module, ssa.ValueID, ssa.ValueID, ssa.BlockID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: arch
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	bytes := m.type_store.get_ptr(m.type_store.get_int(8))
	str := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [bytes, word, word]
		field_names: ['str', 'len', 'is_lit']
	})
	f := m.new_function('loop', word)
	text := m.add_value(.argument, str, 'text', 0)
	m.func_add_param(f, text)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	exit_block := m.add_block(f, 'exit')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(str), [])
	m.add_instr(.store, entry, 0, [text, slot])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	len_ptr := m.type_store.get_ptr(word)
	addr := m.add_instr(.get_element_ptr, header, len_ptr, [slot, m.get_or_add_const(word, '8')])
	if overwrite {
		m.add_instr(.store, header, 0, [m.get_or_add_const(word, '0'), addr])
	}
	length := m.add_instr(.load, header, word, [addr])
	done := m.add_instr(.eq, header, bit, [length, m.get_or_add_const(word, '0')])
	m.add_instr(.br, header, 0, [done, ssa.ValueID(exit_block), ssa.ValueID(header)])
	ret := m.add_instr(.ret, exit_block, 0, [length])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	return m, length, ret, entry
}

fn test_native_hoists_field_reads_of_immutable_param_copy() {
	for arch in ['arm64', 'amd64'] {
		mut m, length, ret, entry := immutable_param_loop(arch, false)
		hoist_immutable_struct_fields(mut m)
		hoisted := m.instrs[m.values[ret].index].operands[0]
		assert hoisted != length
		assert m.instrs[m.values[hoisted].index].op == .load
		assert m.instrs[m.values[hoisted].index].block == entry
		// The load follows the initializing store, not the alloca.
		ids := m.blocks[entry].instrs
		assert ids.index(hoisted) == 3
		assert m.instrs[m.values[ids[1]].index].op == .store
	}
}

fn test_written_or_non_native_slots_keep_their_loads() {
	for arch, overwrite in {
		'amd64':  true
		'wasm32': false
		'arm64':  true
	} {
		mut m, length, ret, _ := immutable_param_loop(arch, overwrite)
		hoist_immutable_struct_fields(mut m)
		assert m.instrs[m.values[ret].index].operands[0] == length
	}
}

fn test_arm64_reads_fields_of_a_copy_from_its_source() {
	check_field_copy_forwarding(false)
	check_field_copy_forwarding(true)
}

fn check_field_copy_forwarding(after_branch bool) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bytes := m.type_store.get_ptr(m.type_store.get_int(8))
	str := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [bytes, word, word]
		field_names: ['str', 'len', 'is_lit']
	})
	f := m.new_function('copy_len', word)
	src := m.add_value(.argument, m.type_store.get_ptr(str), 'src', 0)
	m.func_add_param(f, src)
	entry := m.add_block(f, 'entry')
	// Exercise both a straight-line field read and a copy after a branch.
	mut next := entry
	if after_branch {
		next = m.add_block(f, 'next')
		m.add_instr(.jmp, entry, 0, [ssa.ValueID(next)])
	}
	whole := m.add_instr(.load, next, str, [src])
	slot := m.add_instr(.alloca, next, m.type_store.get_ptr(str), [])
	m.add_instr(.store, next, 0, [whole, slot])
	addr := m.add_instr(.get_element_ptr, next, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '8')])
	length := m.add_instr(.load, next, word, [addr])
	ret := m.add_instr(.ret, next, 0, [length])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	hoist_immutable_struct_fields(mut m)
	forwarded := m.instrs[m.values[ret].index].operands[0]
	field := m.instrs[m.values[forwarded].index]
	assert field.op == .load
	assert m.instrs[m.values[field.operands[0]].index].operands[0] == src
	// The copy, its slot and the old field read are gone.
	for id in [whole, slot, addr, length] {
		assert id !in m.blocks[next].instrs
	}
}

// A copy whose source was written after `load *src` must keep its own bytes.
fn test_arm64_copy_of_a_stale_load_keeps_its_slot() {
	for between in ['store', 'call'] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{
			arch: 'arm64'
		}
		word := m.type_store.get_int(64)
		node := m.type_store.register(ssa.Type{
			kind:        .struct_t
			fields:      [word, word]
			field_names: ['a', 'b']
		})
		f := m.new_function('stale_copy', word)
		src := m.add_value(.argument, m.type_store.get_ptr(node), 'src', 0)
		m.func_add_param(f, src)
		entry := m.add_block(f, 'entry')
		next := m.add_block(f, 'next')
		// `y := *src; src.a = 99; z := y; return z.a`
		whole := m.add_instr(.load, entry, node, [src])
		if between == 'store' {
			m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '99'), src])
		} else if between == 'call' {
			m.add_instr(.call, entry, 0, [src])
		}
		m.add_instr(.jmp, entry, 0, [ssa.ValueID(next)])
		slot := m.add_instr(.alloca, next, m.type_store.get_ptr(node), [])
		m.add_instr(.store, next, 0, [whole, slot])
		addr := m.add_instr(.get_element_ptr, next, m.type_store.get_ptr(word), [slot,
			m.get_or_add_const(word, '0')])
		field := m.add_instr(.load, next, word, [addr])
		ret := m.add_instr(.ret, next, 0, [field])
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)
		hoist_immutable_struct_fields(mut m)
		assert slot in m.blocks[next].instrs, between
		read := m.instrs[m.values[ret].index].operands[0]
		read_addr := m.instrs[m.values[read].index].operands[0]
		assert m.instrs[m.values[read_addr].index].operands[0] == slot, between
	}
}

// Nothing writes memory between `load *src` in one block and the copy in a
// block it dominates, so the copy is read from `src` across the edge too.
fn test_arm64_forwards_a_copy_across_blocks_without_writes() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	node := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [word, word]
		field_names: ['a', 'b']
	})
	f := m.new_function('copy_across', word)
	src := m.add_value(.argument, m.type_store.get_ptr(node), 'src', 0)
	cond := m.add_value(.argument, bit, 'c', 1)
	m.func_add_param(f, src)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	check := m.add_block(f, 'check')
	fail := m.add_block(f, 'fail')
	next := m.add_block(f, 'next')
	whole := m.add_instr(.load, entry, node, [src])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(check)])
	// A bounds check in between: its failing side may call, the path may not.
	m.add_instr(.br, check, 0, [cond, ssa.ValueID(fail), ssa.ValueID(next)])
	m.add_instr(.call, fail, 0, [src])
	m.add_instr(.unreachable, fail, 0, [])
	slot := m.add_instr(.alloca, next, m.type_store.get_ptr(node), [])
	m.add_instr(.store, next, 0, [whole, slot])
	addr := m.add_instr(.get_element_ptr, next, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '8')])
	field := m.add_instr(.load, next, word, [addr])
	ret := m.add_instr(.ret, next, 0, [field])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	hoist_immutable_struct_fields(mut m)
	assert slot !in m.blocks[next].instrs
	read := m.instrs[m.values[ret].index].operands[0]
	read_addr := m.instrs[m.values[read].index].operands[0]
	assert m.instrs[m.values[read_addr].index].operands[0] == src
}

// `node := *src; f(node)` with nothing written in between passes the source
// itself: the whole read loads `*src` again and the copy disappears.
fn test_arm64_forwards_whole_reads_of_an_unchanged_copy() {
	for write in [false, true] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{
			arch: 'arm64'
		}
		word := m.type_store.get_int(64)
		node := m.type_store.register(ssa.Type{
			kind:        .struct_t
			fields:      [word, word, word]
			field_names: ['a', 'b', 'c']
		})
		callee_id := m.new_function('use_node', word)
		callee := m.add_value(.func_ref, word, 'use_node', callee_id)
		f := m.new_function('pass_copy', word)
		src := m.add_value(.argument, m.type_store.get_ptr(node), 'src', 0)
		m.func_add_param(f, src)
		start := m.add_block(f, 'start')
		entry := m.add_block(f, 'body')
		m.add_instr(.jmp, start, 0, [ssa.ValueID(entry)])
		whole := m.add_instr(.load, entry, node, [src])
		slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(node), [])
		m.add_instr(.store, entry, 0, [whole, slot])
		if write {
			m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '7'), src])
		}
		arg := m.add_instr(.load, entry, node, [slot])
		call := m.add_instr(.call, entry, word, [callee, arg])
		m.add_instr(.ret, entry, 0, [call])
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)
		hoist_immutable_struct_fields(mut m)
		passed := m.instrs[m.values[call].index].operands[1]
		if write {
			// The source changed after the copy, so the call keeps the copy.
			assert passed == arg
			assert slot in m.blocks[entry].instrs
		} else {
			assert m.instrs[m.values[passed].index].op == .load
			assert m.instrs[m.values[passed].index].operands[0] == src
			assert slot !in m.blocks[entry].instrs
		}
	}
}

// `m[info.name]` copied the key to a temporary for the lookup. A map lookup
// only reads its key, so it now reads `info.name` where it is, unless the
// source may change between the copy and the call.
fn test_arm64_map_lookup_reads_an_unchanged_key_in_place() {
	for write in [false, true] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{
			arch: 'arm64'
		}
		word := m.type_store.get_int(64)
		bytes := m.type_store.get_ptr(m.type_store.get_int(8))
		str := m.type_store.register(ssa.Type{
			kind:        .struct_t
			fields:      [bytes, word, word]
			field_names: ['str', 'len', 'is_lit']
		})
		str_ptr := m.type_store.get_ptr(str)
		lookup_id := m.new_function('map__get_check', bytes)
		lookup := m.add_value(.func_ref, bytes, 'map__get_check', lookup_id)
		f := m.new_function('find', bytes)
		table := m.add_value(.argument, bytes, 'table', 0)
		key_src := m.add_value(.argument, str_ptr, 'key', 1)
		m.func_add_param(f, table)
		m.func_add_param(f, key_src)
		entry := m.add_block(f, 'entry')
		whole := m.add_instr(.load, entry, str, [key_src])
		slot := m.add_instr(.alloca, entry, str_ptr, [])
		m.add_instr(.store, entry, 0, [whole, slot])
		if write {
			m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '0'), key_src])
		}
		call := m.add_instr(.call, entry, bytes, [lookup, table, slot])
		m.add_instr(.ret, entry, 0, [call])
		rebuild_use_lists(mut m)
		forward_readonly_call_args(mut m)
		passed := m.instrs[m.values[call].index].operands[2]
		if write {
			assert passed == slot
		} else {
			assert passed == key_src
			assert slot !in m.blocks[entry].instrs
		}
	}
}

// `if a[i].name == key` copied the whole element to read its string field.
// A nested record read whole loads from the unchanged source at the read.
fn test_arm64_forwards_whole_reads_of_a_nested_field() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bytes := m.type_store.get_ptr(m.type_store.get_int(8))
	str := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [bytes, word, word]
		field_names: ['str', 'len', 'is_lit']
	})
	ctx := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [str, word]
		field_names: ['name', 'typ']
	})
	eq_id := m.new_function('string__eq', word)
	eq := m.add_value(.func_ref, word, 'string__eq', eq_id)
	f := m.new_function('match_name', word)
	src := m.add_value(.argument, m.type_store.get_ptr(ctx), 'src', 0)
	key := m.add_value(.argument, str, 'key', 1)
	m.func_add_param(f, src)
	m.func_add_param(f, key)
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(body)])
	whole := m.add_instr(.load, body, ctx, [src])
	slot := m.add_instr(.alloca, body, m.type_store.get_ptr(ctx), [])
	m.add_instr(.store, body, 0, [whole, slot])
	name_addr := m.add_instr(.get_element_ptr, body, m.type_store.get_ptr(str), [slot,
		m.get_or_add_const(word, '0')])
	name := m.add_instr(.load, body, str, [name_addr])
	call := m.add_instr(.call, body, word, [eq, name, key])
	m.add_instr(.ret, body, 0, [call])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	hoist_immutable_struct_fields(mut m)
	assert slot !in m.blocks[body].instrs
	read := m.instrs[m.values[call].index].operands[1]
	read_addr := m.instrs[m.values[read].index].operands[0]
	assert m.instrs[m.values[read_addr].index].operands[0] == src
}
