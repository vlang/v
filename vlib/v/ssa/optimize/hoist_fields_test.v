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

fn test_arm64_hoists_field_reads_of_immutable_param_copy() {
	mut m, length, ret, entry := immutable_param_loop('arm64', false)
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

fn test_written_or_non_arm64_slots_keep_their_loads() {
	for arch, overwrite in {
		'amd64': false
		'arm64': true
	} {
		mut m, length, ret, _ := immutable_param_loop(arch, overwrite)
		hoist_immutable_struct_fields(mut m)
		assert m.instrs[m.values[ret].index].operands[0] == length
	}
}

fn test_arm64_reads_fields_of_a_copy_from_its_source() {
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
	next := m.add_block(f, 'next')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(next)])
	// `node := *src` declared after a branch, then only `node.len` is read.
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
	for between in ['store', 'call', 'other_block'] {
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
