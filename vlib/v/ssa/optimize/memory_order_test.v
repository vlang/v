module optimize

import v.ssa

// A single-predecessor block laid out before its predecessor still inherits
// the loads its predecessor made: the memory pass visits blocks in dominator
// order, not layout order.
fn test_arm64_memory_forwarding_follows_dominators_not_layout() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('reload', word)
	p := m.add_value(.argument, m.type_store.get_ptr(word), 'p', 0)
	c := m.add_value(.argument, bit, 'c', 1)
	m.func_add_param(f, p)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	later := m.add_block(f, 'later') // laid out before `first`
	first := m.add_block(f, 'first')
	done := m.add_block(f, 'done')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(first)])
	value := m.add_instr(.load, first, word, [p])
	m.add_instr(.br, first, 0, [c, ssa.ValueID(later), ssa.ValueID(done)])
	again := m.add_instr(.load, later, word, [p])
	ret := m.add_instr(.ret, later, 0, [again])
	m.add_instr(.ret, done, 0, [value])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	optimize_memory(mut m)
	assert m.instrs[m.values[ret].index].operands[0] == value
}

// Storing a struct's second field does not forget its first: the two field
// addresses of one slot cover disjoint bytes. The flag, stored as a wider
// constant, also reads back through the narrower field type.
fn test_arm64_memory_forwards_across_disjoint_fields() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	byte_t := m.type_store.get_int(8)
	opt := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [byte_t, word]
		field_names: ['state', 'data']
	})
	f := m.new_function('wrap', byte_t)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(opt), [])
	state := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(byte_t), [slot,
		m.get_or_add_const(word, '0')])
	data := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '8')])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '1'), state])
	m.add_instr(.store, entry, 0, [x, data])
	flag := m.add_instr(.load, entry, byte_t, [state])
	ret := m.add_instr(.ret, entry, 0, [flag])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	optimize_memory(mut m)
	forwarded := m.values[m.instrs[m.values[ret].index].operands[0]]
	assert forwarded.kind == .constant
	assert forwarded.name == '1'
	assert forwarded.typ == byte_t
}

// reload_after_join builds `a := *p; if c { (store 5 to *p when `write`) };
// return a + *p` and returns the module, the first load and the join's load.
fn reload_after_join(write bool) (&ssa.Module, ssa.ValueID, ssa.ValueID, ssa.ValueID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('reload', word)
	c := m.add_value(.argument, bool_t, 'c', 0)
	p := m.add_value(.argument, m.type_store.get_ptr(word), 'p', 1)
	m.func_add_param(f, c)
	m.func_add_param(f, p)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	join := m.add_block(f, 'join')
	first := m.add_instr(.load, entry, word, [p])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(then_b), ssa.ValueID(join)])
	if write {
		m.add_instr(.store, then_b, 0, [m.get_or_add_const(word, '5'), p])
	}
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	second := m.add_instr(.load, join, word, [p])
	sum := m.add_instr(.add, join, word, [first, second])
	ret := m.add_instr(.ret, join, 0, [sum])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	optimize_memory(mut m)
	return m, first, second, ret
}

// A block with several predecessors keeps a loaded value that every
// predecessor still knows, so the reload after an `if` goes away.
fn test_arm64_memory_forwards_into_a_join() {
	m, first, _, ret := reload_after_join(false)
	sum := m.instrs[m.values[m.instrs[m.values[ret].index].operands[0]].index]
	assert sum.operands[1] == first
}

// A store on one path to the join leaves the reload in place.
fn test_arm64_memory_join_keeps_a_load_written_on_one_path() {
	m, _, second, ret := reload_after_join(true)
	sum := m.instrs[m.values[m.instrs[m.values[ret].index].operands[0]].index]
	assert sum.operands[1] == second
}

// The addresses only become equal after the pointer load is forwarded.
fn test_arm64_cse_reuses_nested_loads_until_a_memory_barrier() {
	for barrier in ['none', 'store', 'fence', 'atomic', 'call'] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{ arch: 'arm64' }
		word := m.type_store.get_int(64)
		ptr := m.type_store.get_ptr(word)
		bit := m.type_store.get_int(1)
		f := m.new_function('reload', word)
		p := m.add_value(.argument, m.type_store.get_ptr(ptr), 'p', 0)
		m.func_add_param(f, p)
		entry := m.add_block(f, 'entry')
		next := m.add_block(f, 'next')
		done := m.add_block(f, 'done')
		offset := m.get_or_add_const(word, '8')
		base := m.add_instr(.load, entry, ptr, [p])
		addr := m.add_instr(.get_element_ptr, entry, ptr, [base, offset])
		value := m.add_instr(.load, entry, word, [addr])
		check := m.add_instr(.eq, entry, bit, [value, offset])
		m.add_instr(.br, entry, 0, [check, ssa.ValueID(next), ssa.ValueID(done)])
		m.add_instr(.ret, done, 0, [value])
		again := m.add_instr(.load, next, ptr, [p])
		field := m.add_instr(.get_element_ptr, next, ptr, [again, offset])
		match barrier {
			'store' { m.add_instr(.store, next, 0, [offset, field]) }
			'fence' { m.add_instr(.fence, next, 0, []) }
			'atomic' { m.add_instr(.atomic_load, next, word, [field]) }
			'call' { m.add_instr(.call, next, word, [m.add_value(.func_ref, 0, 'write', 0)]) }
			else {}
		}
		reload := m.add_instr(.load, next, word, [field])
		ret := m.add_instr(.ret, next, 0, [reload])
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)
		common_subexpression_elimination(mut m, true)
		assert m.instrs[m.values[reload].index].operands == [addr]
		expected := if barrier == 'none' { value } else { reload }
		assert m.instrs[m.values[ret].index].operands == [expected]
	}
}

fn test_arm64_cse_preserves_load_after_conditional_store() {
	mut m, _, reload, ret := reload_after_join(true)
	common_subexpression_elimination(mut m, true)
	sum := m.instrs[m.values[m.instrs[m.values[ret].index].operands[0]].index]
	assert sum.operands[1] == reload
}
