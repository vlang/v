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
