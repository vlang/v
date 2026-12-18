module optimize

import v.ssa

// joined_string builds `s := if c { 'ab' } else { 'xyz' }`, stores the
// merged string in `dest` (a local, or a field of the `p` argument when
// `into_param` is set), and returns `dest.len`.
fn joined_string(into_param bool) (&ssa.Module, ssa.ValueID, ssa.ValueID, ssa.BlockID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	byte_t := m.type_store.get_int(8)
	bool_t := m.type_store.get_int(1)
	str_t := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [m.type_store.get_ptr(byte_t), word, word]
		field_names: ['str', 'len', 'is_lit']
	})
	str_ptr := m.type_store.get_ptr(str_t)
	f := m.new_function('joined', word)
	c := m.add_value(.argument, bool_t, 'c', 0)
	p := m.add_value(.argument, str_ptr, 'p', 1)
	m.func_add_param(f, c)
	m.func_add_param(f, p)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	one := m.get_or_add_const(word, '1')
	a := m.add_instr(.inline_string_init, then_b, str_t, [
		m.get_or_add_const(m.type_store.get_ptr(byte_t), '0'),
		m.get_or_add_const(word, '2'),
		one,
	])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	b := m.add_instr(.inline_string_init, else_b, str_t, [
		m.get_or_add_const(m.type_store.get_ptr(byte_t), '0'),
		m.get_or_add_const(word, '3'),
		one,
	])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, str_t, [a, ssa.ValueID(then_b), b, ssa.ValueID(else_b)])
	dest := if into_param { p } else { m.add_instr(.alloca, join, str_ptr, []) }
	store := m.add_instr(.store, join, 0, [phi, dest])
	len_addr := m.add_instr(.get_element_ptr, join, m.type_store.get_ptr(word), [dest,
		m.get_or_add_const(word, '8')])
	len := m.add_instr(.load, join, word, [len_addr])
	m.add_instr(.ret, join, 0, [len])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	return m, phi, store, join
}

fn test_arm64_string_phi_stored_in_a_local_becomes_field_phis() {
	mut m, phi, store, join := joined_string(false)
	split_string_phis(mut m)
	assert phi !in m.blocks[join].instrs
	assert store !in m.blocks[join].instrs
	ret := m.instrs[m.values[m.blocks[join].instrs.last()].index]
	assert ret.op == .ret
	assert m.instrs[m.values[ret.operands[0]].index].op == .phi
}

// A store into memory the caller can see must stay, even when the function
// itself only reads the string's fields back.
fn test_arm64_string_phi_stored_through_a_param_keeps_its_store() {
	mut m, _, store, join := joined_string(true)
	split_string_phis(mut m)
	assert store in m.blocks[join].instrs
	st := m.instrs[m.values[store].index]
	assert m.instrs[m.values[st.operands[0]].index].op == .inline_string_init
}
