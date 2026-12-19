module optimize

import v.ssa

// param_reader builds `fn f(n Node) int { [write] return n.b }` on ARM64,
// where `n` is stored to a slot at the entry as the builder does.
fn param_reader(write bool) (&ssa.Module, ssa.ValueID, ssa.ValueID) {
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
	other_id := m.new_function('other', 0)
	other := m.add_value(.func_ref, 0, 'other', other_id)
	f := m.new_function('reader', word)
	n := m.add_value(.argument, node, 'n', 0)
	m.func_add_param(f, n)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(node), [])
	m.add_instr(.store, entry, 0, [n, slot])
	if write {
		m.add_instr(.call, entry, 0, [other])
	}
	addr := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '8')])
	field := m.add_instr(.load, entry, word, [addr])
	m.add_instr(.ret, entry, 0, [field])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	return m, n, addr
}

fn test_arm64_large_param_read_before_writes_is_read_in_place() {
	mut m, n, addr := param_reader(false)
	pass_large_params_by_reference(mut m)
	assert m.type_store.types[m.values[n].typ].kind == .ptr_t
	assert m.instrs[m.values[addr].index].operands[0] == n
}

fn test_arm64_large_param_read_after_a_call_keeps_its_copy() {
	mut m, n, addr := param_reader(true)
	pass_large_params_by_reference(mut m)
	assert m.type_store.types[m.values[n].typ].kind == .struct_t
	assert m.instrs[m.values[addr].index].operands[0] != n
}
