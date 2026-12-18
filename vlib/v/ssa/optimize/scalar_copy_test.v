module optimize

import v.ssa

// copy_into_local builds `mut w := u64(0); memcpy(&w, p, size); if &w < 65536 ...; return w`.
fn copy_into_local(size string) (&ssa.Module, ssa.ValueID, ssa.ValueID, ssa.ValueID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	bytes := m.type_store.get_ptr(m.type_store.get_int(8))
	memcpy_id := m.new_function('memcpy', bytes)
	m.funcs[memcpy_id].is_c_extern = true
	memcpy := m.add_value(.func_ref, bytes, 'memcpy', memcpy_id)
	f := m.new_function('first_word', word)
	src := m.add_value(.argument, bytes, 'p', 0)
	m.func_add_param(f, src)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(word), [])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '0'), slot])
	dst := m.add_instr(.bitcast, entry, bytes, [slot])
	addr := m.add_instr(.bitcast, entry, word, [dst])
	low := m.add_instr(.ult, entry, bit, [addr, m.get_or_add_const(word, '65536')])
	call := m.add_instr(.call, entry, bytes, [memcpy, dst, src, m.get_or_add_const(word, size)])
	value := m.add_instr(.load, entry, word, [slot])
	m.add_instr(.ret, entry, 0, [value])
	rebuild_use_lists(mut m)
	return m, low, call, entry
}

fn test_arm64_turns_word_copy_into_local_into_load_and_store() {
	mut m, low, call, entry := copy_into_local('8')
	assert lower_scalar_copies(mut m)
	assert call !in m.blocks[entry].instrs
	ops := m.blocks[entry].instrs.map(m.instrs[m.values[it].index].op)
	assert ops == [.alloca, .store, .bitcast, .bitcast, .ult, .bitcast, .load, .store, .load, .ret]
	// The address of a local is never in the null page.
	assert m.values[low].uses.len == 0
}

fn test_copy_of_another_size_stays_a_call() {
	mut m, _, call, entry := copy_into_local('4')
	assert lower_scalar_copies(mut m)
	assert call in m.blocks[entry].instrs
}
