module optimize

import v.ssa

// built_then_wrapped builds `r := ?T(T{a: x})` as the builder does: the
// literal is filled in its own slot, the option's state is set, and the
// literal is copied into the payload. `reuse` reads the literal again after
// the copy, which must keep its own slot.
fn built_then_wrapped(reuse bool) (&ssa.Module, ssa.ValueID, ssa.ValueID, ssa.BlockID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	byte_t := m.type_store.get_int(8)
	rec := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [word, word, word]
		field_names: ['a', 'b', 'c']
	})
	opt := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [byte_t, rec]
		field_names: ['state', 'data']
	})
	f := m.new_function('wrap', opt)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(body)])
	lit := m.add_instr(.alloca, body, m.type_store.get_ptr(rec), [])
	field := m.add_instr(.get_element_ptr, body, m.type_store.get_ptr(word), [lit,
		m.get_or_add_const(word, '0')])
	m.add_instr(.store, body, 0, [x, field])
	whole := m.add_instr(.load, body, rec, [lit])
	result := m.add_instr(.alloca, body, m.type_store.get_ptr(opt), [])
	state := m.add_instr(.get_element_ptr, body, m.type_store.get_ptr(byte_t), [
		result,
		m.get_or_add_const(word, '0'),
	])
	m.add_instr(.store, body, 0, [m.get_or_add_const(byte_t, '1'), state])
	payload := m.add_instr(.get_element_ptr, body, m.type_store.get_ptr(rec), [result,
		m.get_or_add_const(word, '8')])
	m.add_instr(.store, body, 0, [whole, payload])
	if reuse {
		m.add_instr(.store, body, 0, [m.get_or_add_const(word, '5'), field])
	}
	ret_value := m.add_instr(.load, body, opt, [result])
	m.add_instr(.ret, body, 0, [ret_value])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	return m, lit, whole, body
}

fn test_arm64_struct_literal_is_built_in_its_destination() {
	mut m, lit, whole, body := built_then_wrapped(false)
	propagate_copy_destinations(mut m)
	assert lit !in m.blocks[body].instrs
	assert whole !in m.blocks[body].instrs
}

fn test_arm64_literal_used_after_the_copy_keeps_its_slot() {
	mut m, lit, whole, body := built_then_wrapped(true)
	propagate_copy_destinations(mut m)
	assert lit in m.blocks[body].instrs
	assert whole in m.blocks[body].instrs
}

// `r := ?T(none)` starts zeroed and is then overwritten whole by a copy
// before anything reads it: the zeroing is dead, and the copied value is
// built in `r` directly.
fn test_arm64_zeroed_result_overwritten_by_a_copy_is_built_in_place() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	rec := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [word, word, word]
		field_names: ['a', 'b', 'c']
	})
	rec_ptr := m.type_store.get_ptr(rec)
	f := m.new_function('result', rec)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	result := m.add_instr(.alloca, entry, rec_ptr, [])
	zero := m.add_instr(.store, entry, 0, [m.get_or_add_const(rec, '0'), result])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(body)])
	lit := m.add_instr(.alloca, body, rec_ptr, [])
	field := m.add_instr(.get_element_ptr, body, m.type_store.get_ptr(word), [lit,
		m.get_or_add_const(word, '8')])
	m.add_instr(.store, body, 0, [x, field])
	whole := m.add_instr(.load, body, rec, [lit])
	m.add_instr(.store, body, 0, [whole, result])
	ret_value := m.add_instr(.load, body, rec, [result])
	m.add_instr(.ret, body, 0, [ret_value])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	propagate_copy_destinations(mut m)
	assert zero !in m.blocks[entry].instrs
	assert lit !in m.blocks[body].instrs
	assert m.instrs[m.values[field].index].operands[0] == result
}

// A block that only returns a phi returns in each predecessor that jumps
// to it, so no incoming value is copied into the phi first.
fn test_arm64_phi_return_is_duplicated_into_jumping_predecessors() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('pick', word)
	c := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	left := m.add_block(f, 'left')
	right := m.add_block(f, 'right')
	join := m.add_block(f, 'join')
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(left), ssa.ValueID(right)])
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	left_jump := m.add_instr(.jmp, left, 0, [ssa.ValueID(join)])
	right_jump := m.add_instr(.jmp, right, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, word, [one, ssa.ValueID(left), two, ssa.ValueID(right)])
	m.add_instr(.ret, join, 0, [phi])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	duplicate_phi_returns(mut m)
	for jump, value in {
		left_jump:  one
		right_jump: two
	} {
		ins := m.instrs[m.values[jump].index]
		assert ins.op == .ret
		assert ins.operands == [value]
	}
	assert m.blocks[join].preds.len == 0
}
