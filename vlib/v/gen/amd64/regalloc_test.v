module amd64

import v.ssa

fn test_production_registers_are_reused_after_last_use() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('chain', word)
	arg := m.add_value(.argument, word, 'arg', 0)
	m.func_add_param(f, arg)
	entry := m.add_block(f, 'entry')
	one := m.get_or_add_const(word, '1')
	mut value := arg
	for _ in 0 .. 20 {
		value = m.add_instr(.add, entry, word, [value, one])
	}
	m.add_instr(.ret, entry, 0, [value])
	mut g := Gen.new_with_options(m, optimize_runtime: true)
	g.gen()
	assert g.reg_map.len == 21
	assert g.used_regs.len == 1
	assert g.reg_map[arg] == g.reg_map[value]
}

fn test_loop_backedge_preserves_incoming_values_and_fuses_integer_compare() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('loop', word)
	n := m.add_value(.argument, word, 'n', 0)
	m.func_add_param(f, n)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	one := m.get_or_add_const(word, '1')
	i := m.add_value(.phi_result, word, 'i', -1)
	m.add_instr(.assign, entry, 0, [i, one])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	cond := m.add_instr(.ult, header, bit, [i, n])
	m.add_instr(.br, header, 0, [cond, ssa.ValueID(body), ssa.ValueID(done)])
	inc := m.add_instr(.add, body, word, [i, one])
	m.add_instr(.assign, body, 0, [i, inc])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	m.add_instr(.ret, done, 0, [i])
	mut g := Gen.new_with_options(m, optimize_runtime: true)
	g.gen()
	assert g.reg_map[n] != g.reg_map[inc]
	assert g.reg_map[i] != g.reg_map[inc]
	// The loop body falls through. Branch above-or-equal to the exit.
	end := g.block_offsets[body]
	assert g.elf.text_data[end - 6..end - 4] == [u8(0x0f), 0x83]
	assert end + int(g.elf.text_data[end - 4]) == g.block_offsets[done]
}
