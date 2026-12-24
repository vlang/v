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
	// Each add uses a sign-extended byte immediate directly in RBX.
	start := g.block_offsets[entry]
	for i in 0 .. 20 {
		at := start + 4 * i
		assert g.elf.text_data[at..at + 4] == [u8(0x48), 0x83, 0xc3, 0x01]
	}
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

fn test_register_arithmetic_preserves_wide_constants_and_extended_registers() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	lhs := m.add_value(.argument, word, 'a', 0)
	rhs := m.add_value(.argument, word, 'b', 1)
	result := m.add_value(.instruction, word, '', 0)
	small := m.get_or_add_const(word, '-128')
	medium := m.get_or_add_const(word, '128')
	large := m.get_or_add_const(word, '4294967295')
	mut g := Gen.new_with_options(m, optimize_runtime: true)
	g.reg_map[lhs] = int(r12)
	g.reg_map[rhs] = int(r15)
	g.reg_map[result] = int(r12)
	g.emit_integer_binary(.sub, lhs, rhs, result)
	assert g.elf.text_data == [u8(0x4d), 0x29, 0xfc]
	g.elf.text_data.clear()
	g.emit_integer_binary(.add, lhs, small, result)
	assert g.elf.text_data == [u8(0x49), 0x83, 0xc4, 0x80]
	g.elf.text_data.clear()
	g.emit_integer_binary(.lt, lhs, medium, result)
	assert g.elf.text_data == [u8(0x49), 0x81, 0xfc, 0x80, 0, 0, 0]
	g.elf.text_data.clear()
	g.emit_integer_binary(.and_, lhs, large, result)
	// Sign-extending this immediate would silently turn the mask into -1.
	assert g.elf.text_data == [u8(0x48), 0xb9, 0xff, 0xff, 0xff, 0xff, 0, 0, 0, 0, 0x49, 0x21,
		0xcc]
}
