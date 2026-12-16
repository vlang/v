module arm64

import v.ssa

fn test_shifted_mask_branch_tests_original_bit() {
	for op in [ssa.OpCode.eq, .ne] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		f := m.new_function('test_shifted_mask', word)
		entry := m.add_block(f, 'entry')
		body := m.add_block(f, 'body')
		done := m.add_block(f, 'done')
		arg := m.add_value(.argument, word, 'arg', 0)
		m.func_add_param(f, arg)
		zero := m.get_or_add_const(word, '0')
		one := m.get_or_add_const(word, '1')
		five := m.get_or_add_const(word, '5')
		shift := m.add_instr(.lshr, entry, word, [arg, five])
		masked := m.add_instr(.and_, entry, word, [shift, one])
		check := m.add_instr(op, entry, bit, [masked, zero])
		m.add_instr(.br, entry, ssa.TypeID(0), [check, ssa.ValueID(body), ssa.ValueID(done)])
		m.add_instr(.ret, body, ssa.TypeID(0), [one])
		m.add_instr(.ret, done, ssa.TypeID(0), [zero])
		mut g := Gen.new(m)
		g.gen_func(f)
		start := g.block_offset(entry)? / 4
		end := g.block_offset(body)? / 4
		assert g.block_offset(done)? / 4 == start + 1
		assert g.text_words[start] == asm_test_bit(Reg(0), 5, op == .ne, i32(end - start))
	}
}
