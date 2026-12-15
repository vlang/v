module arm64

import v.ssa

fn test_conditional_branches_use_direct_forward_and_backward_offsets() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('branches', word)
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	zero := m.get_or_add_const(word, '0')
	one := m.get_or_add_const(word, '1')
	equal := m.add_instr(.eq, entry, bit, [zero, one])
	m.add_instr(.br, entry, ssa.TypeID(0), [equal, ssa.ValueID(body), ssa.ValueID(done)])
	m.add_instr(.br, body, ssa.TypeID(0), [one, ssa.ValueID(entry), ssa.ValueID(done)])
	m.add_instr(.ret, done, ssa.TypeID(0), [zero])
	mut g := Gen.new(m)
	g.gen_func(f)
	start := g.block_offset(entry)? / 4
	middle := g.block_offset(body)? / 4
	end := g.block_offset(done)? / 4
	assert g.text_words[middle - 1] == asm_b_cond(cond_ne, i32(end - middle + 1))
	assert g.text_words[end - 1] == asm_cbnz(Reg(8), i32(start - end + 1))
}

fn test_long_conditional_branch_rebuilds_call_relocation() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('far', word)
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	one := m.get_or_add_const(word, '1')
	m.add_instr(.br, entry, ssa.TypeID(0), [one, ssa.ValueID(body), ssa.ValueID(done)])
	callee := m.new_function('external', word)
	ref := m.add_value(.func_ref, word, 'external', callee)
	m.add_instr(.call, body, word, [ref])
	// Pad the body past the forward limit without building a huge SSA module.
	pad := m.add_instr(.unreachable, body, ssa.TypeID(0), []ssa.ValueID{})
	m.blocks[body].instrs << []ssa.ValueID{len: 1 << 18, init: pad}
	m.add_instr(.ret, done, ssa.TypeID(0), [one])
	mut g := Gen.new(m)
	g.gen_func(f)
	middle := g.block_offset(body)? / 4
	end := g.block_offset(done)? / 4
	assert g.text_words[middle - 2] == asm_cbnz(Reg(8), 2)
	assert g.text_words[middle - 1] == asm_b(i32(end - middle + 1))
	assert g.macho.relocs.len == 1
	assert g.macho.relocs[0].addr == middle * 4
}
