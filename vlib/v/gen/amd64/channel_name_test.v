module amd64

import v.ssa

fn test_user_channel_suffix_does_not_change_call_abi() {
	mut m := ssa.Module.new()
	int_type := m.type_store.get_int(32)
	f := m.add_function('LogChannel.close', int_type)
	entry := m.add_block(f, 'entry')
	seven := m.get_or_add_const(int_type, '7')
	m.add_instr(.ret, entry, 0, [seven])
	callee := m.add_value(.func_ref, int_type, 'LogChannel.close', f)
	mut g := Gen.new(m)
	assert !g.call_is_c_extern(ssa.Instruction{ op: .call, operands: [callee] })
	g.gen()
	assert 'LogChannel.close' in g.elf.symbol_by_name
	assert g.elf.symbols[g.elf.symbol_by_name['LogChannel.close']].shndx == 1
}
