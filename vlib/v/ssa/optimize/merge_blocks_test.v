module optimize

import v.ssa

// A chain `entry -> first -> second -> third -> join` whose blocks are listed
// as [entry, other, join, second, first, third] merges `third` into `second`
// before `second` into `first`. The phi in `join` must then name `first`.
fn test_merge_blocks_retargets_phis_across_a_chain() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('chain', word)
	cond := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	other := m.add_block(f, 'other')
	join := m.add_block(f, 'join')
	second := m.add_block(f, 'second')
	first := m.add_block(f, 'first')
	third := m.add_block(f, 'third')
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(first), ssa.ValueID(other)])
	m.add_instr(.jmp, other, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, first, 0, [ssa.ValueID(second)])
	m.add_instr(.jmp, second, 0, [ssa.ValueID(third)])
	m.add_instr(.jmp, third, 0, [ssa.ValueID(join)])
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	phi := m.add_instr(.phi, join, word, [one, ssa.ValueID(other), two, ssa.ValueID(third)])
	m.add_instr(.ret, join, 0, [phi])
	rebuild_use_lists(mut m)
	merge_blocks(mut m)
	prune_phi_operands(mut m)
	ops := m.instrs[m.values[phi].index].operands
	assert ops == [one, ssa.ValueID(other), two, ssa.ValueID(first)]
	assert m.funcs[f].blocks == [entry, other, join, first]
}
