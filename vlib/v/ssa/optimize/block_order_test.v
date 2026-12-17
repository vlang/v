module optimize

import v.ssa

// The builder creates a function's return blocks before its body. Reverse
// postorder puts every block after its predecessors, entry first.
fn test_arm64_blocks_are_laid_out_in_reverse_postorder() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('ordered', word)
	c := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	ret := m.add_block(f, 'ret')
	dead := m.add_block(f, 'dead')
	body := m.add_block(f, 'body')
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(body), ssa.ValueID(ret)])
	m.add_instr(.ret, ret, 0, [m.get_or_add_const(word, '0')])
	m.add_instr(.ret, dead, 0, [m.get_or_add_const(word, '2')])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(ret)])
	build_cfg(mut m)
	order_blocks_rpo(mut m)
	assert m.funcs[f].blocks == [entry, body, ret, dead]
}
