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

// A block that leaves the loop for good (here an early return) moves after
// the loop, so the loop's blocks stay contiguous.
fn test_arm64_loop_exits_are_placed_after_the_loop() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('looped', word)
	c := m.add_value(.argument, bit, 'c', 0)
	m.func_add_param(f, c)
	entry := m.add_block(f, 'entry')
	head := m.add_block(f, 'head')
	body := m.add_block(f, 'body')
	cold := m.add_block(f, 'cold')
	latch := m.add_block(f, 'latch')
	exit := m.add_block(f, 'exit')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(head)])
	m.add_instr(.br, head, 0, [c, ssa.ValueID(body), ssa.ValueID(exit)])
	m.add_instr(.br, body, 0, [c, ssa.ValueID(cold), ssa.ValueID(latch)])
	m.add_instr(.ret, cold, 0, [m.get_or_add_const(word, '1')])
	m.add_instr(.jmp, latch, 0, [ssa.ValueID(head)])
	m.add_instr(.ret, exit, 0, [m.get_or_add_const(word, '0')])
	build_cfg(mut m)
	order_blocks_rpo(mut m)
	blocks := m.funcs[f].blocks
	assert blocks[..4] == [entry, head, body, latch]
	assert cold in blocks[4..]
	assert exit in blocks[4..]
}
