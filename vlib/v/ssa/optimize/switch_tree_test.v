module optimize

import v.ssa

// chain_of builds `if x == c0 {..} else if x == c1 {..} ...` over `values`.
fn chain_of(values []i64) (&ssa.Module, ssa.BlockID, []ssa.BlockID, ssa.BlockID) {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('dispatch', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	head := m.add_block(f, 'head')
	mut tests := [head]
	for _ in 1 .. values.len {
		tests << m.add_block(f, 'test')
	}
	mut arms := []ssa.BlockID{}
	for i, _ in values {
		arm := m.add_block(f, 'arm')
		m.add_instr(.ret, arm, 0, [m.get_or_add_const(word, '${i + 1}')])
		arms << arm
	}
	default := m.add_block(f, 'default')
	m.add_instr(.ret, default, 0, [m.get_or_add_const(word, '0')])
	for i, v in values {
		hit := m.add_instr(.eq, tests[i], bit, [x, m.get_or_add_const(word, '${v}')])
		miss := if i + 1 < values.len { tests[i + 1] } else { default }
		m.add_instr(.br, tests[i], 0, [hit, ssa.ValueID(arms[i]), ssa.ValueID(miss)])
	}
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	return m, head, arms, default
}

fn test_arm64_long_equality_chain_becomes_a_search() {
	mut m, head, arms, default := chain_of([i64(9), -7, 0, 1000, 3, -100])
	balance_equality_chains(mut m)
	// The old chain blocks are unreachable now; the cleanup pass drops them.
	remove_unreachable_blocks(mut m)
	build_cfg(mut m)
	last := m.instrs[m.values[m.blocks[head].instrs.last()].index]
	assert last.op == .jmp
	// Every arm and the default stay reachable, each through one equality test.
	for arm in arms {
		assert m.blocks[arm].preds.len == 1
	}
	assert m.blocks[default].preds.len > 1
}

fn test_short_equality_chain_stays_linear() {
	mut m, head, _, _ := chain_of([i64(1), 2, 3])
	balance_equality_chains(mut m)
	assert m.instrs[m.values[m.blocks[head].instrs.last()].index].op == .br
}
