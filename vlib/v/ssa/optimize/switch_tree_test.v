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

// `x in [..]` sends every hit to one block whose phi takes `true` from each
// test; the leaves of the search take over those incoming edges.
fn test_arm64_chain_into_a_phi_keeps_every_incoming_value() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('member', bit)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	values := [i64(4), 8, 15, 16, 23, 42]
	mut tests := []ssa.BlockID{}
	for _ in values {
		tests << m.add_block(f, 'test')
	}
	join := m.add_block(f, 'join')
	yes := m.get_or_add_const(bit, '1')
	no := m.get_or_add_const(bit, '0')
	mut incoming := []ssa.ValueID{}
	for i, v in values {
		hit := m.add_instr(.eq, tests[i], bit, [x, m.get_or_add_const(word, '${v}')])
		miss := if i + 1 < values.len { tests[i + 1] } else { join }
		m.add_instr(.br, tests[i], 0, [hit, ssa.ValueID(join), ssa.ValueID(miss)])
		incoming << yes
		incoming << ssa.ValueID(tests[i])
	}
	incoming << no
	incoming << ssa.ValueID(tests.last())
	// The default is the join itself here, which the pass leaves alone; use a
	// separate miss block instead.
	miss_block := m.add_block(f, 'miss')
	m.add_instr(.jmp, miss_block, 0, [ssa.ValueID(join)])
	last := m.blocks[tests.last()].instrs.last()
	m.rewrite_instruction(last, .br, [m.instrs[m.values[last].index].operands[0], ssa.ValueID(join),
		ssa.ValueID(miss_block)])
	incoming[incoming.len - 1] = ssa.ValueID(miss_block)
	phi := m.add_instr(.phi, join, bit, incoming)
	m.add_instr(.ret, join, 0, [phi])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	balance_equality_chains(mut m)
	remove_unreachable_blocks(mut m)
	build_cfg(mut m)
	prune_phi_operands(mut m)
	ops := m.instrs[m.values[phi].index].operands
	// One `true` per case, from its leaf, and the `false` from the miss block.
	mut trues := 0
	for i := 0; i + 1 < ops.len; i += 2 {
		pred := int(ops[i + 1])
		assert ssa.BlockID(pred) in m.blocks[join].preds
		if ops[i] == yes {
			trues++
		}
	}
	assert trues == values.len
	assert ops.len == 2 * (values.len + 1)
}

fn test_arm64_membership_mask_respects_word_boundaries() {
	for values in [[i64(0), 7, 13, 63], [i64(-1), 7, 13, 63], [i64(0), 7, 13, 64]] {
		mut m, head, arms, default := chain_of(values)
		for i in 1 .. values.len {
			last := m.blocks[m.funcs[0].blocks[i]].instrs.last()
			br := m.instrs[m.values[last].index]
			m.rewrite_instruction(last, .br, [br.operands[0], ssa.ValueID(arms[0]), br.operands[2]])
		}
		build_cfg(mut m)
		rebuild_use_lists(mut m)
		balance_equality_chains(mut m)
		remove_unreachable_blocks(mut m)
		build_cfg(mut m)
		root := m.blocks[head].succs[0]
		first := m.instrs[m.values[m.blocks[root].instrs[0]].index]
		if values[0] < 0 || values.last() >= 64 {
			assert first.op == .lt
			continue
		}
		assert first.op == .lshr
		assert m.values[first.operands[0]].name == '9223372036854784129'
		assert first.operands[1] == m.funcs[0].params[0]
		assert m.blocks[arms[0]].preds == [root]
		assert m.blocks[default].preds == [root]
	}
}
