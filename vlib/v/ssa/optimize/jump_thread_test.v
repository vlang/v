module optimize

import v.ssa

fn jt_assert_valid(m &ssa.Module, stage string) {
	verify_ssa(m, stage)
	errors := verify(m)
	assert errors.len == 0
}

fn jt_term(m &ssa.Module, blk int) ssa.Instruction {
	last := m.blocks[blk].instrs.last()
	return m.instrs[m.values[last].index]
}

fn jt_phi_pairs(m &ssa.Module, blk int) map[int]ssa.ValueID {
	mut pairs := map[int]ssa.ValueID{}
	for vid in m.blocks[blk].instrs {
		if vid <= 0 || vid >= m.values.len || m.values[vid].kind != .instruction {
			continue
		}
		phi := m.instrs[m.values[vid].index]
		if phi.op != .phi {
			break
		}
		for i := 1; i < phi.operands.len; i += 2 {
			pairs[int(phi.operands[i])] = phi.operands[i - 1]
		}
	}
	return pairs
}

// test_thread_jumps_redirects_known_phi_edge_and_updates_phis builds a join
// whose phis carry constants on both incoming edges, plus one extra pure
// instruction before the branch (so thread_boolean_join cannot apply).
fn test_thread_jumps_redirects_known_phi_edge_and_updates_phis() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fid := m.new_function('main.f', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	y := m.add_value(.argument, i64_t, 'y', 1)
	m.func_add_param(fid, x)
	m.func_add_param(fid, y)
	entry := m.add_block(fid, 'entry')
	t_blk := m.add_block(fid, 't')
	other := m.add_block(fid, 'other')
	join := m.add_block(fid, 'join')
	left := m.add_block(fid, 'left')
	right := m.add_block(fid, 'right')
	zero := m.get_or_add_const(i64_t, '0')
	one := m.get_or_add_const(i64_t, '1')
	twenty := m.get_or_add_const(i64_t, '20')

	c1 := m.add_instr(.eq, entry, i64_t, [x, zero])
	m.add_instr(.br, entry, 0, [c1, ssa.ValueID(t_blk), ssa.ValueID(other)])
	m.add_instr(.jmp, t_blk, 0, [ssa.ValueID(join)])
	c2 := m.add_instr(.eq, other, i64_t, [y, zero])
	m.add_instr(.br, other, 0, [c2, ssa.ValueID(left), ssa.ValueID(join)])
	p := m.add_instr(.phi, join, i64_t, [one, ssa.ValueID(t_blk), zero, ssa.ValueID(other)])
	p2 := m.add_instr(.add, join, i64_t, [p, zero])
	m.add_instr(.br, join, 0, [p2, ssa.ValueID(left), ssa.ValueID(right)])
	q := m.add_instr(.phi, left, i64_t, [y, ssa.ValueID(other), x, ssa.ValueID(join)])
	m.add_instr(.ret, left, 0, [q])
	m.add_instr(.ret, right, 0, [twenty])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	jt_assert_valid(m, 'thread test input')

	assert thread_jumps(mut m)

	assert int(jt_term(m, t_blk).operands[0]) == left
	other_term := jt_term(m, other)
	assert other_term.op == .br && int(other_term.operands[2]) == right
	assert join !in m.funcs[fid].blocks
	left_phis := jt_phi_pairs(m, left)
	assert left_phis[int(other)] == y
	assert left_phis[int(t_blk)] == x
	assert left_phis.len == 2
	jt_assert_valid(m, 'thread test output')
}

// test_thread_jumps_uses_dominating_comparison_fact threads two edges into a
// join whose condition is the inverse comparison of the predecessor's branch.
fn test_thread_jumps_uses_dominating_comparison_fact() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fid := m.new_function('main.f', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	m.func_add_param(fid, x)
	entry := m.add_block(fid, 'entry')
	t_blk := m.add_block(fid, 't')
	f_blk := m.add_block(fid, 'f')
	mid := m.add_block(fid, 'mid')
	a_blk := m.add_block(fid, 'a')
	b_blk := m.add_block(fid, 'b')
	ten := m.get_or_add_const(i64_t, '10')

	c := m.add_instr(.lt, entry, i64_t, [x, ten])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(t_blk), ssa.ValueID(f_blk)])
	m.add_instr(.jmp, t_blk, 0, [ssa.ValueID(mid)])
	m.add_instr(.jmp, f_blk, 0, [ssa.ValueID(mid)])
	inv := m.add_instr(.ge, mid, i64_t, [x, ten])
	m.add_instr(.br, mid, 0, [inv, ssa.ValueID(a_blk), ssa.ValueID(b_blk)])
	m.add_instr(.ret, a_blk, 0, [m.get_or_add_const(i64_t, '1')])
	m.add_instr(.ret, b_blk, 0, [m.get_or_add_const(i64_t, '0')])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	jt_assert_valid(m, 'thread comparison input')

	assert thread_jumps(mut m)
	assert int(jt_term(m, t_blk).operands[0]) == b_blk
	assert int(jt_term(m, f_blk).operands[0]) == a_blk
	assert mid !in m.funcs[fid].blocks
	jt_assert_valid(m, 'thread comparison output')
}

// test_thread_jumps_splits_critical_edge_for_target_phi checks that a critical
// edge into a phi block gets its own edge block when threaded.
fn test_thread_jumps_splits_critical_edge_for_target_phi() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fid := m.new_function('main.f', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	y := m.add_value(.argument, i64_t, 'y', 1)
	m.func_add_param(fid, x)
	m.func_add_param(fid, y)
	entry := m.add_block(fid, 'entry')
	t_blk := m.add_block(fid, 't')
	join := m.add_block(fid, 'join')
	left := m.add_block(fid, 'left')
	right := m.add_block(fid, 'right')
	zero := m.get_or_add_const(i64_t, '0')
	one := m.get_or_add_const(i64_t, '1')

	c1 := m.add_instr(.eq, entry, i64_t, [x, zero])
	m.add_instr(.br, entry, 0, [c1, ssa.ValueID(t_blk), ssa.ValueID(right)])
	c2 := m.add_instr(.eq, t_blk, i64_t, [y, zero])
	m.add_instr(.br, t_blk, 0, [c2, ssa.ValueID(join), ssa.ValueID(left)])
	p := m.add_instr(.phi, join, i64_t, [one, ssa.ValueID(t_blk)])
	p2 := m.add_instr(.add, join, i64_t, [p, zero])
	m.add_instr(.br, join, 0, [p2, ssa.ValueID(left), ssa.ValueID(right)])
	q := m.add_instr(.phi, left, i64_t, [y, ssa.ValueID(t_blk), x, ssa.ValueID(join)])
	m.add_instr(.ret, left, 0, [q])
	m.add_instr(.ret, right, 0, [m.get_or_add_const(i64_t, '20')])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	jt_assert_valid(m, 'thread critical input')

	assert thread_jumps(mut m)
	t_term := jt_term(m, t_blk)
	assert t_term.op == .br
	assert int(t_term.operands[2]) == left
	split := int(t_term.operands[1])
	assert split != join
	assert split in m.funcs[fid].blocks
	split_term := jt_term(m, split)
	assert split_term.op == .jmp && int(split_term.operands[0]) == left
	left_phis := jt_phi_pairs(m, left)
	assert left_phis[int(t_blk)] == y
	assert left_phis[split] == x
	assert left_phis.len == 2
	jt_assert_valid(m, 'thread critical output')
}

fn test_thread_jumps_returns_false_without_known_outcome() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fid := m.new_function('main.f', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	y := m.add_value(.argument, i64_t, 'y', 1)
	m.func_add_param(fid, x)
	m.func_add_param(fid, y)
	entry := m.add_block(fid, 'entry')
	t_blk := m.add_block(fid, 't')
	f_blk := m.add_block(fid, 'f')
	join := m.add_block(fid, 'join')
	left := m.add_block(fid, 'left')
	right := m.add_block(fid, 'right')
	zero := m.get_or_add_const(i64_t, '0')

	c := m.add_instr(.eq, entry, i64_t, [x, zero])
	m.add_instr(.br, entry, 0, [c, ssa.ValueID(t_blk), ssa.ValueID(f_blk)])
	m.add_instr(.jmp, t_blk, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, f_blk, 0, [ssa.ValueID(join)])
	p := m.add_instr(.phi, join, i64_t, [x, ssa.ValueID(t_blk), y, ssa.ValueID(f_blk)])
	m.add_instr(.br, join, 0, [p, ssa.ValueID(left), ssa.ValueID(right)])
	m.add_instr(.ret, left, 0, [m.get_or_add_const(i64_t, '1')])
	m.add_instr(.ret, right, 0, [zero])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	jt_assert_valid(m, 'thread no-op input')

	assert !thread_jumps(mut m)
	assert m.funcs[fid].blocks == [entry, t_blk, f_blk, join, left, right]
	jt_assert_valid(m, 'thread no-op output')
}

// A true edge of a wide integer condition proves `cond != 0`, not `cond == 1`.
fn test_jump_thread_wide_true_edge_does_not_record_one() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.wide_truth', word)
	cond := m.add_value(.argument, word, 'cond', 0)
	m.func_add_param(f, cond)
	mut known := map[ssa.ValueID]i64{}
	mut known_cmps := map[u64]bool{}
	assert jt_learn_fact(m, cond, true, mut known, mut known_cmps)
	assert cond !in known, 'wide true edge must not assume cond == 1'
	mut known_false := map[ssa.ValueID]i64{}
	assert jt_learn_fact(m, cond, false, mut known_false, mut known_cmps)
	assert known_false[cond] == 0
}

fn test_thread_jumps_does_not_reuse_previous_iteration_condition() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('counter', word)
	n := m.add_value(.argument, word, 'n', 0)
	m.func_add_param(f, n)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	zero := m.get_or_add_const(word, '0')
	one := m.get_or_add_const(word, '1')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	i := m.add_instr(.phi, header, word, [zero, ssa.ValueID(entry), ssa.ValueID(0), ssa.ValueID(body)])
	next := m.add_instr(.add, header, word, [i, one])
	m.instrs[m.values[i].index].operands[2] = next
	c := m.add_instr(.ult, header, bit, [next, n])
	m.add_instr(.br, header, 0, [c, ssa.ValueID(body), ssa.ValueID(done)])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	m.add_instr(.ret, done, 0, [zero])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	jt_assert_valid(m, 'counter input')
	_ := thread_jumps(mut m)
	assert int(jt_term(m, body).operands[0]) == header
	jt_assert_valid(m, 'counter output')
}
