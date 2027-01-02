module optimize

import v.ssa

struct TestParallelCopy {
	dest int
	src  int
}

fn resolve_test_parallel_copies(mut m ssa.Module, blk_id int, copies []TestParallelCopy) {
	mut dests := []int{cap: copies.len}
	mut srcs := []int{cap: copies.len}
	for copy in copies {
		dests << copy.dest
		srcs << copy.src
	}
	resolve_parallel_copies(mut m, blk_id, dests, srcs)
}

fn collect_parallel_assigns(m &ssa.Module, blk_id int) []TestParallelCopy {
	mut assigns := []TestParallelCopy{}
	for val_id in m.blocks[blk_id].instrs {
		if m.values[val_id].kind != .instruction {
			continue
		}
		instr := m.instrs[m.values[val_id].index]
		if instr.op != .assign {
			continue
		}
		assert instr.operands.len == 2
		assert instr.operands[0] != 0
		assert instr.operands[1] != 0
		assigns << TestParallelCopy{
			dest: instr.operands[0]
			src:  instr.operands[1]
		}
	}
	return assigns
}

fn block_has_phi_temp(m &ssa.Module, blk_id int) bool {
	for val_id in m.blocks[blk_id].instrs {
		if m.values[val_id].name.starts_with('phi_tmp_') {
			return true
		}
	}
	return false
}

fn test_parallel_copy_cycle_materializes_temp_in_block() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fn_id := m.new_function('f', 0)
	blk_id := m.add_block(fn_id, 'entry')

	c1 := m.get_or_add_const(i64_t, '1')
	c2 := m.get_or_add_const(i64_t, '2')
	a := m.add_instr(.add, blk_id, i64_t, [c1, c2])
	b := m.add_instr(.sub, blk_id, i64_t, [a, c1])
	ret := m.add_instr(.ret, blk_id, 0, [])

	resolve_test_parallel_copies(mut m, blk_id, [
		TestParallelCopy{
			dest: a
			src:  b
		},
		TestParallelCopy{
			dest: b
			src:  a
		},
	])

	mut temp_ids := []int{}
	for val_id in m.blocks[blk_id].instrs {
		if m.values[val_id].name.starts_with('phi_tmp_') {
			temp_ids << val_id
		}
	}
	assigns := collect_parallel_assigns(m, blk_id)

	assert temp_ids.len == 1
	assert assigns.len == 2
	// The temp and the copies are placed before the terminator.
	assert m.blocks[blk_id].instrs.last() == ret

	temp_id := temp_ids[0]
	mut has_temp_src := false
	for copy in assigns {
		if copy.src == temp_id {
			has_temp_src = true
		}
	}
	assert has_temp_src
}

fn test_parallel_copy_acyclic_chain_does_not_create_temp() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fn_id := m.new_function('f', 0)
	blk_id := m.add_block(fn_id, 'entry')

	c1 := m.get_or_add_const(i64_t, '1')
	c2 := m.get_or_add_const(i64_t, '2')
	b := m.add_instr(.add, blk_id, i64_t, [c1, c2])
	a := m.add_instr(.sub, blk_id, i64_t, [b, c1])
	c := m.add_instr(.mul, blk_id, i64_t, [a, c2])
	m.add_instr(.ret, blk_id, 0, [])

	resolve_test_parallel_copies(mut m, blk_id, [
		TestParallelCopy{
			dest: a
			src:  b
		},
		TestParallelCopy{
			dest: c
			src:  a
		},
	])

	assigns := collect_parallel_assigns(m, blk_id)

	assert !block_has_phi_temp(m, blk_id)
	assert assigns.len == 2
	// `c` must read the old `a` before `a` is overwritten.
	assert assigns[0].dest == c
	assert assigns[0].src == a
	assert assigns[1].dest == a
	assert assigns[1].src == b
}

fn test_parallel_copy_skips_self_copies() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fn_id := m.new_function('f', 0)
	blk_id := m.add_block(fn_id, 'entry')

	c1 := m.get_or_add_const(i64_t, '1')
	a := m.add_instr(.add, blk_id, i64_t, [c1, c1])
	m.add_instr(.ret, blk_id, 0, [])
	before := m.blocks[blk_id].instrs.clone()

	resolve_test_parallel_copies(mut m, blk_id, [
		TestParallelCopy{
			dest: a
			src:  a
		},
	])

	assert m.blocks[blk_id].instrs == before
}

fn test_eliminate_phi_nodes_cycle_assign_dests_are_phi_results() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	fn_id := m.new_function('f', 0)
	entry := m.add_block(fn_id, 'entry')
	join := m.add_block(fn_id, 'join')

	m.add_instr(.jmp, entry, 0, [ssa.ValueID(join)])

	zero := m.get_or_add_const(i64_t, '0')
	one := m.get_or_add_const(i64_t, '1')

	// Phi operands are (value, predecessor block id) pairs.
	phi_a := m.add_instr(.phi, join, i64_t, [zero, ssa.ValueID(entry)])
	phi_b := m.add_instr(.phi, join, i64_t, [phi_a, ssa.ValueID(entry)])
	// Make it a true cycle: a <- b, b <- a.
	m.instrs[m.values[phi_a].index].operands[0] = phi_b
	m.add_instr(.ret, join, 0, [one])
	build_cfg(mut m)

	eliminate_phi_nodes(mut m)

	mut saw_assign := false
	mut saw_temp := false
	for blk_id in m.funcs[fn_id].blocks {
		for val_id in m.blocks[blk_id].instrs {
			if m.values[val_id].name.starts_with('phi_tmp_') {
				saw_temp = true
			}
			if m.values[val_id].kind != .instruction {
				continue
			}
			instr := m.instrs[m.values[val_id].index]
			assert instr.op != .phi
			if instr.op == .assign {
				saw_assign = true
				// Phi destinations stay virtual values that only the copies define.
				dest := instr.operands[0]
				assert dest in [phi_a, phi_b]
				assert m.values[dest].kind == .phi_result
			}
		}
	}

	assert saw_assign
	assert saw_temp
	for err in verify(m) {
		assert !err.msg.contains('assign'), err.str()
	}
}

fn test_boolean_join_preserves_successor_phi_inputs() {
	for conflict in [false, true] {
		mut m := ssa.Module.new()
		bit := m.type_store.get_int(1)
		word := m.type_store.get_int(64)
		f := m.new_function('choose', word)
		a := m.add_value(.argument, bit, 'a', 0)
		b := m.add_value(.argument, bit, 'b', 1)
		m.func_add_param(f, a)
		m.func_add_param(f, b)
		entry := m.add_block(f, 'entry')
		left := m.add_block(f, 'left')
		right := m.add_block(f, 'right')
		join := m.add_block(f, 'join')
		yes := m.add_block(f, 'yes')
		no := m.add_block(f, 'no')
		zero := m.get_or_add_const(bit, '0')
		first := m.get_or_add_const(word, '17')
		second := m.get_or_add_const(word, '23')
		m.add_instr(.br, entry, 0, [a, ssa.ValueID(left), ssa.ValueID(right)])
		// When left already reaches no, redirecting left's other edge to
		// no would lose the distinction between the two incoming values.
		other := if conflict { no } else { yes }
		branch := m.add_instr(.br, left, 0, [b, ssa.ValueID(join), ssa.ValueID(other)])
		m.add_instr(.jmp, right, 0, [ssa.ValueID(join)])
		test := m.add_instr(.phi, join, bit, [zero, ssa.ValueID(left), b, ssa.ValueID(right)])
		m.add_instr(.br, join, 0, [test, ssa.ValueID(yes), ssa.ValueID(no)])
		result := m.add_instr(.phi, other, word, [first, ssa.ValueID(left), second, ssa.ValueID(join)])
		m.add_instr(.ret, other, 0, [result])
		m.add_instr(.ret, if conflict { yes } else { no }, 0, [first])
		build_cfg(mut m)
		rebuild_use_lists(mut m)
		assert thread_boolean_join(mut m, join) == !conflict
		build_cfg(mut m)
		remove_unreachable_blocks(mut m)
		build_cfg(mut m)
		prune_phi_operands(mut m)
		expected := if conflict { join } else { right }
		assert m.instrs[m.values[result].index].operands == [first, ssa.ValueID(left), second,
			ssa.ValueID(expected)]
		assert m.instrs[m.values[branch].index].operands[1] == if conflict { join } else { no }
		assert verify(m).len == 0
	}
}

// Inlining can leave a short-circuit guard and an inverse check of the same
// array length. Only the non-short-circuited edge knows the index is valid.
fn test_arm64_threaded_guard_reuses_length_only_on_the_checked_path() {
	for mode in ['same', 'store', 'other', 'join', 'atomic'] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{ arch: 'arm64' }
		bit := m.type_store.get_int(1)
		word := m.type_store.get_int(64)
		ptr := m.type_store.get_ptr(word)
		f := m.new_function('lookup', word)
		ok := m.add_value(.argument, bit, 'ok', 0)
		index := m.add_value(.argument, word, 'index', 1)
		length := m.add_value(.argument, ptr, 'length', 2)
		other := m.add_value(.argument, ptr, 'other', 3)
		for arg in [ok, index, length, other] {
			m.func_add_param(f, arg)
		}
		entry := m.add_block(f, 'entry')
		check := m.add_block(f, 'check')
		join := m.add_block(f, 'join')
		access := m.add_block(f, 'access')
		miss := m.add_block(f, 'miss')
		hit := m.add_block(f, 'hit')
		fallback := m.add_block(f, 'fallback')
		short := m.get_or_add_const(bit, if mode == 'join' { '1' } else { '0' })
		zero := m.get_or_add_const(word, '0')
		m.add_instr(.br, entry, 0, [ok, ssa.ValueID(check), ssa.ValueID(join)])
		n := m.add_instr(.load, check, word, [length])
		valid := m.add_instr(.ult, check, bit, [index, n])
		m.add_instr(.jmp, check, 0, [ssa.ValueID(join)])
		guard := m.add_instr(.phi, join, bit, [short, ssa.ValueID(entry), valid, ssa.ValueID(check)])
		m.add_instr(.br, join, 0, [guard, ssa.ValueID(access), ssa.ValueID(miss)])
		if mode == 'store' {
			m.add_instr(.store, access, 0, [zero, length])
		}
		n2 := m.add_instr(.load, access, word, [if mode == 'other' { other } else { length }])
		if mode == 'atomic' {
			m.instrs[m.values[n2].index].atomic_ord = .acquire
		}
		invalid := m.add_instr(.uge, access, bit, [index, n2])
		m.add_instr(.br, access, 0, [invalid, ssa.ValueID(fallback), ssa.ValueID(hit)])
		m.add_instr(.ret, miss, 0, [zero])
		m.add_instr(.ret, hit, 0, [index])
		m.add_instr(.ret, fallback, 0, [m.get_or_add_const(word, '-1')])
		optimize(mut m)
		assert verify(m).len == 0, mode
		assert (fallback in m.funcs[f].blocks) == (mode != 'same'), mode
	}
}
