module arm64

import v.ssa

// simple_module builds `fn add(a i64, b i64) i64 { return (a + b) * 3 }`.
fn simple_module() &ssa.Module {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	func_id := m.new_function('add', i64_type)
	a := m.add_value(.argument, i64_type, 'a', 0)
	b := m.add_value(.argument, i64_type, 'b', 1)
	m.func_add_param(func_id, a)
	m.func_add_param(func_id, b)
	entry := m.add_block(func_id, 'entry')
	sum := m.add_instr(.add, entry, i64_type, [a, b])
	three := m.get_or_add_const(i64_type, '3')
	product := m.add_instr(.mul, entry, i64_type, [sum, three])
	m.add_instr(.ret, entry, i64_type, [product])
	return m
}

// prepared_gen returns a generator with the value tables of the first function
// ready for allocation, and with statistics enabled.
fn prepared_gen(m &ssa.Module) &Gen {
	mut g := Gen.new(m)
	g.enable_regalloc_stats(true)
	func := m.funcs[0]
	g.reset_value_slots(&func)
	g.reset_block_offsets(&func)
	g.ensure_regalloc_tables(&func)
	return g
}

fn test_regalloc_stats_are_collected_only_when_enabled() {
	m := simple_module()
	mut disabled := Gen.new(m)
	disabled.gen_func(0)
	assert disabled.regalloc_stats.len == 0

	mut g := Gen.new(m)
	g.enable_regalloc_stats(false)
	g.gen_func(0)
	stats := g.regalloc_stats[0]
	assert stats.name == 'add'
	assert stats.int_regs + stats.float_regs + stats.stack == stats.intervals
	assert stats.stats_line('arm64').starts_with('arm64 regalloc add ')
}

fn test_regalloc_stats_classify_homes() {
	m := simple_module()
	mut g := prepared_gen(m)
	func := m.funcs[0]
	g.cur_func_index = 0
	a := func.params[0]
	b := func.params[1]
	instrs := m.blocks[func.blocks[0]].instrs
	product := int(instrs[instrs.len - 2])
	g.ra_integers << LiveInterval{
		value: a
		uses:  2
		start: 0
		end:   4
	}
	g.ra_floats << LiveInterval{
		value: b
		uses:  2
		start: 1
		end:   5
	}
	g.regalloc_assign_home(a, 19, 0)
	g.regalloc_assign_home(b, 8, float_home_base)
	g.regalloc_assign_home(product, 0, folded_copy_home)
	g.record_regalloc_stats(&func, 1)
	stats := g.regalloc_stats[0]
	assert stats.intervals == 2
	assert stats.int_regs == 1
	assert stats.float_regs == 1
	assert stats.stack == 0
	assert stats.folded == 1
	assert stats.pairs == 1
}

fn test_linear_scan_counts_evictions() {
	m := simple_module()
	mut g := prepared_gen(m)
	g.cur_func_index = 0
	func := m.funcs[0]
	a := func.params[0]
	b := func.params[1]
	instrs := m.blocks[func.blocks[0]].instrs
	product := int(instrs[instrs.len - 2])
	// Two registers, three overlapping intervals: the last one has the most
	// uses, so it evicts the least used holder.
	intervals := [
		LiveInterval{
			value: a
			uses:  1
			start: 0
			end:   10
		},
		LiveInterval{
			value: b
			uses:  5
			start: 1
			end:   9
		},
		LiveInterval{
			value: product
			uses:  9
			start: 2
			end:   3
		},
	]
	pairs := g.linear_scan(intervals, 19, 20, 0)
	assert pairs == 1
	assert g.regalloc_stats[0].evictions == 1
	assert g.value_home_reg(product) != 0
}

// loop_with_cold_and_hot_uses builds a loop with one value read in the body
// and another read only after the loop leaves.
fn loop_with_cold_and_hot_uses() &ssa.Module {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	bool_type := m.type_store.get_int(1)
	func_id := m.new_function('loop', i64_type)
	one := m.get_or_add_const(i64_type, '1')
	entry := m.add_block(func_id, 'entry')
	header := m.add_block(func_id, 'header')
	body := m.add_block(func_id, 'body')
	exit_block := m.add_block(func_id, 'exit')
	hot := m.add_instr(.add, entry, i64_type, [one, one])
	cold := m.add_instr(.add, entry, i64_type, [one, one])
	third := m.add_instr(.add, entry, i64_type, [one, one])
	m.add_instr(.jmp, entry, ssa.TypeID(0), [ssa.ValueID(header)])
	cond := m.add_instr(.eq, header, bool_type, [one, one])
	m.add_instr(.br, header, ssa.TypeID(0), [cond, ssa.ValueID(body), ssa.ValueID(exit_block)])
	used_hot := m.add_instr(.add, body, i64_type, [hot, one])
	m.add_instr(.jmp, body, ssa.TypeID(0), [ssa.ValueID(header)])
	used_cold := m.add_instr(.add, exit_block, i64_type, [cold, one])
	m.add_instr(.ret, exit_block, i64_type, [used_cold])
	_ = used_hot
	return m
}

fn test_loop_weighted_spill_cost_protects_loop_values() {
	m := loop_with_cold_and_hot_uses()
	mut g := prepared_gen(m)
	g.cur_func_index = 0
	func := m.funcs[0]
	for bi, blk_id in func.blocks {
		g.ra_block_index[int(blk_id) - g.block_offset_base] = bi + 1
	}
	depths := g.regalloc_loop_depths(&func)
	assert depths.len == 4
	assert depths[0] == 0
	assert depths[1] == 1
	assert depths[2] == 1
	assert depths[3] == 0
	hot := int(m.blocks[func.blocks[0]].instrs[1])
	cold := int(m.blocks[func.blocks[0]].instrs[2])
	third := int(m.blocks[func.blocks[0]].instrs[3])
	g.regalloc_add_interval(hot, 0)
	g.regalloc_add_interval(cold, 0)
	g.regalloc_add_interval(third, 1)
	g.ra_list[0].uses = 1
	g.ra_list[0].end = 5
	g.ra_list[1].uses = 1
	g.ra_list[1].end = 7
	g.ra_list[2].uses = 3
	g.ra_list[2].end = 2
	g.ra_value_block[hot - g.slot_value_base] = 0
	g.ra_value_block[cold - g.slot_value_base] = 0
	g.ra_value_block[third - g.slot_value_base] = 0
	g.regalloc_add_use(0, 2, 5)
	g.regalloc_add_use(1, 3, 7)
	g.regalloc_weight_loop_intervals(depths)
	assert g.ra_list[0].spill_cost == 3
	assert g.ra_list[1].spill_cost == 1
	g.ra_list[2].spill_cost = 9
	// Two registers, three overlapping intervals: the cold one is evicted.
	pairs := g.linear_scan([g.ra_list[0], g.ra_list[1], g.ra_list[2]], 19, 20, 0)
	assert pairs == 1
	assert g.regalloc_stats[0].evictions == 1
	assert g.value_home_reg(hot) != 0
	assert g.value_home_reg(cold) == 0
	assert g.value_home_reg(third) != 0
}
