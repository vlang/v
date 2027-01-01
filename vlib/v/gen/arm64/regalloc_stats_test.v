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
	g.regalloc_build_predecessors(&func)
	g.regalloc_weight_loops(func.blocks.len)
	assert g.ra_loop_weight[..4] == [0, 2, 2, 0]
	hot := int(m.blocks[func.blocks[0]].instrs[0])
	cold := int(m.blocks[func.blocks[0]].instrs[1])
	third := int(m.blocks[func.blocks[0]].instrs[2])
	g.regalloc_add_interval(hot, 0)
	g.regalloc_add_interval(cold, 0)
	g.regalloc_add_interval(third, 1)
	g.ra_list[2].uses = 9
	g.ra_list[2].end = 2
	for bi, blk_id in func.blocks {
		for id in m.blocks[blk_id].instrs {
			g.regalloc_scan_operands(m.instrs[m.values[id].index], 5 + bi, bi, false, g.ra_loop_weight[bi])
		}
	}
	assert g.ra_list[0].uses == 1
	assert g.ra_list[0].loop_cost == 2
	assert g.ra_list[1].uses == 1
	assert g.ra_list[1].loop_cost == 0
	// Two registers, three overlapping intervals: the cold one is evicted.
	pairs := g.linear_scan([g.ra_list[0], g.ra_list[1], g.ra_list[2]], 19, 20, 0)
	assert pairs == 1
	assert g.regalloc_stats[0].evictions == 1
	assert g.value_home_reg(hot) != 0
	assert g.value_home_reg(cold) == 0
	assert g.value_home_reg(third) != 0
}

// PressureLoop is a function with one more value live across a loop than there
// are callee-saved registers. The loop calls a function, so that no value can
// stay in a caller-saved register.
struct PressureLoop {
mut:
	m      &ssa.Module = unsafe { nil }
	header int
	body   int
	exit   int
	hot    int
	cold   int
	warm   []int
}

// pressure_loop builds the blocks and values of a PressureLoop without their
// uses. The hot value is the parameter if `hot_param` is set, or else a local.
fn pressure_loop(hot_param bool) PressureLoop {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	func_id := m.new_function('pressure', i64_type)
	one := m.get_or_add_const(i64_type, '1')
	mut hot := 0
	if hot_param {
		hot = int(m.add_value(.argument, i64_type, 'hot', 0))
		m.func_add_param(func_id, hot)
	}
	entry := m.add_block(func_id, 'entry')
	header := m.add_block(func_id, 'header')
	body := m.add_block(func_id, 'body')
	exit := m.add_block(func_id, 'exit')
	if !hot_param {
		hot = int(m.add_instr(.add, entry, i64_type, [one, one]))
	}
	cold := m.add_instr(.add, entry, i64_type, [one, one])
	mut warm := []int{}
	for _ in 0 .. last_allocatable_reg - first_allocatable_reg {
		warm << int(m.add_instr(.add, entry, i64_type, [one, one]))
	}
	m.add_instr(.jmp, entry, ssa.TypeID(0), [ssa.ValueID(header)])
	cond := m.add_instr(.eq, header, m.type_store.get_int(1), [one, one])
	m.add_instr(.br, header, ssa.TypeID(0), [cond, ssa.ValueID(body), ssa.ValueID(exit)])
	callee := m.add_value(.func_ref, i64_type, 'leaf', 0)
	m.add_instr(.call, body, i64_type, [callee])
	return PressureLoop{
		m:      m
		header: header
		body:   body
		exit:   exit
		hot:    hot
		cold:   cold
		warm:   warm
	}
}

// read adds `count` reads of a value to a block.
fn (mut l PressureLoop) read(block int, value int, count int) {
	i64_type := l.m.type_store.get_int(64)
	one := l.m.get_or_add_const(i64_type, '1')
	for _ in 0 .. count {
		l.m.add_instr(.add, block, i64_type, [ssa.ValueID(value), one])
	}
}

// allocate terminates the blocks and allocates registers for the function.
fn (mut l PressureLoop) allocate() &Gen {
	i64_type := l.m.type_store.get_int(64)
	l.m.add_instr(.jmp, l.body, ssa.TypeID(0), [ssa.ValueID(l.header)])
	l.m.add_instr(.ret, l.exit, i64_type, [l.m.get_or_add_const(i64_type, '1')])
	mut g := prepared_gen(l.m)
	g.cur_func_index = 0
	func := l.m.funcs[0]
	g.regalloc_function(&func)
	return g
}

fn is_saved_register(home int) bool {
	return home >= first_allocatable_reg && home <= last_allocatable_reg
}

fn test_regalloc_function_keeps_local_read_in_loop() {
	mut l := pressure_loop(false)
	// The hot value has the fewest reads, but the only ones inside the loop.
	l.read(l.body, l.hot, 1)
	l.read(l.exit, l.cold, 2)
	for value in l.warm {
		l.read(l.exit, value, 4)
	}
	g := l.allocate()
	assert is_saved_register(g.value_home_reg(l.hot))
	assert g.value_home_reg(l.cold) == 0
	for value in l.warm {
		assert is_saved_register(g.value_home_reg(value))
	}
}

fn test_regalloc_function_keeps_parameter_read_in_loop() {
	mut l := pressure_loop(true)
	// The parameter needs the same loop weight as the locals: by plain counts
	// it has fewer reads than the cold value.
	l.read(l.body, l.hot, 4)
	l.read(l.exit, l.cold, 5)
	for value in l.warm {
		l.read(l.body, value, 2)
	}
	g := l.allocate()
	assert is_saved_register(g.value_home_reg(l.hot))
	assert g.value_home_reg(l.cold) == 0
	for value in l.warm {
		assert is_saved_register(g.value_home_reg(value))
	}
}
