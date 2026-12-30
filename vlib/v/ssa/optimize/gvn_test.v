module optimize

import v.ssa

fn gvn_assert_valid(m &ssa.Module) {
	errors := verify(m)
	assert errors.len == 0, if errors.len > 0 { errors[0].msg } else { '' }
}

fn test_gvn_eliminates_dominated_common_expression() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.cse', word)
	x := m.add_value(.argument, word, 'x', 0)
	y := m.add_value(.argument, word, 'y', 1)
	m.func_add_param(f, x)
	m.func_add_param(f, y)
	entry := m.add_block(f, 'entry')
	first := m.add_instr(.add, entry, word, [x, y])
	second := m.add_instr(.add, entry, word, [x, y])
	ret := m.add_instr(.ret, entry, 0, [second])

	assert gvn_optimize(mut m)
	gvn_assert_valid(m)
	assert m.blocks[entry].instrs == [first, second, ret]
	assert m.instrs[m.values[ret].index].operands == [first]
	assert m.values[second].uses.len == 0
}

fn test_gvn_does_not_eliminate_across_diamond() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.diamond', word)
	x := m.add_value(.argument, word, 'x', 0)
	y := m.add_value(.argument, word, 'y', 1)
	cond := m.add_value(.argument, bool_t, 'cond', 2)
	m.func_add_param(f, x)
	m.func_add_param(f, y)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	left := m.add_instr(.add, then_b, word, [x, y])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	right := m.add_instr(.add, else_b, word, [x, y])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, word, [left, ssa.ValueID(then_b), right, ssa.ValueID(else_b)])
	ret := m.add_instr(.ret, join, 0, [phi])

	assert !gvn_optimize(mut m)
	gvn_assert_valid(m)
	assert m.instrs[m.values[phi].index].operands.len == 4
	assert m.instrs[m.values[ret].index].operands == [phi]
}

fn test_gvn_applies_algebraic_identities() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.identities', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	zero := m.get_or_add_const(word, '0')
	zero_prod := m.add_instr(.mul, entry, word, [x, zero])
	identity_sum := m.add_instr(.add, entry, word, [x, zero])
	same := m.add_instr(.sub, entry, word, [x, x])
	sum := m.add_instr(.add, entry, word, [zero_prod, identity_sum])
	total := m.add_instr(.add, entry, word, [sum, same])
	ret := m.add_instr(.ret, entry, 0, [total])

	assert gvn_optimize(mut m)
	gvn_assert_valid(m)
	assert m.instrs[m.values[ret].index].operands == [x]
	assert m.values[zero_prod].uses.len == 0
	assert m.values[identity_sum].uses.len == 0
	assert m.values[same].uses.len == 0
}

fn test_gvn_collapses_equivalent_phis_to_dominating_value() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.phi', word)
	x := m.add_value(.argument, word, 'x', 0)
	y := m.add_value(.argument, word, 'y', 1)
	cond := m.add_value(.argument, bool_t, 'cond', 2)
	m.func_add_param(f, x)
	m.func_add_param(f, y)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	common := m.add_instr(.add, entry, word, [x, y])
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	left := m.add_instr(.add, then_b, word, [x, y])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	// Commutative operand order still numbers to the same value.
	right := m.add_instr(.add, else_b, word, [y, x])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, word, [left, ssa.ValueID(then_b), right, ssa.ValueID(else_b)])
	ret := m.add_instr(.ret, join, 0, [phi])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)

	assert gvn_optimize(mut m)
	gvn_assert_valid(m)
	assert m.instrs[m.values[ret].index].operands == [common]
	assert m.values[left].uses.len == 0
	assert m.values[right].uses.len == 0
	assert m.values[phi].uses.len == 0
}

fn test_gvn_keeps_calls_and_loads() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	ptr_t := m.type_store.get_ptr(word)
	f := m.new_function('main.side_effects', word)
	fn_ref := m.add_value(.func_ref, word, 'main.helper', -1)
	ptr := m.add_value(.argument, ptr_t, 'ptr', 0)
	m.func_add_param(f, ptr)
	entry := m.add_block(f, 'entry')
	c1 := m.add_instr(.call, entry, word, [fn_ref])
	c2 := m.add_instr(.call, entry, word, [fn_ref])
	l1 := m.add_instr(.load, entry, word, [ptr])
	l2 := m.add_instr(.load, entry, word, [ptr])
	sum := m.add_instr(.add, entry, word, [c1, c2])
	total := m.add_instr(.add, entry, word, [l1, l2])
	res := m.add_instr(.add, entry, word, [sum, total])
	m.add_instr(.ret, entry, 0, [res])

	assert !gvn_optimize(mut m)
	gvn_assert_valid(m)
	assert m.instrs[m.values[sum].index].operands == [c1, c2]
	assert m.instrs[m.values[total].index].operands == [l1, l2]
}

fn test_gvn_handles_copy_equivalence() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.copy', word)
	x := m.add_value(.argument, word, 'x', 0)
	y := m.add_value(.argument, word, 'y', 1)
	m.func_add_param(f, x)
	m.func_add_param(f, y)
	entry := m.add_block(f, 'entry')
	added := m.add_instr(.add, entry, word, [x, y])
	dest := m.add_value(.phi_result, word, 'dest', 0)
	copy := m.add_instr(.assign, entry, word, [dest, added])
	ret := m.add_instr(.ret, entry, 0, [copy])

	assert gvn_optimize(mut m)
	gvn_assert_valid(m)
	assert m.instrs[m.values[ret].index].operands == [added]
}
