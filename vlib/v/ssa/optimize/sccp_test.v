module optimize

import v.ssa

fn sccp_assert_valid(m &ssa.Module) {
	assert verify(m).len == 0
}

// sccp_diamond builds `entry -> (then_b, else_b) -> join` with a phi in join.
// cond_y is the constant or argument tested in entry.
fn sccp_diamond(cond_y ssa.ValueID) (&ssa.Module, int, int, int, int, ssa.ValueID) {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.diamond', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	m.add_instr(.br, entry, 0, [cond_y, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	then_val := m.get_or_add_const(word, '10')
	else_val := m.get_or_add_const(word, '20')
	phi := m.add_instr(.phi, join, word, [then_val, ssa.ValueID(then_b), else_val, ssa.ValueID(else_b)])
	ret := m.add_instr(.ret, join, 0, [phi])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	return m, f, entry, then_b, else_b, ret
}

fn test_sccp_folds_constant_branch_and_arithmetic() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.const', word)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	three := m.get_or_add_const(word, '3')
	sum := m.add_instr(.add, entry, word, [one, two])
	m.add_instr(.br, entry, 0, [sum, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	doubled := m.add_instr(.mul, then_b, word, [sum, three])
	ret_then := m.add_instr(.ret, then_b, 0, [doubled])
	m.add_instr(.ret, else_b, 0, [m.get_or_add_const(word, '99')])

	assert sccp_optimize(mut m)
	sccp_assert_valid(m)
	assert m.funcs[f].blocks == [entry, then_b]
	term := m.instrs[m.values[m.blocks[entry].instrs.last()].index]
	assert term.op == .jmp
	assert term.operands == [ssa.ValueID(then_b)]
	assert m.blocks[then_b].instrs.last() == ret_then
	ret_val := m.values[m.instrs[m.values[ret_then].index].operands[0]]
	assert ret_val.kind == .constant
	assert ret_val.name == '9'
}

fn test_sccp_prunes_unreachable_phi_inputs() {
	mut m, f, entry, then_b, else_b, ret := sccp_diamond(0)
	// Set the branch condition to the constant 1.
	cond := m.get_or_add_const(m.type_store.get_int(1), '1')
	term_id := m.blocks[entry].instrs.last()
	m.rewrite_instruction(term_id, .br, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	join := int(m.instrs[m.values[m.blocks[then_b].instrs.last()].index].operands[0])
	build_cfg(mut m)
	rebuild_use_lists(mut m)

	assert sccp_optimize(mut m)
	sccp_assert_valid(m)
	assert m.funcs[f].blocks == [entry, then_b, join]
	term := m.instrs[m.values[m.blocks[entry].instrs.last()].index]
	assert term.op == .jmp
	assert term.operands == [ssa.ValueID(then_b)]
	ret_val := m.values[m.instrs[m.values[ret].index].operands[0]]
	assert ret_val.kind == .constant
	assert ret_val.name == '10'
}

fn test_sccp_keeps_dynamic_branch_and_phi() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.dynamic', word)
	cond := m.add_value(.argument, bool_t, 'cond', 0)
	m.func_add_param(f, cond)
	entry := m.add_block(f, 'entry')
	then_b := m.add_block(f, 'then')
	else_b := m.add_block(f, 'else')
	join := m.add_block(f, 'join')
	m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
	m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
	m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
	phi := m.add_instr(.phi, join, word, [m.get_or_add_const(word, '10'), ssa.ValueID(then_b),
		m.get_or_add_const(word, '20'), ssa.ValueID(else_b)])
	zero := m.get_or_add_const(word, '0')
	added := m.add_instr(.add, join, word, [phi, zero])
	m.add_instr(.ret, join, 0, [added])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)

	assert !sccp_optimize(mut m)
	sccp_assert_valid(m)
	assert m.instrs[m.values[m.blocks[entry].instrs.last()].index].op == .br
	assert m.instrs[m.values[phi].index].operands.len == 4
	assert m.instrs[m.values[added].index].operands == [phi, zero]
}

// A loop-carried phi with a varying value must stay overdefined.
fn test_sccp_keeps_varying_loop_phi() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.loop', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	exit := m.add_block(f, 'exit')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	i := m.add_instr(.phi, header, word, [m.get_or_add_const(word, '0'), ssa.ValueID(entry),
		ssa.ValueID(0), ssa.ValueID(body)])
	limit := m.get_or_add_const(word, '3')
	cond := m.add_instr(.lt, header, bool_t, [i, limit])
	m.add_instr(.br, header, 0, [cond, ssa.ValueID(body), ssa.ValueID(exit)])
	one := m.get_or_add_const(word, '1')
	next := m.add_instr(.add, body, word, [i, one])
	m.rewrite_instruction(i, .phi, [m.get_or_add_const(word, '0'), ssa.ValueID(entry), next,
		ssa.ValueID(body)])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	m.add_instr(.ret, exit, 0, [i])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)

	assert !sccp_optimize(mut m)
	sccp_assert_valid(m)
	assert m.instrs[m.values[m.blocks[header].instrs.last()].index].op == .br
}

// A self-referential phi with a single constant entry resolves to that constant.
fn test_sccp_resolves_constant_phi_in_loop() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bool_t := m.type_store.get_int(1)
	f := m.new_function('main.const_phi_loop', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	exit := m.add_block(f, 'exit')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	seven := m.get_or_add_const(word, '7')
	p := m.add_instr(.phi, header, word, [seven, ssa.ValueID(entry), ssa.ValueID(0), ssa.ValueID(body)])
	cond := m.add_instr(.lt, header, bool_t, [x, m.get_or_add_const(word, '3')])
	m.add_instr(.br, header, 0, [cond, ssa.ValueID(body), ssa.ValueID(exit)])
	m.rewrite_instruction(p, .phi, [seven, ssa.ValueID(entry), p, ssa.ValueID(body)])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(header)])
	ret := m.add_instr(.ret, exit, 0, [p])
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)

	assert sccp_optimize(mut m)
	sccp_assert_valid(m)
	ret_val := m.values[m.instrs[m.values[ret].index].operands[0]]
	assert ret_val.kind == .constant
	assert ret_val.name == '7'
	assert m.instrs[m.values[m.blocks[header].instrs.last()].index].op == .br
}

fn test_sccp_folds_constant_switch() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.switch', word)
	entry := m.add_block(f, 'entry')
	one := m.add_block(f, 'one')
	two := m.add_block(f, 'two')
	def := m.add_block(f, 'default')
	two_val := m.get_or_add_const(word, '2')
	m.add_instr(.switch_, entry, 0, [two_val, ssa.ValueID(def), m.get_or_add_const(word, '1'),
		ssa.ValueID(one), two_val, ssa.ValueID(two)])
	m.add_instr(.ret, one, 0, [m.get_or_add_const(word, '10')])
	ret_two := m.add_instr(.ret, two, 0, [m.get_or_add_const(word, '20')])
	m.add_instr(.ret, def, 0, [m.get_or_add_const(word, '30')])

	assert sccp_optimize(mut m)
	sccp_assert_valid(m)
	assert m.funcs[f].blocks == [entry, two]
	term := m.instrs[m.values[m.blocks[entry].instrs.last()].index]
	assert term.op == .jmp
	assert term.operands == [ssa.ValueID(two)]
	assert m.blocks[two].instrs.last() == ret_two
}

fn test_sccp_does_not_fold_division_by_zero_or_undef() {
	for use_undef in [false, true] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bool_t := m.type_store.get_int(1)
		f := m.new_function('main.unsafe', word)
		entry := m.add_block(f, 'entry')
		then_b := m.add_block(f, 'then')
		else_b := m.add_block(f, 'else')
		join := m.add_block(f, 'join')
		mut cond := ssa.ValueID(0)
		if use_undef {
			cond = m.get_or_add_const(bool_t, 'undef')
		} else {
			cond = m.add_instr(.udiv, entry, word, [m.get_or_add_const(word, '10'),
				m.get_or_add_const(word, '0')])
		}
		m.add_instr(.br, entry, 0, [cond, ssa.ValueID(then_b), ssa.ValueID(else_b)])
		m.add_instr(.jmp, then_b, 0, [ssa.ValueID(join)])
		m.add_instr(.jmp, else_b, 0, [ssa.ValueID(join)])
		phi := m.add_instr(.phi, join, word, [m.get_or_add_const(word, '1'), ssa.ValueID(then_b),
			m.get_or_add_const(word, '2'), ssa.ValueID(else_b)])
		m.add_instr(.ret, join, 0, [phi])
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)

		assert !sccp_optimize(mut m)
		sccp_assert_valid(m)
		assert m.instrs[m.values[m.blocks[entry].instrs.last()].index].op == .br
		assert m.instrs[m.values[phi].index].operands.len == 4
	}
}

// A left zero in `0 * x` must fold to 0, not to x.
fn test_sccp_left_zero_mul_folds_to_zero() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('main.left_zero_mul', word)
	x := m.add_value(.argument, word, 'x', 0)
	m.func_add_param(f, x)
	entry := m.add_block(f, 'entry')
	zero := m.get_or_add_const(word, '0')
	prod := m.add_instr(.mul, entry, word, [zero, x])
	m.add_instr(.ret, entry, 0, [prod])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	assert sccp_optimize(mut m)
	term := m.instrs[m.values[m.blocks[entry].instrs.last()].index]
	assert m.values[term.operands[0]].kind == .constant
	assert m.values[term.operands[0]].name == '0'
	sccp_assert_valid(m)
}
