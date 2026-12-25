module optimize

import v.ssa

// add_instr_before_term_in_test builds an instruction and inserts it before the
// block's terminator, matching the layout the SSA verifier expects.
fn add_instr_before_term_in_test(mut m ssa.Module, blk_id int, op ssa.OpCode, typ ssa.TypeID, operands []ssa.ValueID) ssa.ValueID {
	val_id := m.add_instr(op, blk_id, typ, operands)
	mut blk := m.blocks[blk_id]
	blk.instrs.delete_last()
	mut idx := blk.instrs.len
	if idx > 0 {
		last := blk.instrs.last()
		if m.instrs[m.values[last].index].op in [.ret, .br, .jmp, .switch_, .unreachable] {
			idx--
		}
	}
	mut ordered := []ssa.ValueID{cap: blk.instrs.len + 1}
	for i in 0 .. idx {
		ordered << blk.instrs[i]
	}
	ordered << val_id
	for i in idx .. blk.instrs.len {
		ordered << blk.instrs[i]
	}
	blk.instrs = ordered
	m.blocks[blk_id] = blk
	return val_id
}

// set_phi_backedge updates the incoming value for a given predecessor block.
fn set_phi_backedge(mut m ssa.Module, phi_val ssa.ValueID, pred int, value ssa.ValueID) {
	mut ins := m.instrs[m.values[phi_val].index]
	for i := 1; i < ins.operands.len; i += 2 {
		if int(ins.operands[i]) == pred {
			ins.operands[i - 1] = value
		}
	}
	m.instrs[m.values[phi_val].index] = ins
}

// find_first_phi returns the first phi value in blk_id, or 0.
fn find_first_phi(m &ssa.Module, blk_id int) ssa.ValueID {
	for vid in m.blocks[blk_id].instrs {
		if vid > 0 && vid < m.values.len && m.values[vid].kind == .instruction
			&& m.instrs[m.values[vid].index].op == .phi {
			return vid
		}
	}
	return 0
}

// build_simple_loop constructs entry -> header -> {body -> header, exit} with
// `iv = phi(0, iv + 1)` and `acc = phi(0, acc + body_value)`. It returns
// (module, arg, entry, header, body, exit, iv_phi, acc_phi).
fn build_simple_loop() (&ssa.Module, ssa.ValueID, int, int, int, int, ssa.ValueID, ssa.ValueID) {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	bool_t := m.type_store.get_int(1)
	func_id := m.new_function('loop', i32_t)
	arg := m.add_value(.argument, i32_t, 'n', 0)
	m.func_add_param(func_id, arg)
	entry := m.add_block(func_id, 'entry')
	header := m.add_block(func_id, 'header')
	body := m.add_block(func_id, 'body')
	exit_blk := m.add_block(func_id, 'exit')

	zero := m.get_or_add_const(i32_t, '0')
	one := m.get_or_add_const(i32_t, '1')
	add_instr_before_term_in_test(mut m, entry, .jmp, 0, [ssa.ValueID(header)])

	iv_phi := m.add_instr(.phi, header, i32_t, [zero, ssa.ValueID(entry), ssa.ValueID(0),
		ssa.ValueID(body)])
	acc_phi := m.add_instr(.phi, header, i32_t, [zero, ssa.ValueID(entry), ssa.ValueID(0),
		ssa.ValueID(body)])
	cmp := add_instr_before_term_in_test(mut m, header, .lt, bool_t, [iv_phi, arg])
	add_instr_before_term_in_test(mut m, header, .br, 0, [cmp, ssa.ValueID(body),
		ssa.ValueID(exit_blk)])

	iv_next := add_instr_before_term_in_test(mut m, body, .add, i32_t, [iv_phi, one])
	add_instr_before_term_in_test(mut m, body, .jmp, 0, [ssa.ValueID(header)])
	add_instr_before_term_in_test(mut m, exit_blk, .ret, 0, [acc_phi])
	set_phi_backedge(mut m, iv_phi, body, iv_next)
	set_phi_backedge(mut m, acc_phi, body, iv_next)
	return m, arg, entry, header, body, exit_blk, iv_phi, acc_phi
}

fn assert_loops_valid(mut m ssa.Module) {
	rebuild_use_lists(mut m)
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	verify_ssa(m, 'loops')
	assert verify(m).len == 0
}

fn test_licm_hoists_chained_pure_invariants() {
	mut m, arg, _entry, header, body, _exit, _iv_phi, acc_phi := build_simple_loop()
	i32_t := m.values[arg].typ
	seven := m.get_or_add_const(i32_t, '7')
	two := m.get_or_add_const(i32_t, '2')
	t1 := add_instr_before_term_in_test(mut m, body, .add, i32_t, [arg, seven])
	t2 := add_instr_before_term_in_test(mut m, body, .mul, i32_t, [t1, two])
	acc_next := add_instr_before_term_in_test(mut m, body, .add, i32_t, [acc_phi, t2])
	set_phi_backedge(mut m, acc_phi, body, acc_next)
	assert_loops_valid(mut m)

	assert optimize_loops(mut m)
	assert_loops_valid(mut m)

	assert m.blocks[header].preds.len == 2
	mut pre := -1
	for pred in m.blocks[header].preds {
		if pred != body {
			pre = int(pred)
		}
	}
	assert pre >= 0
	assert m.instrs[m.values[t1].index].block == pre
	assert m.instrs[m.values[t2].index].block == pre
	pre_instrs := m.blocks[pre].instrs
	assert pre_instrs.len == 3
	assert pre_instrs[0] == t1
	assert pre_instrs[1] == t2
	assert m.instrs[m.values[pre_instrs[2]].index].op == .jmp
}

fn test_licm_skips_calls_loads_and_trapping_divisions() {
	mut m, arg, entry, header, body, _exit, _iv_phi, acc_phi := build_simple_loop()
	i32_t := m.values[arg].typ
	ptr_t := m.type_store.get_ptr(i32_t)
	zero := m.get_or_add_const(i32_t, '0')
	two := m.get_or_add_const(i32_t, '2')
	callee := m.add_value(.func_ref, 0, 'callee', 0)
	slot := add_instr_before_term_in_test(mut m, entry, .alloca, ptr_t, [])
	add_instr_before_term_in_test(mut m, entry, .store, 0, [zero, slot])
	call_val := add_instr_before_term_in_test(mut m, body, .call, i32_t, [callee, arg])
	load_val := add_instr_before_term_in_test(mut m, body, .load, i32_t, [slot])
	div_val := add_instr_before_term_in_test(mut m, body, .sdiv, i32_t, [arg, two])
	acc1 := add_instr_before_term_in_test(mut m, body, .add, i32_t, [acc_phi, call_val])
	acc2 := add_instr_before_term_in_test(mut m, body, .add, i32_t, [acc_phi, load_val])
	acc3 := add_instr_before_term_in_test(mut m, body, .add, i32_t, [acc_phi, div_val])
	_ = acc1
	_ = acc2
	set_phi_backedge(mut m, acc_phi, body, acc3)
	assert_loops_valid(mut m)
	assert !optimize_loops(mut m)
	assert m.blocks.len == 4
	assert m.instrs[m.values[call_val].index].block == body
	assert m.instrs[m.values[load_val].index].block == body
	assert m.instrs[m.values[div_val].index].block == body
	assert_loops_valid(mut m)
}

fn test_licm_skips_loop_with_multiple_outside_predecessors() {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	bool_t := m.type_store.get_int(1)
	func_id := m.new_function('multi_entry', i32_t)
	arg := m.add_value(.argument, i32_t, 'n', 0)
	m.func_add_param(func_id, arg)
	entry := m.add_block(func_id, 'entry')
	left := m.add_block(func_id, 'left')
	right := m.add_block(func_id, 'right')
	header := m.add_block(func_id, 'header')
	body := m.add_block(func_id, 'body')
	exit_blk := m.add_block(func_id, 'exit')

	zero := m.get_or_add_const(i32_t, '0')
	one := m.get_or_add_const(i32_t, '1')
	seven := m.get_or_add_const(i32_t, '7')
	base := add_instr_before_term_in_test(mut m, entry, .mul, i32_t, [arg, seven])
	cond := add_instr_before_term_in_test(mut m, entry, .eq, bool_t, [arg, zero])
	add_instr_before_term_in_test(mut m, entry, .br, 0, [cond, ssa.ValueID(left), ssa.ValueID(right)])
	add_instr_before_term_in_test(mut m, left, .jmp, 0, [ssa.ValueID(header)])
	add_instr_before_term_in_test(mut m, right, .jmp, 0, [ssa.ValueID(header)])
	iv_phi := m.add_instr(.phi, header, i32_t, [zero, ssa.ValueID(left), zero, ssa.ValueID(right),
		ssa.ValueID(0), ssa.ValueID(body)])
	cmp := add_instr_before_term_in_test(mut m, header, .lt, bool_t, [iv_phi, arg])
	add_instr_before_term_in_test(mut m, header, .br, 0, [cmp, ssa.ValueID(body),
		ssa.ValueID(exit_blk)])
	iv_next := add_instr_before_term_in_test(mut m, body, .add, i32_t, [iv_phi, one])
	_ = add_instr_before_term_in_test(mut m, body, .add, i32_t, [base, one])
	add_instr_before_term_in_test(mut m, body, .jmp, 0, [ssa.ValueID(header)])
	add_instr_before_term_in_test(mut m, exit_blk, .ret, 0, [iv_phi])
	set_phi_backedge(mut m, iv_phi, body, iv_next)
	assert_loops_valid(mut m)

	assert !optimize_loops(mut m)
	assert m.blocks.len == 6
	assert_loops_valid(mut m)
}

fn test_iv_strength_reduction_replaces_scaled_multiply() {
	mut m, arg, _entry, header, body, _exit, iv_phi, acc_phi := build_simple_loop()
	i32_t := m.values[arg].typ
	four := m.get_or_add_const(i32_t, '4')
	off := add_instr_before_term_in_test(mut m, body, .mul, i32_t, [iv_phi, four])
	acc_next := add_instr_before_term_in_test(mut m, body, .add, i32_t, [acc_phi, off])
	set_phi_backedge(mut m, acc_phi, body, acc_next)
	assert_loops_valid(mut m)

	assert optimize_loops(mut m)
	assert_loops_valid(mut m)
	assert m.values[off].kind == .unknown
	aux_phi := find_first_phi(m, header)
	assert m.instrs[m.values[acc_next].index].operands[1] == aux_phi

	aux_ins := m.instrs[m.values[aux_phi].index]
	assert aux_ins.op == .phi
	assert aux_ins.operands.len == 4
	init := m.values[aux_ins.operands[0]]
	assert init.kind == .constant
	assert init.name == '0'
	assert int(aux_ins.operands[1]) == m.blocks[header].preds[0]
	aux_next := m.instrs[m.values[aux_ins.operands[2]].index]
	assert aux_next.op == .add
	assert aux_next.operands[0] == aux_phi
	assert m.values[aux_next.operands[1]].kind == .constant
	assert m.values[aux_next.operands[1]].name == '4'
	assert int(aux_ins.operands[3]) == body
}

fn test_iv_strength_reduction_with_nonconstant_init() {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	bool_t := m.type_store.get_int(1)
	func_id := m.new_function('iv_nonconst', i32_t)
	arg := m.add_value(.argument, i32_t, 'n', 0)
	m.func_add_param(func_id, arg)
	entry := m.add_block(func_id, 'entry')
	header := m.add_block(func_id, 'header')
	body := m.add_block(func_id, 'body')
	exit_blk := m.add_block(func_id, 'exit')

	zero := m.get_or_add_const(i32_t, '0')
	one := m.get_or_add_const(i32_t, '1')
	two := m.get_or_add_const(i32_t, '2')
	eight := m.get_or_add_const(i32_t, '8')
	start := add_instr_before_term_in_test(mut m, entry, .add, i32_t, [arg, two])
	add_instr_before_term_in_test(mut m, entry, .jmp, 0, [ssa.ValueID(header)])
	iv_phi := m.add_instr(.phi, header, i32_t, [start, ssa.ValueID(entry), ssa.ValueID(0),
		ssa.ValueID(body)])
	cmp := add_instr_before_term_in_test(mut m, header, .lt, bool_t, [iv_phi, arg])
	add_instr_before_term_in_test(mut m, header, .br, 0, [cmp, ssa.ValueID(body),
		ssa.ValueID(exit_blk)])
	iv_next := add_instr_before_term_in_test(mut m, body, .add, i32_t, [iv_phi, one])
	off := add_instr_before_term_in_test(mut m, body, .mul, i32_t, [iv_phi, eight])
	cmp2 := add_instr_before_term_in_test(mut m, body, .lt, bool_t, [off, arg])
	add_instr_before_term_in_test(mut m, body, .br, 0, [cmp2, ssa.ValueID(header),
		ssa.ValueID(exit_blk)])
	add_instr_before_term_in_test(mut m, exit_blk, .ret, 0, [iv_phi])
	set_phi_backedge(mut m, iv_phi, body, iv_next)
	assert_loops_valid(mut m)

	assert optimize_loops(mut m)
	assert_loops_valid(mut m)
	assert m.values[off].kind == .unknown
	aux_phi := find_first_phi(m, header)
	assert aux_phi != iv_phi
	aux_ins := m.instrs[m.values[aux_phi].index]
	aux_init := m.instrs[m.values[aux_ins.operands[0]].index]
	assert aux_init.op == .mul
	assert aux_init.block == entry
	assert aux_init.operands == [start, eight]
}

fn test_iv_strength_reduction_skips_escaping_multiply() {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	bool_t := m.type_store.get_int(1)
	func_id := m.new_function('escaping', i32_t)
	arg := m.add_value(.argument, i32_t, 'n', 0)
	m.func_add_param(func_id, arg)
	entry := m.add_block(func_id, 'entry')
	header := m.add_block(func_id, 'header')
	body := m.add_block(func_id, 'body')
	exit_blk := m.add_block(func_id, 'exit')

	zero := m.get_or_add_const(i32_t, '0')
	one := m.get_or_add_const(i32_t, '1')
	four := m.get_or_add_const(i32_t, '4')
	add_instr_before_term_in_test(mut m, entry, .jmp, 0, [ssa.ValueID(header)])
	iv_phi := m.add_instr(.phi, header, i32_t, [zero, ssa.ValueID(entry), ssa.ValueID(0),
		ssa.ValueID(body)])
	add_instr_before_term_in_test(mut m, header, .jmp, 0, [ssa.ValueID(body)])
	iv_next := add_instr_before_term_in_test(mut m, body, .add, i32_t, [iv_phi, one])
	off := add_instr_before_term_in_test(mut m, body, .mul, i32_t, [iv_phi, four])
	cmp := add_instr_before_term_in_test(mut m, body, .lt, bool_t, [iv_next, arg])
	add_instr_before_term_in_test(mut m, body, .br, 0, [cmp, ssa.ValueID(header),
		ssa.ValueID(exit_blk)])
	add_instr_before_term_in_test(mut m, exit_blk, .ret, 0, [off])
	set_phi_backedge(mut m, iv_phi, body, iv_next)
	assert_loops_valid(mut m)

	// `off` dominates the exit block, so replacing it with the header's
	// auxiliary phi would break dominance; strength reduction must decline.
	assert !optimize_loops(mut m)
	assert m.values[off].kind == .instruction
	assert_loops_valid(mut m)
}
