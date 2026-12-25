module optimize

import v.ssa

// spec_build_module builds `main.mode(x, y)` with a branch on `x == 1` and a
// `main.caller(arg)` that calls `mode` once per entry in `consts`, passing that
// SSA constant as `x` and `arg` as `y`.
fn spec_build_module(consts []i64) &ssa.Module {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	callee := m.new_function('main.mode', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	y := m.add_value(.argument, i64_t, 'y', 1)
	m.func_add_param(callee, x)
	m.func_add_param(callee, y)
	entry := m.add_block(callee, 'entry')
	one := m.add_block(callee, 'one')
	zero := m.add_block(callee, 'zero')
	cmp := m.add_instr(.eq, entry, i64_t, [x, m.get_or_add_const(i64_t, '1')])
	m.add_instr(.br, entry, 0, [cmp, ssa.ValueID(one), ssa.ValueID(zero)])
	m.add_instr(.ret, one, 0, [m.get_or_add_const(i64_t, '10')])
	m.add_instr(.ret, zero, 0, [y])

	caller := m.new_function('main.caller', i64_t)
	arg := m.add_value(.argument, i64_t, 'arg', 0)
	m.func_add_param(caller, arg)
	c_entry := m.add_block(caller, 'entry')
	ref := m.add_value(.func_ref, i64_t, 'main.mode', callee)
	mut acc := arg
	for c in consts {
		cv := m.get_or_add_const(i64_t, c.str())
		call := m.add_instr(.call, c_entry, i64_t, [ref, cv, arg])
		acc = m.add_instr(.add, c_entry, i64_t, [acc, call])
	}
	m.add_instr(.ret, c_entry, 0, [acc])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	verify_ssa(m, 'specialize test input')
	return m
}

// spec_count_calls counts direct calls in a function whose func_ref names `name`.
fn spec_count_calls(m &ssa.Module, caller int, name string) int {
	mut count := 0
	for blk in m.funcs[caller].blocks {
		for val_id in m.blocks[blk].instrs {
			if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
				continue
			}
			instr := m.instrs[m.values[val_id].index]
			if instr.op == .call && instr.operands.len > 0 {
				ref := m.values[instr.operands[0]]
				if ref.kind == .func_ref && ref.name == name {
					count++
				}
			}
		}
	}
	return count
}

fn test_specialize_binds_constant_argument_and_enables_folding() {
	mut m := spec_build_module([1, 2])
	assert specialize_constant_args(mut m)
	assert m.funcs.len == 4
	assert spec_count_calls(m, 1, 'main.mode') == 0

	mut clones := 0
	for func in m.funcs {
		if func.name.starts_with('main.mode.spec_') {
			clones++
			assert func.params.len == 1
			entry := func.blocks[0]
			term_id := m.blocks[entry].instrs.last()
			entry_term := m.instrs[m.values[term_id].index]
			assert entry_term.op == .br
		}
	}
	assert clones == 2

	// Subsequent folding and branch folding removes both dead branches.
	constant_fold(mut m)
	branch_fold(mut m)
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
	rebuild_use_lists(mut m)
	verify_ssa(m, 'specialize test folded')
	assert verify(m).len == 0

	for func in m.funcs {
		if func.name.starts_with('main.mode.spec_') {
			entry := func.blocks[0]
			term := m.instrs[m.values[m.blocks[entry].instrs.last()].index]
			assert term.op == .jmp
		}
	}
}

fn test_specialize_reuses_one_clone_for_identical_signature() {
	mut m := spec_build_module([3, 3])
	assert specialize_constant_args(mut m)
	assert m.funcs.len == 3
	mut clone_name := ''
	for func in m.funcs {
		if func.name.starts_with('main.mode.spec_') {
			clone_name = func.name
			assert func.params.len == 1
		}
	}
	assert clone_name != ''
	assert spec_count_calls(m, 1, 'main.mode') == 0
	assert spec_count_calls(m, 1, clone_name) == 2
	verify_ssa(m, 'specialize reuse')
	assert verify(m).len == 0
}

fn test_specialize_bounds_clones_per_callee() {
	mut m := spec_build_module([1, 2, 3, 4, 5, 6])
	assert specialize_constant_args(mut m)
	assert m.funcs.len == 5 // original callee + caller + 3 clones
	assert spec_count_calls(m, 1, 'main.mode') == 3
	verify_ssa(m, 'specialize cap')
	assert verify(m).len == 0
}

fn test_specialize_skips_nonconstant_noinline_and_extern_callees() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	callee := m.new_function('main.identity', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	m.func_add_param(callee, x)
	entry := m.add_block(callee, 'entry')
	m.add_instr(.ret, entry, 0, [x])
	caller := m.new_function('main.caller', i64_t)
	arg := m.add_value(.argument, i64_t, 'arg', 0)
	m.func_add_param(caller, arg)
	c_entry := m.add_block(caller, 'entry')
	ref := m.add_value(.func_ref, i64_t, 'main.identity', callee)
	call := m.add_instr(.call, c_entry, i64_t, [ref, arg])
	m.add_instr(.ret, c_entry, 0, [call])
	build_cfg(mut m)
	rebuild_use_lists(mut m)

	assert !specialize_constant_args(mut m)
	assert m.funcs.len == 2

	m.noinline_fns['main.identity'] = true
	arg_const := m.get_or_add_const(i64_t, '7')
	m.rewrite_instruction(call, .call, [ref, arg_const])
	rebuild_use_lists(mut m)
	assert !specialize_constant_args(mut m)
	assert m.funcs.len == 2
	m.noinline_fns.delete('main.identity')

	ext := m.new_function('C.ext', i64_t)
	m.func_set_c_extern(ext, true)
	ext_ref := m.add_value(.func_ref, i64_t, 'C.ext', ext)
	m.rewrite_instruction(call, .call, [ext_ref, arg_const])
	rebuild_use_lists(mut m)
	assert !specialize_constant_args(mut m)
	assert m.funcs.len == 3
	verify_ssa(m, 'specialize skips')
}

fn test_specialize_skips_recursive_callee() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	callee := m.new_function('main.rec', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	m.func_add_param(callee, x)
	entry := m.add_block(callee, 'entry')
	ref := m.add_value(.func_ref, i64_t, 'main.rec', callee)
	inner := m.add_instr(.call, entry, i64_t, [ref, x])
	m.add_instr(.ret, entry, 0, [inner])
	caller := m.new_function('main.caller', i64_t)
	c_entry := m.add_block(caller, 'entry')
	outer := m.add_instr(.call, c_entry, i64_t, [ref, m.get_or_add_const(i64_t, '1')])
	m.add_instr(.ret, c_entry, 0, [outer])
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	verify_ssa(m, 'specialize recursion input')

	assert !specialize_constant_args(mut m)
	assert m.funcs.len == 2
}
