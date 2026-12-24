module optimize

import v.ssa

// call_count builds `caller() i64 { return helper() }` with a one-instruction
// helper, optimizes it, and counts the calls left in the caller.
fn call_count(noinline bool) int {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	helper := m.new_function('main.helper', i64_t)
	helper_entry := m.add_block(helper, 'entry')
	m.add_instr(.ret, helper_entry, 0, [m.get_or_add_const(i64_t, '7')])
	caller := m.new_function('main.caller', i64_t)
	entry := m.add_block(caller, 'entry')
	helper_ref := m.add_value(.func_ref, i64_t, 'main.helper', helper)
	result := m.add_instr(.call, entry, i64_t, [helper_ref])
	m.add_instr(.ret, entry, 0, [result])
	if noinline {
		m.noinline_fns['main.helper'] = true
	}
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	mut calls := 0
	for blk in m.funcs[caller].blocks {
		for val_id in m.blocks[blk].instrs {
			val := m.values[val_id]
			if val.kind == .instruction && m.instrs[val.index].op == .call {
				calls++
			}
		}
	}
	return calls
}

fn test_small_function_is_inlined() {
	assert call_count(false) == 0
}

fn test_noinline_function_keeps_its_call() {
	assert call_count(true) == 1
}

// switch_count builds a caller of `pick(x) i64 { match x { 1 { 10 } 2 { 20 }
// else { 0 } } }`, lowered with `switch_`, and counts the calls left after
// inlining on `arch`.
fn switch_count(arch string) int {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{
		arch: arch
	}
	i64_t := m.type_store.get_int(64)
	pick := m.new_function('main.pick', i64_t)
	x := m.add_value(.argument, i64_t, 'x', 0)
	m.func_add_param(pick, x)
	pick_entry := m.add_block(pick, 'entry')
	one := m.add_block(pick, 'one')
	two := m.add_block(pick, 'two')
	other := m.add_block(pick, 'other')
	m.add_instr(.switch_, pick_entry, 0, [x, ssa.ValueID(other), m.get_or_add_const(i64_t, '1'),
		ssa.ValueID(one), m.get_or_add_const(i64_t, '2'), ssa.ValueID(two)])
	m.add_instr(.ret, one, 0, [m.get_or_add_const(i64_t, '10')])
	m.add_instr(.ret, two, 0, [m.get_or_add_const(i64_t, '20')])
	m.add_instr(.ret, other, 0, [m.get_or_add_const(i64_t, '0')])
	caller := m.new_function('main.caller', i64_t)
	y := m.add_value(.argument, i64_t, 'y', 0)
	m.func_add_param(caller, y)
	entry := m.add_block(caller, 'entry')
	pick_ref := m.add_value(.func_ref, i64_t, 'main.pick', pick)
	result := m.add_instr(.call, entry, i64_t, [pick_ref, y])
	m.add_instr(.ret, entry, 0, [result])
	inline_functions(mut m)
	mut calls := 0
	for blk in m.funcs[caller].blocks {
		for val_id in m.blocks[blk].instrs {
			val := m.values[val_id]
			if val.kind == .instruction && m.instrs[val.index].op == .call {
				calls++
			}
		}
	}
	return calls
}

fn test_native_inlines_a_function_with_a_switch() {
	assert switch_count('arm64') == 0
	assert switch_count('amd64') == 0
	assert switch_count('wasm32') == 1
}

fn test_inline_keeps_successive_calls_before_original_successor() {
	mut m := ssa.Module.new()
	callee := m.new_function('main.helper', 0)
	first := m.add_block(callee, 'entry')
	last := m.add_block(callee, 'exit')
	m.add_instr(.jmp, first, 0, [ssa.ValueID(last)])
	m.add_instr(.ret, last, 0, [])
	caller := m.new_function('main.caller', 0)
	entry := m.add_block(caller, 'entry')
	exit := m.add_block(caller, 'exit')
	ref := m.add_value(.func_ref, 0, 'main.helper', callee)
	m.add_instr(.call, entry, 0, [ref])
	m.add_instr(.call, entry, 0, [ref])
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(exit)])
	m.add_instr(.ret, exit, 0, [])
	inline_functions(mut m)
	blocks := m.funcs[caller].blocks
	assert blocks.len == 8
	assert blocks.first() == entry
	assert blocks.last() == exit
	for i in 0 .. blocks.len - 1 {
		jump := m.instrs[m.values[m.blocks[blocks[i]].instrs.last()].index]
		assert jump.op == .jmp
		assert jump.operands == [ssa.ValueID(blocks[i + 1])]
	}
}
