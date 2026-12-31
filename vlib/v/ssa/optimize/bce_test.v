module optimize

import v.ssa

fn bce_count_fail_blocks(m &ssa.Module, fi int) int {
	mut n := 0
	for bid in m.funcs[fi].blocks {
		if m.blocks[bid].name.starts_with('bounds_fail') {
			n++
		}
	}
	return n
}

fn bce_make_loop_module(init_val string, cmp_op ssa.OpCode, step_val string) (&ssa.Module, int) {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	i1_t := m.type_store.get_int(1)
	f := m.new_function('loop_fn', i64_t)
	len_arg := m.add_value(.argument, i64_t, 'len', 0)
	m.func_add_param(f, len_arg)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	bounds_fail := m.add_block(f, 'bounds_fail')
	bounds_ok := m.add_block(f, 'bounds_ok')
	exit := m.add_block(f, 'exit')

	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	phi := m.add_instr(.phi, header, i64_t, [])
	cond := m.add_instr(cmp_op, header, i1_t, [phi, len_arg])
	m.add_instr(.br, header, 0, [cond, ssa.ValueID(body), ssa.ValueID(exit)])

	fail_cond := m.add_instr(.uge, body, i1_t, [phi, len_arg])
	m.add_instr(.br, body, 0, [fail_cond, ssa.ValueID(bounds_fail), ssa.ValueID(bounds_ok)])

	m.add_instr(.unreachable, bounds_fail, 0, [])

	next := m.add_instr(.add, bounds_ok, i64_t, [phi, m.get_or_add_const(i64_t, step_val)])
	m.add_instr(.jmp, bounds_ok, 0, [ssa.ValueID(header)])

	m.add_instr(.ret, exit, 0, [phi])

	// Wire phi operands now that `next` exists.
	m.rewrite_instruction(phi, .phi, [
		m.get_or_add_const(i64_t, init_val),
		ssa.ValueID(entry),
		next,
		ssa.ValueID(bounds_ok),
	])
	return m, f
}

fn test_bce_eliminates_canonical_counted_loop_bounds_check() {
	mut m, f := bce_make_loop_module('0', .lt, '1')
	assert bce_count_fail_blocks(m, f) == 1
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	assert bce_count_fail_blocks(m, f) == 0, 'canonical 0 <= i < len loop bounds check must be eliminated'
}

fn test_bce_keeps_negative_start_bounds_check() {
	mut m, f := bce_make_loop_module('-1', .lt, '1')
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	assert bce_count_fail_blocks(m, f) == 1, 'negative initial index must retain bounds_fail trap'
}

fn test_bce_keeps_off_by_one_loop_bounds_check() {
	mut m, f := bce_make_loop_module('0', .le, '1')
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	assert bce_count_fail_blocks(m, f) == 1, 'i <= len loop must retain bounds_fail trap'
}

fn test_bce_keeps_stride_two_signed_overflow_risk_check() {
	mut m, f := bce_make_loop_module('0', .lt, '2')
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	assert bce_count_fail_blocks(m, f) == 1, 'step=2 with arbitrary i64 len must retain bounds_fail trap'
}

fn test_bce_eliminates_dominated_duplicate_guard_and_keeps_unproven() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	i1_t := m.type_store.get_int(1)

	// Duplicate dominated check: second check must be eliminated, first kept.
	f := m.new_function('dup_guard', i64_t)
	idx := m.add_value(.argument, i64_t, 'idx', 0)
	len := m.add_value(.argument, i64_t, 'len', 1)
	m.func_add_param(f, idx)
	m.func_add_param(f, len)
	entry := m.add_block(f, 'entry')
	fail1 := m.add_block(f, 'bounds_fail_1')
	ok1 := m.add_block(f, 'bounds_ok_1')
	fail2 := m.add_block(f, 'bounds_fail_2')
	ok2 := m.add_block(f, 'bounds_ok_2')
	c1 := m.add_instr(.uge, entry, i1_t, [idx, len])
	m.add_instr(.br, entry, 0, [c1, ssa.ValueID(fail1), ssa.ValueID(ok1)])
	m.add_instr(.unreachable, fail1, 0, [])
	c2 := m.add_instr(.uge, ok1, i1_t, [idx, len])
	m.add_instr(.br, ok1, 0, [c2, ssa.ValueID(fail2), ssa.ValueID(ok2)])
	m.add_instr(.unreachable, fail2, 0, [])
	m.add_instr(.ret, ok2, 0, [idx])

	// Unproven check: must stay.
	uf := m.new_function('unproven', i64_t)
	uidx := m.add_value(.argument, i64_t, 'idx', 0)
	ulen := m.add_value(.argument, i64_t, 'len', 1)
	m.func_add_param(uf, uidx)
	m.func_add_param(uf, ulen)
	ue := m.add_block(uf, 'entry')
	ufail := m.add_block(uf, 'bounds_fail_u')
	uok := m.add_block(uf, 'bounds_ok_u')
	uc := m.add_instr(.uge, ue, i1_t, [uidx, ulen])
	m.add_instr(.br, ue, 0, [uc, ssa.ValueID(ufail), ssa.ValueID(uok)])
	m.add_instr(.unreachable, ufail, 0, [])
	m.add_instr(.ret, uok, 0, [uidx])

	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	assert bce_count_fail_blocks(m, f) == 1, 'first check must remain, second dominated check must be eliminated'
	assert bce_count_fail_blocks(m, uf) == 1, 'unproven check must remain'
}

fn test_bce_eliminates_zext_i32_loop_index_check() {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	i64_t := m.type_store.get_int(64)
	i1_t := m.type_store.get_int(1)
	f := m.new_function('i32_loop', i32_t)
	len32 := m.add_value(.argument, i32_t, 'len', 0)
	m.func_add_param(f, len32)
	entry := m.add_block(f, 'entry')
	header := m.add_block(f, 'header')
	body := m.add_block(f, 'body')
	fail := m.add_block(f, 'bounds_fail')
	ok := m.add_block(f, 'bounds_ok')
	exit := m.add_block(f, 'exit')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(header)])
	phi := m.add_instr(.phi, header, i32_t, [])
	cond := m.add_instr(.lt, header, i1_t, [phi, len32])
	m.add_instr(.br, header, 0, [cond, ssa.ValueID(body), ssa.ValueID(exit)])
	idx64 := m.add_instr(.sext, body, i64_t, [phi])
	len64 := m.add_instr(.zext, body, i64_t, [len32])
	oob := m.add_instr(.uge, body, i1_t, [idx64, len64])
	m.add_instr(.br, body, 0, [oob, ssa.ValueID(fail), ssa.ValueID(ok)])
	m.add_instr(.unreachable, fail, 0, [])
	next := m.add_instr(.add, ok, i32_t, [phi, m.get_or_add_const(i32_t, '1')])
	m.add_instr(.jmp, ok, 0, [ssa.ValueID(header)])
	m.add_instr(.ret, exit, 0, [phi])
	m.rewrite_instruction(phi, .phi, [
		m.get_or_add_const(i32_t, '0'),
		ssa.ValueID(entry),
		next,
		ssa.ValueID(ok),
	])
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	assert bce_count_fail_blocks(m, f) == 0, 'sext(i32) vs zext(i32 len) inside canonical loop must be eliminated'
}

fn test_bce_slice_start_guard() {
	mut m := ssa.Module.new()
	i64_t := m.type_store.get_int(64)
	i1_t := m.type_store.get_int(1)
	f := m.new_function('slice_guard', i64_t)
	start := m.add_value(.argument, i64_t, 'start', 0)
	m.func_add_param(f, start)
	entry := m.add_block(f, 'entry')
	guarded := m.add_block(f, 'guarded')
	fail := m.add_block(f, 'bounds_fail_slice')
	ok := m.add_block(f, 'bounds_ok_slice')
	exit := m.add_block(f, 'exit')
	zero := m.get_or_add_const(i64_t, '0')
	nonneg := m.add_instr(.ge, entry, i1_t, [start, zero])
	m.add_instr(.br, entry, 0, [nonneg, ssa.ValueID(guarded), ssa.ValueID(exit)])
	neg := m.add_instr(.lt, guarded, i1_t, [start, zero])
	m.add_instr(.br, guarded, 0, [neg, ssa.ValueID(fail), ssa.ValueID(ok)])
	m.add_instr(.unreachable, fail, 0, [])
	m.add_instr(.ret, ok, 0, [start])
	m.add_instr(.ret, exit, 0, [zero])
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
	assert bce_count_fail_blocks(m, f) == 0, 'slice start < 0 check must be eliminated under start >= 0 guard'
}
