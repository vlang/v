module arm64

import v.ssa

// A variable assigned in the body of an inner loop gets a phi in the header of
// both loops. When nothing reads it after the body, those two phis only feed
// each other: a ring that counting uses cannot remove. These tests build the
// form phi elimination leaves, where a phi is a `phi_result` value defined by
// one `assign` copy per predecessor.

// RingUse says what reads the two phis of the variable assigned in the inner
// loop body.
enum RingUse {
	unread   // nothing but the copies between the two phis
	returned // the function returns the outer phi
	absent   // the phis and their copies are not built at all
}

// nested_loops builds
//
//	for i in 0 .. n { for k in 0 .. n { t := k + i; sum += t } }; return sum
//
// `sum` is read after the loops, so its two phis and their copies have to stay.
// `t` is the variable of the ring. No block starts with a copy of the ring, so
// that leaving the ring out moves no position register allocation looks at.
fn nested_loops(ring RingUse) &ssa.Module {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	bool_type := m.type_store.get_int(1)
	no_type := ssa.TypeID(0)
	func_id := m.new_function('nested', i64_type)
	n := m.add_value(.argument, i64_type, 'n', 0)
	m.func_add_param(func_id, n)
	zero := m.get_or_add_const(i64_type, '0')
	one := m.get_or_add_const(i64_type, '1')
	entry := m.add_block(func_id, 'entry')
	outer_header := m.add_block(func_id, 'outer_header')
	outer_body := m.add_block(func_id, 'outer_body')
	inner_header := m.add_block(func_id, 'inner_header')
	inner_body := m.add_block(func_id, 'inner_body')
	inner_exit := m.add_block(func_id, 'inner_exit')
	exit_block := m.add_block(func_id, 'exit')
	// Give the ring the same numeric IDs as branch targets. Jumping to a
	// block must not count as a read of the corresponding value.
	has_ring := ring != .absent
	mut ring_in := ssa.ValueID(0)
	mut ring_out := ssa.ValueID(0)
	if has_ring {
		ring_in = m.add_value(.phi_result, i64_type, 'ring_in', -1)
		ring_out = m.add_value(.phi_result, i64_type, 'ring_out', -1)
		assert int(ring_in) == int(inner_body)
		assert int(ring_out) == int(inner_exit)
	}
	i := m.add_value(.phi_result, i64_type, 'i', -1)
	k := m.add_value(.phi_result, i64_type, 'k', -1)
	sum_out := m.add_value(.phi_result, i64_type, 'sum_out', -1)
	sum_in := m.add_value(.phi_result, i64_type, 'sum_in', -1)

	m.add_instr(.assign, entry, i64_type, [i, zero])
	m.add_instr(.assign, entry, i64_type, [sum_out, zero])
	if has_ring {
		m.add_instr(.assign, entry, i64_type, [ring_out, zero])
	}
	m.add_instr(.jmp, entry, no_type, [ssa.ValueID(outer_header)])

	outer_cond := m.add_instr(.lt, outer_header, bool_type, [i, n])
	m.add_instr(.br, outer_header, no_type, [outer_cond, ssa.ValueID(outer_body),
		ssa.ValueID(exit_block)])

	m.add_instr(.assign, outer_body, i64_type, [k, zero])
	m.add_instr(.assign, outer_body, i64_type, [sum_in, sum_out])
	if has_ring {
		m.add_instr(.assign, outer_body, i64_type, [ring_in, ring_out])
	}
	m.add_instr(.jmp, outer_body, no_type, [ssa.ValueID(inner_header)])

	inner_cond := m.add_instr(.lt, inner_header, bool_type, [k, n])
	m.add_instr(.br, inner_header, no_type, [inner_cond, ssa.ValueID(inner_body),
		ssa.ValueID(inner_exit)])

	t := m.add_instr(.add, inner_body, i64_type, [k, i])
	next_sum := m.add_instr(.add, inner_body, i64_type, [sum_in, t])
	next_k := m.add_instr(.add, inner_body, i64_type, [k, one])
	m.add_instr(.assign, inner_body, i64_type, [k, next_k])
	m.add_instr(.assign, inner_body, i64_type, [sum_in, next_sum])
	if has_ring {
		m.add_instr(.assign, inner_body, i64_type, [ring_in, t])
	}
	m.add_instr(.jmp, inner_body, no_type, [ssa.ValueID(inner_header)])

	next_i := m.add_instr(.add, inner_exit, i64_type, [i, one])
	m.add_instr(.assign, inner_exit, i64_type, [i, next_i])
	m.add_instr(.assign, inner_exit, i64_type, [sum_out, sum_in])
	if has_ring {
		m.add_instr(.assign, inner_exit, i64_type, [ring_out, ring_in])
	}
	m.add_instr(.jmp, inner_exit, no_type, [ssa.ValueID(outer_header)])

	result := if ring == .returned { ring_out } else { sum_out }
	m.add_instr(.ret, exit_block, no_type, [result])
	return m
}

// phi_named returns the lowered phi called `name`, or 0.
fn phi_named(m &ssa.Module, name string) int {
	for id, value in m.values {
		if value.kind == .phi_result && value.name == name {
			return id
		}
	}
	return 0
}

// allocated runs register allocation, and with it the search for dead copies,
// on the first function of `m`.
fn allocated(m &ssa.Module) &Gen {
	mut g := Gen.new(m)
	func := m.funcs[0]
	g.reset_value_slots(&func)
	g.reset_block_offsets(&func)
	g.regalloc_function(&func)
	return g
}

// generated returns the Gen that emitted the first function of `m`.
fn generated(m &ssa.Module) &Gen {
	mut g := Gen.new(m)
	g.gen_func(0)
	return g
}

fn test_unread_phi_ring_of_nested_loops_costs_nothing() {
	// Word for word the function generated when the ring was never built: no
	// copy, no register, no stack slot and no saved pair is spent on it.
	unread := generated(nested_loops(.unread))
	absent := generated(nested_loops(.absent))
	assert unread.text_words == absent.text_words
	assert unread.stack_size == absent.stack_size
	assert unread.saved_callee_pairs == absent.saved_callee_pairs
	// The same ring, read by the return, keeps its copies and its registers.
	returned := generated(nested_loops(.returned))
	assert returned.text_words.len > unread.text_words.len
	// This leaf can hold the extra live values in caller-saved registers.
	for name in ['ring_in', 'ring_out'] {
		assert returned.value_home_reg(phi_named(returned.m, name)) != 0
	}
}

fn test_unread_phi_ring_gets_no_register_and_no_slot() {
	m := nested_loops(.unread)
	g := generated(m)
	for name in ['ring_in', 'ring_out'] {
		phi := phi_named(m, name)
		assert phi > 0, name
		assert g.is_dead_copy_dest(phi), name
		assert g.value_home_reg(phi) == 0, name
		assert g.stack_slot(phi) == none, name
	}
	// The phis the loops do read are untouched: each lives in a register.
	for name in ['i', 'k', 'sum_in', 'sum_out'] {
		phi := phi_named(m, name)
		assert phi > 0, name
		assert !g.is_dead_copy_dest(phi), name
		assert g.value_home_reg(phi) != 0, name
	}
}

fn test_phi_ring_read_after_the_loops_is_live() {
	m := nested_loops(.returned)
	g := allocated(m)
	for name in ['ring_in', 'ring_out', 'i', 'k', 'sum_in', 'sum_out'] {
		phi := phi_named(m, name)
		assert phi > 0, name
		assert !g.is_dead_copy_dest(phi), name
		assert g.value_home_reg(phi) != 0, name
	}
}

// CopyReader says what else a one-block function does with the phi `first`,
// which it always defines with one copy.
enum CopyReader {
	nobody     // nothing
	add        // an `add` reads it
	live_phi   // it is copied into `second`, which the return reads
	dead_phi   // it is copied into `second`, which nothing reads
	wide_copy  // a second copy into it has three operands
	inline_asm // the function also holds inline assembly
}

fn copy_reader_module(reader CopyReader) &ssa.Module {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	no_type := ssa.TypeID(0)
	func_id := m.new_function('copies', i64_type)
	block := m.add_block(func_id, 'entry')
	one := m.get_or_add_const(i64_type, '1')
	first := m.add_value(.phi_result, i64_type, 'first', -1)
	second := m.add_value(.phi_result, i64_type, 'second', -1)
	m.add_instr(.assign, block, i64_type, [first, one])
	mut result := one
	match reader {
		.nobody {}
		.add {
			result = m.add_instr(.add, block, i64_type, [first, one])
		}
		.live_phi {
			m.add_instr(.assign, block, i64_type, [second, first])
			result = second
		}
		.dead_phi {
			m.add_instr(.assign, block, i64_type, [second, first])
		}
		.wide_copy {
			m.add_instr(.assign, block, i64_type, [first, one, one])
		}
		.inline_asm {
			m.add_instr(.inline_asm, block, no_type, []ssa.ValueID{})
		}
	}
	m.add_instr(.ret, block, no_type, [result])
	return m
}

fn dead_phis(reader CopyReader) []string {
	m := copy_reader_module(reader)
	g := allocated(m)
	mut dead := []string{}
	for name in ['first', 'second'] {
		if g.is_dead_copy_dest(phi_named(m, name)) {
			dead << name
		}
	}
	return dead
}

fn test_a_copy_is_dropped_only_when_nothing_reads_its_phi() {
	assert dead_phis(.nobody) == ['first']
	// A read by any instruction that is not a copy keeps the phi.
	assert dead_phis(.add) == []
	// So does a copy into a phi that is read, however long the chain.
	assert dead_phis(.live_phi) == []
	// A chain that ends in nothing is dead from end to end.
	assert dead_phis(.dead_phi) == ['first', 'second']
	// Forms this pass does not know keep everything.
	assert dead_phis(.wide_copy) == []
	assert dead_phis(.inline_asm) == []
}

fn test_dropped_copy_emits_no_instruction() {
	// movz x0, #1 and the epilogue: the copy into `first` left nothing.
	dropped := generated(copy_reader_module(.nobody))
	assert dropped.text_words == [asm_movz(Reg(0), 1), asm_ret()]
	// The live copy materializes the constant in the phi's register.
	kept := generated(copy_reader_module(.add))
	home := kept.value_home_reg(phi_named(kept.m, 'first'))
	assert home != 0
	assert asm_movz(Reg(home), 1) in kept.text_words
	assert kept.text_words.len > dropped.text_words.len
}

fn test_copy_into_a_value_that_is_not_a_lowered_phi_is_kept() {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	func_id := m.new_function('copies', i64_type)
	block := m.add_block(func_id, 'entry')
	target := m.add_value(.argument, i64_type, 'target', 0)
	m.func_add_param(func_id, target)
	one := m.get_or_add_const(i64_type, '1')
	m.add_instr(.assign, block, i64_type, [target, one])
	m.add_instr(.ret, block, ssa.TypeID(0), [one])
	g := allocated(m)
	assert !g.is_dead_copy_dest(target)
	assert g.copy_dest_ids.len == 0
}

fn test_dead_copies_of_one_function_do_not_reach_the_next() {
	mut m := copy_reader_module(.dead_phi)
	i64_type := m.type_store.get_int(64)
	next_id := m.new_function('next', i64_type)
	block := m.add_block(next_id, 'entry')
	one := m.get_or_add_const(i64_type, '1')
	live := m.add_value(.phi_result, i64_type, 'live', -1)
	m.add_instr(.assign, block, i64_type, [live, one])
	m.add_instr(.ret, block, ssa.TypeID(0), [live])
	mut g := Gen.new(m)
	for fi in 0 .. m.funcs.len {
		func := m.funcs[fi]
		g.reset_value_slots(&func)
		g.reset_block_offsets(&func)
		g.regalloc_function(&func)
		if fi == 0 {
			assert g.is_dead_copy_dest(phi_named(m, 'first'))
			assert g.copy_dest_ids.len == 2
		}
	}
	// Only the second function's one copy is recorded, and it is read.
	assert g.copy_dest_ids.len == 1
	for id in 1 .. m.values.len {
		assert !g.is_dead_copy_dest(id), m.values[id].name
	}
}
