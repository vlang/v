// vtest batch: allowed
module optimize

import v.ssa

fn sroat_instr_op(m &ssa.Module, id ssa.ValueID) ssa.OpCode {
	return m.instrs[m.values[id].index].op
}

fn sroat_instr_operands(m &ssa.Module, id ssa.ValueID) []ssa.ValueID {
	return m.instrs[m.values[id].index].operands
}

fn sroat_block_ids(m &ssa.Module, blk ssa.BlockID) []ssa.ValueID {
	return m.blocks[blk].instrs
}

fn sroat_ret_operand(m &ssa.Module, ret_id ssa.ValueID) ssa.ValueID {
	return m.instrs[m.values[ret_id].index].operands[0]
}

fn sroat_optimize(mut m ssa.Module) {
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg:        true
		eliminate_phis: true
		strict_verify:  true
	})
}

// A private two-field struct accessed only through constant field addresses
// splits into two scalar allocas that mem2reg can promote to constants.
fn test_sroa_splits_struct_alloca() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [word, word]
	})
	f := m.new_function('split_struct', word)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	zero := m.get_or_add_const(word, '0')
	eight := m.get_or_add_const(word, '8')
	p0 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, zero])
	p1 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, eight])
	v0 := m.get_or_add_const(word, '11')
	v1 := m.get_or_add_const(word, '29')
	m.add_instr(.store, entry, 0, [v0, p0])
	m.add_instr(.store, entry, 0, [v1, p1])
	l0 := m.add_instr(.load, entry, word, [p0])
	l1 := m.add_instr(.load, entry, word, [p1])
	sum := m.add_instr(.add, entry, word, [l0, l1])
	ret := m.add_instr(.ret, entry, 0, [sum])

	assert sroa(mut m)
	assert sroat_instr_op(m, slot) != .alloca || slot !in sroat_block_ids(m, entry)
	assert p0 !in sroat_block_ids(m, entry)
	assert p1 !in sroat_block_ids(m, entry)
	mut scalar_allocs := 0
	for id in sroat_block_ids(m, entry) {
		if sroat_instr_op(m, id) == .alloca {
			scalar_allocs++
			assert m.type_store.types[m.values[id].typ].elem_type == word
		}
	}
	assert scalar_allocs == 2
	assert verify(m).len == 0

	sroat_optimize(mut m)
	forty := m.get_or_add_const(word, '40')
	assert sroat_ret_operand(m, ret) == forty
	assert verify(m).len == 0
}

// Fixed array elements split the same way as struct fields.
fn test_sroa_splits_array_elements() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	arr := m.type_store.get_array(word, 2)
	f := m.new_function('split_array', word)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(arr), [])
	zero := m.get_or_add_const(word, '0')
	eight := m.get_or_add_const(word, '8')
	a0 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, zero])
	a1 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, eight])
	three := m.get_or_add_const(word, '3')
	four := m.get_or_add_const(word, '4')
	m.add_instr(.store, entry, 0, [three, a0])
	m.add_instr(.store, entry, 0, [four, a1])
	l0 := m.add_instr(.load, entry, word, [a0])
	l1 := m.add_instr(.load, entry, word, [a1])
	sum := m.add_instr(.add, entry, word, [l0, l1])
	ret := m.add_instr(.ret, entry, 0, [sum])

	assert sroa(mut m)
	assert slot !in sroat_block_ids(m, entry)
	assert a0 !in sroat_block_ids(m, entry)
	assert a1 !in sroat_block_ids(m, entry)
	sroat_optimize(mut m)
	seven := m.get_or_add_const(word, '7')
	assert sroat_ret_operand(m, ret) == seven
	assert verify(m).len == 0
}

fn sroat_escaping_struct_module() (&ssa.Module, ssa.BlockID, ssa.ValueID) {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [word, word]
	})
	f := m.new_function('escapes', 0)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	p0 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '0')])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '1'), p0])
	callee := m.add_value(.func_ref, 0, 'sink', 0)
	m.add_instr(.call, entry, 0, [callee, slot])
	m.add_instr(.ret, entry, 0, [])
	return m, entry, slot
}

// An escaping aggregate stays intact.
fn test_sroa_skips_escaping_slot() {
	mut m, entry, slot := sroat_escaping_struct_module()
	assert !sroa(mut m)
	assert slot in sroat_block_ids(m, entry)
	assert verify(m).len == 0
}

// A dynamic field offset cannot be split into fixed scalar allocas.
fn test_sroa_skips_nonconstant_offset() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	arr := m.type_store.get_array(word, 4)
	f := m.new_function('dynamic', word)
	entry := m.add_block(f, 'entry')
	idx := m.add_value(.argument, word, 'idx', 0)
	m.func_add_param(f, idx)
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(arr), [])
	p := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, idx])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '5'), p])
	loaded := m.add_instr(.load, entry, word, [p])
	ret := m.add_instr(.ret, entry, 0, [loaded])

	assert !sroa(mut m)
	assert slot in sroat_block_ids(m, entry)
	assert sroat_instr_op(m, p) == .get_element_ptr
	assert verify(m).len == 0
}

// Whole-aggregate loads/stores are outside the splitting subset.
fn test_sroa_skips_whole_aggregate_accesses() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [word, word]
	})
	f := m.new_function('whole', word)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	val := m.add_instr(.load, entry, rec, [slot])
	m.add_instr(.store, entry, 0, [val, slot])
	p0 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '0')])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '9'), p0])
	l0 := m.add_instr(.load, entry, word, [p0])
	ret := m.add_instr(.ret, entry, 0, [l0])

	assert !sroa(mut m)
	assert slot in sroat_block_ids(m, entry)
	assert verify(m).len == 0
}

// Overlapping field pieces must not be split into distinct allocas.
fn test_sroa_skips_overlapping_pieces() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	byte_t := m.type_store.get_int(32)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [word]
	})
	f := m.new_function('overlap', word)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	p0 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '0')])
	p1 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(byte_t), [slot,
		m.get_or_add_const(word, '4')])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '1'), p0])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(byte_t, '2'), p1])
	l0 := m.add_instr(.load, entry, word, [p0])
	ret := m.add_instr(.ret, entry, 0, [l0])

	assert !sroa(mut m)
	assert slot in sroat_block_ids(m, entry)
	assert verify(m).len == 0
}

// A non-escaping aggregate whose bytes are never read is dropped with its stores.
fn test_sroa_drops_dead_aggregate_slot() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [word, word]
	})
	f := m.new_function('dead_agg', 0)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	p1 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '8')])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '3'), p1])
	ret := m.add_instr(.ret, entry, 0, [])

	assert sroa(mut m)
	assert sroat_block_ids(m, entry) == [ret]
	assert verify(m).len == 0
}

fn test_sroa_returns_false_when_nothing_changes() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('plain', word)
	entry := m.add_block(f, 'entry')
	seven := m.get_or_add_const(word, '7')
	m.add_instr(.ret, entry, 0, [seven])

	assert !sroa(mut m)
	assert !sroa(mut m)
	assert verify(m).len == 0
}

// Two constant GEPs addressing the same field share one scalar alloca.
fn test_sroa_shares_duplicate_field_addresses() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	rec := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [word, word]
	})
	f := m.new_function('shared_field', word)
	entry := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, entry, m.type_store.get_ptr(rec), [])
	zero := m.get_or_add_const(word, '0')
	p0 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, zero])
	p0_dup := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot, zero])
	p1 := m.add_instr(.get_element_ptr, entry, m.type_store.get_ptr(word), [slot,
		m.get_or_add_const(word, '8')])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '17'), p0])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(word, '25'), p1])
	l0 := m.add_instr(.load, entry, word, [p0_dup])
	l1 := m.add_instr(.load, entry, word, [p1])
	sum := m.add_instr(.add, entry, word, [l0, l1])
	ret := m.add_instr(.ret, entry, 0, [sum])

	assert sroa(mut m)
	assert slot !in sroat_block_ids(m, entry)
	mut scalar_allocs := 0
	for id in sroat_block_ids(m, entry) {
		if sroat_instr_op(m, id) == .alloca {
			scalar_allocs++
		}
	}
	assert scalar_allocs == 2
	sroat_optimize(mut m)
	forty_two := m.get_or_add_const(word, '42')
	assert sroat_ret_operand(m, ret) == forty_two
	assert verify(m).len == 0
}
