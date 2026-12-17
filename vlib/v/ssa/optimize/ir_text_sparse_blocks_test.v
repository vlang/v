module optimize

import v.ssa

// Removing an unreachable block leaves a gap in the layouts (@b1 is gone while
// @b2 stays). The text format must still round-trip: the materializer recreates
// inert slots for the omitted IDs instead of rejecting the printed text.
fn test_ir_text_round_trip_after_unreachable_block_removal() {
	mut m := ssa.Module.new()
	void_t := ssa.TypeID(0)
	i32_type := m.type_store.get_int(32)
	fid := m.new_function('f', i32_type)
	entry := m.add_block(fid, 'entry')
	dead := m.add_block(fid, 'dead')
	tail := m.add_block(fid, 'tail')
	zero := m.get_or_add_const(i32_type, '0')
	_ = m.add_instr(.jmp, entry, void_t, [ssa.ValueID(tail)])
	_ = m.add_instr(.ret, tail, i32_type, [zero])
	_ = m.add_instr(.ret, dead, i32_type, [zero])
	m.block_add_succ(entry, tail)
	m.block_add_pred(tail, entry)

	remove_unreachable_blocks(mut m)
	assert m.funcs[fid].blocks == [entry, tail]

	text := ssa.module_to_text(m) or { panic(err) }
	m2 := ssa.module_from_text(text) or { panic(err) }
	round_tripped := ssa.module_to_text(m2) or { panic(err) }
	assert round_tripped == text
}
