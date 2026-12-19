module optimize

import v.ssa

// build_struct_alloca_sample builds a function whose only alloca is backed by a
// struct, which mem2reg deliberately leaves in memory.
fn build_struct_alloca_sample() &ssa.Module {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	struct_t := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [i32_t]
		field_names: ['x']
	})
	slot_t := m.type_store.get_ptr(struct_t)
	fid := m.new_function('f', i32_t)
	entry := m.add_block(fid, 'entry')
	slot := m.add_instr(.alloca, entry, slot_t, [])
	zero := m.get_or_add_const(i32_t, '0')
	// Keep the alloca alive: dead-code elimination drops an alloca whose only
	// stores are never loaded, and mem2reg would never see it.
	m.add_instr(.store, entry, 0, [zero, slot])
	loaded := m.add_instr(.load, entry, i32_t, [slot])
	m.add_instr(.ret, entry, i32_t, [loaded])
	return m
}

// build_promotable_sample builds a function whose scalar alloca is fully
// promotable, so no pass has anything to bail out on.
fn build_promotable_sample() &ssa.Module {
	mut m := ssa.Module.new()
	i32_t := m.type_store.get_int(32)
	ptr_t := m.type_store.get_ptr(i32_t)
	fid := m.new_function('g', i32_t)
	entry := m.add_block(fid, 'entry')
	slot := m.add_instr(.alloca, entry, ptr_t, [])
	one := m.get_or_add_const(i32_t, '1')
	m.add_instr(.store, entry, 0, [one, slot])
	loaded := m.add_instr(.load, entry, i32_t, [slot])
	m.add_instr(.ret, entry, i32_t, [loaded])
	return m
}

fn test_fallback_recorded_for_unpromotable_alloca() {
	mut m := build_struct_alloca_sample()
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg: true
	})
	summary := m.fallbacks.summary()
	assert summary['mem2reg'] > 0
	mut found := false
	for entry in m.fallbacks.entries {
		if entry.pass == 'mem2reg' && entry.reason == 'alloca backed by pointer/array/struct'
			&& entry.fn_name == 'f' {
			found = true
			break
		}
	}
	assert found
}

fn test_clean_function_records_no_fallback() {
	mut m := build_promotable_sample()
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg: true
	})
	assert m.fallbacks.entries.len == 0
}

fn test_fallback_str_and_summary() {
	mut log := ssa.FallbackLog{}
	log.record('mem2reg', 'alloca has non-instruction user', 'f', 'a.v', 12)
	log.record('inline', 'budget', 'g', '', 0)
	log.record('inline', 'not inlinable', 'h', '', 0)
	assert log.entries[0].str() == 'mem2reg f (a.v:12): alloca has non-instruction user'
	assert log.entries[1].str() == 'inline g: budget'
	summary := log.summary()
	assert summary['mem2reg'] == 1
	assert summary['inline'] == 2
}
