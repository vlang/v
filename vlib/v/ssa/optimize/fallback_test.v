module optimize

import v.ssa

// build_struct_alloca_sample builds a function whose only alloca is backed by a
// struct, which mem2reg deliberately leaves in memory.
fn build_struct_alloca_sample() &ssa.Module {
	mut m := ssa.Module.new()
	m.fallbacks.enabled = true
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
	m.fallbacks.enabled = true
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

// Without -stats / -v the driver leaves the log disabled, so the passes
// record nothing and build no entries.
fn test_disabled_log_records_nothing() {
	mut m := build_struct_alloca_sample()
	m.fallbacks.enabled = false
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg: true
	})
	assert m.fallbacks.entries.len == 0
	mut log := ssa.FallbackLog{}
	log.record('inline', 'budget', 'g', '', 0)
	assert log.entries.len == 0
}

fn test_fallback_str_and_summary() {
	mut log := ssa.FallbackLog{
		enabled: true
	}
	log.record('mem2reg', 'alloca has non-instruction user', 'f', 'a.v', 12)
	log.record('inline', 'budget', 'g', '', 0)
	log.record('inline', 'not inlinable', 'h', '', 0)
	assert log.entries[0].str() == 'mem2reg f (a.v:12): alloca has non-instruction user'
	assert log.entries[1].str() == 'inline g: budget'
	summary := log.summary()
	assert summary['mem2reg'] == 1
	assert summary['inline'] == 2
}

fn has_fallback(m &ssa.Module, pass string, reason string, fn_name string) bool {
	for entry in m.fallbacks.entries {
		if entry.pass == pass && entry.reason == reason && entry.fn_name == fn_name {
			return true
		}
	}
	return false
}

// build_struct_field_sample builds an ARM64 function whose struct alloca is
// only reached through a constant field GEP, or escapes into a call.
fn build_struct_field_sample(escape bool) &ssa.Module {
	mut m := ssa.Module.new()
	m.fallbacks.enabled = true
	m.target = ssa.TargetData{
		arch: 'arm64'
	}
	i32_t := m.type_store.get_int(32)
	i64_t := m.type_store.get_int(64)
	struct_t := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [i32_t]
		field_names: ['x']
	})
	slot_t := m.type_store.get_ptr(struct_t)
	field_t := m.type_store.get_ptr(i32_t)
	sink := m.new_function('sink', 0)
	sink_arg := m.add_value(.argument, slot_t, 'p', 0)
	m.func_add_param(sink, sink_arg)
	m.noinline_fns['sink'] = true
	fid := m.new_function('f', i32_t)
	entry := m.add_block(fid, 'entry')
	slot := m.add_instr(.alloca, entry, slot_t, [])
	zero := m.get_or_add_const(i64_t, '0')
	field := m.add_instr(.get_element_ptr, entry, field_t, [slot, zero])
	m.add_instr(.store, entry, 0, [m.get_or_add_const(i32_t, '5'), field])
	if escape {
		sink_ref := m.add_value(.func_ref, slot_t, 'sink', sink)
		m.add_instr(.call, entry, 0, [sink_ref, slot])
	}
	loaded := m.add_instr(.load, entry, i32_t, [field])
	m.add_instr(.ret, entry, i32_t, [loaded])
	return m
}

fn test_arm64_split_struct_fields_record_no_mem2reg_fallback() {
	mut m := build_struct_field_sample(false)
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg: true
	})
	assert m.fallbacks.summary()['mem2reg'] == 0
}

fn test_arm64_escaping_struct_records_mem2reg_fallback() {
	mut m := build_struct_field_sample(true)
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg: true
	})
	assert has_fallback(m, 'mem2reg', 'alloca has non-instruction user', 'f')
		|| has_fallback(m, 'mem2reg', 'alloca use is not a direct load/store', 'f')
}

fn test_noinline_callee_records_inline_fallback() {
	mut m := ssa.Module.new()
	m.fallbacks.enabled = true
	i64_t := m.type_store.get_int(64)
	helper := m.new_function('main.helper', i64_t)
	helper_entry := m.add_block(helper, 'entry')
	m.add_instr(.ret, helper_entry, 0, [m.get_or_add_const(i64_t, '7')])
	m.noinline_fns['main.helper'] = true
	cost, reason := inline_function_cost(m, helper)
	assert cost == -1
	assert reason == 'not inlinable'
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg: true
	})
	assert has_fallback(m, 'inline', 'not inlinable', 'main.helper')
}

fn test_inlinable_callee_has_no_reason() {
	mut m := ssa.Module.new()
	m.fallbacks.enabled = true
	i64_t := m.type_store.get_int(64)
	helper := m.new_function('main.helper', i64_t)
	helper_entry := m.add_block(helper, 'entry')
	m.add_instr(.ret, helper_entry, 0, [m.get_or_add_const(i64_t, '7')])
	cost, reason := inline_function_cost(m, helper)
	assert cost >= 0
	assert reason == ''
}

// A call may overwrite memory reached through a pointer argument, so the
// memory pass forgets what it knew and records it once per function.
fn test_call_after_store_records_memory_fallback_once() {
	mut m := ssa.Module.new()
	m.fallbacks.enabled = true
	i64_t := m.type_store.get_int(64)
	ptr_t := m.type_store.get_ptr(i64_t)
	other := m.new_function('main.other', 0)
	m.add_instr(.ret, m.add_block(other, 'entry'), 0, [])
	m.noinline_fns['main.other'] = true
	fid := m.new_function('main.f', i64_t)
	p := m.add_value(.argument, ptr_t, 'p', 0)
	m.func_add_param(fid, p)
	entry := m.add_block(fid, 'entry')
	other_ref := m.add_value(.func_ref, ptr_t, 'main.other', other)
	for i in 0 .. 3 {
		m.add_instr(.store, entry, 0, [m.get_or_add_const(i64_t, i.str()), p])
		m.add_instr(.call, entry, 0, [other_ref])
	}
	loaded := m.add_instr(.load, entry, i64_t, [p])
	m.add_instr(.ret, entry, 0, [loaded])
	optimize_with_options(mut m, OptimizeOptions{
		mem2reg: true
	})
	mut count := 0
	for entry_ in m.fallbacks.entries {
		if entry_.pass == 'memory' && entry_.reason == 'may-write invalidation'
			&& entry_.fn_name == 'main.f' {
			count++
		}
	}
	assert count == 1
}
