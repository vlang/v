module arm64

import encoding.binary
import v.ssa
import v.workers

// Generating functions on several threads must produce the object sequential
// generation does. Each function calls one defined earlier and one defined later,
// so the calls fall on both sides of the range boundaries, and uses a literal
// shared with every other range, which must end up stored once.
fn parallel_test_module() &ssa.Module {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	u8_type := m.type_store.get_int(8)
	string_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [m.type_store.get_ptr(u8_type), i64_type, i64_type]
		field_names: ['str', 'len', 'is_lit']
	})
	external_id := m.new_function('consume', ssa.TypeID(0))
	mut external := m.funcs[external_id]
	external.is_c_extern = true
	external.is_variadic = true
	external.variadic_start = 0
	m.funcs[external_id] = external
	consume := m.add_value(.func_ref, ssa.TypeID(0), 'consume', external_id)
	count := 300
	mut function_ids := []int{cap: count}
	for i in 0 .. count {
		function_ids << m.new_function('f${i}', ssa.TypeID(0))
	}
	m.export_aliases['f0'] = 'entry_point'
	dead := m.new_function('unreachable', ssa.TypeID(0))
	dead_entry := m.add_block(dead, 'entry')
	m.add_instr(.ret, dead_entry, ssa.TypeID(0), []ssa.ValueID{})
	for i in 0 .. count {
		func_id := function_ids[i]
		entry := m.add_block(func_id, 'entry')
		shared_literal := m.add_value(.string_literal, string_type, 'shared', 0)
		own_literal := m.add_value(.string_literal, string_type, 'only ${i}', 0)
		m.add_instr(.call, entry, ssa.TypeID(0), [consume, shared_literal, own_literal])
		earlier_index := (i + count - 7) % count
		later_index := (i + 11) % count
		earlier := m.add_value(.func_ref, ssa.TypeID(0), 'f${earlier_index}', function_ids[earlier_index])
		later := m.add_value(.func_ref, ssa.TypeID(0), 'f${later_index}', function_ids[later_index])
		m.add_instr(.call, entry, ssa.TypeID(0), [earlier])
		m.add_instr(.call, entry, ssa.TypeID(0), [later])
		m.add_instr(.ret, entry, ssa.TypeID(0), []ssa.ValueID{})
	}
	return m
}

// parallel_test_linked_text resolves calls between the generated functions:
// the sequential path emits a direct `bl` where the callee is already known,
// while a range only knows its own functions and leaves a relocation.
fn parallel_test_linked_text(g &Gen) []u8 {
	mut text := g.macho.text_data.clone()
	for relocation in g.macho.relocs {
		symbol := g.macho.symbols[relocation.sym_idx]
		if relocation.type_ == arm64_reloc_branch26 && symbol.sect == 1 {
			offset := i32(i64(symbol.value) - i64(relocation.addr)) / 4
			write_u32_le_at_arr(mut text, relocation.addr, asm_bl(offset))
		}
	}
	return text
}

fn test_parallel_generation_matches_sequential_generation() {
	mut pool := workers.new(3)
	defer {
		pool.close()
	}
	for prune_unused in [false, true] {
		compare_parallel_test_generation(pool, prune_unused)
	}
}

fn test_live_slots_follow_names_across_function_reordering() {
	mut hosts := []string{}
	for names in [['alpha', 'beta'], ['beta', 'alpha']] {
		mut m := ssa.Module.new()
		for name in names {
			fi := m.new_function(name, ssa.TypeID(0))
			block := m.add_block(fi, 'entry')
			m.add_instr(.call, block, ssa.TypeID(0), [m.add_value(.func_ref, ssa.TypeID(0), name, fi)])
			if fi == 0 {
				// An unrelated value can appear between instructions.
				m.add_value(.constant, ssa.TypeID(0), '0', 0)
			}
			m.add_instr(.ret, block, ssa.TypeID(0), []ssa.ValueID{})
		}
		mut g := Gen.new(m)
		g.live_image = true
		g.gen()
		host, _ := g.live_program(false)!
		// Body offsets follow text layout, while the ABI and imports must
		// stay identical across discovery orders.
		offsets := 'static const unsigned live_offsets[] = {\n' +
			g.live_entries.map(it.str() + ',').join('\n') + '\n};'
		assert host.contains(offsets)
		hosts << host.replace(offsets, '')
		_, image := g.live_program(true)!
		header := 68 + 4 * g.live_entries.len
		assert image.len == header + int(binary.little_endian_u32_at(image, 64))
		for slot, name in ['alpha', 'beta'] {
			assert g.m.funcs[g.live_functions[slot]].name == name
			entry := g.live_entries[slot]
			assert g.macho.text_data[entry - 12] == u8(0x11 + slot * 32)
			assert binary.little_endian_u32_at(image, 68 + 4 * slot) == u32(entry)
			assert binary.little_endian_u32_at(image, header + entry - 12) == 0xd2800011 | (u32(slot) << 5)
		}
	}
	assert hosts[0] == hosts[1]
}

fn test_parallel_live_images_match_sequential_generation() {
	mut sequential := Gen.new(parallel_test_module())
	sequential.live_image = true
	sequential.gen()
	host, _ := sequential.live_program(false)!
	_, image := sequential.live_program(true)!
	assert sequential.live_entries.len == 301
	for jobs in [2, 5] {
		mut pool := workers.new(jobs)
		mut parallel := Gen.new(parallel_test_module())
		parallel.live_image = true
		parallel.gen_parallel(pool)
		pool.close()
		parallel_host, _ := parallel.live_program(false)!
		assert parallel.live_functions == sequential.live_functions
		assert parallel.live_entries == sequential.live_entries
		_, parallel_image := parallel.live_program(true)!
		assert parallel_host == host
		assert parallel_image == image
	}
}

fn compare_parallel_test_generation(pool &workers.Pool, prune_unused bool) {
	mut sequential := Gen.new(parallel_test_module())
	sequential.prune_unused = prune_unused
	sequential.gen()
	mut parallel := Gen.new(parallel_test_module())
	parallel.prune_unused = prune_unused
	parallel.gen_parallel(pool)
	assert parallel.macho.symbols.any(it.name == '_unreachable') == !prune_unused
	assert parallel_test_linked_text(parallel) == parallel_test_linked_text(sequential)
	assert parallel.macho.str_data == sequential.macho.str_data
	assert parallel.macho.symbols.len == sequential.macho.symbols.len
	for index, symbol in sequential.macho.symbols {
		other := parallel.macho.symbols[index]
		assert other.name == symbol.name
		assert other.value == symbol.value
		assert other.sect == symbol.sect
		assert other.type_ == symbol.type_
	}
}

// A use laid out before the loop that reaches it: the value is live through every
// block of the loop even though the last mention of it comes first in the layout.
fn test_value_stays_live_through_a_loop_after_its_last_use_in_layout() {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	bool_type := m.type_store.get_int(1)
	func_id := m.new_function('looping', i64_type)
	entry := m.add_block(func_id, 'entry')
	exit_block := m.add_block(func_id, 'exit')
	header := m.add_block(func_id, 'header')
	body := m.add_block(func_id, 'body')
	one := m.add_value(.constant, i64_type, '1', 0)
	value := m.add_instr(.add, entry, i64_type, [one, one])
	m.add_instr(.jmp, entry, ssa.TypeID(0), [ssa.ValueID(header)])
	used := m.add_instr(.add, exit_block, i64_type, [value, value])
	m.add_instr(.ret, exit_block, ssa.TypeID(0), [used])
	cond := m.add_instr(.lt, header, bool_type, [one, one])
	m.add_instr(.br, header, ssa.TypeID(0), [cond, ssa.ValueID(body), ssa.ValueID(exit_block)])
	counted := m.add_instr(.add, body, i64_type, [one, one])
	m.add_instr(.jmp, body, ssa.TypeID(0), [ssa.ValueID(header)])
	mut g := Gen.new(m)
	func := m.funcs[func_id]
	g.reset_value_slots(&func)
	g.reset_block_offsets(&func)
	g.regalloc_function(&func)
	mut interval := LiveInterval{
		value: 0
	}
	for candidate in g.ra_list {
		if candidate.value == int(value) {
			interval = candidate
		}
	}
	assert interval.value == int(value)
	assert interval.start == 0
	// Live through the back edge at the end of `body`.
	assert interval.end == 7
	_ = counted
}

fn test_volatile_registers_at_call_boundaries() {
	mut m := ssa.Module.new()
	typ := m.type_store.get_int(64)
	callee := m.new_function('consume', typ)
	target := m.add_value(.func_ref, ssa.TypeID(0), 'consume', callee)
	func_id := m.new_function('caller', typ)
	entry := m.add_block(func_id, 'entry')
	one := m.add_value(.constant, typ, '1', 0)
	preserved := m.add_instr(.add, entry, typ, [one, one])
	arg := m.add_instr(.add, entry, typ, [one, preserved])
	result := m.add_instr(.call, entry, typ, [target, arg])
	sum := m.add_instr(.add, entry, typ, [preserved, result])
	m.add_instr(.ret, entry, ssa.TypeID(0), [sum])
	mut g := Gen.new(m)
	func := m.funcs[func_id]
	g.reset_value_slots(&func)
	g.reset_block_offsets(&func)
	g.regalloc_function(&func)
	// The call consumes the argument and returns the result in x0 (encoded as 1).
	assert g.value_home_reg(arg) == 1
	assert g.value_home_reg(result) == 1
	assert g.value_home_reg(preserved) >= first_allocatable_reg
}

fn test_live_patch_rebuilds_only_the_edited_function() {
	mut host := Gen.new(parallel_test_module())
	host.live_image = true
	host.gen()
	refs, _ := host.live_program(false)!
	_, full := host.live_program(true)!
	mut manifest := []string{}
	for line in refs.all_after('static const char live_imports[] =').all_before('"";').split_into_lines() {
		if line.starts_with('"') {
			manifest << line[1..line.len - 3]
		}
	}
	mut m := parallel_test_module()
	for mut value in m.values {
		if value.name == 'only 42' {
			value.name = 'edited'
		}
	}
	mut pool := workers.new(3)
	defer {
		pool.close()
	}
	mut patch := Gen.new(m)
	assert patch.prepare_live(manifest).len == 0
	patch.gen_parallel(pool)
	_, image := patch.live_program(true)!
	assert image[..64] == full[..64]
	assert image.len < full.len
	assert patch.live_functions.len == 301
	// f42 calls f35 and f53. The export f0 must keep its alias as well.
	assert patch.live_entries.filter(it >= 0).len == 4
	for name in ['_f35', '_f53', '_f0', '_entry_point'] {
		assert name in patch.macho.sym_by_name
		assert patch.macho.symbols[patch.macho.sym_by_name[name]].sect == 1
	}
	assert '_f41' !in patch.macho.sym_by_name
	mut unchanged := Gen.new(parallel_test_module())
	mut restored := Gen.new(parallel_test_module())
	restore := restored.prepare_live(manifest)
	assert restore.len == 68
	assert restore[..64] == full[..64]
	assert binary.little_endian_u32_at(restore, 64) == 0
	assert unchanged.prepare_live(manifest.filter(it != '@restore1')).len == 0
	unchanged.gen()
	_, same := unchanged.live_program(true)!
	assert same[..64] == full[..64]
	assert unchanged.live_entries.filter(it >= 0).len == 1
	assert binary.little_endian_u32_at(image, 64) & 1 == 1
	assert binary.little_endian_u32_at(image, 68) == 1
	slot42 := int(binary.little_endian_u32_at(image, 72))
	assert m.funcs[patch.live_functions[slot42]].name == 'f42'
	assert binary.little_endian_u32_at(image, 76) == u32(patch.live_entries[slot42])
	assert image.len == 80 + int(binary.little_endian_u32_at(image, 64) - 1)
	assert binary.little_endian_u32_at(same, 68) == 0
	// The warm worker must produce the same relocations and dispatch slots,
	// even after emitting another function in between.
	mut session := Gen.new(m)
	session.prepare_live_session(manifest)
	edited_id := patch.live_functions[slot42]
	assert session.live_function(edited_id)! == image
	other := session.live_function(1)!
	assert other[..64] == image[..64]
	assert session.live_function(edited_id)! == image
	mut missing := Gen.new(m)
	missing.prepare_live_session(manifest.filter(it != '_consume'))
	if _ := missing.live_function(edited_id) {
		assert false, 'a patch must not use an unbound import'
	}
	// Hosts without sparse support still receive a full table.
	patch.live_sparse = false
	_, dense := patch.live_program(true)!
	assert dense[68 + 4 * patch.live_functions.len..] == image[80..]
	for slot, fi in patch.live_functions {
		offset := binary.little_endian_u32_at(dense, 68 + 4 * slot)
		if m.funcs[fi].name == 'f42' {
			assert offset == u32(patch.live_entries[slot])
		} else {
			assert offset == u32(0xffffffff)
		}
	}
}

fn test_live_patch_with_no_changed_functions_or_exports() {
	mut m := ssa.Module.new()
	fi := m.new_function('main', ssa.TypeID(0))
	block := m.add_block(fi, 'entry')
	m.add_instr(.ret, block, ssa.TypeID(0), []ssa.ValueID{})
	mut g := Gen.new(m)
	g.live_image = true
	g.live_reuse = [true]
	g.gen()
	_, image := g.live_program(true)!
	assert g.live_entries == [-1]
	assert binary.little_endian_u32_at(image, 68) == u32(0xffffffff)
	assert binary.little_endian_u32_at(image, 64) == 16
	assert image.len == 72 + 16
}
