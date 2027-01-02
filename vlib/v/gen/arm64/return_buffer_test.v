module arm64

import v.ssa

fn test_local_return_stores_fields_directly_in_result_buffer() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	typ := m.type_store.get_tuple([word, word, word])
	f := m.new_function('build', typ)
	block := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, block, m.type_store.get_ptr(typ), [])
	for i in 0 .. 3 {
		offset := m.get_or_add_const(word, (i * 8).str())
		ptr := m.add_instr(.get_element_ptr, block, m.type_store.get_ptr(word), [slot, offset])
		m.add_instr(.store, block, 0, [m.get_or_add_const(word, (i + 1).str()), ptr])
	}
	result := m.add_instr(.load, block, typ, [slot])
	m.add_instr(.ret, block, 0, [result])
	mut g := Gen.new(m)
	g.gen_func(f)
	assert g.alloca_slot(slot) == none
	assert g.value_home_reg(result) == return_buffer_home
	assert g.stack_size == 0
	assert g.cur_func_sret_reg != 0
	for i in 0 .. 3 {
		assert asm_str_imm(Reg(8), Reg(g.cur_func_sret_reg), u32(i)) in g.text_words
	}
}

fn test_local_return_keeps_private_storage_for_observable_construction() {
	for reason in ['call', 'escape', 'read', 'outside', 'count', 'alias'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		typ := m.type_store.get_tuple([word, word, word])
		f := m.new_function('build', typ)
		block := m.add_block(f, 'entry')
		arg := m.add_value(.argument, m.type_store.get_ptr(word), 'arg', 0)
		m.func_add_param(f, arg)
		one := m.get_or_add_const(word, '1')
		count := if reason == 'count' { [one] } else { []ssa.ValueID{} }
		slot := m.add_instr(.alloca, block, m.type_store.get_ptr(typ), count)
		offset := m.get_or_add_const(word, if reason == 'outside' { '24' } else { '8' })
		ptr := m.add_instr(.get_element_ptr, block, m.type_store.get_ptr(word), [slot, offset])
		m.add_instr(.store, block, 0, [one, ptr])
		match reason {
			'call' {
				callee := m.new_function('observe', word)
				m.add_instr(.call, block, word, [
					m.add_value(.func_ref, word, 'observe', callee),
					slot,
				])
			}
			'escape' { m.add_instr(.store, block, 0, [ptr, slot]) }
			'read' { m.add_instr(.load, block, word, [ptr]) }
			'alias' { m.add_instr(.load, block, word, [arg]) }
			else {}
		}
		result := m.add_instr(.load, block, typ, [slot])
		m.add_instr(.ret, block, 0, [result])
		mut g := Gen.new(m)
		g.gen_func(f)
		assert g.alloca_slot(slot) != none, reason
		assert g.value_home_reg(result) != return_buffer_home, reason
	}
}

fn test_returned_field_keeps_incoming_scalar_until_clobbered() {
	for with_call in [false, true] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		typ := m.type_store.get_tuple([word, word, word])
		f := m.new_function('wrap', typ)
		block := m.add_block(f, 'entry')
		arg := m.add_value(.argument, word, 'n', 0)
		m.func_add_param(f, arg)
		if with_call {
			other := m.new_function('clobber', word)
			m.add_instr(.call, block, word, [m.add_value(.func_ref, word, 'clobber', other)])
		}
		slot := m.add_instr(.alloca, block, m.type_store.get_ptr(typ), [])
		m.add_instr(.store, block, 0, [m.get_or_add_const(typ, '0'), slot])
		offset := m.get_or_add_const(word, '8')
		field := m.add_instr(.get_element_ptr, block, m.type_store.get_ptr(word), [
			slot,
			offset,
		])
		m.add_instr(.store, block, 0, [arg, field])
		result := m.add_instr(.load, block, typ, [slot])
		m.add_instr(.ret, block, 0, [result])
		mut g := Gen.new(m)
		g.gen_func(f)
		assert g.value_home_reg(result) == return_buffer_home
		if with_call {
			assert g.value_home_reg(arg) != 1
			assert g.cur_func_sret_offset != 0
		} else {
			assert g.value_home_reg(arg) == 1
			// The last zero store and the field store form one pair.
			assert asm_stp_offset(Reg(0), xzr, Reg(g.cur_func_sret_reg), 1) in g.text_words
		}
	}
}

fn test_returned_pair_stays_in_the_call_result_registers() {
	for kind in ['direct', 'external', 'simd', 'intervening_call'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		typ := if kind == 'simd' {
			lane := m.type_store.get_float(32)
			m.type_store.get_tuple([lane, lane, lane, lane])
		} else {
			m.type_store.get_tuple([word, word])
		}
		name := if kind == 'simd' { 'simd.add_native' } else { 'make_pair' }
		callee := m.new_function(name, typ)
		m.funcs[callee].is_c_extern = kind == 'external'
		ref := m.add_value(.func_ref, typ, name, callee)
		f := m.new_function('forward', typ)
		block := m.add_block(f, 'entry')
		mut args := [ref]
		if kind == 'simd' {
			vector := m.add_instr(.struct_init, block, typ, [])
			args << [vector, vector]
		}
		result := m.add_instr(.call, block, typ, args)
		if kind == 'intervening_call' {
			m.add_instr(.call, block, typ, [ref])
		}
		m.add_instr(.ret, block, 0, [result])
		mut g := Gen.new(m)
		g.gen_func(f)
		if kind == 'direct' {
			assert g.stack_slot(result) == none
			assert g.stack_size == 0
			assert g.text_words == [asm_stp_fp_lr_pre(), asm_mov_fp_sp(), asm_bl(0),
				asm_ldp_fp_lr_post(), asm_ret()]
		} else {
			assert g.stack_slot(result) != none, kind
			if kind == 'simd' {
				assert asm_fadd_v4s(0, 0, 1) in g.text_words
			}
		}
	}
}

fn test_pair_call_initializes_only_an_unshared_local_directly() {
	for reuse in [false, true] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		typ := m.type_store.get_tuple([word, word])
		callee := m.new_function('make_pair', typ)
		ref := m.add_value(.func_ref, typ, 'make_pair', callee)
		f := m.new_function('build', typ)
		block := m.add_block(f, 'entry')
		result := m.add_instr(.call, block, typ, [ref])
		slot := m.add_instr(.alloca, block, m.type_store.get_ptr(typ), [])
		m.add_instr(.store, block, 0, [result, slot])
		value := if reuse { result } else { m.add_instr(.load, block, typ, [slot]) }
		m.add_instr(.ret, block, 0, [value])
		mut g := Gen.new(m)
		g.gen_func(f)
		local := g.alloca_slot(slot) or { panic('missing local') }
		spill := g.stack_slot(result) or { panic('missing result') }
		if reuse {
			assert spill != local
		} else {
			assert spill == local
			assert asm_stp_offset(Reg(0), Reg(1), fp, i32(local / 8)) in g.text_words
		}
	}
}

fn test_pair_return_loads_both_words_directly_from_the_pointer() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	typ := m.type_store.get_tuple([word, word])
	f := m.new_function('read_pair', typ)
	ptr := m.add_value(.argument, m.type_store.get_ptr(typ), 'ptr', 0)
	m.func_add_param(f, ptr)
	block := m.add_block(f, 'entry')
	pair := m.add_instr(.load, block, typ, [ptr])
	m.add_instr(.ret, block, 0, [pair])
	mut g := Gen.new(m)
	g.gen_func(f)
	assert g.stack_slot(pair) == none
	assert g.text_words == [asm_ldp_offset(Reg(0), Reg(1), Reg(0), 0), asm_ret()]
}

fn test_pair_return_keeps_padding_for_a_narrow_source() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ os: 'macos', arch: 'arm64' }
	word := m.type_store.get_int(64)
	typ := m.type_store.get_tuple([word, word])
	f := m.new_function('read_word', typ)
	block := m.add_block(f, 'entry')
	slot := m.add_instr(.alloca, block, m.type_store.get_ptr(word), [])
	m.add_instr(.store, block, 0, [m.get_or_add_const(word, '7'), slot])
	pair := m.add_instr(.load, block, typ, [slot])
	m.add_instr(.ret, block, 0, [pair])
	mut g := Gen.new(m)
	g.gen_func(f)
	off := g.stack_slot(pair) or { panic('missing padded result') }
	assert g.aggregate_load_size(slot, typ) == 8
	assert g.frameless
	assert asm_stur(xzr, sp, i32(off + 8)) in g.text_words
}
