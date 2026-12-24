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
