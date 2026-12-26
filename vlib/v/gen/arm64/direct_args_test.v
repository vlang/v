module arm64

import v.ssa

// descriptor_gen builds a generator whose module declares one function taking
// the given parameter types, with descriptor argument passing enabled.
fn descriptor_gen(mut m ssa.Module, param_types []ssa.TypeID) &Gen {
	f := m.new_function('take', ssa.TypeID(0))
	for i, typ in param_types {
		param := m.add_value(.argument, typ, 'p${i}', i)
		m.func_add_param(f, param)
	}
	block := m.add_block(f, 'entry')
	m.add_instr(.ret, block, ssa.TypeID(0), [])
	mut g := Gen.new(m)
	g.descriptor_args = true
	g.reset_value_slots(&m.funcs[f])
	return g
}

fn string_type(mut m ssa.Module) ssa.TypeID {
	return m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [m.type_store.get_ptr(m.type_store.get_int(8)), m.type_store.get_int(64),
			m.type_store.get_int(64)]
		field_names: ['str', 'len', 'is_lit']
	})
}

fn slice_type(mut m ssa.Module) ssa.TypeID {
	return m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [m.type_store.get_ptr(m.type_store.get_int(8)), m.type_store.get_int(64),
			m.type_store.get_int(64), m.type_store.get_int(64), m.type_store.get_int(64),
			m.type_store.get_int(64)]
		field_names: ['data', 'offset', 'len', 'cap', 'flags', 'element_size']
	})
}

fn test_descriptor_words_recognizes_string_and_slice_layouts() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	str_t := string_type(mut m)
	slice_t := slice_type(mut m)
	small := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [m.type_store.get_int(64), m.type_store.get_int(64)]
	})
	assert g.descriptor_words(str_t) == 3
	assert g.descriptor_words(slice_t) == 6
	assert g.descriptor_words(small) == 0
	assert g.descriptor_words(m.type_store.get_int(64)) == 0
}

fn test_descriptor_plan_places_extra_registers_after_the_params() {
	mut m := ssa.Module.new()
	str_t := string_type(mut m)
	scalar := m.type_store.get_int(64)
	mut g := descriptor_gen(mut m, [scalar, str_t])
	plan := g.descriptor_plan(&g.m.funcs[0])
	assert plan.count == 1
	// The string is the second parameter, so its words start at x2.
	arg := plan.for_param(1)
	assert arg.index == 1
	assert arg.extra == 2
	assert arg.words == 3
	assert arg.reg(0) == 1
	assert arg.reg(1) == 2
	assert arg.reg(2) == 3
	// A parameter that is not a descriptor has no entry.
	assert plan.for_param(0).words == 0
	assert plan.for_param(9).words == 0
}

fn test_descriptor_plan_rejects_a_function_without_room() {
	mut m := ssa.Module.new()
	slice_t := slice_type(mut m)
	// Six parameters leave only x6..x7, not the six words a slice needs.
	mut g := descriptor_gen(mut m, [slice_t, slice_t, slice_t, slice_t, slice_t, slice_t])
	plan := g.descriptor_plan(&g.m.funcs[0])
	assert plan.count == 0
}

fn test_unpack_descriptor_loads_pairs_and_the_third_word() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.unpack_descriptor(9, DescriptorArg{
		index: 0
		extra: 1
		words: 3
	})
	// The tail first, then the low pair from the base register.
	assert g.text_words == [
		asm_ldr_imm(Reg(2), Reg(9), 2),
		asm_ldp_offset(Reg(0), Reg(1), Reg(9), 0),
	]
}

fn test_pass_descriptor_from_a_stack_slot_loads_pairs() {
	mut m := ssa.Module.new()
	str_t := string_type(mut m)
	mut g := descriptor_gen(mut m, [str_t])
	g.stack_size = 32
	param := g.m.funcs[0].params[0]
	g.set_stack_slot(param, -24)
	g.pass_descriptor(param, DescriptorArg{
		index: 0
		extra: 1
		words: 3
	})
	// ldp x0, x1, [x29, #-24]; ldr x2, [sp, #24]
	assert g.text_words == [
		asm_ldp_offset(Reg(0), Reg(1), fp, -3),
		asm_ldr_imm(Reg(2), sp, 3),
	]
}

fn test_descriptor_entry_names_are_stable() {
	assert descriptor_entry(0) == 'l_v_descriptor_0'
	assert descriptor_entry(7) == 'l_v_descriptor_7'
}

fn test_pair_argument_load_survives_earlier_argument_setup() {
	for leading in [1, 6, 7, 8] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		pair := m.type_store.get_tuple([word, word])
		callee := m.new_function('consume', 0)
		caller := m.new_function('pass', 0)
		block := m.add_block(caller, 'entry')
		p := m.add_value(.argument, m.type_store.get_ptr(pair), 'p', 0)
		m.func_add_param(caller, p)
		val := m.add_instr(.load, block, pair, [p])
		mut args := [m.add_value(.func_ref, 0, 'consume', callee)]
		for i in 0 .. leading {
			args << m.get_or_add_const(word, (i + 42).str())
		}
		args << val
		m.add_instr(.call, block, 0, args)
		m.add_instr(.ret, block, 0, [])
		mut g := Gen.new(m)
		g.gen_func(caller)
		assert g.stack_slot(val) == none
		// x0 now holds 42. Load through the saved pointer, even if the
		// outgoing pair has to go on the stack.
		assert g.stack_slot(p) != none
		if leading <= 6 {
			assert asm_ldp_offset(Reg(leading), Reg(leading + 1), Reg(9), 0) in g.text_words
		} else {
			assert asm_ldp_offset(Reg(8), Reg(9), Reg(9), 0) in g.text_words
			assert asm_stp_offset(Reg(8), Reg(9), sp, 0) in g.text_words
		}
	}
}

fn test_pair_argument_keeps_snapshot_across_side_effects() {
	for kind in ['store', 'call', 'atomic', 'external'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		pair := m.type_store.get_tuple([word, word])
		callee := m.new_function('consume', 0)
		m.funcs[callee].is_c_extern = kind == 'external'
		caller := m.new_function('pass', 0)
		block := m.add_block(caller, 'entry')
		p := m.add_value(.argument, m.type_store.get_ptr(pair), 'p', 0)
		m.func_add_param(caller, p)
		val := m.add_instr(.load, block, pair, [p])
		match kind {
			'store' {
				m.add_instr(.store, block, 0, [m.get_or_add_const(pair, '0'), p])
			}
			'call' {
				other := m.new_function('mutate', 0)
				m.add_instr(.call, block, 0, [
					m.add_value(.func_ref, 0, 'mutate', other),
					p,
				])
			}
			'atomic' { m.instrs[m.values[val].index].atomic_ord = .acquire }
			else {}
		}
		m.add_instr(.call, block, 0, [m.add_value(.func_ref, 0, 'consume', callee), val])
		m.add_instr(.ret, block, 0, [])
		mut g := Gen.new(m)
		g.gen_func(caller)
		assert g.stack_slot(val) != none, kind
	}
}

fn test_global_pair_load_uses_both_outgoing_registers() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	pair := m.type_store.get_tuple([word, word])
	src := m.add_global('data', pair)
	callee := m.new_function('consume', 0)
	caller := m.new_function('pass', 0)
	block := m.add_block(caller, 'entry')
	val := m.add_instr(.load, block, pair, [src])
	m.add_instr(.call, block, 0, [m.add_value(.func_ref, 0, 'consume', callee), val])
	m.add_instr(.ret, block, 0, [])
	mut g := Gen.new(m)
	g.gen_func(caller)
	assert g.stack_slot(val) == none
	assert g.stack_size == 0
	assert asm_ldp_offset(Reg(0), Reg(1), Reg(9), 0) in g.text_words
}

fn test_return_pair_field_uses_signed_scaled_ldp_offset() {
	for offset in [-520, -512, 4, 16, 504, 512] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		pair := m.type_store.get_tuple([word, word])
		ptr := m.type_store.get_ptr(pair)
		f := m.new_function('get', pair)
		block := m.add_block(f, 'entry')
		base := m.add_value(.argument, ptr, 'p', 0)
		m.func_add_param(f, base)
		field := m.add_instr(.get_element_ptr, block, ptr, [base,
			m.get_or_add_const(word, offset.str())])
		val := m.add_instr(.load, block, pair, [field])
		m.add_instr(.ret, block, 0, [val])
		mut g := Gen.new(m)
		g.gen_func(f)
		if offset in [-512, 16, 504] {
			assert g.text_words == [
				asm_ldp_offset(Reg(0), Reg(1), Reg(0), i32(offset / 8)),
				asm_ret(),
			], offset.str()
		} else {
			assert g.value_home_reg(field) != folded_address_home, offset.str()
		}
	}
}

fn test_pair_argument_preserves_base_and_shared_address() {
	for kind in ['field', 'array', 'incoming', 'shared', 'shared_cast'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		pair := m.type_store.get_tuple([word, word])
		ptr := m.type_store.get_ptr(pair)
		callee := m.new_function('consume', 0)
		caller := m.new_function('pass', 0)
		block := m.add_block(caller, 'entry')
		param := m.add_value(.argument, if kind == 'incoming' {
			ptr
		} else {
			m.type_store.get_ptr(ptr)
		}, 'p', 0)
		m.func_add_param(caller, param)
		base := if kind == 'incoming' { param } else { m.add_instr(.load, block, ptr, [param]) }
		cast := kind in ['array', 'shared_cast']
		op := if cast { ssa.OpCode.add } else { ssa.OpCode.get_element_ptr }
		raw := m.add_instr(op, block, if cast { m.type_store.get_ptr(word) } else { ptr },
			[base, m.get_or_add_const(word, '16')])
		field := if cast { m.add_instr(.bitcast, block, ptr, [raw]) } else { raw }
		val := m.add_instr(.load, block, pair, [field])
		mut args := [m.add_value(.func_ref, 0, 'consume', callee), m.get_or_add_const(word, '42'),
			val]
		if kind in ['shared', 'shared_cast'] { args << raw }
		m.add_instr(.call, block, 0, args)
		m.add_instr(.ret, block, 0, [])
		mut g := Gen.new(m)
		g.gen_func(caller)
		assert g.stack_slot(val) == none
		if kind in ['field', 'array'] {
			assert g.value_home_reg(field) == folded_address_home
			assert g.value_home_reg(raw) == folded_address_home
			assert asm_ldp_offset(Reg(1), Reg(2), Reg(g.value_home_reg(base)), 2) in g.text_words
		} else {
			assert g.value_home_reg(field) != folded_address_home, kind
		}
	}
}
