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
