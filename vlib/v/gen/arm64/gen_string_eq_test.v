module arm64

import v.ssa

fn test_native_string_eq_branches_to_shared_result() {
	for name in ['string__eq', 'fast_string_eq'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		ptr := m.type_store.get_ptr(m.type_store.get_int(8))
		str := m.type_store.register(ssa.Type{
			kind:        .struct_t
			fields:      [ptr, word, word]
			field_names: ['str', 'len', 'is_lit']
		})
		callee := m.new_function(name, bit)
		ref := m.add_value(.func_ref, bit, name, callee)
		caller := m.new_function('caller', bit)
		block := m.add_block(caller, 'entry')
		a := m.add_value(.argument, str, 'a', 0)
		b := m.add_value(.argument, str, 'b', 1)
		m.func_add_param(caller, a)
		m.func_add_param(caller, b)
		call := m.add_instr(.call, block, bit, [ref, a, b])
		mut g := Gen.new(m)
		g.reset_value_slots(&m.funcs[caller])
		g.stack_size = 64
		g.set_stack_slot(a, -64)
		g.set_stack_slot(b, -40)
		g.set_stack_slot(call, -8)
		g.gen_instr(call)
		assert g.text_words == [
			asm_ldp_offset(Reg(0), Reg(2), fp, -8),
			asm_ldp_offset(Reg(1), Reg(3), fp, -5),
			asm_cmp_reg(Reg(2), Reg(3)),
			asm_b_cond(cond_ne, 6),
			asm_cbz(Reg(2), 5),
			asm_cmp_reg(Reg(0), Reg(1)),
			asm_b_cond(cond_eq, 3),
			asm_bl(0),
			asm_cmp_imm_w(Reg(0), 0),
			asm_cset_eq(Reg(0)),
			asm_str_imm(Reg(0), sp, 7),
		]
		assert g.macho.relocs.len == 1
		assert g.macho.symbols[g.macho.relocs[0].sym_idx].name == '_memcmp'
	}
}
