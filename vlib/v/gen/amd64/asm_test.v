module amd64

import v.ssa

fn test_amd64_prologue_and_stack_encodings() {
	mut g := Gen.new(ssa.Module.new())
	asm_endbr64(mut g)
	asm_push_rbp(mut g)
	asm_mov_rbp_rsp(mut g)
	asm_sub_rsp_imm8(mut g, 0x20)
	asm_store_rbp_disp_reg(mut g, -0x18, rax)
	asm_add_rsp_imm8(mut g, 0x20)
	asm_pop_rbp(mut g)
	asm_ret(mut g)
	assert g.elf.text_data == [
		u8(0xf3),
		0x0f,
		0x1e,
		0xfa,
		0x55,
		0x48,
		0x89,
		0xe5,
		0x48,
		0x83,
		0xec,
		0x20,
		0x48,
		0x89,
		0x45,
		0xe8,
		0x48,
		0x83,
		0xc4,
		0x20,
		0x5d,
		0xc3,
	]
}

fn test_amd64_extended_register_encodings() {
	mut g := Gen.new(ssa.Module.new())
	asm_store_rbp_disp_reg(mut g, 128, r8)
	asm_mov_reg_imm64(mut g, r9, 0x1122334455667788)
	asm_call_r10(mut g)
	assert g.elf.text_data == [
		u8(0x4c),
		0x89,
		0x85,
		0x80,
		0x00,
		0x00,
		0x00,
		0x49,
		0xb9,
		0x88,
		0x77,
		0x66,
		0x55,
		0x44,
		0x33,
		0x22,
		0x11,
		0x41,
		0xff,
		0xd2,
	]
}

fn test_amd64_condition_and_select_encodings() {
	mut g := Gen.new(ssa.Module.new())
	asm_cmp_rax_rcx(mut g)
	asm_setcc_al_movzx(mut g, cc_l)
	asm_test_rax_rax(mut g)
	asm_cmovne_rcx_rdx(mut g)
	asm_je_rel32(mut g)
	assert g.elf.text_data == [
		u8(0x48),
		0x39,
		0xc8,
		0x0f,
		0x9c,
		0xc0,
		0x48,
		0x0f,
		0xb6,
		0xc0,
		0x48,
		0x85,
		0xc0,
		0x48,
		0x0f,
		0x45,
		0xca,
		0x0f,
		0x84,
	]
}

fn test_amd64_missing_implementations_remain_undefined() {
	mut m := ssa.Module.new()
	m.new_function('unsupported__body', 0)
	mut g := Gen.new(m)
	for name in ['unsupported__body', '__getpid', 'custom__external'] {
		g.elf.add_undefined(name)
	}
	g.gen()
	assert g.elf.text_data.len == 0
	for symbol in g.elf.symbols {
		if symbol.name in ['unsupported__body', '__getpid', 'custom__external'] {
			assert symbol.shndx == 0, symbol.name
		}
	}
}

fn test_c_integer_returns_are_extended_before_use() {
	for unsigned in [false, true] {
		for widened_destination in [false, true] {
			mut m := ssa.Module.new()
			typ := if unsigned { m.type_store.get_uint(32) } else { m.type_store.get_int(32) }
			destination := if widened_destination { m.type_store.get_int(64) } else { typ }
			function := m.new_function('external_int', typ)
			m.funcs[function].is_c_extern = true
			callee := m.add_value(.func_ref, typ, 'external_int', function)
			result := m.add_value(.instruction, destination, '', 0)
			mut g := Gen.new(m)
			g.reg_map[result] = int(rax)
			g.gen_call(result, ssa.Instruction{ op: .call, typ: destination, operands: [callee] })
			expected := if unsigned {
				[u8(0x31), 0xc0, 0xe8, 0, 0, 0, 0, 0x89, 0xc0]
			} else {
				[u8(0x31), 0xc0, 0xe8, 0, 0, 0, 0, 0x48, 0x63, 0xc0]
			}
			assert g.elf.text_data == expected
		}
	}
}

fn test_amd64_inline_asm_immediate_widths() {
	mut g := Gen.new(ssa.Module.new())
	asm_imm_reg_op(mut g, 'addq', rax, 127)
	asm_imm_reg_op(mut g, 'subq', rcx, -128)
	asm_imm_reg_op(mut g, 'addq', rax, 256)
	asm_imm_reg_op(mut g, 'xorq', r8, -129)
	assert g.elf.text_data == [
		// addq rax, 127: 48 83 /0 ib
		u8(0x48),
		0x83,
		0xc0,
		0x7f,
		// subq rcx, -128: 48 83 /5 ib
		0x48,
		0x83,
		0xe9,
		0x80,
		// addq rax, 256: 48 81 /0 id
		0x48,
		0x81,
		0xc0,
		0x00,
		0x01,
		0x00,
		0x00,
		// xorq r8, -129: 49 81 /6 id
		0x49,
		0x81,
		0xf0,
		0x7f,
		0xff,
		0xff,
		0xff,
	]
}

fn test_amd64_frame_alignment_with_saved_registers() {
	for count in 1 .. 5 {
		mut m := ssa.Module.new()
		typ := m.type_store.get_int(64)
		external := m.new_function('external_call', typ)
		m.func_set_c_extern(external, true)
		caller := m.new_function('caller', typ)
		block := m.add_block(caller, 'entry')
		callee := m.add_value(.func_ref, typ, 'external_call', external)
		mut operands := [callee]
		for i in 0 .. count {
			param := m.add_value(.argument, typ, 'arg${i}', 0)
			m.func_add_param(caller, param)
			external_param := m.add_value(.argument, typ, 'external_arg${i}', 0)
			m.func_add_param(external, external_param)
			operands << param
		}
		m.add_instr(.call, block, typ, operands)
		m.add_instr(.ret, block, typ, [operands[1]])
		mut g := Gen.new_with_options(m, GenOptions{ optimize_runtime: true })
		g.gen()
		assert g.used_regs.len == count
		assert (g.stack_size + count * 8) % 16 == 0, 'SysV stack must be aligned before calls'
	}
}
