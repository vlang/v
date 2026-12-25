module amd64

import v.ssa

fn test_amd64_known_shift_counts_skip_runtime_guard() {
	mut m := ssa.Module.new()
	typ := m.type_store.get_int(64)
	lhs := m.add_value(.argument, typ, 'value', 0)
	result := m.add_value(.instruction, typ, '', 0)
	mut g := Gen.new(m)
	g.reg_map[lhs] = int(rdi)
	g.reg_map[result] = int(rax)

	for i, op in [ssa.OpCode.shl, .ashr, .lshr] {
		for count in ['17', '63', '-1', '64', '9223372036854775808'] {
			rhs := m.get_or_add_const(typ, count)
			g.elf.text_data.clear()
			g.gen_integer_shift(op, lhs, rhs, result)

			if count in ['17', '63'] {
				modrm := [u8(0xe0), 0xf8, 0xe8][i]
				assert g.elf.text_data == [u8(0x48), 0x89, 0xf8, 0x48, 0xc1, modrm, u8(count.int())]
			} else {
				assert g.elf.text_data == [u8(0x31), 0xc0]
			}
		}
	}
}

fn test_amd64_immediate_left_shift_wraps_to_byte_width() {
	mut m := ssa.Module.new()
	count_type := m.type_store.get_int(64)
	rhs := m.get_or_add_const(count_type, '7')
	for unsigned in [false, true] {
		typ := if unsigned { m.type_store.get_uint(8) } else { m.type_store.get_int(8) }
		lhs := m.add_value(.argument, typ, 'value', 0)
		result := m.add_value(.instruction, typ, '', 0)
		mut g := Gen.new(m)
		g.reg_map[lhs] = int(rdi)
		g.reg_map[result] = int(rax)

		g.gen_integer_shift(.shl, lhs, rhs, result)

		// mov rax, rdi; shl rax, 7; movsx/movzx rax, al
		extend := if unsigned { u8(0xb6) } else { u8(0xbe) }
		assert g.elf.text_data == [u8(0x48), 0x89, 0xf8, 0x48, 0xc1, 0xe0, 7, 0x48, 0x0f, extend,
			0xc0]
	}
}

fn test_amd64_runtime_arithmetic_shift_zeros_oversized_counts() {
	mut m := ssa.Module.new()
	typ := m.type_store.get_int(64)
	lhs := m.add_value(.argument, typ, 'value', 0)
	rhs := m.add_value(.argument, typ, 'count', 1)
	result := m.add_value(.instruction, typ, '', 0)
	mut g := Gen.new(m)
	g.reg_map[lhs] = int(rdi)
	g.reg_map[rhs] = int(rsi)
	g.reg_map[result] = int(rax)

	g.gen_integer_shift(.ashr, lhs, rhs, result)

	code := g.elf.text_data
	// jae skips the regular shift to reach xor eax, eax.
	assert code[11..17] == [u8(0x0f), 0x83, 14, 0, 0, 0]
	// sar rax, cl; jmp past xor eax, eax.
	assert code[23..] == [u8(0x48), 0xd3, 0xf8, 0xe9, 2, 0, 0, 0, 0x31, 0xc0]
}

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

fn test_amd64_production_call_stack_alignment() {
	for register_count in 0 .. 5 {
		mut m := ssa.Module.new()
		i64_type := m.type_store.get_int(64)
		callee_id := m.new_function('callee', 0)
		caller_id := m.new_function('caller', 0)
		block := m.add_block(caller_id, 'entry')
		callee := m.add_value(.func_ref, 0, 'callee', callee_id)
		mut operands := [callee]
		for i in 0 .. register_count {
			param := m.add_value(.argument, i64_type, 'arg${i}', 0)
			m.func_add_param(caller_id, param)
			operands << param
		}
		m.add_instr(.call, block, 0, operands)
		m.add_instr(.ret, block, 0, [])

		mut g := Gen.new_with_options(m, GenOptions{ optimize_runtime: true })
		g.gen()
		assert g.used_regs.len == register_count
		assert (g.stack_size + register_count * 8) % 16 == 0, 'saved registers: ${register_count}'
	}
}

fn test_win64_array_fill_and_indirect_return_preserve_rdi() {
	mut m := ssa.Module.new()
	elem := m.type_store.get_uint(8)
	array_type := m.type_store.get_array(elem, 32)
	ptr := m.type_store.get_ptr(array_type)
	f := m.new_function('zero_array', array_type)
	entry := m.add_block(f, 'entry')
	local := m.add_instr(.alloca, entry, ptr, [])
	m.add_instr(.ret, entry, ssa.TypeID(0), [local])
	mut g := Gen.new_with_options(m, target_os: 'windows')
	g.gen_func(m.funcs[f])
	code := g.elf.text_data.hex()
	// mov r11,rdi then mov rdi,rax before the fill. Restore RDI immediately.
	assert code.contains('4989fb4889c7'), code
	assert code.contains('f3aa4c89df'), code
	// Load the destination into R11 and return it via RAX, leaving RDI alone.
	assert code.contains('4c8b5d'), code
	assert code.contains('4c89d8'), code
	assert !code.contains('488b7d'), code
}

fn win64_float_call_code(variadic bool) string {
	mut m := ssa.Module.new()
	single := m.type_store.get_float(32)
	double := m.type_store.get_float(64)
	ext := m.new_function('callee', ssa.TypeID(0))
	m.func_set_c_extern(ext, true)
	m.funcs[ext].is_variadic = variadic
	m.funcs[ext].variadic_start = 1
	param := m.add_value(.argument, single, 'first', 0)
	m.func_add_param(ext, param)
	target := m.add_value(.func_ref, ssa.TypeID(0), 'callee', ext)
	f := m.new_function('caller', ssa.TypeID(0))
	entry := m.add_block(f, 'entry')
	a := m.get_or_add_const(single, '1.25')
	b := m.get_or_add_const(double, '2.5')
	call := m.add_instr(.call, entry, ssa.TypeID(0), [target, a, b, a, b, a])
	mut g := Gen.new_with_options(m, target_os: 'windows')
	g.gen_instr(call)
	return g.elf.text_data.hex()
}

fn test_win64_variadic_floats_have_matching_integer_registers() {
	code := win64_float_call_code(true)
	// The named float keeps its width, while unnamed floats become doubles.
	// Match each XMM load immediately followed by a copy to RCX, RDX, R8 or R9.
	assert code.contains('660f6ec04889c1'), code
	assert code.contains('66480f6ec84889c2'), code
	assert code.contains('66480f6ed04989c0'), code
	assert code.contains('66480f6ed84989c1'), code
	// Promote both the register and stack f32. Only the stack argument is pushed.
	assert code.count('f30f5ae466480f7ee0') == 2, code
	assert code.contains('f30f5ae466480f7ee050'), code
	fixed := win64_float_call_code(false)
	assert !fixed.contains('660f6ec04889c1'), fixed
	assert !fixed.contains('f30f5ae4'), fixed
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

fn test_amd64_narrow_left_shift_canonicalizes_its_result() {
	for unsigned in [false, true] {
		mut m := ssa.Module.new()
		typ := if unsigned { m.type_store.get_uint(8) } else { m.type_store.get_int(8) }
		lhs := m.add_value(.argument, typ, 'value', 0)
		rhs := m.add_value(.argument, m.type_store.get_int(64), 'count', 1)
		result := m.add_value(.instruction, typ, '', 0)
		mut g := Gen.new(m)
		g.reg_map[lhs] = int(rdi)
		g.reg_map[rhs] = int(rsi)
		g.reg_map[result] = int(rax)

		g.gen_integer_shift(.shl, lhs, rhs, result)

		// The in-range path left-shifts, then sign- or zero-extends AL.
		data := g.elf.text_data
		code := data[data.len - 14..data.len - 7]
		extend := if unsigned { u8(0xb6) } else { u8(0xbe) }
		assert code == [u8(0x48), 0xd3, 0xe0, 0x48, 0x0f, extend, 0xc0]
	}
}

fn test_amd64_out_of_range_arithmetic_shift_returns_zero() {
	mut m := ssa.Module.new()
	typ := m.type_store.get_int(64)
	lhs := m.add_value(.argument, typ, 'value', 0)
	rhs := m.add_value(.argument, typ, 'count', 1)
	result := m.add_value(.instruction, typ, '', 0)
	mut g := Gen.new(m)
	g.reg_map[lhs] = int(rdi)
	g.reg_map[rhs] = int(rsi)
	g.reg_map[result] = int(rax)

	g.gen_integer_shift(.ashr, lhs, rhs, result)

	data := g.elf.text_data
	// The out-of-range path ends by clearing EAX.
	assert data[data.len - 2..] == [u8(0x31), 0xc0]
}

// min_i64 / -1 does not fit in a signed 64-bit quotient, so x86 idiv traps
// (#DE, SIGFPE) while V and the C backend wrap the quotient and give 0 for the
// remainder. The guard negates (or zeroes) instead of dividing by -1.
fn test_amd64_signed_division_guards_the_min_int_overflow() {
	expected := {
		ssa.OpCode.sdiv: [u8(0x48), 0x83, 0xF9, 0xFF, 0x0F, 0x85, 0x08, 0x00, 0x00, 0x00, 0x48,
			0xF7, 0xD8, 0xE9, 0x05, 0x00, 0x00, 0x00, 0x48, 0x99, 0x48, 0xF7, 0xF9]
		ssa.OpCode.srem: [u8(0x48), 0x83, 0xF9, 0xFF, 0x0F, 0x85, 0x07, 0x00, 0x00, 0x00, 0x31,
			0xC0, 0xE9, 0x08, 0x00, 0x00, 0x00, 0x48, 0x99, 0x48, 0xF7, 0xF9, 0x48, 0x89, 0xD0]
	}
	for op, bytes in expected {
		mut m := ssa.Module.new()
		mut g := Gen.new(m)
		g.gen_signed_division_overflow_guard(op)
		assert g.elf.text_data == bytes, '${op}: ${g.elf.text_data}'
	}
}

fn test_amd64_bulk_aggregate_copy_preserves_arguments_and_exact_tail() {
	mut m := ssa.Module.new()
	mut g := Gen.new_with_options(m, optimize_runtime: true)
	g.emit_copy_memory(rdi, r10, 65)
	// Save arguments, copy eight words, restore the hidden result pointer,
	// then copy only the last byte.
	assert g.elf.text_data[..17] == [u8(0x57), 0x51, 0x56, 0x4c, 0x89, 0xd6, 0xb9, 8, 0, 0, 0,
		0xf3, 0x48, 0xa5, 0x5e, 0x59, 0x5f]
	assert g.elf.text_data[g.elf.text_data.len - 4..] == [u8(0x40), 0x88, 0x47, 0x40]
	g.elf.text_data.clear()
	g.emit_zero_stack_range(-4096, 4096)
	assert g.elf.text_data.len < 32
	assert g.elf.text_data[g.elf.text_data.len - 5..] == [u8(0xf3), 0x48, 0xab, 0x59, 0x5f]
}

fn test_inline_string_fields_start_at_the_aggregate_address() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	ptr := m.type_store.get_ptr(m.type_store.get_int(8))
	str_t := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [ptr, word, word]
		field_names: ['str', 'len', 'is_lit']
	})
	f := m.new_function('make_string', str_t)
	entry := m.add_block(f, 'entry')
	data := m.add_value(.argument, ptr, 'data', 0)
	value := m.add_instr(.inline_string_init, entry, str_t, [data, m.get_or_add_const(word, '3'),
		m.get_or_add_const(word, '1')])
	mut g := Gen.new_with_options(m, optimize_runtime: true)
	g.reg_map[data] = int(rax)
	g.stack_map[value] = -24
	g.gen_instr(value)
	// The pointer, length and literal flag occupy the three words of the value.
	assert g.elf.text_data[..4] == [u8(0x48), 0x89, 0x45, 0xe8]
	assert g.elf.text_data[g.elf.text_data.len - 4..] == [u8(0x48), 0x89, 0x45, 0xf8]
}

fn test_amd64_extended_memory_registers_and_displacement_boundaries() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	asm_reg_mem(mut g, 0x8b, r8, r12, 0)
	asm_reg_mem(mut g, 0x89, r15, r13, 0)
	asm_reg_mem(mut g, 0x8d, rcx, r12, -128)
	asm_reg_mem(mut g, 0x8d, r14, rbx, 128)
	assert g.elf.text_data == [u8(0x4d), 0x8b, 0x04, 0x24, 0x4d, 0x89, 0x7d, 0x00, 0x49, 0x8d,
		0x4c, 0x24, 0x80, 0x4c, 0x8d, 0xb3, 0x80, 0, 0, 0]
}
