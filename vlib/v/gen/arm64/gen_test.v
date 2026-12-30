module arm64

import v.ssa
import os

fn arm64_constant_rhs_words(op ssa.OpCode, width int, unsigned bool, count string) []u32 {
	mut m := ssa.Module.new()
	typ := if unsigned { m.type_store.get_uint(width) } else { m.type_store.get_int(width) }
	count_type := m.type_store.get_int(64)
	func_id := m.new_function('shift', typ)
	block := m.add_block(func_id, 'entry')
	lhs := m.add_value(.argument, typ, 'value', 0)
	m.func_add_param(func_id, lhs)
	rhs := m.get_or_add_const(count_type, count)
	result := m.add_instr(op, block, typ, [lhs, rhs])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[func_id])
	g.set_stack_slot(lhs, -8)
	g.set_stack_slot(result, -16)
	g.gen_instr(result)
	return g.text_words
}

fn test_field_offsets_use_arithmetic_immediates() {
	for offset, word in {
		'4095':     asm_add_imm(8, 8, 4095)
		'0x20000':  asm_add_imm_lsl12(8, 8, 32)
		'-4096':    asm_sub_imm_lsl12(8, 8, 1)
		'0xfff000': asm_add_imm_lsl12(8, 8, 4095)
	} {
		assert arm64_constant_rhs_words(.get_element_ptr, 64, true, offset) == [
			u32(0xf85f83a8),
			word,
			0xf81f03a8,
		], offset
	}
	// The low bits cannot be discarded to fit a shifted immediate.
	assert arm64_constant_rhs_words(.get_element_ptr, 64, true, '4097').len == 4
}

fn test_logical_immediate_masks() {
	for width in [2, 4, 8, 16, 32, 64] {
		for ones in 1 .. width {
			for rotation in 0 .. width {
				mut mask := u64(0)
				for bit in 0 .. 64 {
					if (bit + rotation) % width < ones {
						mask |= u64(1) << bit
					}
				}
				fields := logical_imm_bits(mask) or { panic('unrecognized mask ${mask:x}') }
				assert fields >> 22 == u32(width == 64)
				assert (fields >> 16) & 63 == rotation
				assert (fields >> 10) & 63 == (64 - width * 2 + ones - 1) & 63
			}
		}
	}
	for mask in [u64(0), ~u64(0), 0x1234, 0x11, 0x5555555555555551] {
		assert logical_imm_bits(mask) == none
	}
}

fn test_constant_logical_ops_emit_immediates() {
	for i, op in [ssa.OpCode.and_, .or_, .xor] {
		mask := ['255', '1', '0x5555555555555555'][i]
		word := [u32(0x92401d08), 0xb2400108, 0xd200f108][i]
		assert arm64_constant_rhs_words(op, 64, true, mask) == [u32(0xf85f83a8), word, 0xf81f03a8]
		assert instruction_writes_rd(word)
	}
	assert arm64_constant_rhs_words(.and_, 64, true, '0x1234').len == 4
}

fn test_complement_wraps_to_unsigned_width() {
	// MVN W8, W8 clears the upper half without a separate extract.
	words := arm64_constant_rhs_words(.xor, 32, true, '-1')
	assert words == [u32(0xf85f83a8), 0x2a2803e8, 0xf81f03a8]
	assert instruction_writes_rd(words[1])
	assert !instruction_writes_rd(0x2a0803e8) // mov w8, w8
	// MVN X8, X8 followed by a byte or halfword extract.
	assert arm64_constant_rhs_words(.xor, 8, true, '-1') == [u32(0xf85f83a8), 0xaa2803e8, 0xd3401d08,
		0xf81f03a8]
	assert arm64_constant_rhs_words(.xor, 16, true, '-1') == [u32(0xf85f83a8), 0xaa2803e8, 0xd3403d08,
		0xf81f03a8]
	// Inverting a sign-extended value preserves its sign extension.
	assert arm64_constant_rhs_words(.xor, 32, false, '-1') == [u32(0xf85f83a8), 0xaa2803e8, 0xf81f03a8]
}

fn test_constant_integer_shifts_emit_immediate_instructions() {
	// ldur x8, [x29, #-8]; lsl/asr/lsr x8, x8, #17; stur x8, [x29, #-16]
	for i, op in [ssa.OpCode.shl, .ashr, .lshr] {
		shift := [u32(0xd36fb908), 0x9351fd08, 0xd351fd08][i]
		assert arm64_constant_rhs_words(op, 64, false, '17') == [u32(0xf85f83a8), shift, 0xf81f03a8]
	}
}

fn test_constant_left_shift_wraps_to_byte_width() {
	// ldur; lsl x8, x8, #7; sxtb/ubfx; stur
	assert arm64_constant_rhs_words(.shl, 8, false, '7') == [u32(0xf85f83a8), 0xd379e108, 0x93401d08,
		0xf81f03a8]
	assert arm64_constant_rhs_words(.shl, 8, true, '7') == [u32(0xf85f83a8), 0xd379e108, 0xd3401d08,
		0xf81f03a8]
	// movz x8, #0; stur x8, [x29, #-16]
	for count in ['8', '64', '-1'] {
		assert arm64_constant_rhs_words(.shl, 8, false, count) == [u32(0xd2800008), 0xf81f03a8]
	}
}

fn test_pruning_keeps_exported_bodies_aliases_and_dependencies() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ os: 'linux', arch: 'arm64' }
	i64_type := m.type_store.get_int(64)
	main_id := m.new_function('main', i64_type)
	callback := m.new_function('callback', i64_type)
	helper := m.new_function('helper', i64_type)
	same_name := m.new_function('same_name', i64_type)
	unused := m.new_function('unused', i64_type)
	m.export_aliases['callback'] = 'external_callback'
	m.export_aliases['same_name'] = 'same_name'
	answer := m.add_value(.constant, i64_type, '42', 0)
	for id in [main_id, helper, same_name, unused] {
		block := m.add_block(id, 'entry')
		m.add_instr(.ret, block, i64_type, [answer])
	}
	block := m.add_block(callback, 'entry')
	callee := m.add_value(.func_ref, i64_type, 'helper', helper)
	result := m.add_instr(.call, block, i64_type, [callee])
	m.add_instr(.ret, block, i64_type, [result])
	mut g := Gen.new(m)
	g.prune_unused = true
	g.gen()
	for name in ['main', 'callback', 'helper', 'same_name', 'external_callback'] {
		assert '_' + name in g.macho.sym_by_name, name
	}
	assert '_unused' !in g.macho.sym_by_name
}

fn test_native_main_stack_matches_macos_c_backend() {
	mut linker := Linker.new(MachOObject.new())
	linker.write_main_cmd(4096)
	assert read_u32_le(linker.buf, 0) == lc_main
	assert read_u32_le(linker.buf, 8) == 4096
	assert read_u32_le(linker.buf, 16) == 64 * 1024 * 1024
	assert read_u32_le(linker.buf, 20) == 0
}

fn test_sparse_codegen_slots_only_store_current_function_ids() {
	mut m := ssa.Module.new()
	for i in 0 .. 8 {
		m.add_value(.constant, ssa.TypeID(0), i.str(), 0)
	}
	m.blocks << ssa.BasicBlock{
		instrs: [ssa.ValueID(3), ssa.ValueID(6)]
	}
	func := ssa.Function{
		blocks: [ssa.BlockID(0)]
	}
	mut g := Gen.new(m)
	g.reset_value_slots(&func)
	g.reset_block_offsets(&func)
	g.set_stack_slot(3, -8)
	g.set_alloca_slot(6, -16, 24, 32)
	g.set_block_offset(0, 32)
	assert g.stack_offsets.len == 64
	assert g.slot_value_indices == [0, 3]
	assert g.block_offsets.len == 16
	assert g.stack_slot(3)? == -8
	assert g.alloca_slot(6)? == -16
	assert g.alloca_byte_size(6)? == 24
	assert g.alloca_alignment(6)? == 32
	assert g.block_offset(0)? == 32
	g.reset_value_slots(&func)
	g.reset_block_offsets(&func)
	assert g.slot_value_indices.len == 0
	assert g.block_offset_indices.len == 0
	assert g.stack_slot(3) == none
	assert g.alloca_slot(6) == none
	assert g.alloca_byte_size(6) == none
	assert g.alloca_alignment(6) == none
	assert g.block_offset(0) == none
}

fn test_local_address_selects_single_frame_relative_instruction() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.stack_size = 16384
	g.transient_stack_size = 32
	g.emit_lea_fp(8, -4095)
	g.emit_lea_fp(9, -8192)
	g.emit_lea_fp(10, -16376)
	g.emit_lea_fp(11, -4097)
	assert g.text_words == [
		asm_sub_imm(Reg(8), fp, 4095),
		asm_sub_imm_lsl12(Reg(9), fp, 2),
		asm_add_imm(Reg(10), sp, 40),
		asm_add_imm_lsl12(Reg(11), sp, 3),
		asm_add_imm(Reg(11), Reg(11), 31),
	]
}

fn test_scalar_zero_stores_use_zero_register() {
	for width in [8, 16, 32, 64] {
		mut m := ssa.Module.new()
		typ := m.type_store.get_int(width)
		f := m.new_function('clear', ssa.TypeID(0))
		block := m.add_block(f, 'entry')
		ptr := m.add_value(.argument, m.type_store.get_ptr(typ), 'dst', 0)
		m.func_add_param(f, ptr)
		zero := m.get_or_add_const(typ, '0')
		store := m.add_instr(.store, block, ssa.TypeID(0), [zero, ptr])
		mut g := Gen.new(m)
		g.reset_value_slots(&m.funcs[f])
		g.set_stack_slot(ptr, -8)
		g.gen_instr(store)
		word := match width {
			8 { asm_str_imm_b(xzr, Reg(9), 0) }
			16 { asm_str_imm_h(xzr, Reg(9), 0) }
			32 { asm_str_imm_w(xzr, Reg(9), 0) }
			else { asm_str_imm(xzr, Reg(9), 0) }
		}
		assert g.text_words == [asm_ldur(Reg(9), fp, -8), word]
	}
}

fn test_narrow_store_reads_low_bits_without_extending() {
	for width in [8, 16, 32] {
		for signed in [false, true] {
			mut m := ssa.Module.new()
			typ := if signed { m.type_store.get_int(width) } else { m.type_store.get_uint(width) }
			f := m.new_function('put', ssa.TypeID(0))
			block := m.add_block(f, 'entry')
			ptr := m.add_value(.argument, m.type_store.get_ptr(typ), 'dst', 0)
			arg := m.add_value(.argument, m.type_store.get_int(64), 'n', 1)
			m.func_add_param(f, ptr)
			m.func_add_param(f, arg)
			v := m.add_instr(.trunc, block, typ, [arg])
			m.add_instr(.store, block, 0, [v, ptr])
			m.add_instr(.ret, block, 0, [])
			mut g := Gen.new(m)
			g.gen_func(f)
			store := match width {
				8 { asm_str_imm_b(Reg(1), Reg(0), 0) }
				16 { asm_str_imm_h(Reg(1), Reg(0), 0) }
				else { asm_str_imm_w(Reg(1), Reg(0), 0) }
			}
			assert g.text_words == [store, asm_ret()]
		}
	}
}

fn test_narrow_store_folds_extension_across_field_address() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	narrow := m.type_store.get_int(32)
	ptr := m.type_store.get_ptr(narrow)
	f := m.new_function('put_field', ssa.TypeID(0))
	block := m.add_block(f, 'entry')
	base := m.add_value(.argument, ptr, 'dst', 0)
	arg := m.add_value(.argument, word, 'n', 1)
	m.func_add_param(f, base)
	m.func_add_param(f, arg)
	offset := m.get_or_add_const(word, '12')
	v := m.add_instr(.trunc, block, narrow, [arg])
	field := m.add_instr(.get_element_ptr, block, ptr, [base, offset])
	m.add_instr(.store, block, 0, [v, field])
	m.add_instr(.ret, block, 0, [])
	mut g := Gen.new(m)
	g.gen_func(f)
	assert g.value_home_reg(field) == folded_address_home
	assert g.text_words == [asm_str_imm_w(Reg(1), Reg(0), 3), asm_ret()]
}

fn test_store_keeps_extension_for_wider_store_or_second_use() {
	for wide in [false, true] {
		mut m := ssa.Module.new()
		byte := m.type_store.get_int(8)
		word := m.type_store.get_int(64)
		typ := if wide { word } else { byte }
		f := m.new_function('put', if wide { ssa.TypeID(0) } else { byte })
		block := m.add_block(f, 'entry')
		ptr := m.add_value(.argument, m.type_store.get_ptr(typ), 'dst', 0)
		arg := m.add_value(.argument, if wide { byte } else { word }, 'n', 1)
		m.func_add_param(f, ptr)
		m.func_add_param(f, arg)
		op := if wide { ssa.OpCode.sext } else { ssa.OpCode.trunc }
		v := m.add_instr(op, block, typ, [arg])
		m.add_instr(.store, block, 0, [v, ptr])
		m.add_instr(.ret, block, 0, if wide { []ssa.ValueID{} } else { [v] })
		mut g := Gen.new(m)
		g.gen_func(f)
		assert g.text_words.any(it & 0xfffffc00 == 0x93401c00)
	}
}

fn test_spilled_phi_zero_uses_zero_register_only_for_integers() {
	for floating in [false, true] {
		mut m := ssa.Module.new()
		typ := if floating { m.type_store.get_float(64) } else { m.type_store.get_int(64) }
		f := m.new_function('spill', typ)
		block := m.add_block(f, 'entry')
		dst := m.add_value(.phi_result, typ, 'dst', -1)
		zero := m.get_or_add_const(typ, if floating { '-0.0' } else { '0' })
		m.add_instr(.assign, block, typ, [dst, zero])
		mut g := Gen.new(m)
		g.reset_value_slots(&m.funcs[f])
		g.set_stack_slot(dst, -8)
		g.emit_phi_copy_value(zero, dst)
		if floating {
			assert g.text_words == [u32(0xb24103e8), asm_stur(Reg(8), fp, -8)]
		} else {
			assert g.text_words == [asm_stur(xzr, fp, -8)]
		}
	}
}

fn test_constant_materialization_skips_redundant_halfwords() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.emit_mov_imm(8, 0)
	g.emit_mov_imm(8, -1)
	g.emit_mov_imm(8, 0x00ff00ff00ff00ff)
	g.emit_mov_imm(8, 0x5678123400000000)
	g.emit_mov_imm(8, ~i64(0x0000123400000000))
	g.emit_mov_imm(8, i64(u64(0xffffedcbffff5678)))
	assert g.text_words == [
		asm_movz(Reg(8), 0),
		asm_movn(Reg(8), 0),
		u32(0xb2009fe8), // orr x8, xzr, #0x00ff00ff00ff00ff
		u32(0xd2c24688), // movz x8, #0x1234, lsl #32
		asm_movk(Reg(8), 0x5678, 3),
		u32(0x92c24688), // movn x8, #0x1234, lsl #32
		asm_movn(Reg(8), 0xa987),
		asm_movk(Reg(8), 0xedcb, 2),
	]
}

fn test_negative_zero_store_preserves_float_sign() {
	mut m := ssa.Module.new()
	typ := m.type_store.get_float(64)
	f := m.new_function('store_float', ssa.TypeID(0))
	block := m.add_block(f, 'entry')
	ptr := m.add_value(.argument, m.type_store.get_ptr(typ), 'dst', 0)
	m.func_add_param(f, ptr)
	zero := m.get_or_add_const(typ, '-0.0')
	store := m.add_instr(.store, block, ssa.TypeID(0), [zero, ptr])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[f])
	g.set_stack_slot(ptr, -8)
	g.gen_instr(store)
	assert g.text_words == [
		asm_ldur(Reg(9), fp, -8),
		u32(0xb24103e8), // orr x8, xzr, #0x8000000000000000
		asm_str_imm(Reg(8), Reg(9), 0),
	]
}

fn test_vector_pair_copy_preserves_tail_and_unaligned_slot() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.stack_size = 64
	g.emit_aggregate_words(9, -32, 4, true)
	assert g.text_words == [u32(0xad404530), 0xad3f47b0] // ldp q16,q17,[x9]; stp q16,q17,[fp,#-32]
	g.text_words.clear()
	g.emit_aggregate_words(9, -56, 7, false)
	assert g.text_words == [
		asm_sub_imm(Reg(12), fp, 56),
		asm_ldp_q_offset(16, 17, Reg(12), 0),
		asm_stp_q_offset(16, 17, Reg(9), 0),
		asm_ldp_offset(Reg(10), Reg(11), Reg(12), 4),
		asm_stp_offset(Reg(10), Reg(11), Reg(9), 4),
		asm_ldr_imm(Reg(10), sp, 7),
		asm_str_imm(Reg(10), Reg(9), 6),
	]
}

fn test_zero_aggregate_loops_over_large_vector_fills() {
	mut m := ssa.Module.new()
	large_array := m.type_store.get_array(m.type_store.get_int(64), 4097)
	mut g := Gen.new(m)
	g.emit_zero_aggregate(9, large_array, 0)
	// 64 iterations of 512 bytes, then one word at the advanced pointer.
	assert g.text_words.len == 23
	assert g.text_words[0] == 0x4f00e410
	assert g.text_words[1] == asm_mov_reg(Reg(12), Reg(9))
	assert g.text_words[2] == asm_movz(Reg(13), 64)
	for i in 0 .. 16 {
		assert g.text_words[3 + i] == asm_stp_q_offset(16, 16, Reg(12), i32(i * 2))
	}
	assert g.text_words[19] == asm_add_imm(Reg(12), Reg(12), 512)
	assert g.text_words[20] == asm_sub_imm(Reg(13), Reg(13), 1)
	assert g.text_words[21] == asm_cbnz(Reg(13), -18)
	assert g.text_words[22] == asm_str_imm(xzr, Reg(12), 0)
}

fn test_zero_aggregate_uses_address_fallback_past_immediate_range() {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	large_array := m.type_store.get_array(i64_type, 4097)
	mut g := Gen.new(m)
	g.freestanding = true
	g.emit_zero_aggregate(9, large_array, 0)
	g.materialize_text()
	// Without SIMD, 32 integer pairs cover the first 64 words.
	pairs := 32
	singles := 4096 - 2 * pairs
	assert g.macho.text_data.len == (pairs + singles + 3) * 4
	assert read_u32_le(g.macho.text_data, 0) == asm_stp_offset(xzr, xzr, Reg(9), 0)
	assert read_u32_le(g.macho.text_data, (pairs - 1) * 4) == asm_stp_offset(xzr, xzr, Reg(9), 62)
	assert read_u32_le(g.macho.text_data, pairs * 4) == asm_str_imm(xzr, Reg(9), 64)
	assert read_u32_le(g.macho.text_data, (pairs + singles - 1) * 4) == asm_str_imm(xzr, Reg(9), 4095)
	last := g.macho.text_data.len - 4
	assert read_u32_le(g.macho.text_data, last) == asm_str(xzr, Reg(11))
}

fn test_external_global_address_uses_got_load_relocations() {
	mut m := ssa.Module.new()
	i8_type := m.type_store.get_int(8)
	m.add_external_global('environ', m.type_store.get_ptr(m.type_store.get_ptr(i8_type)))
	mut g := Gen.new(m)
	g.emit_global_addr(8, 'environ')
	g.materialize_text()
	assert g.macho.relocs.len == 2
	assert g.macho.relocs[0].type_ == arm64_reloc_got_load_page21
	assert g.macho.relocs[1].type_ == arm64_reloc_got_load_pageoff12
	assert read_u32_le(g.macho.text_data, 4) == asm_ldr_pageoff(Reg(8))
}

fn test_scalar_arguments_stay_in_registers_only_until_a_call() {
	for with_call in [false, true] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		f := m.new_function('sum', word)
		block := m.add_block(f, 'entry')
		a := m.add_value(.argument, word, 'a', 0)
		b := m.add_value(.argument, word, 'b', 1)
		m.func_add_param(f, a)
		m.func_add_param(f, b)
		if with_call {
			callee := m.new_function('other', word)
			ref := m.add_value(.func_ref, word, 'other', callee)
			m.add_instr(.call, block, word, [ref, b, a])
		}
		sum := m.add_instr(.add, block, word, [a, b])
		m.add_instr(.ret, block, ssa.TypeID(0), [sum])
		mut g := Gen.new(m)
		g.gen_func(f)
		if with_call {
			assert g.value_home_reg(a) == 0
			assert g.value_home_reg(b) == 0
		} else {
			assert (g.stack_slot(a) or { 0 }) == 0
			assert (g.stack_slot(b) or { 0 }) == 0
			assert asm_add_reg(Reg(0), Reg(0), Reg(1)) in g.text_words
			assert asm_str_imm(Reg(0), sp, 1) !in g.text_words
			assert asm_str_imm(Reg(1), sp, 0) !in g.text_words
		}
	}
}

fn test_reuse_argument_registers_only_on_paths_after_a_call() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('choose', word)
	a := m.add_value(.argument, word, 'a', 0)
	b := m.add_value(.argument, word, 'b', 1)
	m.func_add_param(f, a)
	m.func_add_param(f, b)
	entry := m.add_block(f, 'entry')
	called := m.add_block(f, 'called')
	next := m.add_block(f, 'next')
	bypass := m.add_block(f, 'bypass')
	callee := m.new_function('consume', word)
	target := m.add_value(.func_ref, word, 'consume', callee)
	one := m.get_or_add_const(word, '1')
	two := m.get_or_add_const(word, '2')
	m.add_instr(.br, entry, 0, [a, ssa.ValueID(called), ssa.ValueID(bypass)])
	m.add_instr(.call, called, word, [target, one, two])
	left := m.add_instr(.add, called, word, [one, two])
	right := m.add_instr(.sub, called, word, [two, one])
	m.add_instr(.call, called, word, [target, left, right])
	m.add_instr(.jmp, called, 0, [ssa.ValueID(next)])
	key := m.add_instr(.add, next, word, [one, two])
	result := m.add_instr(.call, next, word, [target, one, key])
	m.add_instr(.ret, next, 0, [result])
	// This block follows the calls in layout, but still reads the incoming x1.
	early := m.add_instr(.add, bypass, word, [one, two])
	sum := m.add_instr(.add, bypass, word, [a, b])
	other := m.add_instr(.call, bypass, word, [target, sum, early])
	m.add_instr(.ret, bypass, 0, [other])
	mut g := Gen.new(m)
	g.gen_func(f)
	assert g.value_home_reg(a) == 1
	assert g.value_home_reg(b) == 2
	assert g.value_home_reg(early) != 2
	assert g.value_home_reg(left) == 1
	assert g.value_home_reg(right) == 2
	assert g.value_home_reg(key) == 2
}

fn test_madd_folds_only_adjacent_single_use_full_width_products() {
	for mode in ['index', 'narrow', 'reuse', 'double', 'gap'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		factor := if mode == 'narrow' { m.type_store.get_int(32) } else { word }
		ptr := m.type_store.get_ptr(word)
		f := m.new_function('index', ptr)
		block := m.add_block(f, 'entry')
		base := m.add_value(.argument, ptr, 'base', 0)
		a := m.add_value(.argument, factor, 'index', 1)
		b := m.add_value(.argument, factor, 'stride', 2)
		for arg in [base, a, b] {
			m.func_add_param(f, arg)
		}
		product := m.add_instr(.mul, block, factor, [a, b])
		if mode == 'gap' {
			m.add_instr(.add, block, word, [a, b])
		}
		lhs := if mode == 'double' { product } else { base }
		mut result := m.add_instr(.add, block, ptr, [lhs, product])
		if mode == 'reuse' {
			result = m.add_instr(.add, block, ptr, [result, product])
		}
		m.add_instr(.ret, block, ssa.TypeID(0), [result])
		mut g := Gen.new(m)
		g.gen_func(f)
		assert (g.value_home_reg(product) == folded_product_home) == (mode == 'index'), mode
		if mode == 'index' {
			assert asm_madd(Reg(0), Reg(1), Reg(2), Reg(0)) in g.text_words
			assert g.stack_slot(product) == none
		}
	}
}

fn test_indirect_return_copies_three_words_with_ld1_st1() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	typ := m.type_store.get_tuple([word, word, word])
	func_id := m.new_function('identity', typ)
	block := m.add_block(func_id, 'entry')
	arg := m.add_value(.argument, typ, 'value', 0)
	m.func_add_param(func_id, arg)
	ret := m.add_instr(.ret, block, ssa.TypeID(0), [arg])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[func_id])
	g.stack_size = 32
	g.cur_func_ret_type = typ
	g.cur_func_sret_offset = -8
	g.set_stack_slot(arg, -32)
	g.gen_instr(ret)
	assert g.text_words[..3] == [
		asm_ldr_imm(Reg(9), sp, 3),
		u32(0x0c4063f0), // ld1 {v16.1d-v18.1d}, [sp]
		u32(0x0c006130), // st1 {v16.1d-v18.1d}, [x9]
	]
}

fn test_global_string_load_copies_both_words() {
	mut m := ssa.Module.new()
	i8_type := m.type_store.get_int(8)
	i32_type := m.type_store.get_int(32)
	string_type := m.type_store.get_tuple([m.type_store.get_ptr(i8_type), i32_type, i32_type])
	global := m.add_global('message', string_type)
	func_id := m.new_function('read_message', string_type)
	block_id := m.add_block(func_id, 'entry')
	result := m.add_instr(.load, block_id, string_type, [global])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[func_id])
	g.set_stack_slot(result, -16)
	g.gen_instr(result)
	g.materialize_text()
	assert g.macho.relocs.len == 2
	assert g.macho.text_data.len == 16
	assert read_u32_le(g.macho.text_data, 8) == asm_ldp_offset(Reg(10), Reg(11), Reg(9), 0)
	assert read_u32_le(g.macho.text_data, 12) == asm_stp_offset(Reg(10), Reg(11), fp, -2)
}

fn test_signed_global_load_preserves_width_and_sign() {
	mut m := ssa.Module.new()
	i32_type := m.type_store.get_int(32)
	global := m.add_global('number', i32_type)
	func_id := m.new_function('read_number', i32_type)
	block_id := m.add_block(func_id, 'entry')
	result := m.add_instr(.load, block_id, i32_type, [global])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[func_id])
	g.set_stack_slot(result, -8)
	g.gen_instr(result)
	g.materialize_text()
	assert g.macho.relocs.len == 2
	assert g.macho.text_data.len == 16
	assert read_u32_le(g.macho.text_data, 8) == asm_ldrsw(Reg(8), Reg(9))
}

fn test_aggregate_copy_uses_vector_pairs_and_preserves_tails() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.emit_aggregate_words(9, -64, 7, true)
	assert g.text_words == [
		u32(0xad404530), // ldp q16, q17, [x9]
		u32(0xad3e47b0), // stp q16, q17, [fp, #-64]
		asm_ldp_offset(Reg(10), Reg(11), Reg(9), 4),
		asm_stp_offset(Reg(10), Reg(11), fp, -4),
		asm_ldr_imm(Reg(10), Reg(9), 6),
		asm_stur(Reg(10), fp, -16),
	]
	g.text_words.clear()
	g.emit_aggregate_words(9, -64, 8, false)
	assert g.text_words == [
		asm_sub_imm(Reg(12), fp, 64),
		u32(0x4c402190), // ld1 {v16.16b-v19.16b}, [x12]
		u32(0x4c002130), // st1 {v16.16b-v19.16b}, [x9]
	]
	g.text_words.clear()
	g.emit_aggregate_words(9, -40, 4, true)
	assert g.text_words.len == 4
	assert g.text_words[1] == asm_stp_offset(Reg(10), Reg(11), fp, -5)
	g.text_words.clear()
	g.freestanding = true
	g.emit_aggregate_words(9, -64, 4, true)
	assert g.text_words.len == 4
	assert g.text_words[0] == asm_ldp_offset(Reg(10), Reg(11), Reg(9), 0)
}

fn test_vector_group_copies_exact_descriptor_sizes() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.stack_size = 64
	g.emit_aggregate_words(9, -64, 3, true)
	assert g.text_words == [u32(0x0c406130), 0x0c0063f0]
	g.text_words.clear()
	g.emit_aggregate_words(9, -64, 6, false)
	assert g.text_words == [u32(0x4c4063f0), 0x4c006130]
}

fn test_aggregate_copy_stops_before_vector_pair_offset_wraps() {
	mut m := ssa.Module.new()
	mut g := Gen.new(m)
	g.stack_size = 1040
	g.emit_aggregate_words(9, -1040, 129, true)
	// Four iterations advance both scratch pointers by 1024 bytes in total.
	assert g.text_words.len == 15
	assert g.text_words[0] == asm_sub_imm(Reg(12), fp, 1040)
	assert g.text_words[1] == asm_mov_reg(Reg(13), Reg(9))
	assert g.text_words[2] == asm_movz(Reg(10), 4)
	for i in 0 .. 4 {
		assert g.text_words[3 + i * 2] == 0x4cdf21b0 // ld1 {v16.16b-v19.16b}, [x13], #64
		assert g.text_words[4 + i * 2] == 0x4c9f2190 // st1 {v16.16b-v19.16b}, [x12], #64
	}
	assert g.text_words[11] == asm_sub_imm(Reg(10), Reg(10), 1)
	assert g.text_words[12] == asm_cbnz(Reg(10), -9)
	assert g.text_words[13] == asm_ldr_imm(Reg(10), Reg(13), 0)
	assert g.text_words[14] == asm_str_imm(Reg(10), Reg(12), 0)
}

fn test_aggregate_bitcast_copies_every_word() {
	mut m := ssa.Module.new()
	i64_type := m.type_store.get_int(64)
	pair_type := m.type_store.get_tuple([i64_type, i64_type])
	func_id := m.new_function('copy_pair', pair_type)
	block_id := m.add_block(func_id, 'entry')
	source := m.add_instr(.struct_init, block_id, pair_type, [])
	result := m.add_instr(.bitcast, block_id, pair_type, [source])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[func_id])
	g.set_stack_slot(source, -16)
	g.set_stack_slot(result, -32)
	g.gen_instr(result)
	assert g.text_words == [
		asm_ldp_offset(Reg(8), Reg(9), fp, -2),
		asm_stp_offset(Reg(8), Reg(9), fp, -4),
	]
}

fn test_large_c_variadic_aggregate_passes_its_address() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ os: 'macos', arch: 'arm64' }
	i64_type := m.type_store.get_int(64)
	large_type := m.type_store.get_tuple([i64_type, i64_type, i64_type])
	external_id := m.new_function('consume', ssa.TypeID(0))
	mut external := m.funcs[external_id]
	external.is_c_extern = true
	external.is_variadic = true
	external.variadic_start = 1
	m.funcs[external_id] = external
	consume := m.add_value(.func_ref, ssa.TypeID(0), 'consume', external_id)
	caller_id := m.new_function('caller', ssa.TypeID(0))
	block_id := m.add_block(caller_id, 'entry')
	tag := m.add_value(.constant, i64_type, '1', 0)
	large := m.add_instr(.struct_init, block_id, large_type, [])
	call := m.add_instr(.call, block_id, ssa.TypeID(0), [consume, tag, large])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller_id])
	g.set_stack_slot(large, -24)
	g.gen_call(int(call), m.instrs[m.values[call].index])
	g.materialize_text()
	mut words := []u32{}
	for i := 0; i < g.macho.text_data.len; i += 4 {
		words << read_u32_le(g.macho.text_data, i)
	}
	assert asm_sub_imm(Reg(8), fp, 24) in words
	assert asm_str(Reg(8), sp) in words
}

fn test_c_homogeneous_float_aggregate_uses_simd_argument_registers() {
	mut m := ssa.Module.new()
	f64_type := m.type_store.get_float(64)
	pair_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [f64_type, f64_type]
		is_c_struct: true
	})
	external_id := m.new_function('consume_pair', ssa.TypeID(0))
	mut external := m.funcs[external_id]
	external.is_c_extern = true
	m.funcs[external_id] = external
	consume := m.add_value(.func_ref, ssa.TypeID(0), 'consume_pair', external_id)
	caller_id := m.new_function('caller', ssa.TypeID(0))
	block_id := m.add_block(caller_id, 'entry')
	pair := m.add_instr(.struct_init, block_id, pair_type, [])
	call := m.add_instr(.call, block_id, ssa.TypeID(0), [consume, pair])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller_id])
	g.set_stack_slot(pair, -16)
	g.gen_call(int(call), m.instrs[m.values[call].index])
	g.materialize_text()
	mut words := []u32{}
	for i := 0; i < g.macho.text_data.len; i += 4 {
		words << read_u32_le(g.macho.text_data, i)
	}
	assert asm_fmov_d_x(0, Reg(9)) in words
	assert asm_fmov_d_x(1, Reg(9)) in words
}

fn test_c_homogeneous_float_aggregate_overflow_uses_the_stack() {
	mut m := ssa.Module.new()
	f64_type := m.type_store.get_float(64)
	pair_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [f64_type, f64_type]
		is_c_struct: true
	})
	external_id := m.new_function('consume_pair', ssa.TypeID(0))
	mut external := m.funcs[external_id]
	external.is_c_extern = true
	m.funcs[external_id] = external
	consume := m.add_value(.func_ref, ssa.TypeID(0), 'consume_pair', external_id)
	caller_id := m.new_function('caller', ssa.TypeID(0))
	block_id := m.add_block(caller_id, 'entry')
	mut operands := [consume]
	for i in 1 .. 8 {
		operands << m.add_value(.constant, f64_type, i.str(), 0)
	}
	pair := m.add_instr(.struct_init, block_id, pair_type, [])
	operands << pair
	call := m.add_instr(.call, block_id, ssa.TypeID(0), operands)
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller_id])
	g.set_stack_slot(pair, -16)
	g.gen_call(int(call), m.instrs[m.values[call].index])
	g.materialize_text()
	mut words := []u32{}
	for i := 0; i < g.macho.text_data.len; i += 4 {
		words << read_u32_le(g.macho.text_data, i)
	}
	assert asm_str_imm(Reg(8), sp, 0) in words
	assert asm_str_imm(Reg(8), sp, 1) in words
	assert asm_ldur(Reg(0), fp, -16) !in words
	assert asm_ldur(Reg(1), fp, -8) !in words
}

fn test_overaligned_c_float_aggregate_with_padding_is_not_hfa() {
	mut m := ssa.Module.new()
	f64_type := m.type_store.get_float(64)
	padded_pair_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [f64_type, f64_type]
		is_c_struct: true
		alignment:   32
	})
	aligned_quad_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [f64_type, f64_type, f64_type, f64_type]
		is_c_struct: true
		alignment:   32
	})
	g := Gen.new(m)
	assert m.type_size(padded_pair_type) == 32
	assert g.c_homogeneous_float_aggregate(padded_pair_type) == none
	quad := g.c_homogeneous_float_aggregate(aligned_quad_type) or {
		panic('aligned C quad should remain an HFA when it has no padding')
	}
	assert quad.elements.len == 4
}

fn test_c_homogeneous_float_aggregate_return_uses_simd_registers() {
	mut m := ssa.Module.new()
	f64_type := m.type_store.get_float(64)
	triple_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [f64_type, f64_type, f64_type]
		is_c_struct: true
	})
	external_id := m.new_function('make_triple', triple_type)
	mut external := m.funcs[external_id]
	external.is_c_extern = true
	m.funcs[external_id] = external
	make_triple := m.add_value(.func_ref, triple_type, 'make_triple', external_id)
	caller_id := m.new_function('caller', ssa.TypeID(0))
	block_id := m.add_block(caller_id, 'entry')
	call := m.add_instr(.call, block_id, triple_type, [make_triple])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller_id])
	g.set_stack_slot(call, -24)
	g.gen_call(int(call), m.instrs[m.values[call].index])
	g.materialize_text()
	mut words := []u32{}
	for i := 0; i < g.macho.text_data.len; i += 4 {
		words << read_u32_le(g.macho.text_data, i)
	}
	assert asm_fmov_x_d(Reg(8), 0) in words
	assert asm_fmov_x_d(Reg(8), 1) in words
	assert asm_fmov_x_d(Reg(8), 2) in words
	assert asm_sub_imm(Reg(8), fp, 24) !in words
}

fn test_c_f32_homogeneous_float_aggregate_return_uses_simd_registers() {
	mut m := ssa.Module.new()
	f32_type := m.type_store.get_float(32)
	pair_type := m.type_store.register(ssa.Type{
		kind:        .struct_t
		fields:      [f32_type, f32_type]
		is_c_struct: true
	})
	external_id := m.new_function('make_pair', pair_type)
	mut external := m.funcs[external_id]
	external.is_c_extern = true
	m.funcs[external_id] = external
	make_pair := m.add_value(.func_ref, pair_type, 'make_pair', external_id)
	caller_id := m.new_function('caller', ssa.TypeID(0))
	block_id := m.add_block(caller_id, 'entry')
	call := m.add_instr(.call, block_id, pair_type, [make_pair])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller_id])
	g.set_stack_slot(call, -8)
	g.gen_call(int(call), m.instrs[m.values[call].index])
	g.materialize_text()
	mut words := []u32{}
	for i := 0; i < g.macho.text_data.len; i += 4 {
		words << read_u32_le(g.macho.text_data, i)
	}
	assert asm_fmov_w_s(Reg(8), 0) in words
	assert asm_fmov_w_s(Reg(8), 1) in words
}

fn test_literal_c_variadic_string_stores_both_words() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ os: 'macos', arch: 'arm64' }
	i64_type := m.type_store.get_int(64)
	i32_type := m.type_store.get_int(32)
	ptr_type := m.type_store.get_ptr(m.type_store.get_int(8))
	string_type := m.type_store.register(ssa.Type{
		kind:   .struct_t
		fields: [ptr_type, i32_type, i32_type]
	})
	external_id := m.new_function('consume', ssa.TypeID(0))
	mut external := m.funcs[external_id]
	external.is_c_extern = true
	external.is_variadic = true
	external.variadic_start = 1
	m.funcs[external_id] = external
	consume := m.add_value(.func_ref, ssa.TypeID(0), 'consume', external_id)
	caller_id := m.new_function('caller', ssa.TypeID(0))
	block_id := m.add_block(caller_id, 'entry')
	tag := m.add_value(.constant, i64_type, '1', 0)
	literal := m.add_value(.string_literal, string_type, 'hello', 0)
	call := m.add_instr(.call, block_id, ssa.TypeID(0), [consume, tag, literal])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller_id])
	g.gen_call(int(call), m.instrs[m.values[call].index])
	g.materialize_text()
	mut words := []u32{}
	for i := 0; i < g.macho.text_data.len; i += 4 {
		words << read_u32_le(g.macho.text_data, i)
	}
	assert asm_str_imm(Reg(8), sp, 0) in words
	assert asm_str_imm(Reg(10), sp, 1) in words
}

fn float_binop_words(mut m ssa.Module, fop ssa.OpCode, arg_type ssa.TypeID, ret_type ssa.TypeID,
	a string, b string) []u32 {
	func_id := m.new_function('caller', ret_type)
	block_id := m.add_block(func_id, 'entry')
	lhs := m.add_value(.constant, arg_type, a, 0)
	rhs := m.add_value(.constant, arg_type, b, 0)
	result := m.add_instr(fop, block_id, ret_type, [lhs, rhs])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[func_id])
	g.gen_instr(int(result))
	g.materialize_text()
	mut words := []u32{}
	for i := 0; i < g.macho.text_data.len; i += 4 {
		words << read_u32_le(g.macho.text_data, i)
	}
	return words
}

fn test_f32_arithmetic_stays_single_precision() {
	mut m := ssa.Module.new()
	f32_type := m.type_store.get_float(32)
	words := float_binop_words(mut m, .fadd, f32_type, f32_type, '1', '2')
	assert asm_fadd_s(0, 0, 1) in words
	// The old path widened both operands to f64, operated, and narrowed back;
	// none of that register traffic should survive for a plain f32 add.
	assert asm_fadd_d0_d0_d1() !in words
	assert asm_fcvt_d_s(0, 0) !in words
	assert asm_fcvt_s_d(0, 0) !in words
}

fn test_f64_arithmetic_uses_double_precision() {
	mut m := ssa.Module.new()
	f64_type := m.type_store.get_float(64)
	words := float_binop_words(mut m, .fadd, f64_type, f64_type, '1', '2')
	assert asm_fadd_d0_d0_d1() in words
	assert asm_fadd_s(0, 0, 1) !in words
}

fn test_f32_comparison_stays_single_precision() {
	mut m := ssa.Module.new()
	f32_type := m.type_store.get_float(32)
	bool_type := m.type_store.get_int(1)
	words := float_binop_words(mut m, .lt, f32_type, bool_type, '1', '2')
	// The operands are f32 even though the comparison's result is not, so FCMP
	// runs at the operands' width.
	assert asm_fcmp_s(Reg(0), Reg(1)) in words
	assert asm_fcmp_d(Reg(0), Reg(1)) !in words
}

fn test_native_output_writer_preserves_binary_bytes() {
	path := os.join_path(os.vtmp_dir(), 'arm64-binary-writer-${os.getpid()}.o')
	defer {
		os.rm(path) or {}
	}
	bytes := [u8(0xCF), 0xFA, 0xED, 0xFE, 0, 10, 13, 26, 255]
	assert write_file_array_raw(path, bytes)
	assert os.read_bytes(path)! == bytes
}

fn test_c_variadic_argument_registers_follow_target_abi() {
	for target_os in ['macos', 'linux'] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{ os: target_os, arch: 'arm64' }
		i64_type := m.type_store.get_int(64)
		f64_type := m.type_store.get_float(64)
		external_id := m.new_function('printf', ssa.TypeID(0))
		m.funcs[external_id].is_c_extern = true
		m.funcs[external_id].is_variadic = true
		m.funcs[external_id].variadic_start = 1
		callee := m.add_value(.func_ref, ssa.TypeID(0), 'printf', external_id)
		caller := m.new_function('caller', ssa.TypeID(0))
		block := m.add_block(caller, 'entry')
		format := m.add_value(.constant, i64_type, '0', 0)
		integer := m.add_value(.constant, i64_type, '42', 0)
		float := m.add_value(.constant, f64_type, '3.5', 0)
		call := m.add_instr(.call, block, ssa.TypeID(0), [callee, format, integer, float])
		mut g := Gen.new(m)
		instruction := m.instrs[m.values[call].index]
		assert g.call_stack_arg_size(instruction) == if target_os == 'linux' { 0 } else { 16 }
		g.reset_value_slots(&m.funcs[caller])
		g.gen_call(int(call), instruction)
		g.materialize_text()
		mut words := []u32{}
		for i := 0; i < g.macho.text_data.len; i += 4 {
			words << read_u32_le(g.macho.text_data, i)
		}
		assert (asm_fmov_d_x(0, Reg(9)) in words) == (target_os == 'linux')
	}
}

fn test_argument_spill_pairs_respect_float_and_stack_arguments() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	float_type := m.type_store.get_float(64)
	f := m.new_function('mixed_args', word)
	block := m.add_block(f, 'entry')
	mut last := ssa.ValueID(0)
	for i in 0 .. 10 {
		typ := if i == 1 { float_type } else { word }
		last = m.add_value(.argument, typ, 'arg${i}', i)
		m.func_add_param(f, last)
	}
	m.add_instr(.ret, block, ssa.TypeID(0), [last])
	mut g := Gen.new(m)
	g.gen_func(f)
	// The float separates x0 and x1. The ninth integer arrives on the stack.
	assert asm_str_imm(Reg(0), sp, 9) in g.text_words
	assert asm_fmov_x_d(Reg(8), 0) in g.text_words
	assert asm_stp_offset(Reg(2), Reg(1), fp, -4) in g.text_words
	assert asm_stp_offset(Reg(4), Reg(3), fp, -6) in g.text_words
	assert asm_stp_offset(Reg(6), Reg(5), fp, -8) in g.text_words
	assert asm_str_imm(Reg(7), sp, 1) in g.text_words
	assert asm_ldr_imm(Reg(8), fp, 2) in g.text_words
}

fn test_aggregate_copy_loads_before_storing_and_preserves_reused_values() {
	for reuse in [false, true] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		typ := m.type_store.get_array(word, 7)
		ptr := m.type_store.get_ptr(typ)
		f := m.new_function('copy', ssa.TypeID(0))
		block := m.add_block(f, 'entry')
		src := m.add_value(.argument, ptr, 'src', 0)
		dst := m.add_value(.argument, ptr, 'dst', 1)
		m.func_add_param(f, src)
		m.func_add_param(f, dst)
		value := m.add_instr(.load, block, typ, [src])
		m.add_instr(.store, block, ssa.TypeID(0), [value, dst])
		if reuse {
			m.add_instr(.store, block, ssa.TypeID(0), [value, src])
		}
		m.add_instr(.ret, block, ssa.TypeID(0), [])
		mut g := Gen.new(m)
		g.gen_func(f)
		if reuse {
			assert g.value_home_reg(value) == 0
			assert (g.stack_slot(value) or { 0 }) < 0
		} else {
			assert g.value_home_reg(value) == folded_copy_home
			start := g.text_words.index(asm_ldp_q_offset(16, 17, Reg(0), 0))
			assert start >= 0
			assert g.text_words[start..start + 6] == [
				asm_ldp_q_offset(16, 17, Reg(0), 0),
				asm_ldr_q_imm(18, Reg(0), 2),
				asm_ldr_imm(Reg(10), Reg(0), 6),
				asm_stp_q_offset(16, 17, Reg(1), 0),
				asm_str_q_imm(18, Reg(1), 2),
				asm_str_imm(Reg(10), Reg(1), 6),
			]
		}
	}
}

fn test_leaf_uses_incoming_argument_and_extended_load_across_edge() {
	for signed in [true, false] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		narrow := if signed { m.type_store.get_int(32) } else { m.type_store.get_uint(32) }
		f := m.new_function('extend', word)
		entry := m.add_block(f, 'entry')
		done := m.add_block(f, 'done')
		p := m.add_value(.argument, m.type_store.get_ptr(narrow), 'p', 0)
		m.func_add_param(f, p)
		m.add_instr(.jmp, entry, ssa.TypeID(0), [ssa.ValueID(done)])
		v := m.add_instr(.load, done, narrow, [p])
		op := if signed { ssa.OpCode.sext } else { ssa.OpCode.zext }
		extended := m.add_instr(op, done, word, [v])
		m.add_instr(.ret, done, ssa.TypeID(0), [extended])
		mut g := Gen.new(m)
		g.gen_func(f)
		assert g.stack_size == 0
		assert g.macho.unwind_saved_pairs['_extend'] == unwind_frameless
		assert g.block_offset(done)? == 0
		load := if signed { asm_ldrsw(Reg(0), Reg(0)) } else { asm_ldr_w(Reg(0), Reg(0)) }
		assert g.text_words == [load, asm_ret()]
	}
}

fn test_immediately_returned_call_keeps_x0() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	callee := m.new_function('other', word)
	target := m.add_value(.func_ref, word, 'other', callee)
	f := m.new_function('forward', word)
	entry := m.add_block(f, 'entry')
	value := m.add_instr(.call, entry, word, [target])
	m.add_instr(.ret, entry, ssa.TypeID(0), [value])
	mut g := Gen.new(m)
	g.gen_func(f)
	start := g.block_offset(entry)? / 4
	assert g.text_words[start..] == [asm_bl(0), asm_ldp_fp_lr_post(), asm_ret()]
}

fn test_local_aggregate_forwarding_excludes_c_calls() {
	for external in [false, true] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		typ := m.type_store.get_array(word, 4)
		ptr := m.type_store.get_ptr(typ)
		callee := m.new_function('consume', ssa.TypeID(0))
		m.funcs[callee].is_c_extern = external
		target := m.add_value(.func_ref, ptr, 'consume', callee)
		f := m.new_function('send', ssa.TypeID(0))
		entry := m.add_block(f, 'entry')
		local := m.add_instr(.alloca, entry, ptr, [])
		value := m.add_instr(.load, entry, typ, [local])
		m.add_instr(.call, entry, ssa.TypeID(0), [target, value])
		m.add_instr(.ret, entry, ssa.TypeID(0), [])
		mut g := Gen.new(m)
		g.gen_func(f)
		assert (g.stack_slot(value)? == g.alloca_slot(local)?) == !external
	}
}

fn test_darwin_c_variadic_float32_is_promoted_before_storing() {
	mut m := ssa.Module.new()
	m.target = ssa.TargetData{ os: 'macos', arch: 'arm64' }
	f32_type := m.type_store.get_float(32)
	external := m.new_function('printf', ssa.TypeID(0))
	m.funcs[external].is_c_extern = true
	m.funcs[external].is_variadic = true
	m.funcs[external].variadic_start = 1
	callee := m.add_value(.func_ref, ssa.TypeID(0), 'printf', external)
	caller := m.new_function('caller', ssa.TypeID(0))
	block := m.add_block(caller, 'entry')
	format := m.add_value(.constant, m.type_store.get_int(64), '0', 0)
	value := m.add_value(.constant, f32_type, '1.5', 0)
	call := m.add_instr(.call, block, ssa.TypeID(0), [callee, format, value])
	mut g := Gen.new(m)
	g.reset_value_slots(&m.funcs[caller])
	g.gen_call(int(call), m.instrs[m.values[call].index])
	assert asm_fcvt_d_s(16, 16) in g.text_words
	assert asm_fmov_x_d(Reg(8), 16) in g.text_words
	assert asm_str(Reg(8), sp) in g.text_words
}

fn test_large_frame_probes_and_restore() {
	for target in ['linux', 'macos'] {
		mut m := ssa.Module.new()
		m.target = ssa.TargetData{ arch: 'arm64', os: target }
		mut g := Gen.new(m)
		page := if target == 'linux' { 4096 } else { 16384 }
		step := asm_sub_imm_lsl12(sp, sp, u32(page >> 12))
		touch := asm_str(xzr, sp)
		g.emit_frame_allocation(page)
		assert g.text_words == [step, touch]
		g.text_words.clear()
		g.emit_frame_allocation(2 * page + 16)
		assert g.text_words == [step, touch, step, touch, asm_sub_imm(sp, sp, 16)]
		g.text_words.clear()
		g.stack_size = 3 * page + 32
		g.emit_frame_allocation(g.stack_size)
		g.emit_function_return()
		assert g.text_words == [asm_movz(Reg(9), 3), step, touch, asm_subs_imm(Reg(9), Reg(9), 1),
			asm_b_cond(cond_ne, -3), asm_sub_imm(sp, sp, 32), asm_add_imm(sp, fp, 0),
			asm_ldp_fp_lr_post(), asm_ret()]
		if target == 'macos' {
			g.text_words.clear()
			g.emit_frame_allocation(page - 16)
			assert g.text_words == [asm_sub_imm_lsl12(sp, sp, 3), asm_sub_imm(sp, sp, 4080)]
		}
	}
}

fn test_rotate_loops_finds_first_latch_after_outer_rotation() {
	mut m := ssa.Module.new()
	f := m.new_function('nested', 0)
	entry := m.add_block(f, 'entry')
	outer := m.add_block(f, 'outer')
	body := m.add_block(f, 'body')
	inner := m.add_block(f, 'inner')
	first := m.add_block(f, 'first')
	second := m.add_block(f, 'second')
	back := m.add_block(f, 'back')
	exit := m.add_block(f, 'exit')
	cond := m.get_or_add_const(m.type_store.get_int(1), '1')
	m.add_instr(.jmp, entry, 0, [ssa.ValueID(outer)])
	m.add_instr(.br, outer, 0, [cond, ssa.ValueID(body), ssa.ValueID(exit)])
	m.add_instr(.jmp, body, 0, [ssa.ValueID(inner)])
	m.add_instr(.br, inner, 0, [cond, ssa.ValueID(first), ssa.ValueID(back)])
	m.add_instr(.jmp, first, 0, [ssa.ValueID(inner)])
	m.add_instr(.jmp, second, 0, [ssa.ValueID(inner)])
	m.add_instr(.jmp, back, 0, [ssa.ValueID(outer)])
	m.add_instr(.ret, exit, 0, [])
	mut g := Gen.new(m)
	mut order := m.funcs[f].blocks.map(int(it))
	g.rotate_loops(mut order)
	assert order == [entry, body, first, inner, second, back, outer, exit].map(int(it))
}

fn test_lookup_key_reuses_spill_only_for_a_borrowed_key() {
	for scenario in ['parameter', 'result', 'scalar', 'write', 'fallback', 'escape'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bytes := m.type_store.get_ptr(m.type_store.get_int(8))
		str := m.type_store.register(ssa.Type{
			kind:        .struct_t
			fields:      [bytes, word, word]
			field_names: ['str', 'len', 'is_lit']
		})
		typ := if scenario == 'scalar' { word } else { str }
		ptr := m.type_store.get_ptr(typ)
		f := m.new_function('query', word)
		entry := m.add_block(f, 'entry')
		body := m.add_block(f, 'lookup')
		table := m.add_value(.argument, bytes, 'table', 0)
		m.func_add_param(f, table)
		param := m.add_value(.argument, typ, 'key', 1)
		m.func_add_param(f, param)
		m.add_instr(.jmp, entry, ssa.TypeID(0), [ssa.ValueID(body)])
		key := if scenario == 'result' {
			make_key := m.add_value(.func_ref, ssa.TypeID(0), 'make_key', -1)
			m.add_instr(.call, body, typ, [make_key])
		} else {
			param
		}
		local := m.add_instr(.alloca, body, ptr, [])
		m.add_instr(.store, body, ssa.TypeID(0), [key, local])
		name := match scenario {
			'write' { 'map__set' }
			'fallback' { 'map__get' }
			else { 'map__exists' }
		}
		callee := m.add_value(.func_ref, ssa.TypeID(0), name, -1)
		mut args := [callee, table, local]
		if scenario == 'fallback' { args << local }
		if scenario == 'write' { args << table }
		m.add_instr(.call, body, word, args)
		if scenario == 'escape' {
			sink := m.add_value(.func_ref, ssa.TypeID(0), 'sink', -1)
			m.add_instr(.call, body, ssa.TypeID(0), [sink, local])
		}
		// Keep the original value live across the lookup.
		consume := m.add_value(.func_ref, ssa.TypeID(0), 'consume', -1)
		result := m.add_instr(.call, body, word, [consume, key])
		m.add_instr(.ret, body, ssa.TypeID(0), [result])
		m.release_codegen_analysis_metadata()
		mut g := Gen.new(m)
		g.gen_func(f)
		assert g.alloca_slot(local) != none, scenario
		assert g.stack_slot(key) != none, scenario
		shared := g.alloca_slot(local)? == g.stack_slot(key)?
		assert shared == (scenario in ['parameter', 'result', 'scalar']), scenario
	}
}
