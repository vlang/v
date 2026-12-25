module arm64

// The expected words in this file are not derived from the encoder functions
// they test: each one was disassembled as ARM64 and checked to decode to the
// instruction in the comment beside it. These are the encoders the rest of the
// backend test suite never reaches, so without this file a wrong opcode field
// in them would go unnoticed until a rare program emitted it.

fn test_immediate_mask_encoders_match_reference() {
	// and x1, x2, #1 / and x7, x8, #0xffffffff
	assert asm_and_imm_1(Reg(1), Reg(2)) == 0x92400041
	assert asm_and_imm_0xffffffff(Reg(7), Reg(8)) == 0x92407D07
}

fn test_variable_shift_encoders_match_reference() {
	// asr x4, x5, x6 / lsr x7, x8, x9
	assert asm_asrv(Reg(4), Reg(5), Reg(6)) == 0x9AC628A4
	assert asm_lsrv(Reg(7), Reg(8), Reg(9)) == 0x9AC92507
}

fn test_bit_count_encoders_match_reference() {
	// rbit x1, x2 / rbit w3, w4
	assert asm_rbit(Reg(1), Reg(2), 64) == 0xDAC00041
	assert asm_rbit(Reg(3), Reg(4), 32) == 0x5AC00083
	// clz x5, x6 / clz w7, w8
	assert asm_clz(Reg(5), Reg(6), 64) == 0xDAC010C5
	assert asm_clz(Reg(7), Reg(8), 32) == 0x5AC01107
}

fn test_sign_extension_encoders_match_reference() {
	// sxth x7, w8
	assert asm_sxth(Reg(7), Reg(8)) == 0x93403D07
}

fn test_conditional_set_encoders_match_reference() {
	// cset x1, hs
	assert asm_cset_hs(Reg(1)) == 0x9A9F37E1
}

fn test_narrow_store_encoders_match_reference() {
	// str w3, [x4] / strh w5, [x6]
	assert asm_str_w(Reg(3), Reg(4)) == 0xB9000083
	assert asm_str_h(Reg(5), Reg(6)) == 0x790000C5
	// stur w3, [x4, #-4] / sturh w5, [x6, #-2] / sturb w7, [x8, #-1]
	assert asm_stur_w(Reg(3), Reg(4), -4) == 0xB81FC083
	assert asm_stur_h(Reg(5), Reg(6), -2) == 0x781FE0C5
	assert asm_stur_b(Reg(7), Reg(8), -1) == 0x381FF107
}

fn test_narrow_load_encoders_match_reference() {
	// ldrh w7, [x8] / ldurh w5, [x6, #-2] / ldurb w7, [x8, #-1]
	assert asm_ldr_h(Reg(7), Reg(8)) == 0x79400107
	assert asm_ldur_h(Reg(5), Reg(6), -2) == 0x785FE0C5
	assert asm_ldur_b(Reg(7), Reg(8), -1) == 0x385FF107
}

fn test_branch_and_stack_encoders_match_reference() {
	// bl #0, the placeholder a relocation later fills in.
	assert asm_bl_reloc() == 0x94000000
	// sub sp, sp, x1 / add sp, sp, x1
	assert asm_sub_sp_reg(Reg(1)) == 0xCB2163FF
	assert asm_add_sp_reg(Reg(1)) == 0x8B2163FF
	// sub x2, x29, x3
	assert asm_sub_fp_to_reg(Reg(2), Reg(3)) == 0xCB0303A2
}

fn test_float_conversion_encoders_match_reference() {
	// fcvtzs x5, d6 / ucvtf d9, x10 / fcvtzu x1, d2
	assert asm_fcvtzs_x_d(Reg(5), 6) == 0x9E7800C5
	assert asm_ucvtf_d_x(9, Reg(10)) == 0x9E630149
	assert asm_fcvtzu_x_d(Reg(1), 2) == 0x9E790041
}
