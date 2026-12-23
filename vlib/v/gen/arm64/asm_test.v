module arm64

// The expected words in this file are not derived from the encoder functions
// they test: each one is the encoding that `clang --target=aarch64-linux-gnu`
// produces for the mnemonic in the comment beside it. A hand-written encoder
// that disagrees with an assembler is wrong even when the binary it builds
// happens to run, so the two are asserted against each other here.

const rd_mask = u32(0x1F)
const rn_shift = 5
const rm_shift = 16

fn test_atomic_encoders_match_reference() {
	// ldarb w1, [x2] / ldarh w3, [x4] / ldar w5, [x6] / ldar x7, [x8]
	assert asm_ldar(1, 2, 0) == 0x08DFFC41
	assert asm_ldar(3, 4, 1) == 0x48DFFC83
	assert asm_ldar(5, 6, 2) == 0x88DFFCC5
	assert asm_ldar(7, 8, 3) == 0xC8DFFD07
	// stlrb w1, [x2] / stlrh w3, [x4] / stlr w5, [x6] / stlr x7, [x8]
	assert asm_stlr(1, 2, 0) == 0x089FFC41
	assert asm_stlr(3, 4, 1) == 0x489FFC83
	assert asm_stlr(5, 6, 2) == 0x889FFCC5
	assert asm_stlr(7, 8, 3) == 0xC89FFD07
	// ldaxrb w1, [x2] / ldaxrh w3, [x4] / ldaxr w5, [x6] / ldaxr x7, [x8]
	assert asm_ldaxr(1, 2, 0) == 0x085FFC41
	assert asm_ldaxr(3, 4, 1) == 0x485FFC83
	assert asm_ldaxr(5, 6, 2) == 0x885FFCC5
	assert asm_ldaxr(7, 8, 3) == 0xC85FFD07
	// stlxrb w9, w1, [x2] / stlxrh w10, w3, [x4]
	assert asm_stlxr(9, 1, 2, 0) == 0x0809FC41
	assert asm_stlxr(10, 3, 4, 1) == 0x480AFC83
	// stlxr w11, w5, [x6] / stlxr w12, x7, [x8]
	assert asm_stlxr(11, 5, 6, 2) == 0x880BFCC5
	assert asm_stlxr(12, 7, 8, 3) == 0xC80CFD07
	// dmb ish
	assert asm_dmb_ish() == 0xD5033BBF
}

fn test_double_precision_encoders_match_reference() {
	// fadd d0, d1, d2 / fadd d5, d6, d7
	assert asm_fadd_d(0, 1, 2) == 0x1E622820
	assert asm_fadd_d(5, 6, 7) == 0x1E6728C5
	// fsub d0, d1, d2 / fsub d5, d6, d7
	assert asm_fsub_d(0, 1, 2) == 0x1E623820
	assert asm_fsub_d(5, 6, 7) == 0x1E6738C5
	// fmul d0, d1, d2 / fmul d5, d6, d7
	assert asm_fmul_d(0, 1, 2) == 0x1E620820
	assert asm_fmul_d(5, 6, 7) == 0x1E6708C5
	// fdiv d0, d1, d2 / fdiv d5, d6, d7
	assert asm_fdiv_d(0, 1, 2) == 0x1E621820
	assert asm_fdiv_d(5, 6, 7) == 0x1E6718C5
	// fsqrt d0, d1 / fsqrt d5, d6
	assert asm_fsqrt_d(0, 1) == 0x1E61C020
	assert asm_fsqrt_d(5, 6) == 0x1E61C0C5
	// fadd d0, d0, d1 (kept for gen_test.v, which asserts on this word)
	assert asm_fadd_d0_d0_d1() == 0x1E612800
	// frintz d2, d2 / fmsub d0, d2, d1, d0 — the frem sequence, now written
	// through the general encoders rather than a fixed form each.
	assert asm_frintz_d(2, 2) == 0x1E65C042
	assert asm_fmsub_d(0, 2, 1, 0) == 0x1F418040
	// fmsub d0, d2, d0, d0 / fmsub d5, d6, d8, d7
	assert asm_fmsub_d(0, 2, 0, 0) == 0x1F408040
	assert asm_fmsub_d(5, 6, 8, 7) == 0x1F489CC5
	assert asm_fcmp_d(Reg(0), Reg(1)) == 0x1E612000
}

fn test_single_precision_encoders_match_reference() {
	// fadd s0, s1, s2 / fadd s5, s6, s7
	assert asm_fadd_s(0, 1, 2) == 0x1E222820
	assert asm_fadd_s(5, 6, 7) == 0x1E2728C5
	// fsub s0, s1, s2 / fsub s5, s6, s7
	assert asm_fsub_s(0, 1, 2) == 0x1E223820
	assert asm_fsub_s(5, 6, 7) == 0x1E2738C5
	// fmul s0, s1, s2 / fmul s5, s6, s7
	assert asm_fmul_s(0, 1, 2) == 0x1E220820
	assert asm_fmul_s(5, 6, 7) == 0x1E2708C5
	// fdiv s0, s1, s2 / fdiv s5, s6, s7
	assert asm_fdiv_s(0, 1, 2) == 0x1E221820
	assert asm_fdiv_s(5, 6, 7) == 0x1E2718C5
	// fsqrt s0, s1 / fsqrt s5, s6
	assert asm_fsqrt_s(0, 1) == 0x1E21C020
	assert asm_fsqrt_s(5, 6) == 0x1E21C0C5
	// frintz s0, s1 / frintz s5, s6
	assert asm_frintz_s(0, 1) == 0x1E25C020
	assert asm_frintz_s(5, 6) == 0x1E25C0C5
	// fmsub s0, s2, s1, s0 / fmsub s5, s2, s1, s5
	assert asm_fmsub_s(0, 2, 1, 0) == 0x1F018040
	assert asm_fmsub_s(5, 2, 1, 5) == 0x1F019445
	// fcmp s0, s1 / fcmp s5, s6
	assert asm_fcmp_s(Reg(0), Reg(1)) == 0x1E212000
	assert asm_fcmp_s(Reg(5), Reg(6)) == 0x1E2620A0
}

fn test_single_print_registers_occupy_the_same_bits_as_double() {
	// The single-precision opcodes are the double-precision ones with a
	// different type field, so a dispatch shared by both widths can rely on the
	// register fields staying in place.
	single := asm_fadd_s(3, 4, 5)
	double := asm_fadd_d(3, 4, 5)
	assert single & rd_mask == 3
	assert double & rd_mask == 3
	assert (single >> rm_shift) & rd_mask == 5
	assert (double >> rm_shift) & rd_mask == 5
	assert (single >> rn_shift) & rd_mask == 4
	assert (double >> rn_shift) & rd_mask == 4
}

fn test_vector_four_lane_encoders_match_reference() {
	// fadd v0.4s, v1.4s, v2.4s / fadd v5.4s, v6.4s, v7.4s
	assert asm_fadd_v4s(0, 1, 2) == 0x4E22D420
	assert asm_fadd_v4s(5, 6, 7) == 0x4E27D4C5
	// fsub v0.4s, v1.4s, v2.4s / fsub v5.4s, v6.4s, v7.4s
	assert asm_fsub_v4s(0, 1, 2) == 0x4EA2D420
	assert asm_fsub_v4s(5, 6, 7) == 0x4EA7D4C5
	// fmul v0.4s, v1.4s, v2.4s / fmul v5.4s, v6.4s, v7.4s
	assert asm_fmul_v4s(0, 1, 2) == 0x6E22DC20
	assert asm_fmul_v4s(5, 6, 7) == 0x6E27DCC5
	// fdiv v0.4s, v1.4s, v2.4s / fdiv v5.4s, v6.4s, v7.4s
	assert asm_fdiv_v4s(0, 1, 2) == 0x6E22FC20
	assert asm_fdiv_v4s(5, 6, 7) == 0x6E27FCC5
	// fsqrt v0.4s, v1.4s / fsqrt v5.4s, v6.4s
	assert asm_fsqrt_v4s(0, 1) == 0x6EA1F820
	assert asm_fsqrt_v4s(5, 6) == 0x6EA1F8C5
}

fn test_vector_load_store_encoders_match_reference() {
	// ldr q0, [x1] / ldr q7, [x8, #16] / ldr q7, [x8, #112]
	assert asm_ldr_q_imm(0, Reg(1), 0) == 0x3DC00020
	assert asm_ldr_q_imm(7, Reg(8), 1) == 0x3DC00507
	assert asm_ldr_q_imm(7, Reg(8), 7) == 0x3DC01D07
	// ldr s0, [x1] / ldr s5, [x8, #4] / ldr s3, [x8, #12]
	assert asm_ldr_s_imm(0, Reg(1), 0) == 0xBD400020
	assert asm_ldr_s_imm(5, Reg(8), 1) == 0xBD400505
	assert asm_ldr_s_imm(3, Reg(8), 3) == 0xBD400D03
	// str q0, [x1] / str q7, [x8, #16] / str q7, [x8, #112]
	assert asm_str_q_imm(0, Reg(1), 0) == 0x3D800020
	assert asm_str_q_imm(7, Reg(8), 1) == 0x3D800507
	assert asm_str_q_imm(7, Reg(8), 7) == 0x3D801D07
	// The immediate counts 16-byte units, so the byte offset must be a multiple
	// of 16; anything else is truncated rather than trapped.
	assert ((asm_ldr_q_imm(3, Reg(2), 1) >> 10) & 0xFFF) == 1
	assert ((asm_str_q_imm(3, Reg(2), 2) >> 10) & 0xFFF) == 2
}

fn test_scalar_f64_memory_encoders_match_reference() {
	// ldr d0, [x1] / ldr d5, [x8, #8] / str d0, [x1] / str d5, [x8, #8]
	assert asm_ldr_d_imm(0, Reg(1), 0) == 0xFD400020
	assert asm_ldr_d_imm(5, Reg(8), 1) == 0xFD400505
	assert asm_str_d_imm(0, Reg(1), 0) == 0xFD000020
	assert asm_str_d_imm(5, Reg(8), 1) == 0xFD000505
	// ldur d3, [x29, #-16] / stur d3, [x29, #-16] / ldur s3, [x29, #-16]
	assert asm_ldur_d(3, Reg(29), -16) == 0xFC5F03A3
	assert asm_stur_d(3, Reg(29), -16) == 0xFC1F03A3
	assert asm_ldur_s(3, Reg(29), -16) == asm_ldur_w(Reg(3), Reg(29), -16) | 0x04000000
	// Each f64 word is the integer 64-bit one with the SIMD flag set, the same
	// relationship `ldr s` has to `ldr w` above, so the register fields cannot
	// have drifted between the two widths.
	assert asm_ldr_d_imm(0, Reg(1), 0) == asm_ldr_imm(Reg(0), Reg(1), 0) | 0x04000000
	assert asm_str_d_imm(0, Reg(1), 0) == asm_str(Reg(0), Reg(1)) | 0x04000000
	assert asm_ldur_d(3, Reg(29), -16) == asm_ldur(Reg(3), Reg(29), -16) | 0x04000000
	assert asm_stur_d(3, Reg(29), -16) == asm_stur(Reg(3), Reg(29), -16) | 0x04000000
	// The immediate counts 8-byte units for the double form and 4-byte units
	// for the single one.
	assert ((asm_ldr_d_imm(3, Reg(2), 2) >> 10) & 0xFFF) == 2
}

fn test_vector_registers_occupy_the_same_bits_as_scalar_ones() {
	// vd sits in the same five bits as dd, vn as dn and vm as dm, which is what
	// lets one dispatch serve the scalar and four-lane forms of an operation.
	vector := asm_fmul_v4s(3, 4, 5)
	scalar := asm_fmul_d(3, 4, 5)
	assert vector & rd_mask == scalar & rd_mask
	assert (vector >> rn_shift) & rd_mask == (scalar >> rn_shift) & rd_mask
	assert (vector >> rm_shift) & rd_mask == (scalar >> rm_shift) & rd_mask
}

fn test_immediate_shift_encoders_match_reference() {
	// Encodings from clang targeting AArch64.
	assert asm_lsl_imm(8, 9, 17) == 0xD36FB928
	assert asm_lsl_imm(10, 11, 63) == 0xD341016A
	assert asm_asr_imm(8, 9, 17) == 0x9351FD28
	assert asm_asr_imm(10, 11, 63) == 0x937FFD6A
	assert asm_lsr_imm(8, 9, 17) == 0xD351FD28
	assert asm_lsr_imm(10, 11, 63) == 0xD37FFD6A
}

fn test_inline_asm_flag_setting_and_carry_encoders_match_reference() {
	// adds x5, x6, x7 / subs x5, x6, x7
	assert asm_adds_reg(5, 6, 7) == 0xAB0700C5
	assert asm_subs_reg(5, 6, 7) == 0xEB0700C5
	// adc x5, x6, x7 / sbc x5, x6, x7
	assert asm_adc(5, 6, 7) == 0x9A0700C5
	assert asm_sbc(5, 6, 7) == 0xDA0700C5
	// adc x0, x1, xzr
	assert asm_adc(0, 1, xzr) == 0x9A1F0020
}

fn test_inline_asm_multiply_and_trap_encoders_match_reference() {
	// umulh x5, x6, x7
	assert asm_umulh(5, 6, 7) == 0x9BC77CC5
	// mul x0, x1, x2 / umulh x0, x1, x2
	assert asm_mul(0, 1, 2) == 0x9B027C20
	assert asm_umulh(0, 1, 2) == 0x9BC27C20
	// svc #7 / svc #0
	assert asm_svc(7) == 0xD40000E1
	assert asm_svc(0) == 0xD4000001
	// nop
	assert asm_nop() == 0xD503201F
}

fn test_inline_asm_register_names_resolve_to_numbers() {
	assert arm64_asm_register_number('x0') or { -1 } == 0
	assert arm64_asm_register_number('x30') or { -1 } == 30
	assert arm64_asm_register_number('xzr') or { -1 } == 31
	assert arm64_asm_register_number('x31') == none
	assert arm64_asm_register_number('scn') == none
}
