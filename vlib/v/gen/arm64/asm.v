// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.

module arm64

import math.bits

// logical_imm_bits encodes a rotated run of ones repeated across a 64-bit word.
fn logical_imm_bits(mask u64) ?u32 {
	if mask == 0 || mask == ~u64(0) {
		return none
	}
	// Rotate the first zero-to-one boundary down to bit zero.
	start := bits.trailing_zeros_64(mask & ~((mask << 1) | (mask >> 63)))
	pattern := if start == 0 { mask } else { bits.rotate_left_64(mask, -start) }
	ones := bits.trailing_zeros_64(~pattern)
	rest := pattern >> ones
	width := if rest == 0 { 64 } else { ones + bits.trailing_zeros_64(rest) }
	if width & (width - 1) != 0 || (width < 64 && bits.rotate_left_64(pattern, width) != pattern) {
		return none
	}
	// N selects a 64-bit element. Smaller sizes are encoded in the high bits of imms.
	n := if width == 64 { u32(1) << 22 } else { u32(0) }
	immr := u32((width - start) & (width - 1))
	imms := u32(((-2 * width) | (ones - 1)) & 63)
	return n | (immr << 16) | (imms << 10)
}

// ARM64 Instruction Encoding Helpers
// These functions provide type-safe instruction encoding for the ARM64 backend.

// Register type for type safety
type Reg = int

// Common register constants
const xzr = Reg(31) // Zero register

const sp = Reg(31) // Stack pointer (context-dependent)

const fp = Reg(29) // Frame pointer

const lr = Reg(30) // Link register

// === Prologue/Epilogue ===

// stp fp, lr, [sp, -16]! (pre-indexed)
fn asm_stp_fp_lr_pre() u32 {
	return 0xA9BF7BFD
}

// mov fp, sp
fn asm_mov_fp_sp() u32 {
	return 0x910003FD
}

// ldp fp, lr, [sp], 16 (post-indexed)
fn asm_ldp_fp_lr_post() u32 {
	return 0xA8C17BFD
}

// ret
fn asm_ret() u32 {
	return 0xD65F03C0
}

// === Store/Load Pair ===

// Pre-indexed STP and post-indexed LDP use signed offsets in 8-byte units.
fn asm_stp_pair_pre(r1 Reg, r2 Reg, words i32) u32 {
	return 0xA9800000 | (u32(-words & 0x7f) << 15) | (u32(r2) << 10) | (31 << 5) | u32(r1)
}

fn asm_ldp_pair_post(r1 Reg, r2 Reg, words i32) u32 {
	return 0xA8C00000 | (u32(words & 0x7f) << 15) | (u32(r2) << 10) | (31 << 5) | u32(r1)
}

// === Arithmetic ===

// add rd, rn, #imm12
fn asm_add_imm(rd Reg, rn Reg, imm u32) u32 {
	return 0x91000000 | (imm << 10) | (u32(rn) << 5) | u32(rd)
}

// add rd, rn, #imm, lsl #12
fn asm_add_imm_lsl12(rd Reg, rn Reg, imm u32) u32 {
	return 0x91400000 | (imm << 10) | (u32(rn) << 5) | u32(rd)
}

// add rd, rn, rm
fn asm_add_reg(rd Reg, rn Reg, rm Reg) u32 {
	return 0x8B000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// add rd, rn, rm, lsl #shift
fn asm_add_reg_lsl(rd Reg, rn Reg, rm Reg, shift u32) u32 {
	return asm_add_reg(rd, rn, rm) | (shift << 10)
}

// sub rd, rn, #imm12
fn asm_sub_imm(rd Reg, rn Reg, imm u32) u32 {
	return 0xD1000000 | (imm << 10) | (u32(rn) << 5) | u32(rd)
}

// subs rd, rn, #imm12
fn asm_subs_imm(rd Reg, rn Reg, imm u32) u32 {
	return 0xF1000000 | (imm << 10) | (u32(rn) << 5) | u32(rd)
}

// sub rd, rn, #imm12, lsl #12
fn asm_sub_imm_lsl12(rd Reg, rn Reg, imm u32) u32 {
	return 0xD1400000 | (imm << 10) | (u32(rn) << 5) | u32(rd)
}

// sub rd, rn, rm
fn asm_sub_reg(rd Reg, rn Reg, rm Reg) u32 {
	return 0xCB000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// madd rd, rn, rm, ra
fn asm_madd(rd Reg, rn Reg, rm Reg, ra Reg) u32 {
	return 0x9B000000 | (u32(rm) << 16) | (u32(ra) << 10) | (u32(rn) << 5) | u32(rd)
}

// madd rd, rn, rm, xzr (multiply: rd = rn * rm)
fn asm_mul(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9B007C00 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// sdiv rd, rn, rm
fn asm_sdiv(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9AC00C00 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// udiv rd, rn, rm
fn asm_udiv(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9AC00800 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// msub rd, rn, rm, ra (rd = ra - rn * rm)
fn asm_msub(rd Reg, rn Reg, rm Reg, ra Reg) u32 {
	return 0x9B008000 | (u32(rm) << 16) | (u32(ra) << 10) | (u32(rn) << 5) | u32(rd)
}

// === Logical ===

// and rd, rn, rm
fn asm_and(rd Reg, rn Reg, rm Reg) u32 {
	return 0x8A000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// and rd, rn, #1 — truncate to 1 bit (AND Xd, Xn, #1: N=1, immr=0, imms=0x00)
fn asm_and_imm_1(rd Reg, rn Reg) u32 {
	return 0x92400000 | (u32(rn) << 5) | u32(rd)
}

// and rd, rn, #0xFF — zero-extend u8 (AND Xd, Xn, #0xFF: N=1, immr=0, imms=0x07)
fn asm_and_imm_0xff(rd Reg, rn Reg) u32 {
	return 0x92401C00 | (u32(rn) << 5) | u32(rd)
}

// and rd, rn, #0xFFFF — zero-extend u16 (AND Xd, Xn, #0xFFFF: N=1, immr=0, imms=0x0F)
fn asm_and_imm_0xffff(rd Reg, rn Reg) u32 {
	return 0x92403C00 | (u32(rn) << 5) | u32(rd)
}

// and rd, rn, #0xFFFFFFFF — zero-extend u32 (AND Xd, Xn, #0xFFFFFFFF: N=1, immr=0, imms=0x1F)
fn asm_and_imm_0xffffffff(rd Reg, rn Reg) u32 {
	return 0x92407C00 | (u32(rn) << 5) | u32(rd)
}

// orr rd, rn, rm
fn asm_orr(rd Reg, rn Reg, rm Reg) u32 {
	return 0xAA000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// eor rd, rn, rm (xor)
fn asm_eor(rd Reg, rn Reg, rm Reg) u32 {
	return 0xCA000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// orn rd, xzr, rm (mvn rd, rm)
fn asm_mvn(rd Reg, rm Reg) u32 {
	return 0xAA2003E0 | (u32(rm) << 16) | u32(rd)
}

// orr rd, xzr, rm (mov rd, rm)
fn asm_mov_reg(rd Reg, rm Reg) u32 {
	return 0xAA0003E0 | (u32(rm) << 16) | u32(rd)
}

// === Shifts ===

// lslv rd, rn, rm (logical shift left variable)
fn asm_lslv(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9AC02000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// asrv rd, rn, rm (arithmetic shift right variable)
fn asm_asrv(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9AC02800 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// lsrv rd, rn, rm (logical shift right variable)
fn asm_lsrv(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9AC02400 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// RBIT reverses all bits in a W or X register.
fn asm_rbit(rd Reg, rn Reg, width int) u32 {
	base := if width == 32 { u32(0x5ac00000) } else { u32(0xdac00000) }
	return base | (u32(rn) << 5) | u32(rd)
}

// CLZ returns the register width on zero.
fn asm_clz(rd Reg, rn Reg, width int) u32 {
	base := if width == 32 { u32(0x5ac01000) } else { u32(0xdac01000) }
	return base | (u32(rn) << 5) | u32(rd)
}

// lsl xd, xn, #shift (alias for UBFM)
fn asm_lsl_imm(rd Reg, rn Reg, shift u32) u32 {
	immr := (64 - shift) & 0x3f
	imms := 63 - shift
	return 0xD3400000 | (immr << 16) | (imms << 10) | (u32(rn) << 5) | u32(rd)
}

// lsl wd, wn, #shift (alias for 32-bit UBFM)
fn asm_lsl_imm_w(rd Reg, rn Reg, shift u32) u32 {
	immr := (32 - shift) & 0x1f
	imms := 31 - shift
	return 0x53000000 | (immr << 16) | (imms << 10) | (u32(rn) << 5) | u32(rd)
}

// asr xd, xn, #shift (alias for SBFM)
fn asm_asr_imm(rd Reg, rn Reg, shift u32) u32 {
	return 0x9340FC00 | (shift << 16) | (u32(rn) << 5) | u32(rd)
}

// lsr xd, xn, #shift (logical shift right immediate, 64-bit)
// Alias for UBFM Xd, Xn, #shift, #63
fn asm_lsr_imm(rd Reg, rn Reg, shift u32) u32 {
	return 0xD340FC00 | ((shift & 0x3F) << 16) | (u32(rn) << 5) | u32(rd)
}

// ubfx xd, xn, #0, #width  (unsigned bitfield extract, zero-extend lower bits)
// Alias for UBFM Xd, Xn, #0, #(width-1)
fn asm_ubfx_lower(rd Reg, rn Reg, width u32) u32 {
	imms := (width - 1) & 0x3F
	return 0xD3400000 | (imms << 10) | (u32(rn) << 5) | u32(rd)
}

// sxtw rd, rn — sign-extend 32-bit value to 64-bit (SBFM Xd, Xn, #0, #31)
fn asm_sxtw(rd Reg, rn Reg) u32 {
	return 0x93407C00 | (u32(rn) << 5) | u32(rd)
}

// sxth rd, rn — sign-extend 16-bit value to 64-bit (SBFM Xd, Xn, #0, #15)
fn asm_sxth(rd Reg, rn Reg) u32 {
	return 0x93403C00 | (u32(rn) << 5) | u32(rd)
}

// sxtb rd, rn — sign-extend 8-bit value to 64-bit (SBFM Xd, Xn, #0, #7)
fn asm_sxtb(rd Reg, rn Reg) u32 {
	return 0x93401C00 | (u32(rn) << 5) | u32(rd)
}

// === Compare ===

// cmp rn, rm (subs xzr, rn, rm) — 64-bit
fn asm_cmp_reg(rn Reg, rm Reg) u32 {
	return 0xEB00001F | (u32(rm) << 16) | (u32(rn) << 5)
}

// cmp xn, #imm12 (subs xzr, xn, #imm12) — 64-bit immediate compare
fn asm_cmp_imm(rn Reg, imm12 u32) u32 {
	return 0xF100001F | (imm12 << 10) | (u32(rn) << 5)
}

// cmp wn, #imm12 (subs wzr, wn, #imm12) — 32-bit immediate compare
fn asm_cmp_imm_w(rn Reg, imm12 u32) u32 {
	return 0x7100001F | (imm12 << 10) | (u32(rn) << 5)
}

// cmp wn, wm (subs wzr, wn, wm) — 32-bit, sign-aware for i32
fn asm_cmp_reg_w(rn Reg, rm Reg) u32 {
	return 0x6B00001F | (u32(rm) << 16) | (u32(rn) << 5)
}

// === Conditional Set ===

// cset rd, eq
fn asm_cset_eq(rd Reg) u32 {
	return 0x9A9F17E0 | u32(rd)
}

// cset rd, ne
fn asm_cset_ne(rd Reg) u32 {
	return 0x9A9F07E0 | u32(rd)
}

// cset rd, lt
fn asm_cset_lt(rd Reg) u32 {
	return 0x9A9FA7E0 | u32(rd)
}

// cset rd, gt
fn asm_cset_gt(rd Reg) u32 {
	return 0x9A9FD7E0 | u32(rd)
}

// cset rd, le
fn asm_cset_le(rd Reg) u32 {
	return 0x9A9FC7E0 | u32(rd)
}

// cset rd, ge
fn asm_cset_ge(rd Reg) u32 {
	return 0x9A9FB7E0 | u32(rd)
}

// cset rd, hi (unsigned greater than)
fn asm_cset_hi(rd Reg) u32 {
	return 0x9A9F97E0 | u32(rd)
}

// cset rd, hs (unsigned greater or equal)
fn asm_cset_hs(rd Reg) u32 {
	return 0x9A9F37E0 | u32(rd)
}

// cset rd, lo (unsigned less than)
fn asm_cset_lo(rd Reg) u32 {
	return 0x9A9F27E0 | u32(rd)
}

// csel rd, rn, rm, cond
fn asm_csel(rd Reg, rn Reg, rm Reg, cond u32) u32 {
	return 0x9A800000 | (u32(rm) << 16) | (cond << 12) | (u32(rn) << 5) | u32(rd)
}

// csel rd, rn, xzr, lo selects zero when the unsigned comparison is out of range.
fn asm_csel_lo_or_zero(rd Reg, rn Reg) u32 {
	return 0x9A9F3000 | (u32(rn) << 5) | u32(rd)
}

// cset rd, ls (unsigned less or equal)
fn asm_cset_ls(rd Reg) u32 {
	return 0x9A9F87E0 | u32(rd)
}

// === Float Compare ===

// fcmp dn, dm (compare two double-precision floats, sets NZCV)
fn asm_fcmp_d(dn Reg, dm Reg) u32 {
	return 0x1E602000 | (u32(dm) << 16) | (u32(dn) << 5)
}

// fcmp sn, sm (compare two single-precision floats, sets NZCV)
fn asm_fcmp_s(dn Reg, dm Reg) u32 {
	return 0x1E202000 | (u32(dm) << 16) | (u32(dn) << 5)
}

// === Memory ===

// str rt, [rn] (store 64-bit)
fn asm_str(rt Reg, rn Reg) u32 {
	return 0xF9000000 | (u32(rn) << 5) | u32(rt)
}

// str wt, [rn] (store 32-bit)
fn asm_str_w(rt Reg, rn Reg) u32 {
	return 0xB9000000 | (u32(rn) << 5) | u32(rt)
}

// strh wt, [rn] (store 16-bit)
fn asm_str_h(rt Reg, rn Reg) u32 {
	return 0x79000000 | (u32(rn) << 5) | u32(rt)
}

// strb wt, [rn] (store 8-bit)
fn asm_str_b(rt Reg, rn Reg) u32 {
	return 0x39000000 | (u32(rn) << 5) | u32(rt)
}

// str rt, [rn, #imm12] (scaled by 8)
// imm12 is the byte offset divided by 8; range 0..32760 step 8
fn asm_str_imm(rt Reg, rn Reg, imm12 u32) u32 {
	return 0xF9000000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// str wt, [rn, #imm12] (32-bit store, unsigned offset scaled by 4)
// imm12 is the byte offset divided by 4; range 0..16380 step 4
fn asm_str_imm_w(rt Reg, rn Reg, imm12 u32) u32 {
	return 0xB9000000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// strh wt, [rn, #imm12] (16-bit store, unsigned offset scaled by 2)
// imm12 is the byte offset divided by 2; range 0..8190 step 2
fn asm_str_imm_h(rt Reg, rn Reg, imm12 u32) u32 {
	return 0x79000000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// strb wt, [rn, #imm12] (8-bit store, unsigned offset)
// imm12 is the byte offset; range 0..4095
fn asm_str_imm_b(rt Reg, rn Reg, imm12 u32) u32 {
	return 0x39000000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// fmov dd, dn
fn asm_fmov_d_d(dd int, dn int) u32 {
	return 0x1E604000 | (u32(dn) << 5) | u32(dd)
}

// stp dt, dt2, [rn, #simm7] (signed offset scaled by 8)
fn asm_stp_d_offset(dt int, dt2 int, rn Reg, simm7 i32) u32 {
	return 0x6D000000 | (u32(simm7 & 0x7F) << 15) | (u32(dt2) << 10) | (u32(rn) << 5) | u32(dt)
}

// ldp dt, dt2, [rn, #simm7] (signed offset scaled by 8)
fn asm_ldp_d_offset(dt int, dt2 int, rn Reg, simm7 i32) u32 {
	return 0x6D400000 | (u32(simm7 & 0x7F) << 15) | (u32(dt2) << 10) | (u32(rn) << 5) | u32(dt)
}

// stp rt, rt2, [rn, #simm7] (store pair, signed offset scaled by 8)
// simm7 is byte offset / 8; range -512..504 step 8
fn asm_stp_offset(rt Reg, rt2 Reg, rn Reg, simm7 i32) u32 {
	return 0xA9000000 | (u32(simm7 & 0x7F) << 15) | (u32(rt2) << 10) | (u32(rn) << 5) | u32(rt)
}

// ldp rt, rt2, [rn, #simm7] (load pair, signed offset scaled by 8)
// simm7 is byte offset / 8; range -512..504 step 8
fn asm_ldp_offset(rt Reg, rt2 Reg, rn Reg, simm7 i32) u32 {
	return 0xA9400000 | (u32(simm7 & 0x7F) << 15) | (u32(rt2) << 10) | (u32(rn) << 5) | u32(rt)
}

// LD1/ST1 transfer consecutive bytes through caller-saved v16-v19.
// Three 8-byte registers cover a string without reading past its end.
fn asm_vector_group(base Reg, size int, load bool) u32 {
	op := match size {
		24 { u32(0x0c006010) } // v16.8b-v18.8b
		48 { u32(0x4c006010) } // v16.16b-v18.16b
		64 { u32(0x4c002010) } // v16.16b-v19.16b
		else { panic('invalid ARM64 vector copy size ${size}') }
	}
	return op | (u32(load) << 22) | (u32(base) << 5)
}

// LD1/ST1 of four Q registers with a 64-byte post-increment.
fn asm_vector_group_post(base Reg, first int, load bool) u32 {
	return u32(0x4c9f2000) | (u32(load) << 22) | (u32(base) << 5) | u32(first)
}

// Q-register pair offsets count 16-byte units, from -64 through 63.
fn asm_ldp_q_offset(qt int, qt2 int, rn Reg, simm7 i32) u32 {
	return 0xad400000 | (u32(simm7 & 0x7f) << 15) | (u32(qt2) << 10) | (u32(rn) << 5) | u32(qt)
}

fn asm_stp_q_offset(qt int, qt2 int, rn Reg, simm7 i32) u32 {
	return 0xad000000 | (u32(simm7 & 0x7f) << 15) | (u32(qt2) << 10) | (u32(rn) << 5) | u32(qt)
}

// stur xt, [xn, #simm9] (unscaled 64-bit store)
fn asm_stur(rt Reg, rn Reg, simm9 i32) u32 {
	return 0xF8000000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// stur wt, [xn, #simm9] (unscaled 32-bit store)
fn asm_stur_w(rt Reg, rn Reg, simm9 i32) u32 {
	return 0xB8000000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// sturh wt, [xn, #simm9] (unscaled 16-bit store)
fn asm_stur_h(rt Reg, rn Reg, simm9 i32) u32 {
	return 0x78000000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// sturb wt, [xn, #simm9] (unscaled 8-bit store)
fn asm_stur_b(rt Reg, rn Reg, simm9 i32) u32 {
	return 0x38000000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// ldr rt, [rn] (load 64-bit)
fn asm_ldr(rt Reg, rn Reg) u32 {
	return 0xF9400000 | (u32(rn) << 5) | u32(rt)
}

// ldr wt, [rn] (load 32-bit, zero-extend to x)
fn asm_ldr_w(rt Reg, rn Reg) u32 {
	return 0xB9400000 | (u32(rn) << 5) | u32(rt)
}

// ldrsw xt, [rn] (load 32-bit, sign-extend to 64-bit x)
// Used for signed i32 loads to preserve negative values in 64-bit registers.
fn asm_ldrsw(rt Reg, rn Reg) u32 {
	return 0xB9800000 | (u32(rn) << 5) | u32(rt)
}

// ldrh wt, [rn] (load 16-bit, zero-extend to x)
fn asm_ldr_h(rt Reg, rn Reg) u32 {
	return 0x79400000 | (u32(rn) << 5) | u32(rt)
}

// ldrb wt, [rn] (load 8-bit, zero-extend to x)
fn asm_ldr_b(rt Reg, rn Reg) u32 {
	return 0x39400000 | (u32(rn) << 5) | u32(rt)
}

// ldr rt, [rn, #imm12] (load 64-bit with unsigned scaled offset)
// imm12 is the byte offset divided by 8; range 0..32760 step 8
fn asm_ldr_imm(rt Reg, rn Reg, imm12 u32) u32 {
	return 0xF9400000 | ((imm12 & 0xFFF) << 10) | (u32(rn) << 5) | u32(rt)
}

// ldr wt, [rn, #imm12] (32-bit load, unsigned offset scaled by 4)
// imm12 is the byte offset divided by 4; range 0..16380 step 4
fn asm_ldr_imm_w(rt Reg, rn Reg, imm12 u32) u32 {
	return 0xB9400000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// ldrh wt, [rn, #imm12] (16-bit load, unsigned offset scaled by 2)
// imm12 is the byte offset divided by 2; range 0..8190 step 2
fn asm_ldr_imm_h(rt Reg, rn Reg, imm12 u32) u32 {
	return 0x79400000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// ldrb wt, [rn, #imm12] (8-bit load, unsigned offset)
// imm12 is the byte offset; range 0..4095
fn asm_ldr_imm_b(rt Reg, rn Reg, imm12 u32) u32 {
	return 0x39400000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// ldrsb xt, [rn, #imm12] sign-extends to 64 bits.
fn asm_ldrsb_imm(rt Reg, rn Reg, imm12 u32) u32 {
	return 0x39800000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// ldrsh xt, [rn, #imm12] sign-extends to 64 bits.
fn asm_ldrsh_imm(rt Reg, rn Reg, imm12 u32) u32 {
	return 0x79800000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// ldrsw xt, [rn, #imm12] (32-bit sign-extending load, unsigned offset scaled by 4)
fn asm_ldrsw_imm(rt Reg, rn Reg, imm12 u32) u32 {
	return 0xB9800000 | (imm12 << 10) | (u32(rn) << 5) | u32(rt)
}

// ldur xt, [xn, #simm9] (unscaled 64-bit load)
fn asm_ldur(rt Reg, rn Reg, simm9 i32) u32 {
	return 0xF8400000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// ldur wt, [xn, #simm9] (unscaled 32-bit load, zero-extend)
fn asm_ldur_w(rt Reg, rn Reg, simm9 i32) u32 {
	return 0xB8400000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// ldurh wt, [xn, #simm9] (unscaled 16-bit load, zero-extend)
fn asm_ldur_h(rt Reg, rn Reg, simm9 i32) u32 {
	return 0x78400000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// ldurb wt, [xn, #simm9] (unscaled 8-bit load, zero-extend)
fn asm_ldur_b(rt Reg, rn Reg, simm9 i32) u32 {
	return 0x38400000 | (u32(simm9 & 0x1FF) << 12) | (u32(rn) << 5) | u32(rt)
}

// === Branches ===

// b #imm26 (unconditional branch)
fn asm_b(rel26 i32) u32 {
	return 0x14000000 | (u32(rel26) & 0x3FFFFFF)
}

// bl #imm26 (branch with link / call)
fn asm_bl(rel26 i32) u32 {
	return 0x94000000 | (u32(rel26) & 0x3FFFFFF)
}

// bl (placeholder for relocation)
fn asm_bl_reloc() u32 {
	return 0x94000000
}

// blr rn (branch with link to register)
fn asm_blr(rn Reg) u32 {
	return 0xD63F0000 | (u32(rn) << 5)
}

// ldar: load-acquire of 1 << size bytes, zero-extended.
fn asm_ldar(rt Reg, rn Reg, size u32) u32 {
	return (size << 30) | 0x08DFFC00 | (u32(rn) << 5) | u32(rt)
}

// stlr: store-release of the low 1 << size bytes of rt.
fn asm_stlr(rt Reg, rn Reg, size u32) u32 {
	return (size << 30) | 0x089FFC00 | (u32(rn) << 5) | u32(rt)
}

// ldaxr: load-acquire exclusive of 1 << size bytes, zero-extended.
fn asm_ldaxr(rt Reg, rn Reg, size u32) u32 {
	return (size << 30) | 0x085FFC00 | (u32(rn) << 5) | u32(rt)
}

// stlxr: store-release exclusive; rs is 0 when the store happened. It must differ
// from rt and rn.
fn asm_stlxr(rs Reg, rt Reg, rn Reg, size u32) u32 {
	return (size << 30) | 0x0800FC00 | (u32(rs) << 16) | (u32(rn) << 5) | u32(rt)
}

// dmb ish
fn asm_dmb_ish() u32 {
	return 0xD5033BBF
}

// cbnz rt, #imm19
fn asm_cbnz(rt Reg, rel19 i32) u32 {
	return 0xB5000000 | ((u32(rel19) & 0x7FFFF) << 5) | u32(rt)
}

// cbz rt, #imm19
fn asm_cbz(rt Reg, rel19 i32) u32 {
	return 0xB4000000 | ((u32(rel19) & 0x7FFFF) << 5) | u32(rt)
}

// TBZ/TBNZ split the bit index between bit 31 and bits 23:19.
fn asm_test_bit(rt Reg, bit u32, nonzero bool, rel14 i32) u32 {
	return 0x36000000 | ((bit & 32) << 26) | (u32(nonzero) << 24) | ((bit & 31) << 19) |
		((u32(rel14) & 0x3fff) << 5) | u32(rt)
}

// b.cond #imm19 (conditional branch)
fn asm_b_cond(cond u32, rel19 i32) u32 {
	return 0x54000000 | ((u32(rel19) & 0x7FFFF) << 5) | cond
}

// Condition codes for b.cond
const cond_eq = u32(0x0) // equal
const cond_hs = u32(0x2) // higher or same (unsigned)
const cond_hi = u32(0x8) // higher (unsigned)
const cond_ls = u32(0x9) // lower or same (unsigned)
const cond_lo = u32(0x3) // lower (unsigned)

const cond_ne = u32(0x1) // not equal

const cond_lt = u32(0xB) // less than (signed)

const cond_gt = u32(0xC) // greater than (signed)

const cond_le = u32(0xD) // less or equal (signed)

const cond_ge = u32(0xA) // greater or equal (signed)

// === Move Immediate ===

// movz rd, #imm16 (move wide with zero)
fn asm_movz(rd Reg, imm16 u32) u32 {
	return 0xD2800000 | (imm16 << 5) | u32(rd)
}

// movk rd, #imm16, lsl #(hw*16) (move wide with keep, hw=0..3)
fn asm_movk(rd Reg, imm16 u32, hw int) u32 {
	return 0xF2800000 | (u32(hw) << 21) | (imm16 << 5) | u32(rd)
}

// movn rd, #imm16 (move wide with NOT)
fn asm_movn(rd Reg, imm16 u32) u32 {
	return 0x92800000 | (imm16 << 5) | u32(rd)
}

// === PC-Relative Addressing ===

// adrp rd, #imm21 (load page address - placeholder for reloc)
fn asm_adrp(rd Reg) u32 {
	return 0x90000000 | u32(rd)
}

// add rd, rd, #imm12 (add page offset - typically follows adrp)
fn asm_add_pageoff(rd Reg) u32 {
	return 0x91000000 | u32(rd) | (u32(rd) << 5)
}

// ldr rd, [rd, #imm12] (load from page offset - for GOT access, typically follows adrp)
fn asm_ldr_pageoff(rd Reg) u32 {
	return 0xF9400000 | u32(rd) | (u32(rd) << 5)
}

// === Stack Operations ===

// sub sp, sp, Xrm (extended register form: UXTX treats reg 31 as SP)
fn asm_sub_sp_reg(rm Reg) u32 {
	return 0xCB200000 | (u32(rm) << 16) | (3 << 13) | (31 << 5) | 31
}

// add sp, sp, Xrm (extended register form: UXTX treats reg 31 as SP)
fn asm_add_sp_reg(rm Reg) u32 {
	return 0x8B200000 | (u32(rm) << 16) | (3 << 13) | (31 << 5) | 31
}

// sub x10, x29, x10
fn asm_sub_fp_to_reg(rd Reg, rm Reg) u32 {
	return 0xCB0003A0 | (u32(rm) << 16) | u32(rd)
}

// === Float Operations ===

// fadd dd, dn, dm
fn asm_fadd_d(dd int, dn int, dm int) u32 {
	return 0x1E602800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fsub dd, dn, dm
fn asm_fsub_d(dd int, dn int, dm int) u32 {
	return 0x1E603800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fmul dd, dn, dm
fn asm_fmul_d(dd int, dn int, dm int) u32 {
	return 0x1E600800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fdiv dd, dn, dm
fn asm_fdiv_d(dd int, dn int, dm int) u32 {
	return 0x1E601800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fsqrt dd, dn
fn asm_fsqrt_d(dd int, dn int) u32 {
	return 0x1E61C000 | (u32(dn) << 5) | u32(dd)
}

// fadd sd, sn, sm
fn asm_fadd_s(dd int, dn int, dm int) u32 {
	return 0x1E202800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fsub sd, sn, sm
fn asm_fsub_s(dd int, dn int, dm int) u32 {
	return 0x1E203800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fmul sd, sn, sm
fn asm_fmul_s(dd int, dn int, dm int) u32 {
	return 0x1E200800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fdiv sd, sn, sm
fn asm_fdiv_s(dd int, dn int, dm int) u32 {
	return 0x1E201800 | (u32(dm) << 16) | (u32(dn) << 5) | u32(dd)
}

// fsqrt sd, sn
fn asm_fsqrt_s(dd int, dn int) u32 {
	return 0x1E21C000 | (u32(dn) << 5) | u32(dd)
}

// frintz sd, sn (truncate toward zero)
fn asm_frintz_s(dd int, dn int) u32 {
	return 0x1E25C000 | (u32(dn) << 5) | u32(dd)
}

// frintz dd, dn (truncate toward zero)
fn asm_frintz_d(dd int, dn int) u32 {
	return 0x1E65C000 | (u32(dn) << 5) | u32(dd)
}

// fadd d0, d0, d1 (common case)
// Kept because gen_test.v asserts on this word; the general encoder above
// emits the same one for the same registers.
fn asm_fadd_d0_d0_d1() u32 {
	return 0x1E612800
}

// fmsub dd, dn, dm, da (dd = da - dn * dm) — the double-precision frem
// sequence: d - trunc(d/n)*m.
fn asm_fmsub_d(sd int, sn int, sm int, sa int) u32 {
	return 0x1F408000 | (u32(sm) << 16) | (u32(sa) << 10) | (u32(sn) << 5) | u32(sd)
}

// fmsub sd, sn, sm, sa (sd = sa - sn * sm) — the single-precision frem sequence
fn asm_fmsub_s(sd int, sn int, sm int, sa int) u32 {
	return 0x1F008000 | (u32(sm) << 16) | (u32(sa) << 10) | (u32(sn) << 5) | u32(sd)
}

// === Float Conversions ===

// fmov xd, dn (copy float bits to integer)
fn asm_fmov_x_d(xd Reg, dn int) u32 {
	return 0x9E660000 | (u32(dn) << 5) | u32(xd)
}

// fmov dd, xn (copy integer bits to float)
fn asm_fmov_d_x(dd int, xn Reg) u32 {
	return 0x9E670000 | (u32(xn) << 5) | u32(dd)
}

// fcvtzs xd, dn (float to signed int, truncate toward zero)
fn asm_fcvtzs_x_d(xd Reg, dn int) u32 {
	return 0x9E780000 | (u32(dn) << 5) | u32(xd)
}

// scvtf dd, xn (signed int to float)
fn asm_scvtf_d_x(dd int, xn Reg) u32 {
	return 0x9E620000 | (u32(xn) << 5) | u32(dd)
}

// ucvtf dd, xn (unsigned int to float)
fn asm_ucvtf_d_x(dd int, xn Reg) u32 {
	return 0x9E630000 | (u32(xn) << 5) | u32(dd)
}

// fcvtzu xd, dn (float to unsigned int, truncate toward zero)
fn asm_fcvtzu_x_d(xd Reg, dn int) u32 {
	return 0x9E790000 | (u32(dn) << 5) | u32(xd)
}

// fmov sd, wn (copy 32-bit integer to single-precision float register)
fn asm_fmov_s_w(sd int, wn Reg) u32 {
	return 0x1E270000 | (u32(wn) << 5) | u32(sd)
}

// fmov wd, sn (copy single-precision float to 32-bit integer register)
fn asm_fmov_w_s(wd Reg, sn int) u32 {
	return 0x1E260000 | (u32(sn) << 5) | u32(wd)
}

// fcvt dd, sn (convert single-precision to double-precision float)
fn asm_fcvt_d_s(dd int, sn int) u32 {
	return 0x1E22C000 | (u32(sn) << 5) | u32(dd)
}

// fcvt sd, dn (convert double-precision to single-precision float)
fn asm_fcvt_s_d(sd int, dn int) u32 {
	return 0x1E624000 | (u32(dn) << 5) | u32(sd)
}

// === Vector (Advanced SIMD) ===
//
// A `v` register holds four f32 lanes; the same register number names the low
// 64 bits as `d` and the low 32 bits as `s`. These encoders cover the
// four-lane f32 operations the `simd` module needs, and the 16-byte load/store
// pair that moves a whole vector between memory and a `v` register.

// fadd vd.4s, vn.4s, vm.4s
fn asm_fadd_v4s(vd int, vn int, vm int) u32 {
	return 0x4E20D400 | (u32(vm) << 16) | (u32(vn) << 5) | u32(vd)
}

// fsub vd.4s, vn.4s, vm.4s
fn asm_fsub_v4s(vd int, vn int, vm int) u32 {
	return 0x4EA0D400 | (u32(vm) << 16) | (u32(vn) << 5) | u32(vd)
}

// fmul vd.4s, vn.4s, vm.4s
fn asm_fmul_v4s(vd int, vn int, vm int) u32 {
	return 0x6E20DC00 | (u32(vm) << 16) | (u32(vn) << 5) | u32(vd)
}

// fdiv vd.4s, vn.4s, vm.4s
fn asm_fdiv_v4s(vd int, vn int, vm int) u32 {
	return 0x6E20FC00 | (u32(vm) << 16) | (u32(vn) << 5) | u32(vd)
}

// fsqrt vd.4s, vn.4s
fn asm_fsqrt_v4s(vd int, vn int) u32 {
	return 0x6EA1F800 | (u32(vn) << 5) | u32(vd)
}

// ldr qd, [xn, #imm12] (load 128-bit, unsigned offset scaled by 16)
// imm12 is the byte offset divided by 16; range 0..65520 step 16.
// ARMv8-A permits an unaligned base register here, so a vector that lives in
// two consecutive 8-byte stack slots is reachable without re-aligning the frame.
fn asm_ldr_q_imm(vd int, xn Reg, imm12 u32) u32 {
	return 0x3DC00000 | ((imm12 & 0xFFF) << 10) | (u32(xn) << 5) | u32(vd)
}

// ldr sd, [xn, #imm12] (load one f32 lane, unsigned offset scaled by 4)
// imm12 is the byte offset divided by 4; range 0..16380 step 4. Four of these
// fill four consecutive FP registers, which is how a four-lane f32 aggregate is
// passed to a C function under the AAPCS64 HFA rules: one `ldr q` fills one
// register's lanes, not the four registers the callee reads.
fn asm_ldr_s_imm(vd int, xn Reg, imm12 u32) u32 {
	return 0xBD400000 | ((imm12 & 0xFFF) << 10) | (u32(xn) << 5) | u32(vd)
}

// str qd, [xn, #imm12] (store 128-bit, unsigned offset scaled by 16)
// imm12 is the byte offset divided by 16; range 0..65520 step 16
fn asm_str_q_imm(vd int, xn Reg, imm12 u32) u32 {
	return 0x3D800000 | ((imm12 & 0xFFF) << 10) | (u32(xn) << 5) | u32(vd)
}

// The scalar f64 forms of the loads and stores above. They are the integer
// 64-bit forms with the SIMD flag (V) set, which is the same step that turns
// `ldr w` into `ldr s`, so a value in a stack slot moves into the register the
// instruction names in one word instead of an integer load plus an `fmov`.
// imm12 is the byte offset divided by 8; range 0..32760 step 8
fn asm_ldr_d_imm(vd int, xn Reg, imm12 u32) u32 {
	return 0xFD400000 | ((imm12 & 0xFFF) << 10) | (u32(xn) << 5) | u32(vd)
}

fn asm_str_d_imm(vd int, xn Reg, imm12 u32) u32 {
	return 0xFD000000 | ((imm12 & 0xFFF) << 10) | (u32(xn) << 5) | u32(vd)
}

// ldur dd, [xn, #simm9] / stur dd, [xn, #simm9] (unscaled f64 load/store).
// The unscaled immediate reaches negative offsets the scaled form cannot, so
// the frames too small for an sp-relative slot still take one instruction.
fn asm_ldur_d(vd int, xn Reg, simm9 i32) u32 {
	return 0xFC400000 | (u32(simm9 & 0x1FF) << 12) | (u32(xn) << 5) | u32(vd)
}

fn asm_stur_d(vd int, xn Reg, simm9 i32) u32 {
	return 0xFC000000 | (u32(simm9 & 0x1FF) << 12) | (u32(xn) << 5) | u32(vd)
}

// ldur sd, [xn, #simm9] (unscaled f32 load), for the same frames.
fn asm_ldur_s(vd int, xn Reg, simm9 i32) u32 {
	return 0xBC400000 | (u32(simm9 & 0x1FF) << 12) | (u32(xn) << 5) | u32(vd)
}

// === Special ===

// udf #0 (undefined - trap)
fn asm_udf() u32 {
	return 0x00000000
}

// adds rd, rn, rm (flags set)
fn asm_adds_reg(rd Reg, rn Reg, rm Reg) u32 {
	return 0xAB000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// subs rd, rn, rm (flags set)
fn asm_subs_reg(rd Reg, rn Reg, rm Reg) u32 {
	return 0xEB000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// adc rd, rn, rm (add with carry)
fn asm_adc(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9A000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// sbc rd, rn, rm (subtract with carry)
fn asm_sbc(rd Reg, rn Reg, rm Reg) u32 {
	return 0xDA000000 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// umulh rd, rn, rm (high 64 bits of the unsigned 128-bit product)
fn asm_umulh(rd Reg, rn Reg, rm Reg) u32 {
	return 0x9BC07C00 | (u32(rm) << 16) | (u32(rn) << 5) | u32(rd)
}

// svc #imm (supervisor call; the kernel answers in x0)
fn asm_svc(imm u32) u32 {
	return 0xD4000001 | ((imm & 0xFFFF) << 5)
}

// nop
fn asm_nop() u32 {
	return 0xD503201F
}
