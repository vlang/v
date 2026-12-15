module riscv64

// rm bits 12..14 of an FCVT instruction select the rounding mode. V casts
// truncate toward zero, so FCVT.<signed|unsigned>.<s|d> must encode rm = 001,
// not the round-to-nearest default rm = 000.
fn assert_round_toward_zero(instr u32, name string) {
	assert ((instr >> 12) & 7) == 1, '${name}: rm = ${(instr >> 12) & 7}'
}

fn test_float_to_int_conversions_truncate_toward_zero() {
	assert_round_toward_zero(rv_fcvt_w_d(1, 2), 'fcvt.w.d')
	assert_round_toward_zero(rv_fcvt_wu_d(1, 2), 'fcvt.wu.d')
	assert_round_toward_zero(rv_fcvt_l_d(1, 2), 'fcvt.l.d')
	assert_round_toward_zero(rv_fcvt_lu_d(1, 2), 'fcvt.lu.d')
	assert_round_toward_zero(rv_fcvt_w_s(1, 2), 'fcvt.w.s')
	assert_round_toward_zero(rv_fcvt_wu_s(1, 2), 'fcvt.wu.s')
	assert_round_toward_zero(rv_fcvt_l_s(1, 2), 'fcvt.l.s')
	assert_round_toward_zero(rv_fcvt_lu_s(1, 2), 'fcvt.lu.s')
}

// FMV.W.X (funct12 = 0x78) NaN-boxes the low 32 bits into an f32 operand;
// FMV.D.X (0x79) would leave the upper 32 bits unboxed.
fn test_f32_moves_nan_box_operands() {
	assert rv_fmv_w_x(1, 2) >> 25 == 0x78
	assert rv_fmv_x_w(1, 2) >> 25 == 0x70
}
