module riscv64

// The M-extension divide/remainder encodings share funct7 == 0b0000001 with
// MUL; the SUB/SRA funct7 (0x20) is wrong here. See rv_div/rv_divu/rv_rem/rv_remu.
fn test_riscv64_m_extension_div_rem_funct7() {
	div := rv_div(1, 2, 3)
	assert div >> 25 == 1, 'rv_div funct7 must be 1, got ${div >> 25:07b}'
	assert (div >> 12) & 0x7 == 4
	assert div & 0x7f == 0x33

	divu := rv_divu(1, 2, 3)
	assert divu >> 25 == 1, 'rv_divu funct7 must be 1, got ${divu >> 25:07b}'
	assert (divu >> 12) & 0x7 == 5
	assert divu & 0x7f == 0x33

	rem := rv_rem(1, 2, 3)
	assert rem >> 25 == 1, 'rv_rem funct7 must be 1, got ${rem >> 25:07b}'
	assert (rem >> 12) & 0x7 == 6
	assert rem & 0x7f == 0x33

	remu := rv_remu(1, 2, 3)
	assert remu >> 25 == 1, 'rv_remu funct7 must be 1, got ${remu >> 25:07b}'
	assert (remu >> 12) & 0x7 == 7
	assert remu & 0x7f == 0x33
}
