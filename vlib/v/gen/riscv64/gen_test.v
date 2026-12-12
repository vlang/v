module riscv64

import os
import v.parser
import v.pref
import v.ssa
import v.types

// text_words decodes the little-endian instruction stream the generator emits.
fn text_words(data []u8) []u32 {
	mut words := []u32{}
	for i := 0; i + 3 < data.len; i += 4 {
		words << u32(data[i]) | (u32(data[i + 1]) << 8) | (u32(data[i + 2]) << 16) |
			(u32(data[i + 3]) << 24)
	}
	return words
}

// is_rv_add reports whether an instruction is ADD (funct7 0, funct3 0, opcode 0x33).
fn is_rv_add(w u32) bool {
	return (w & 0x7f) == 0x33 && ((w >> 12) & 0x7) == 0 && (w >> 25) == 0
}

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

// A narrow arithmetic result must be normalized to its SSA width: RV64 ADD
// computes at 64 bits, so u32(0xffffffff) + 1 must wrap to 0, not 0x100000000.
fn test_riscv64_normalizes_arithmetic_results_to_ssa_width() {
	src := 'fn wraps_u32(a u32) bool {\n\treturn (a + u32(1)) == u32(0)\n}\n' +
		'fn wraps_i32(a i32) bool {\n\treturn (a + i32(1)) == i32(0)\n}\n' +
		'fn main() {\n\t_ := wraps_u32(0)\n\t_ := wraps_i32(0)\n}\n'
	path := os.join_path(os.vtmp_dir(), 'riscv64_width_${os.getpid()}.v')
	os.write_file(path, src) or { panic(err) }
	defer {
		os.rm(path) or {}
	}
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.annotate_types()
	assert tc.errors.len == 0, tc.errors.str()
	m := ssa.build_with_used(a, map[string]bool{}, tc)
	mut g := Gen.new(m)
	g.gen()

	words := text_words(g.elf.text_data)
	mut zero_extended := false
	mut sign_extended := false
	for i in 0 .. words.len - 2 {
		if !is_rv_add(words[i]) || ((words[i] >> 7) & 0x1f) != u32(rv_reg_t0) {
			continue
		}
		if words[i + 1] != rv_slli(rv_reg_t0, rv_reg_t0, 32) {
			continue
		}
		if words[i + 2] == rv_srli(rv_reg_t0, rv_reg_t0, 32) {
			zero_extended = true
		}
		if words[i + 2] == rv_srai(rv_reg_t0, rv_reg_t0, 32) {
			sign_extended = true
		}
	}
	assert zero_extended, 'u32 add must be zero-extended to 32 bits'
	assert sign_extended, 'i32 add must be sign-extended to 32 bits'
}
