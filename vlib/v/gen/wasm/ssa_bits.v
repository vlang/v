module wasm

import os
import v.ssa

fn is_vlib_math_bits_file(file string, vroot string) bool {
	if file.len == 0 || vroot.len == 0 {
		return false
	}
	expected_dir := os.real_path(os.join_path(vroot, 'vlib', 'math', 'bits'))
	return os.real_path(os.dir(file)) == expected_dir
}

fn bits_intrinsic_leaf_op(fn_name string) (u8, int) {
	return match fn_name {
		'ones_count_64' { u8(0x7b), 64 }
		'ones_count_32' { u8(0x69), 32 }
		'leading_zeros_64' { u8(0x79), 64 }
		'leading_zeros_32' { u8(0x67), 32 }
		'trailing_zeros_64' { u8(0x7a), 64 }
		'trailing_zeros_32' { u8(0x68), 32 }
		else { u8(0), 0 }
	}
}

fn bits_opcode_width(op u8) int {
	return match op {
		0x79, 0x7a, 0x7b { 64 }
		0x67, 0x68, 0x69 { 32 }
		else { 0 }
	}
}

fn float_unary_opcode_width(op u8) int {
	return match op {
		0x8e, 0x91 { 32 } // f32.floor, f32.sqrt
		0x9b, 0x9c, 0x9d, 0x9e, 0x9f { 64 } // f64.ceil, f64.floor, f64.trunc, f64.nearest, f64.sqrt
		else { 0 }
	}
}

fn bits_intrinsic_signature_ok(m &ssa.Module, f &ssa.Function, op u8) bool {
	if f.params.len != 1 {
		return false
	}
	float_w := float_unary_opcode_width(op)
	if float_w != 0 {
		param := m.type_store.types[m.values[f.params[0]].typ]
		ret := m.type_store.types[f.typ]
		return param.kind == .float_t && param.width == float_w && ret.kind == .float_t
			&& ret.width == float_w
	}
	expect_w := bits_opcode_width(op)
	if expect_w == 0 {
		return false
	}
	param_t := m.type_store.types[m.values[f.params[0]].typ]
	if param_t.kind != .int_t || !param_t.is_unsigned || param_t.width != expect_w {
		return false
	}
	ret_t := m.type_store.types[f.typ]
	return ret_t.kind == .int_t && !ret_t.is_unsigned && ret_t.width == 32
}

// mark_noinline_intrinsics prevents the SSA inliner from expanding verified
// stdlib math functions that SSAGen lowers directly to single Wasm opcodes.
pub fn mark_noinline_intrinsics(mut m ssa.Module, intrinsics map[string]u8) {
	if intrinsics.len == 0 {
		return
	}
	for f in m.funcs {
		op := intrinsics[f.name] or { continue }
		if bits_intrinsic_signature_ok(m, f, op) {
			m.noinline_fns[f.name] = true
		}
	}
}

fn (g &SSAGen) bits_intrinsic_op(instr ssa.Instruction) (u8, bool) {
	if g.bits_intrinsics.len == 0 || instr.op != .call || instr.operands.len != 2 {
		return 0, false
	}
	callee := g.m.values[instr.operands[0]]
	if callee.index < 0 || callee.index >= g.m.funcs.len {
		return 0, false
	}
	f := g.m.funcs[callee.index]
	op := g.bits_intrinsics[g.function_name(callee)] or { return 0, false }
	if !bits_intrinsic_signature_ok(g.m, f, op) {
		return 0, false
	}
	return op, true
}
