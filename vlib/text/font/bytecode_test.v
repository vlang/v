module font

import os

// The TrueType VM is driven two ways: handcrafted instruction programs run
// against a bare VM for the opcode semantics, and the bundled hinted font
// (RobotoMono carries fpgm/prep/cvt) for the whole outline path.

// Opcode names, kept beside the programs so a byte list reads as a program.
const bc_pushb1 = u8(0xb0)
const bc_pushb2 = u8(0xb1)
const bc_pushb3 = u8(0xb2)
const bc_pushw1 = u8(0xb8)
const bc_npushb = u8(0x40)
const bc_npushw = u8(0x41)
const bc_dup = u8(0x20)
const bc_pop = u8(0x21)
const bc_clear = u8(0x22)
const bc_swap = u8(0x23)
const bc_depth = u8(0x24)
const bc_cindex = u8(0x25)
const bc_mindex = u8(0x26)
const bc_roll = u8(0x8a)
const bc_ws = u8(0x42)
const bc_rs = u8(0x43)
const bc_wcvtp = u8(0x44)
const bc_rcvt = u8(0x45)
const bc_wcvtf = u8(0x70)
const bc_mppem = u8(0x4b)
const bc_mps = u8(0x4c)
const bc_svtca_y = u8(0x00)
const bc_svtca_x = u8(0x01)
const bc_sfvtpv = u8(0x0e)
const bc_gpv = u8(0x0c)
const bc_gfv = u8(0x0d)
const bc_srp0 = u8(0x10)
const bc_szp0 = u8(0x13)
const bc_sloop = u8(0x17)
const bc_smd = u8(0x1a)
const bc_if = u8(0x58)
const bc_else = u8(0x1b)
const bc_eif = u8(0x59)
const bc_jmpr = u8(0x1c)
const bc_jrot = u8(0x78)
const bc_jrof = u8(0x79)
const bc_fdef = u8(0x2c)
const bc_endf = u8(0x2d)
const bc_call = u8(0x2b)
const bc_loopcall = u8(0x2a)
const bc_mdap1 = u8(0x2f)
const bc_scfs = u8(0x48)
const bc_gc0 = u8(0x46)
const bc_md0 = u8(0x49)
const bc_alignpts = u8(0x27)
const bc_shpix = u8(0x38)
const bc_flippt = u8(0x80)
const bc_fliprgon = u8(0x81)
const bc_round = u8(0x68)
const bc_rtg = u8(0x18)
const bc_rthg = u8(0x19)
const bc_roff = u8(0x7a)
const bc_sround = u8(0x76)
const bc_getinfo = u8(0x88)
const bc_instctrl = u8(0x8e)
const bc_add = u8(0x60)
const bc_sub = u8(0x61)
const bc_div = u8(0x62)
const bc_mul = u8(0x63)
const bc_abs = u8(0x64)
const bc_neg = u8(0x65)
const bc_floor = u8(0x66)
const bc_ceiling = u8(0x67)
const bc_max = u8(0x8b)
const bc_min = u8(0x8c)
const bc_lt = u8(0x50)
const bc_lteq = u8(0x51)
const bc_gt = u8(0x52)
const bc_gteq = u8(0x53)
const bc_eq = u8(0x54)
const bc_neq = u8(0x55)
const bc_odd = u8(0x56)
const bc_even = u8(0x57)
const bc_and = u8(0x5a)
const bc_or = u8(0x5b)
const bc_not = u8(0x5c)

// bytecode_test_vm builds a VM around one glyph program with a small CVT so
// the table opcodes have somewhere in range to write.
fn bytecode_test_vm(program []u8) &BytecodeVM {
	mut vm := new_bytecode_vm([]u8{}, []u8{}, program, 65536, 12, 64) or {
		panic('new_bytecode_vm: ${err}')
	}
	vm.cvt = []i64{len: 8}
	vm.reset_for_run()
	vm.run(bytecode_code_glyf) or { panic('bytecode run: ${err}') }
	return vm
}

fn bytecode_test_stack(program []u8) []i64 {
	vm := bytecode_test_vm(program)
	return vm.stack
}

// bytecode_test_points_vm_at runs a program over a two-point glyph zone whose
// points are at (x0, x0) and (x1, x1).
fn bytecode_test_points_vm_at(program []u8, x0 i64, x1 i64) &BytecodeVM {
	mut vm := new_bytecode_vm([]u8{}, []u8{}, program, 65536, 12, 64) or {
		panic('new_bytecode_vm: ${err}')
	}
	vm.tw_n = 2
	vm.glyph_base = 2
	vm.n_real = 2
	vm.n_points = 2
	vm.points = []BytecodePoint{len: 4}
	vm.points[2].x = x0
	vm.points[2].y = x0
	vm.points[2].ox = x0
	vm.points[2].oy = x0
	vm.points[3].x = x1
	vm.points[3].y = x1
	vm.points[3].ox = x1
	vm.points[3].oy = x1
	vm.reset_for_run()
	vm.run(bytecode_code_glyf) or { panic('bytecode run: ${err}') }
	return vm
}

fn bytecode_test_points_vm(program []u8) &BytecodeVM {
	return bytecode_test_points_vm_at(program, 30, 90)
}

// bytecode_test_vm_result runs a program and keeps the Result, so a test can
// assert on a refusal instead of panicking on it.
fn bytecode_test_vm_result(program []u8) !&BytecodeVM {
	mut vm := new_bytecode_vm([]u8{}, []u8{}, program, 65536, 12, 64)!
	vm.reset_for_run()
	vm.run(bytecode_code_glyf)!
	return vm
}

fn test_bytecode_options() {
	def := default_bytecode_options()
	assert def.run_program
	assert def.min_ppem == 0
	assert def.max_ppem == 0
	off := disabled_bytecode_options()
	assert !off.run_program
	assert bytecode_refusal_reason().contains('bytecode')
}

fn test_bytecode_stack_arithmetic() {
	assert bytecode_test_stack([bc_pushb2, 2, 3, bc_add]) == [i64(5)]
	assert bytecode_test_stack([bc_pushb2, 10, 3, bc_sub]) == [i64(7)]
	assert bytecode_test_stack([bc_pushb2, 64, 64, bc_mul]) == [i64(64)]
	assert bytecode_test_stack([bc_pushb2, 128, 64, bc_div]) == [i64(128)]
	// Division by zero leaves the dividend, as FreeType's non-pedantic path does.
	assert bytecode_test_stack([bc_pushb2, 5, 0, bc_div]) == [i64(5)]
	assert bytecode_test_stack([bc_pushw1, 0xff, 0xfb, bc_abs]) == [i64(5)]
	assert bytecode_test_stack([bc_pushb1, 5, bc_neg]) == [i64(-5)]
	assert bytecode_test_stack([bc_pushb1, 65, bc_floor]) == [i64(64)]
	assert bytecode_test_stack([bc_pushb1, 65, bc_ceiling]) == [i64(128)]
	assert bytecode_test_stack([bc_pushb2, 3, 7, bc_max]) == [i64(7)]
	assert bytecode_test_stack([bc_pushb2, 3, 7, bc_min]) == [i64(3)]
}

fn test_bytecode_comparisons_and_logic() {
	assert bytecode_test_stack([bc_pushb2, 1, 2, bc_lt]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 2, 1, bc_lt]) == [i64(0)]
	assert bytecode_test_stack([bc_pushb2, 2, 2, bc_lteq]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 3, 2, bc_gt]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 2, 2, bc_gteq]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 2, 2, bc_eq]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 2, 3, bc_neq]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb1, 3, bc_odd]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb1, 4, bc_odd]) == [i64(0)]
	assert bytecode_test_stack([bc_pushb1, 4, bc_even]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 1, 1, bc_and]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 1, 0, bc_and]) == [i64(0)]
	assert bytecode_test_stack([bc_pushb2, 1, 0, bc_or]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb2, 0, 0, bc_or]) == [i64(0)]
	assert bytecode_test_stack([bc_pushb1, 0, bc_not]) == [i64(1)]
	assert bytecode_test_stack([bc_pushb1, 5, bc_not]) == [i64(0)]
}

fn test_bytecode_stack_manipulation() {
	assert bytecode_test_stack([bc_pushb1, 9, bc_dup]) == [i64(9), 9]
	assert bytecode_test_stack([bc_pushb1, 9, bc_pop]) == []i64{}
	assert bytecode_test_stack([bc_pushb2, 1, 2, bc_clear]) == []i64{}
	assert bytecode_test_stack([bc_pushb2, 1, 2, bc_swap]) == [i64(2), 1]
	assert bytecode_test_stack([bc_pushb2, 1, 2, bc_depth]) == [i64(1), 2, 2]
	assert bytecode_test_stack([bc_pushb3, 10, 20, 2, bc_cindex]) == [i64(10), 20, 10]
	// A CINDEX past the bottom pushes zero instead of failing.
	assert bytecode_test_stack([bc_pushb3, 10, 20, 0, bc_cindex]) == [i64(10), 20, 0]
	// MINDEX moves the named entry to the top.
	assert bytecode_test_stack([bc_pushb3, 10, 20, 2, bc_mindex]) == [i64(20), 10]
	assert bytecode_test_stack([bc_pushb3, 1, 2, 3, bc_roll]) == [i64(3), 1, 2]
	// The variadic pushes: NPUSHB takes a count and bytes, NPUSHW words.
	assert bytecode_test_stack([bc_npushb, 3, 7, 8, 9]) == [i64(7), 8, 9]
	assert bytecode_test_stack([bc_npushw, 2, 0xff, 0xfe, 0x00, 0x01]) == [i64(-2), 1]
	assert bytecode_test_stack([bc_pushw1, 0x01, 0x02]) == [i64(0x102)]
}

fn test_bytecode_storage_and_cvt() {
	// WS takes the index first and the value last; RS reads the index back.
	assert bytecode_test_stack([bc_pushb2, 5, 42, bc_ws, bc_pushb1, 5, bc_rs]) == [i64(42)]
	// An out-of-range index is ignored on write and answers zero on read.
	assert bytecode_test_stack([bc_pushb2, 99, 1, bc_ws, bc_pushb1, 99, bc_rs]) == [i64(0)]
	assert bytecode_test_stack([bc_pushb2, 0, 100, bc_wcvtp, bc_pushb1, 0, bc_rcvt]) == [i64(100)]
	// WCVTF scales from font units; with scale 1.0 the value is unchanged.
	assert bytecode_test_stack([bc_pushb2, 0, 100, bc_wcvtf, bc_pushb1, 0, bc_rcvt]) == [i64(100)]
	assert bytecode_test_stack([bc_pushb1, 99, bc_rcvt]) == [i64(0)]
	assert bytecode_test_stack([bc_mppem]) == [i64(12)]
	assert bytecode_test_stack([bc_mps]) == [i64(12)]
}

fn test_bytecode_vectors_and_state() {
	assert bytecode_test_stack([bc_svtca_y, bc_gpv]) == [i64(0), 16384]
	assert bytecode_test_stack([bc_svtca_x, bc_gfv]) == [i64(16384), 0]
	// SFVTPV copies the projection vector into the freedom vector.
	assert bytecode_test_stack([bc_svtca_y, bc_sfvtpv, bc_gfv]) == [i64(0), 16384]
	vm := bytecode_test_points_vm([bc_pushb1, 1, bc_srp0, bc_pushb1, 0, bc_szp0, bc_pushb1, 3,
		bc_sloop, bc_pushb1, 64, bc_smd])
	assert vm.rp0 == 1
	assert vm.zp0 == 0
	assert vm.gep0 == 0
	assert vm.loop == 3
	assert vm.min_dist == 64
}

fn test_bytecode_conditional_jumps() {
	// IF runs the then arm and ELSE skips to EIF once it is reached.
	assert bytecode_test_stack([bc_pushb1, 1, bc_if, bc_pushb1, 10, bc_else, bc_pushb1, 20, bc_eif]) == [i64(10)]
	// IF without ELSE skips the then arm when false.
	assert bytecode_test_stack([bc_pushb1, 0, bc_if, bc_pushb1, 10, bc_eif, bc_pushb1, 30]) == [i64(30)]
	assert bytecode_test_stack([bc_pushb1, 1, bc_if, bc_pushb1, 10, bc_eif, bc_pushb1, 30]) == [
		i64(10),
		30,
	]
	// JMPR jumps forward by the offset it popped.
	assert bytecode_test_stack([bc_pushb1, 5, bc_jmpr, bc_pushb1, 9, bc_pushb1, 9, bc_pushb1, 7]) == [i64(7)]
	// JROT/JROF take the offset first and the condition last.
	assert bytecode_test_stack([bc_pushb1, 3, bc_pushb1, 1, bc_jrot, bc_pushb1, 9, bc_pushb1, 8]) == [i64(8)]
	assert bytecode_test_stack([bc_pushb1, 3, bc_pushb1, 0, bc_jrof, bc_pushb1, 9, bc_pushb1, 8]) == [i64(8)]
	// A condition that does not take the branch falls through.
	assert bytecode_test_stack([bc_pushb1, 3, bc_pushb1, 0, bc_jrot, bc_pushb1, 9, bc_pushb1, 8]) == [
		i64(9),
		8,
	]
}

fn test_bytecode_functions() {
	fpgm := [bc_pushb1, 0, bc_fdef, bc_pushb1, 1, bc_add, bc_endf]
	glyph := [bc_pushb1, 5, bc_pushb1, 0, bc_call]
	mut vm := new_bytecode_vm(fpgm, []u8{}, glyph, 65536, 12, 64)!
	vm.reset_for_run()
	vm.run(bytecode_code_fpgm)!
	vm.reset_for_run()
	vm.run(bytecode_code_glyf)!
	assert vm.stack == [i64(6)]
	// LOOPCALL repeats the body: the count is pushed first, the id last.
	fpgm2 := [bc_pushb1, 0, bc_fdef, bc_pushb1, 1, bc_add, bc_endf]
	glyph2 := [bc_pushb1, 5, bc_pushb1, 3, bc_pushb1, 0, bc_loopcall]
	mut vm2 := new_bytecode_vm(fpgm2, []u8{}, glyph2, 65536, 12, 64)!
	vm2.reset_for_run()
	vm2.run(bytecode_code_fpgm)!
	vm2.reset_for_run()
	vm2.run(bytecode_code_glyf)!
	assert vm2.stack == [i64(8)]
	// A call to an undefined function is ignored, as FreeType does.
	assert bytecode_test_stack([bc_pushb1, 99, bc_call, bc_pushb1, 7]) == [i64(7)]
}

fn test_bytecode_rounding_states() {
	// The default state is grid rounding.
	assert bytecode_test_stack([bc_pushb1, 70, bc_round]) == [i64(64)]
	// Half grid: floor to the pixel then half.
	assert bytecode_test_stack([bc_rthg, bc_pushb1, 70, bc_round]) == [i64(96)]
	// Round to grid explicitly.
	assert bytecode_test_stack([bc_rthg, bc_rtg, bc_pushb1, 70, bc_round]) == [i64(64)]
	// Round off leaves the value alone.
	assert bytecode_test_stack([bc_roff, bc_pushb1, 70, bc_round]) == [i64(70)]
	// SROUND with selector 0x48: period 64, phase 0, threshold 32.
	assert bytecode_test_stack([bc_pushb1, 0x48, bc_sround, bc_pushb1, 70, bc_round]) == [i64(64)]
}

fn test_bytecode_point_instructions() {
	// SHPIX moves the named point by the amount, along the freedom vector.
	vm := bytecode_test_points_vm([bc_pushb2, 0, 64, bc_shpix])
	assert vm.points[2].x == 94
	// MDAP[1] rounds the point onto the grid: 62 rounds up to 64.
	vm2 := bytecode_test_points_vm_at([bc_pushb1, 0, bc_mdap1], 62, 90)
	assert vm2.points[2].x == 64
	assert vm2.points[2].tx
	assert vm2.rp0 == 0
	assert vm2.rp1 == 0
	// SCFS sets the projected coordinate exactly.
	vm3 := bytecode_test_points_vm([bc_pushb2, 0, 100, bc_scfs])
	assert vm3.points[2].x == 100
	// GC pushes the projected coordinate of a point.
	vm_gc := bytecode_test_points_vm([bc_pushb1, 0, bc_gc0])
	assert vm_gc.stack == [i64(30)]
	// MD measures between two points.
	vm4 := bytecode_test_points_vm([bc_pushb2, 0, 1, bc_md0])
	assert vm4.stack == [i64(-60)]
	// ALIGNPTS leaves two points that already agree where they are.
	vm5 := bytecode_test_points_vm_at([bc_pushb2, 1, 0, bc_alignpts], 50, 50)
	assert vm5.points[2].x == 50
	assert vm5.points[3].x == 50
	// FLIPPT toggles on-curve, FLIPRGON sets a range on.
	vm6 := bytecode_test_points_vm([bc_pushb1, 0, bc_flippt])
	assert vm6.points[2].on
	vm7 := bytecode_test_points_vm([bc_pushb2, 0, 1, bc_fliprgon])
	assert vm7.points[2].on
	assert vm7.points[3].on
}

fn test_bytecode_getinfo_and_instctrl() {
	assert bytecode_test_stack([bc_pushb1, 1, bc_getinfo]) == [i64(35)]
	assert bytecode_test_stack([bc_pushb1, 32, bc_getinfo]) == [i64(1 << 12)]
	// A selector outside 1..3 is refused.
	if _ := bytecode_test_vm_result([bc_pushb2, 1, 4, bc_instctrl]) {
		assert false, 'an invalid INSTCTRL selector must be refused'
	} else {
		assert err.msg().contains('invalid INSTCTRL selector 4')
	}
}

fn test_bytecode_unsupported_opcodes_are_named() {
	if _ := bytecode_test_vm_result([u8(0x89)]) {
		assert false, 'IDEF must be refused'
	} else {
		assert err.msg().contains('unsupported instruction 0x89')
		assert err.msg().contains('IDEF')
	}
	if _ := bytecode_test_vm_result([u8(0x91)]) {
		assert false, 'GETVARIATION must be refused'
	} else {
		assert err.msg().contains('GETVARIATION')
	}
	if _ := bytecode_test_vm_result([u8(0x0f)]) {
		assert false, 'ISECT must be refused'
	} else {
		assert err.msg().contains('ISECT')
	}
	if _ := bytecode_test_vm_result([u8(0x28)]) {
		assert false, 'an unassigned opcode must be refused'
	} else {
		assert err.msg().contains('no implementation')
	}
}

fn test_bytecode_runtime_errors() {
	if _ := bytecode_test_vm_result([u8(0x1c)]) {
		assert false, 'a zero jump on an empty stack must be refused'
	} else {
		assert err.msg().contains('relative jump of zero')
	}
	if _ := bytecode_test_vm_result([bc_pushb1, 100, bc_jmpr]) {
		assert false, 'a jump out of the range must be refused'
	} else {
		assert err.msg().contains('leaves its code range')
	}
	if _ := bytecode_test_vm_result([bc_endf]) {
		assert false, 'ENDF outside a call must be refused'
	} else {
		assert err.msg().contains('ENDF outside a call')
	}
	if _ := bytecode_test_vm_result([bc_pushb1, 0, bc_fdef, bc_endf]) {
		assert false, 'FDEF in a glyph program must be refused'
	} else {
		assert err.msg().contains('FDEF in a glyph program is refused')
	}
}

fn test_bytecode_block_scanning_errors() {
	if _ := new_bytecode_vm([]u8{}, []u8{}, [bc_if], 65536, 12, 64) {
		assert false, 'an unterminated IF must be refused'
	} else {
		assert err.msg().contains('unterminated IF block')
	}
	if _ := new_bytecode_vm([]u8{}, []u8{}, [bc_else], 65536, 12, 64) {
		assert false, 'an ELSE without IF must be refused'
	} else {
		assert err.msg().contains('ELSE at byte 0 has no IF')
	}
	if _ := new_bytecode_vm([]u8{}, []u8{}, [bc_eif], 65536, 12, 64) {
		assert false, 'an EIF without IF must be refused'
	} else {
		assert err.msg().contains('EIF at byte 0 has no IF')
	}
	if _ := new_bytecode_vm([]u8{}, []u8{}, [bc_npushb], 65536, 12, 64) {
		assert false, 'a truncated push count must be refused'
	} else {
		assert err.msg().contains('truncated push count')
	}
	pushb_len := bytecode_instr_len([bc_pushb1, 7], 0) or { panic(err) }
	npushb_len := bytecode_instr_len([bc_npushb, 3, 1, 2, 3], 0) or { panic(err) }
	pushw_len := bytecode_instr_len([bc_pushw1, 0, 1], 0) or { panic(err) }
	assert pushb_len == 2
	assert npushb_len == 5
	assert pushw_len == 3
}

const bytecode_test_font_dir = @VMODROOT + '/examples/assets/fonts'

fn bytecode_test_face_bytes() []u8 {
	path := '${bytecode_test_font_dir}/RobotoMono-Regular.ttf'
	assert os.is_file(path), 'missing bundled font ${path}'
	return os.read_bytes(path) or { panic(err) }
}

fn test_bytecode_outline_of_hinted_glyph() {
	face := new_face(bytecode_test_face_bytes())!
	gid := face.glyph_index(`B`)
	enabled := face.bytecode_outline(gid, 16.0, default_bytecode_options())!
	disabled := face.bytecode_outline(gid, 16.0, disabled_bytecode_options())!
	assert enabled.program_ran
	assert !disabled.program_ran
	assert enabled.ppem == 16
	assert enabled.xs.len == disabled.xs.len
	assert enabled.xs.len > 0
	mut moved := 0
	for i in 0 .. enabled.xs.len {
		if enabled.xs[i] != disabled.xs[i] || enabled.ys[i] != disabled.ys[i] {
			moved++
		}
	}
	assert moved > 0, 'hinting B must move at least one point'
	xmin, ymin, xmax, ymax := enabled.bounds()
	assert xmin <= xmax
	assert ymin <= ymax
	assert enabled.advance > 0
	// The disabled path still reports the rounded phantom metrics.
	assert disabled.advance > 0
	// The box helper answers a non-empty box for the same glyph.
	box := face.bytecode_hinted_box(gid, 16.0, default_bytecode_options())!
	assert box.width > 0
	assert box.height > 0
}

fn test_bytecode_outline_refusals() {
	face := new_face(bytecode_test_face_bytes())!
	gid := face.glyph_index(`B`)
	if _ := face.bytecode_outline(gid, 0.0, default_bytecode_options()) {
		assert false, 'a non-positive size must be refused'
	} else {
		assert err.msg().contains('non-positive size')
	}
	if _ := face.bytecode_outline(gid, 16.0, BytecodeOptions{ min_ppem: 20 }) {
		assert false, 'a size under MINPS must be refused'
	} else {
		assert err.msg().contains('MINPS')
	}
	if _ := face.bytecode_outline(gid, 16.0, BytecodeOptions{ max_ppem: 10 }) {
		assert false, 'a size over MAXPS must be refused'
	} else {
		assert err.msg().contains('MAXPS')
	}
	// A composite glyph has no single program this VM could run.
	composite := face.glyph_index(rune(0xe9))
	if composite == 0 {
		return
	}
	if _ := face.bytecode_outline(composite, 16.0, default_bytecode_options()) {
		assert false, 'a composite glyph must be refused'
	} else {
		assert err.msg().contains('composite')
	}
	// An empty outline has an empty box.
	empty := BytecodeOutline{}
	xmin, ymin, xmax, ymax := empty.bounds()
	assert xmin == 0 && ymin == 0 && xmax == 0 && ymax == 0
}
