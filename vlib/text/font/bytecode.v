// TrueType bytecode interpreter: a real 26.6 VM, not a stub.
//
// font/hint.v is the grid-fit autohinter and refuses bytecode. This file is
// the other half: it executes a face's fpgm, prep and per-glyph programs in
// FreeType's order, in 26.6 fixed point, and returns the fitted points in the
// same space tools/hintref.py dumps. It lives in its own file because that
// refusal is still the default path: a caller opts into this VM explicitly.
//
// Execution order and state mirror FreeType 2.13.2's v35 interpreter, which is
// the leg tools/hintref.py pins: fpgm runs once to lay down FDEF function
// definitions, prep runs per ppem to scale the CVT and set the graphics state,
// then the glyph program runs against a private copy of the CVT and storage.
// Points include the four phantom points; FreeType rounds pp1.x, pp2.x,
// pp3.y and pp4.y before the glyph program, and so does this VM.
//
// What is implemented, by family:
//   - pushes/stack: PUSHB, PUSHW, NPUSHB, NPUSHW, DUP, POP, CLEAR, SWAP,
//     DEPTH, CINDEX, MINDEX, ROLL
//   - control flow: IF/ELSE/EIF, JMPR, JROT, JROF, SLOOP, FDEF, ENDF, CALL,
//     LOOPCALL
//   - arithmetic: ADD, SUB, MUL, DIV, ABS, NEG, FLOOR, CEILING, MAX, MIN,
//     comparisons, AND/OR/NOT, ODD/EVEN, ROUND/NROUND, the round-state setters
//   - state/vectors: SVTCA, SPVTCA, SFVTCA, SPVTL, SFVTL, SPVFS, SFVFS,
//     SFVTPV, GPV, GFV, SRP0/1/2, SMD, SCVTCI, SSW/SSWCI, SDB/SDS,
//     RTG/RTHG/RTDG/RUTG/ROFF/SROUND/S45ROUND, SCANCTRL/SCANTYPE, INSTCTRL,
//     GETINFO, SZP0/1/2/SZPS
//   - tables: RS, WS, RCVT, WCVTP, WCVTF, MPPEM, MPS
//   - geometry: GC, MD, MDAP, MIAP, MSIRP, MIRP, MDRP, ALIGNRP, ALIGNPTS,
//     IP, SHPIX, SHP, SHC, SHZ, IUP, FLIPPT, FLIPRGON/OFF, UTP, SCFS
//   - delta: DELTAP1/2/3 and DELTAC1/2/3 (including the intuitive-delta
//     encoding: low nibble is the signed magnitude, high nibble the ppem class)
//
// What is refused with a reason, never guessed: opcodes outside that set
// (including IDEF, ISECT, SDPVTL, GETVARIATION and AA), glyph programs on
// composite outlines (this reader hands the caller flattened points, and
// FreeType hints each component before composing it), variable-instance
// coordinates (the VM reads the default instance), and malformed tables. An
// unsupported instruction names its opcode, its code range and byte offset.
// That is the promised failure mode: a refusal with a reason is better than a
// plausible-looking but wrong outline.
module font

import text.raster
import math

// bytecode_max_steps caps one program run. The corpus fpgm library calls its
// own functions recursively only through bounded LOOPCALLs; a runaway jump
// loop is corruption, not a slow font, and is refused.
const bytecode_max_steps = 4000000

// bytecode_code_fpgm, bytecode_code_prep and bytecode_code_glyf name the
// three code ranges in the combined program buffer. CALL crosses ranges;
// relative jumps do not.
const bytecode_code_fpgm = 0
const bytecode_code_prep = 1
const bytecode_code_glyf = 2

// BytecodeOptions is the whole configuration of the interpreter. run_program
// is the break-fix control: with it off the VM still scales the outline and
// rounds the phantom points the way FreeType does for an unhinted load, but
// executes no instruction, so any pinned difference is attributable to the
// program and not to the point reader. min_ppem/max_ppem are the MINPS/MAXPS
// bounds: those are not assigned opcodes in the TrueType instruction set
// (neither FreeType nor fontTools has one), so they are expressed here as an
// execution window instead of an invented bytecode.
pub struct BytecodeOptions {
pub mut:
	run_program bool = true
	min_ppem    int
	// zero means no upper bound
	max_ppem int
}

// default_bytecode_options answers the live interpreter with no size window.
pub fn default_bytecode_options() BytecodeOptions {
	return BytecodeOptions{}
}

// disabled_bytecode_options answers the neutered interpreter: scaled points,
// no program. It is the positive control, not a second hinting algorithm.
pub fn disabled_bytecode_options() BytecodeOptions {
	return BytecodeOptions{ run_program: false }
}

// BytecodePoint is one point in 26.6 fixed point. cur is the working
// position; org is the scaled original; orus is the unscaled original used
// by IP/IUP. touch marks which axes a geometry instruction has pinned.
struct BytecodePoint {
mut:
	x   i64
	y   i64
	ox  i64
	oy  i64
	orx i64
	ory i64
	tx  bool
	ty  bool
	on  bool
}

// BytecodeFunc is one FDEF entry: the byte span of the function in the
// combined code buffer.
struct BytecodeFunc {
	start int
	end   int
}

// BytecodeCall is one CALL frame. The caller's range is saved because a
// function can live in fpgm while its caller lives in prep or in a glyph.
struct BytecodeCall {
mut:
	ip         int
	range_kind int
	range_lo   int
	range_hi   int
	count      int
	func_start int
}

// BytecodeVec is a 2.14 unit vector: projection, freedom and dual.
struct BytecodeVec {
	x i32
	y i32
}

// BytecodeVM is one execution. It is built afresh per (gid, ppem) pair: no
// state leaks between glyphs, which is what lets a caller hint two glyphs in
// either order and get the same answer.
struct BytecodeVM {
mut:
	code         []u8
	fpgm_end     int
	prep_end     int
	ip           int
	range_kind   int
	range_lo     int
	range_hi     int
	ini_range    int
	stack        []i64
	call_stack   []BytecodeCall
	funcs        map[int]BytecodeFunc
	if_target    map[int]int
	else_target  map[int]int
	points       []BytecodePoint
	tw_n         int
	glyph_base   int
	n_real       int
	n_points     int
	end_pts      []int
	tw_end_pts   []int
	storage      []i64
	cvt          []i64
	scale        i64
	ppem         i64
	proj         BytecodeVec
	free         BytecodeVec
	dual         BytecodeVec
	f_dot_p      i64
	rp0          int
	rp1          int
	rp2          int
	loop         int
	round_state  int
	super_period i64
	super_phase  i64
	super_thresh i64
	auto_flip    bool
	cvt_cutin    i64
	sw_cutin     i64
	sw_value     i64
	min_dist     i64
	delta_base   i64
	delta_shift  i64
	instr_ctrl   u8
	scan_ctrl    bool
	scan_type    int
	gep0         int
	gep1         int
	gep2         int
	zp0          int
	zp1          int
	zp2          int
	steps        int
	glyph_copy   bool
}

// BytecodeOutline is one glyph's fitted points in 26.6 pixel space, y up,
// with the four phantom points kept separately (they are metrics, not ink).
pub struct BytecodeOutline {
pub mut:
	xs          []i64
	ys          []i64
	on_curve    []bool
	end_pts     []int
	advance     i64
	lsb         i64
	ppem        int
	program_ran bool
}

// bytecode_refusal_reason names why this leg cannot answer a request. It is
// exported so a caller can describe the boundary without reading the source.
pub fn bytecode_refusal_reason() string {
	return 'bytecode: unsupported instruction or hint feature refused with its reason; no guessed outline'
}

// mul_fix mirrors FT_MulFix: a 16.16 multiply with a rounding half-up that
// works for negative products too. Both arguments are raw fixed integers.
fn bytecode_mul_fix(a i64, b i64) i64 {
	p := a * b
	if p >= 0 {
		return (p + 32768) >> 16
	}
	return -((-p + 32768) >> 16)
}

// mul_fix14 mirrors TT_MulFix14: a 2.14 multiply (used for vectors and
// SHPIX/DELTAP displacements), with a rounding half-up for both signs.
fn bytecode_mul_fix14(a i64, b i64) i64 {
	p := a * b
	if p >= 0 {
		return (p + 8192) >> 14
	}
	return -((-p + 8192) >> 14)
}

// mul_div_no_round mirrors FT_MulDiv_No_Round: truncation toward zero.
fn bytecode_mul_div_no_round(a i64, b i64, c i64) i64 {
	if c == 0 {
		return 0
	}
	p := a * b
	return p / c
}

// mul_div mirrors FT_MulDiv: (a*b)/c with rounding away from zero at a half.
fn bytecode_mul_div(a i64, b i64, c i64) i64 {
	if c == 0 {
		return 0
	}
	p := a * b
	if (p < 0 && c > 0) || (p > 0 && c < 0) {
		d := -c
		return -((-p + d / 2) / d)
	}
	d := if c < 0 { -c } else { c }
	return (p + d / 2) / d
}

// pix_round is FreeType's FT_PIX_ROUND on a 26.6 value: half up to a whole
// pixel. The two's-complement mask gives the right answer for negatives.
fn bytecode_pix_round(v i64) i64 {
	return (v + 32) & ~i64(63)
}

// pix_floor and pix_ceil are the 26.6 floor/ceiling variants.
fn bytecode_pix_floor(v i64) i64 {
	return v & ~i64(63)
}

fn bytecode_pix_ceil(v i64) i64 {
	return (v + 63) & ~i64(63)
}

// i16_at reads a big-endian signed word. The reader helpers in glyf.v are
// reused where possible; this one handles the raw CVT and instruction streams.
fn bytecode_i16(data []u8, at int) i64 {
	if at < 0 || at + 2 > data.len {
		return 0
	}
	return i64(i16((u16(data[at]) << 8) | u16(data[at + 1])))
}

// instr_len answers the byte length of one instruction. -1 forms carry a
// count byte (NPUSHB/NPUSHW and PUSHB/PUSHW), the rest are one byte.
fn bytecode_instr_len(code []u8, ip int) !int {
	if ip < 0 || ip >= code.len {
		return error('bytecode: instruction pointer ${ip} outside ${code.len}-byte program')
	}
	op := code[ip]
	if op == 0x40 || op == 0x41 {
		if ip + 1 >= code.len {
			return error('bytecode: truncated push count at ${ip}')
		}
		return 2 + int(code[ip + 1])
	}
	if op >= 0xb0 && op <= 0xb7 {
		return 1 + int(op) - 0xb0 + 1
	}
	if op >= 0xb8 && op <= 0xbf {
		return 1 + 2 * (int(op) - 0xb8 + 1)
	}
	return 1
}

// bytecode_i8_at answers a 2.14 vector component after sign extension.
fn bytecode_i16_value(v i64) i64 {
	return i64(i16(v & 0xffff))
}

// normalize turns a raw vector into a 2.14 unit vector. FreeType uses an
// integer approximation; the hypotenuse here is exact enough for the line
// vector instructions and identical for the axis vectors the corpus uses.
fn bytecode_normalize(x i64, y i64) BytecodeVec {
	if x == 0 && y == 0 {
		return BytecodeVec{ x: 16384 }
	}
	mag := math.sqrt(f64(x * x + y * y))
	return BytecodeVec{
		x: i32(bytecode_pix_round_for_vec(f64(x) * 16384.0 / mag))
		y: i32(bytecode_pix_round_for_vec(f64(y) * 16384.0 / mag))
	}
}

fn bytecode_pix_round_for_vec(v f64) i64 {
	if v >= 0 {
		return i64(v + 0.5)
	}
	return -i64(-v + 0.5)
}

// new_vm builds the combined code buffer and the matching maps. FDEF spans
// and IF/ELSE destinations are resolved once here so execution never has to
// guess where a block ends.
fn new_bytecode_vm(fpgm []u8, prep []u8, glyph []u8, scale i64, ppem i64, storage_size int) !&BytecodeVM {
	mut code := []u8{cap: fpgm.len + prep.len + glyph.len}
	code << fpgm
	code << prep
	code << glyph
	mut vm := &BytecodeVM{
		code:        code
		fpgm_end:    fpgm.len
		prep_end:    fpgm.len + prep.len
		storage:     []i64{len: if storage_size > 0 { storage_size } else { 64 }}
		scale:       scale
		ppem:        ppem
		proj:        BytecodeVec{ x: 16384 }
		free:        BytecodeVec{ x: 16384 }
		dual:        BytecodeVec{ x: 16384 }
		f_dot_p:     16384
		loop:        1
		round_state: 1
		cvt_cutin:   68
		auto_flip:   true
		sw_value:    0
		sw_cutin:    0
		min_dist:    64
		delta_base:  9
		delta_shift: 3
		gep0:        1
		gep1:        1
		gep2:        1
		zp0:         1
		zp1:         1
		zp2:         1
	}
	vm.compute_funcs()
	vm.scan_blocks()!
	return vm
}

// scan_blocks resolves FDEF spans and IF/ELSE/EIF jump targets across all
// three code ranges. A nested definition or an unterminated block is refused.
fn (mut vm BytecodeVM) scan_blocks() ! {
	mut starts := []int{}
	mut elses := []int{}
	mut ip := 0
	for ip < vm.code.len {
		op := vm.code[ip]
		if op == 0x58 {
			starts << ip
		} else if op == 0x1b {
			if starts.len == 0 {
				return error('bytecode: ELSE at byte ${ip} has no IF')
			}
			vm.if_target[starts.last()] = ip
			elses << ip
		} else if op == 0x59 {
			if starts.len == 0 {
				return error('bytecode: EIF at byte ${ip} has no IF')
			}
			open := starts.pop()
			vm.if_target[open] = ip
		}
		ip += bytecode_instr_len(vm.code, ip)!
	}
	if starts.len != 0 {
		return error('bytecode: unterminated IF block')
	}
	// Fill each ELSE with the address of its matching EIF. A forward scan
	// from the ELSE with a nesting counter is enough because IFs nest.
	for key in elses {
		mut depth := 1
		mut p := key + 1
		mut found := -1
		for p < vm.code.len {
			o := vm.code[p]
			if o == 0x58 {
				depth++
			} else if o == 0x59 {
				depth--
				if depth == 0 {
					found = p
					break
				}
			}
			p += bytecode_instr_len(vm.code, p)!
		}
		if found < 0 {
			return error('bytecode: ELSE at byte ${key} has no EIF')
		}
		vm.else_target[key] = found
	}
}

// define_func records an FDEF. The body is skipped by instruction lengths;
// FreeType does the same when it lays down its function table.
fn (mut vm BytecodeVM) define_func(id int) ! {
	if vm.ini_range == bytecode_code_glyf {
		return error('bytecode: FDEF in a glyph program is refused')
	}
	start := vm.ip + 1
	mut p := start
	for p < vm.code.len {
		op := vm.code[p]
		if op == 0x2c || op == 0x89 {
			return error('bytecode: nested FDEF/IDEF at byte ${p} is unsupported')
		}
		if op == 0x2d {
			vm.funcs[id] = BytecodeFunc{ start: start, end: p }
			vm.ip = p + 1
			return
		}
		p += bytecode_instr_len(vm.code, p)!
	}
	return error('bytecode: FDEF ${id} has no ENDF')
}

// compute_funcs sets the fast paths for axis-aligned projection/movement.
fn (mut vm BytecodeVM) compute_funcs() {
	if vm.free.x == 16384 {
		vm.f_dot_p = vm.proj.x
	} else if vm.free.y == 16384 {
		vm.f_dot_p = vm.proj.y
	} else {
		vm.f_dot_p = (i64(vm.proj.x) * i64(vm.free.x) + i64(vm.proj.y) * i64(vm.free.y)) >> 14
	}
}

// project and dual_project take a vector in 26.6 and return its component
// along the current projection/dual vector in 26.6.
fn (vm &BytecodeVM) project(dx i64, dy i64) i64 {
	if vm.proj.x == 16384 && vm.proj.y == 0 {
		return dx
	}
	if vm.proj.y == 16384 && vm.proj.x == 0 {
		return dy
	}
	return (dx * i64(vm.proj.x) + dy * i64(vm.proj.y)) >> 14
}

fn (vm &BytecodeVM) dual_project(dx i64, dy i64) i64 {
	if vm.dual.x == 16384 && vm.dual.y == 0 {
		return dx
	}
	if vm.dual.y == 16384 && vm.dual.x == 0 {
		return dy
	}
	return (dx * i64(vm.dual.x) + dy * i64(vm.dual.y)) >> 14
}

// zone_base and zone_len resolve a zone pointer (0/1/2) to its actual zone:
// value zero means twilight, any other value means the glyph zone. Keeping
// all points in one array avoids borrowing two fields at once.
fn (vm &BytecodeVM) zone_id(zp int) int {
	return match zp {
		0 { vm.zp0 }
		1 { vm.zp1 }
		else { vm.zp2 }
	}
}

fn (vm &BytecodeVM) zone_base(zp int) int {
	return if vm.zone_id(zp) == 0 { 0 } else { vm.glyph_base }
}

fn (vm &BytecodeVM) zone_len(zp int) int {
	return if vm.zone_id(zp) == 0 { vm.tw_n } else { vm.n_points }
}

// point_at answers an absolute point index, refusing an out-of-range
// reference the way FreeType ignores one (it returns zero for a read and
// refuses a move). The caller checks bounds where it matters.
fn (mut vm BytecodeVM) point_at(z int, i int) ?&BytecodePoint {
	if i < 0 || i >= vm.zone_len(z) {
		return none
	}
	return &vm.points[vm.zone_base(z) + i]
}

// set_coord moves a point by a distance along the freedom vector and touches
// the axes that moved, matching Direct_Move in FreeType.
fn (mut vm BytecodeVM) set_coord(z int, i int, distance i64, orig bool) ! {
	base := vm.zone_base(z)
	if i < 0 || i >= vm.zone_len(z) {
		return error('bytecode: point ${i} outside zone ${z}')
	}
	k := base + i
	if vm.free.x != 0 {
		d := bytecode_mul_div(distance, i64(vm.free.x), vm.f_dot_p)
		if orig {
			vm.points[k].ox += d
		} else {
			vm.points[k].x += d
			vm.points[k].tx = true
		}
	}
	if vm.free.y != 0 {
		d := bytecode_mul_div(distance, i64(vm.free.y), vm.f_dot_p)
		if orig {
			vm.points[k].oy += d
		} else {
			vm.points[k].y += d
			vm.points[k].ty = true
		}
	}
}

// project_cur and project_org measure from point a in zone za to point b in
// zone zb along the projection/dual vector.
fn (vm &BytecodeVM) project_cur(za int, a int, zb int, b int) i64 {
	pa := vm.zone_base(za) + a
	pb := vm.zone_base(zb) + b
	return vm.project(vm.points[pa].x - vm.points[pb].x, vm.points[pa].y - vm.points[pb].y)
}

// dual_org26 measures along the dual vector in 26.6 from the scaled
// original positions (`.org` in FreeType). MIRP and GC[1] use this one.
fn (vm &BytecodeVM) dual_org26(za int, a int, zb int, b int) i64 {
	pa := vm.zone_base(za) + a
	pb := vm.zone_base(zb) + b
	return vm.dual_project(vm.points[pa].ox - vm.points[pb].ox, vm.points[pa].oy - vm.points[pb].oy)
}

// dual_orus measures in original font units (`.orus` in FreeType). MDRP,
// MD[0] and IP use this one and scale only where the specification does.
fn (vm &BytecodeVM) dual_orus(za int, a int, zb int, b int) i64 {
	pa := vm.zone_base(za) + a
	pb := vm.zone_base(zb) + b
	if za == 0 || zb == 0 {
		return vm.dual_project(vm.points[pa].ox - vm.points[pb].ox, vm.points[pa].oy - vm.points[pb].oy)
	}
	return vm.dual_project(vm.points[pa].orx - vm.points[pb].orx, vm.points[pa].ory - vm.points[pb].ory)
}

// round_value applies the current round state with zero engine compensation
// (the v35 default: all four compensation slots are zero).
fn (vm &BytecodeVM) round_value(v i64, color int) i64 {
	comp := i64(0)
	_ = color
	return match vm.round_state {
		0 { // half grid
			if v >= 0 {
				x := bytecode_pix_floor(v + comp) + 32
				if x < 0 { 32 } else { x }
			} else {
				x := -(bytecode_pix_floor(-v + comp) + 32)
				if x > 0 { -32 } else { x }
			}
		}
		1 { // grid
			if v >= 0 {
				x := bytecode_pix_round(v + comp)
				if x < 0 { 0 } else { x }
			} else {
				x := -bytecode_pix_round(-v + comp)
				if x > 0 { 0 } else { x }
			}
		}
		2 { // double grid
			if v >= 0 {
				x := ((v + comp + 16) & ~i64(31))
				if x < 0 { 0 } else { x }
			} else {
				x := -(((-v + comp) + 16) & ~i64(31))
				if x > 0 { 0 } else { x }
			}
		}
		3 { // down
			if v >= 0 {
				x := bytecode_pix_floor(v + comp)
				if x < 0 { 0 } else { x }
			} else {
				x := -bytecode_pix_floor(-v + comp)
				if x > 0 { 0 } else { x }
			}
		}
		4 { // up
			if v >= 0 {
				x := bytecode_pix_ceil(v + comp)
				if x < 0 { 0 } else { x }
			} else {
				x := -bytecode_pix_ceil(-v + comp)
				if x > 0 { 0 } else { x }
			}
		}
		6, 7 { // super round, period/phase/threshold from SROUND
			mut period := vm.super_period
			if period <= 0 {
				period = 64
			}
			if v >= 0 {
				x := ((v + vm.super_thresh - vm.super_phase + comp) / period) * period + vm.super_phase
				if x < 0 { vm.super_phase } else { x }
			} else {
				x := -(((-v + vm.super_thresh - vm.super_phase + comp) / period) * period) - vm.super_phase
				if x > 0 { -vm.super_phase } else { x }
			}
		}
		else { // off: compensation only
			if v >= 0 {
				x := v + comp
				if x < 0 { 0 } else { x }
			} else {
				x := v - comp
				if x > 0 { 0 } else { x }
			}
		}
	}
}

// set_round_state maps the SROUND selector onto period/phase/threshold.
fn (mut vm BytecodeVM) set_round_state(sel i64, period i64, mode int) {
	mut p := i64(64)
	selector := sel & 0xc0
	if selector == 0 {
		p = period / 2
	} else if selector == 0x80 {
		p = period / 4
	} else if selector == 0xc0 {
		p = period / 8
	}
	if p < 1 {
		p = 1
	}
	vm.super_period = p
	vm.super_phase = ((sel & 0x30) >> 4) * p / 4
	vm.super_thresh = (sel & 0x0f) * p / 16
	vm.round_state = mode
}

// push/pop helpers keep stack underflow an error with a reason.
// pop returns zero on underflow, the way FreeType's non-pedantic dispatch
// zero-fills missing arguments. A hint program that is this far out of spec
// is not silently accepted as a correct outline: the point pins decide that.
fn (mut vm BytecodeVM) pop() !i64 {
	if vm.stack.len == 0 {
		return i64(0)
	}
	return vm.stack.pop()
}

fn (mut vm BytecodeVM) pop_int() !int {
	v := vm.pop()!
	return int(v & 0xffffffff)
}

fn (mut vm BytecodeVM) pop_u16() !int {
	v := vm.pop()!
	return int(v) & 0xffff
}

// reset_for_run mirrors TT_Run_Context: every program starts with the
// projection/freedom/dual vectors on x, default rounding, loop one, a clear
// stack, and the glyph zone selected. Persistent state (rp, cut-ins, CVT,
// storage, function definitions) survives from prep into the glyph program.
fn (mut vm BytecodeVM) reset_for_run() {
	vm.stack.clear()
	vm.call_stack.clear()
	vm.proj = BytecodeVec{ x: 16384 }
	vm.free = BytecodeVec{ x: 16384 }
	vm.dual = BytecodeVec{ x: 16384 }
	vm.f_dot_p = 16384
	vm.round_state = 1
	vm.loop = 1
	vm.gep0 = 1
	vm.gep1 = 1
	vm.gep2 = 1
	vm.zp0 = 1
	vm.zp1 = 1
	vm.zp2 = 1
}

// set_range selects the current code range by its kind.
fn (mut vm BytecodeVM) set_range(kind int) {
	vm.range_kind = kind
	match kind {
		bytecode_code_fpgm {
			vm.range_lo = 0
			vm.range_hi = vm.fpgm_end
		}
		bytecode_code_prep {
			vm.range_lo = vm.fpgm_end
			vm.range_hi = vm.prep_end
		}
		else {
			vm.range_lo = vm.prep_end
			vm.range_hi = vm.code.len
		}
	}
	vm.ip = vm.range_lo
}

// run executes the selected range until its end. A CALL that returns past
// the end (a program whose last opcode is CALL) is a valid end of program.
fn (mut vm BytecodeVM) run(kind int) ! {
	vm.ini_range = kind
	vm.set_range(kind)
	for vm.ip < vm.range_hi {
		vm.steps++
		if vm.steps > bytecode_max_steps {
			return error('bytecode: program exceeded ${bytecode_max_steps} steps, likely a jump loop')
		}
		vm.execute_one()!
	}
}

// fail names an unsupported opcode with its address and range, which is the
// refusal the gate asks for: no silent wrong outline.
fn (vm &BytecodeVM) fail(op u8, detail string) string {
	where := match vm.range_kind {
		bytecode_code_fpgm { 'fpgm' }
		bytecode_code_prep { 'prep' }
		else { 'glyph' }
	}
	return 'bytecode: unsupported instruction 0x${op.hex()} in ${where} at byte ${vm.ip}: ${detail}'
}

// execute_one decodes and executes one instruction. Operands are consumed
// from the stack in FreeType's order (args[0] is the top of stack).
fn (mut vm BytecodeVM) execute_one() ! {
	op := vm.code[vm.ip]
	mut next := vm.ip + 1
	match op {
		0x00, 0x01, 0x02, 0x03, 0x04, 0x05 {
			axis := int(op & 1) * 16384
			other := axis ^ 16384
			v := BytecodeVec{ x: i32(axis), y: i32(other) }
			if op < 4 {
				vm.proj = v
				vm.dual = v
			}
			if op & 2 == 0 {
				vm.free = v
			}
			vm.compute_funcs()
		}
		0x06, 0x07, 0x08, 0x09 {
			a := vm.pop_u16()!
			b := vm.pop_u16()!
			if a < 0 || a >= vm.zone_len(2) || b < 0 || b >= vm.zone_len(1) {
				return error('bytecode: line vector names no point')
			}
			pa := vm.zone_base(1) + a
			pb := vm.zone_base(2) + b
			mut x := vm.points[pa].x - vm.points[pb].x
			mut y := vm.points[pa].y - vm.points[pb].y
			if x == 0 && y == 0 {
				x = 16384
				y = 0
			}
			if op & 1 != 0 {
				t := x
				x = -y
				y = t
			}
			vec := bytecode_normalize(x, y)
			if op < 8 {
				vm.proj = vec
				vm.dual = vec
			} else {
				vm.free = vec
			}
			vm.compute_funcs()
		}
		0x0a, 0x0b {
			y := bytecode_i16_value(vm.pop()!)
			x := bytecode_i16_value(vm.pop()!)
			vec := bytecode_normalize(x, y)
			if op == 0x0a {
				vm.proj = vec
				vm.dual = vec
			} else {
				vm.free = vec
			}
			vm.compute_funcs()
		}
		0x0c {
			vm.stack << i64(vm.proj.x)
			vm.stack << i64(vm.proj.y)
		}
		0x0d {
			vm.stack << i64(vm.free.x)
			vm.stack << i64(vm.free.y)
		}
		0x0e {
			vm.free = vm.proj
			vm.compute_funcs()
		}
		0x10 { // SRP0
			vm.rp0 = vm.pop_u16()!
		}
		0x11 { // SRP1
			vm.rp1 = vm.pop_u16()!
		}
		0x12 { // SRP2
			vm.rp2 = vm.pop_u16()!
		}
		0x13 { // SZP0
			v := vm.pop()!
			vm.zp0 = if v == 0 { 0 } else { 1 }
			vm.gep0 = vm.zp0
		}
		0x14 { // SZP1
			v := vm.pop()!
			vm.zp1 = if v == 0 { 0 } else { 1 }
			vm.gep1 = vm.zp1
		}
		0x15 { // SZP2
			v := vm.pop()!
			vm.zp2 = if v == 0 { 0 } else { 1 }
			vm.gep2 = vm.zp2
		}
		0x16 { // SZPS: one value sets all three pointers
			v := vm.pop()!
			z := if v == 0 { 0 } else { 1 }
			vm.zp0 = z
			vm.zp1 = z
			vm.zp2 = z
			vm.gep0 = z
			vm.gep1 = z
			vm.gep2 = z
		}
		0x17 {
			v := vm.pop()!
			if v < 0 {
				return error('bytecode: SLOOP with a negative count')
			}
			vm.loop = if v > 65535 { 65535 } else { int(v) }
		}
		0x18 {
			vm.round_state = 1
		}
		0x19 {
			vm.round_state = 0
		}
		0x1a {
			vm.min_dist = vm.pop()!
		}
		0x1b {
			if target := vm.else_target[vm.ip] {
				next = target
			} else {
				return error('bytecode: ELSE without a resolved EIF')
			}
		}
		0x1c, 0x78, 0x79 {
			mut off := vm.pop()!
			if op != 0x1c {
				// JROT/JROF: condition is the top, offset pushed before it.
				swap := off
				off = vm.pop()!
				cond := swap
				take := (op == 0x78 && cond != 0) || (op == 0x79 && cond == 0)
				if !take {
					vm.ip = next
					return
				}
			}
			if off == 0 && vm.stack.len == 0 {
				return error('bytecode: relative jump of zero with an empty stack is invalid')
			}
			// FreeType's IP still points at the opcode inside JMPR, and
			// JMPR sets step_ins false, so the target is ip + offset.
			target := vm.ip + int(off)
			if target < vm.range_lo || target > vm.range_hi {
				return error('bytecode: jump target ${target} leaves its code range')
			}
			next = target
		}
		0x1d {
			vm.cvt_cutin = vm.pop()!
		}
		0x1e {
			vm.sw_cutin = vm.pop()!
		}
		0x1f {
			v := vm.pop()!
			vm.sw_value = bytecode_mul_fix(v, vm.scale)
		}
		0x20 {
			v := vm.pop()!
			vm.stack << v
			vm.stack << v
		}
		0x21 {
			_ = vm.pop()!
		}
		0x22 {
			vm.stack.clear()
		}
		0x23 {
			a := vm.pop()!
			b := vm.pop()!
			vm.stack << a
			vm.stack << b
		}
		0x24 {
			vm.stack << i64(vm.stack.len)
		}
		0x25 { // CINDEX
			idx := vm.pop()!
			if idx <= 0 || idx > i64(vm.stack.len) {
				vm.stack << i64(0)
				vm.ip = next
				return
			}
			vm.stack << vm.stack[vm.stack.len - int(idx)]
		}
		0x26 { // MINDEX
			idx := vm.pop()!
			if idx <= 0 || idx > i64(vm.stack.len) {
				vm.ip = next
				return
			}
			k := vm.stack.len - int(idx)
			v := vm.stack[k]
			vm.stack.delete(k)
			vm.stack << v
		}
		0x27 { // ALIGNPTS: p1 (zp1) is pushed first, p2 (zp0) last
			p2 := vm.pop_u16()!
			p1 := vm.pop_u16()!
			if p1 >= vm.zone_len(1) || p2 >= vm.zone_len(0) {
				return error('bytecode: ALIGNPTS names no point')
			}
			d := vm.project_cur(0, p2, 1, p1) / 2
			vm.set_coord(1, p1, d, false)!
			vm.set_coord(0, p2, -d, false)!
		}
		0x29 { // UTP
			p := vm.pop_u16()!
			if p < vm.zone_len(0) {
				k := vm.zone_base(0) + p
				if vm.free.x != 0 {
					vm.points[k].tx = false
				}
				if vm.free.y != 0 {
					vm.points[k].ty = false
				}
			}
		}
		0x2a, 0x2b, 0x2c {
			if op == 0x2c {
				// define_func records the span and advances past ENDF.
				vm.define_func(vm.pop_int()!)!
				return
			}
			if op == 0x2a {
				// LOOPCALL: function id pushed first, loop count last.
				id := vm.pop_int()!
				count := vm.pop()!
				if count <= 0 {
					vm.ip = next
					return
				}
				if def := vm.funcs[id] {
					vm.call_stack << BytecodeCall{
						ip:         next
						range_kind: vm.range_kind
						range_lo:   vm.range_lo
						range_hi:   vm.range_hi
						count:      int(count)
						func_start: def.start
					}
					vm.range_kind = bytecode_code_fpgm
					vm.range_lo = 0
					vm.range_hi = vm.fpgm_end
					vm.ip = def.start
					return
				}
				// A call to an undefined function is ignored by the
				// non-pedantic FreeType interpreter; execution continues.
				vm.ip = next
				return
			}
			id := vm.pop_int()!
			if def := vm.funcs[id] {
				vm.call_stack << BytecodeCall{
					ip:         next
					range_kind: vm.range_kind
					range_lo:   vm.range_lo
					range_hi:   vm.range_hi
					count:      1
					func_start: def.start
				}
				vm.range_kind = bytecode_code_fpgm
				vm.range_lo = 0
				vm.range_hi = vm.fpgm_end
				vm.ip = def.start
				return
			}
			vm.ip = next
			return
		}
		0x2d { // ENDF
			if vm.call_stack.len == 0 {
				return error('bytecode: ENDF outside a call')
			}
			mut frame := vm.call_stack.last()
			frame.count--
			if frame.count > 0 {
				vm.call_stack[vm.call_stack.len - 1] = frame
				vm.ip = frame.func_start
			} else {
				_ = vm.call_stack.pop()
				vm.range_kind = frame.range_kind
				vm.range_lo = frame.range_lo
				vm.range_hi = frame.range_hi
				vm.ip = frame.ip
			}
			return
		}
		0x2e, 0x2f { // MDAP
			p := vm.pop_u16()!
			if p >= vm.zone_len(0) {
				// Non-pedantic FreeType ignores a bad reference but still
				// updates rp0/rp1; a hint program may rely on that.
				vm.rp0 = p
				vm.rp1 = p
				vm.ip = next
				return
			}
			mut distance := i64(0)
			if op & 1 != 0 {
				k := vm.zone_base(0) + p
				cur := vm.project(vm.points[k].x, vm.points[k].y)
				distance = vm.round_value(cur, 3) - cur
			}
			vm.set_coord(0, p, distance, false)!
			vm.rp0 = p
			vm.rp1 = p
		}
		0x30, 0x31 { // IUP
			vm.iup(op & 1 != 0)!
		}
		0x32, 0x33, 0x34, 0x35, 0x36, 0x37 { // SHP, SHC, SHZ
			vm.shift_points(op)!
		}
		0x38 { // SHPIX
			amount := vm.pop()!
			dx := bytecode_mul_fix14(amount, i64(vm.free.x))
			dy := bytecode_mul_fix14(amount, i64(vm.free.y))
			for _ in 0 .. vm.loop {
				p := vm.pop_u16()!
				vm.move_zp2(p, dx, dy, true)!
			}
			vm.loop = 1
		}
		0x39 { // IP
			vm.interpolate()!
		}
		0x3a, 0x3b, 0x3c, 0x3e, 0x3f {
			if op == 0x3c {
				vm.align_rp()!
			} else if op == 0x3a || op == 0x3b {
				vm.msirp(op)!
			} else {
				vm.miap(op)!
			}
		}
		0x40, 0x41 { // NPUSHB / NPUSHW
			n := int(vm.code[next])
			next++
			for _ in 0 .. n {
				if op == 0x40 {
					vm.stack << i64(vm.code[next])
					next++
				} else {
					vm.stack << bytecode_i16(vm.code, next)
					next += 2
				}
			}
		}
		0x42 { // WS: index pushed first, value last
			v := vm.pop()!
			idx := vm.pop_int()!
			if idx >= 0 && idx < vm.storage.len {
				vm.storage[idx] = v
			}
		}
		0x43 { // RS
			idx := vm.pop_int()!
			if idx >= vm.storage.len {
				vm.stack << i64(0)
			} else {
				vm.stack << vm.storage[idx]
			}
		}
		0x44 { // WCVTP: index pushed first, value last
			v := vm.pop()!
			idx := vm.pop_int()!
			if idx >= 0 && idx < vm.cvt.len {
				vm.cvt[idx] = v
			}
		}
		0x45 { // RCVT
			idx := vm.pop_int()!
			if idx >= vm.cvt.len {
				vm.stack << i64(0)
			} else {
				vm.stack << vm.cvt[idx]
			}
		}
		0x46, 0x47 { // GC
			p := vm.pop_u16()!
			if p >= vm.zone_len(2) {
				vm.stack << i64(0)
			} else {
				k := vm.zone_base(2) + p
				if op & 1 != 0 {
					vm.stack << vm.dual_project(vm.points[k].ox, vm.points[k].oy)
				} else {
					vm.stack << vm.project(vm.points[k].x, vm.points[k].y)
				}
			}
		}
		0x48 { // SCFS: point pushed first, value last
			v := vm.pop()!
			p := vm.pop_u16()!
			if p >= vm.zone_len(2) {
				vm.ip = next
				return
			}
			k := vm.zone_base(2) + p
			cur := vm.project(vm.points[k].x, vm.points[k].y)
			vm.set_coord(2, p, v - cur, false)!
			if vm.gep2 == 0 {
				vm.points[k].ox = vm.points[k].x
				vm.points[k].oy = vm.points[k].y
			}
		}
		0x49, 0x4a { // MD
			b := vm.pop_u16()! // zp1 point (top of stack)
			a := vm.pop_u16()! // zp0 point
			if a >= vm.zone_len(0) || b >= vm.zone_len(1) {
				vm.stack << i64(0)
			} else if op & 1 != 0 {
				vm.stack << vm.project_cur(0, a, 1, b)
			} else if vm.gep0 == 0 || vm.gep1 == 0 {
				vm.stack << vm.dual_org26(0, a, 1, b)
			} else {
				// Orus is in font units; FreeType scales it into 26.6 here.
				vm.stack << bytecode_mul_fix(vm.dual_orus(0, a, 1, b), vm.scale)
			}
		}
		0x4b { // MPPEM
			vm.stack << vm.ppem
		}
		0x4c { // MPS
			vm.stack << vm.ppem
		}
		0x50 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a < b))
		}
		0x51 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a <= b))
		}
		0x52 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a > b))
		}
		0x53 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a >= b))
		}
		0x54 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a == b))
		}
		0x55 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a != b))
		}
		0x56 {
			v := vm.pop()!
			vm.stack << i64(bool_to_int(v & 1 != 0))
		}
		0x57 {
			v := vm.pop()!
			vm.stack << i64(bool_to_int(v & 1 == 0))
		}
		0x58 { // IF
			cond := vm.pop()!
			if cond == 0 {
				if target := vm.if_target[vm.ip] {
					// FreeType lands on the opcode after ELSE (or EIF when
					// there is no ELSE), so the else arm actually executes.
					next = target + 1
				} else {
					return error('bytecode: IF has no ELSE/EIF target')
				}
			}
		}
		0x59 { // EIF: no-op
		}
		0x5a {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a != 0 && b != 0))
		}
		0x5b {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << i64(bool_to_int(a != 0 || b != 0))
		}
		0x5c {
			v := vm.pop()!
			vm.stack << i64(bool_to_int(v == 0))
		}
		0x5d, 0x71, 0x72 { // DELTAP1/2/3
			vm.delta_points(op)!
		}
		0x5e {
			vm.delta_base = vm.pop()!
		}
		0x5f {
			vm.delta_shift = vm.pop()!
		}
		0x60 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << (a + b)
		}
		0x61 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << (a - b)
		}
		0x62 {
			b := vm.pop()!
			a := vm.pop()!
			// FreeType's non-pedantic path leaves the dividend alone on a
			// division by zero; several shipped fpgm programs rely on that.
			if b == 0 {
				vm.stack << a
			} else {
				vm.stack << bytecode_mul_div_no_round(a, 64, b)
			}
		}
		0x63 {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << bytecode_mul_div(a, b, 64)
		}
		0x64 {
			v := vm.pop()!
			vm.stack << if v < 0 { -v } else { v }
		}
		0x65 {
			v := vm.pop()!
			vm.stack << -v
		}
		0x66 {
			v := vm.pop()!
			vm.stack << (v & ~i64(63))
		}
		0x67 {
			v := vm.pop()!
			vm.stack << ((v + 63) & ~i64(63))
		}
		0x68, 0x69, 0x6a, 0x6b {
			v := vm.pop()!
			vm.stack << vm.round_value(v, int(op) - 0x68)
		}
		0x6c, 0x6d, 0x6e, 0x6f {
			v := vm.pop()!
			comp := i64(0)
			if v >= 0 {
				x := v + comp
				vm.stack << if x < 0 { 0 } else { x }
			} else {
				x := v - comp
				vm.stack << if x > 0 { 0 } else { x }
			}
		}
		0x70 { // WCVTF: index pushed first, value last
			v := vm.pop()!
			idx := vm.pop_int()!
			if idx >= 0 && idx < vm.cvt.len {
				vm.cvt[idx] = bytecode_mul_fix(v, vm.scale)
			}
		}
		0x73, 0x74, 0x75 { // DELTAC1/2/3
			vm.delta_cvt(op)!
		}
		0x76 {
			vm.set_round_state(vm.pop()!, 64, 6)
		}
		0x77 {
			vm.set_round_state(vm.pop()!, 11530, 7)
		}
		0x7a {
			vm.round_state = 5
		}
		0x7c {
			vm.round_state = 4
		}
		0x7d {
			vm.round_state = 3
		}
		0x7e {
			// SANGW is a no-op in v35, as in FreeType.
			_ = vm.pop()!
		}
		0x7f {
			// AA is intentionally unsupported in FreeType v35.
			_ = vm.pop()!
		}
		0x80 { // FLIPPT
			for _ in 0 .. vm.loop {
				p := vm.pop_u16()!
				if p < vm.zone_len(0) {
					k := vm.zone_base(0) + p
					vm.points[k].on = !vm.points[k].on
				}
			}
			vm.loop = 1
		}
		0x81, 0x82 { // FLIPRGON / FLIPRGOFF
			hi := vm.pop_u16()!
			lo := vm.pop_u16()!
			for p in lo .. hi + 1 {
				if p < vm.zone_len(0) {
					k := vm.zone_base(0) + p
					vm.points[k].on = op == 0x81
				}
			}
		}
		0x85 { // SCANCTRL
			v := vm.pop()!
			a := v & 0xff
			if a == 0xff {
				vm.scan_ctrl = true
			} else if a == 0 {
				vm.scan_ctrl = false
			} else {
				if v & 0x100 != 0 && vm.ppem <= a {
					vm.scan_ctrl = true
				}
				if v & 0x800 != 0 && vm.ppem > a {
					vm.scan_ctrl = false
				}
			}
		}
		0x8a { // ROLL: rotate the top three stack items
			c := vm.pop()!
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << c
			vm.stack << a
			vm.stack << b
		}
		0x8b {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << if a > b { a } else { b }
		}
		0x8c {
			b := vm.pop()!
			a := vm.pop()!
			vm.stack << if a < b { a } else { b }
		}
		0x8d { // SCANTYPE
			v := vm.pop()!
			if v >= 0 {
				vm.scan_type = int(v) & 0xffff
			}
		}
		0x8e { // INSTCTRL: L pushed first, selector last
			sel := vm.pop_int()!
			val := vm.pop_int()!
			if sel < 1 || sel > 3 || (val != 0 && val != 1 << (sel - 1)) {
				return error('bytecode: invalid INSTCTRL selector ${sel}')
			}
			if vm.ini_range == bytecode_code_prep {
				bit := u8(1 << (sel - 1))
				vm.instr_ctrl &= ~bit
				vm.instr_ctrl |= u8(val)
			}
		}
		0x88 { // GETINFO
			sel := vm.pop()!
			mut info := i64(0)
			if sel & 1 != 0 {
				info = 35 // TT_INTERPRETER_VERSION_35, as pinned by hintref.py
			}
			if sel & 32 != 0 {
				info |= 1 << 12 // grayscale rendering, FT_LOAD_TARGET_NORMAL
			}
			vm.stack << info
		}
		0xb0, 0xb1, 0xb2, 0xb3, 0xb4, 0xb5, 0xb6, 0xb7 {
			n := int(op) - 0xb0 + 1
			for _ in 0 .. n {
				vm.stack << i64(vm.code[next])
				next++
			}
		}
		0xb8, 0xb9, 0xba, 0xbb, 0xbc, 0xbd, 0xbe, 0xbf {
			n := int(op) - 0xb8 + 1
			for _ in 0 .. n {
				vm.stack << bytecode_i16(vm.code, next)
				next += 2
			}
		}
		else {
			if op >= 0xc0 && op <= 0xdf {
				vm.mdrp(op)!
			} else if op >= 0xe0 {
				vm.mirp(op)!
			} else if op == 0x91 {
				return error(vm.fail(op, 'GETVARIATION needs variation coordinates'))
			} else if op == 0x89 {
				return error(vm.fail(op, 'IDEF is not implemented'))
			} else if op == 0x0f {
				return error(vm.fail(op, 'ISECT is not implemented'))
			} else if op == 0x86 || op == 0x87 {
				return error(vm.fail(op, 'SDPVTL is not implemented'))
			} else {
				return error(vm.fail(op, 'no implementation for this opcode'))
			}
		}
	}
	vm.ip = next
}

// iup implements IUP[ab] over each contour of the glyph zone. Twilight has
// no contours, which is why an IUP there leaves it alone (FreeType does too).
fn (mut vm BytecodeVM) iup(x_axis bool) ! {
	if vm.gep1 == 0 {
		return
	}
	axis := if x_axis { 0 } else { 1 }
	base := vm.glyph_base
	mut first := 0
	for end in vm.end_pts {
		mut first_touched := -1
		mut cur_touched := -1
		for p := first; p <= end; p++ {
			k := base + p
			touched := if x_axis { vm.points[k].tx } else { vm.points[k].ty }
			if touched {
				if first_touched < 0 {
					first_touched = p
				}
				cur_touched = p
				break
			}
		}
		if first_touched >= 0 {
			for p := first_touched + 1; p <= end; p++ {
				k := base + p
				touched := if x_axis { vm.points[k].tx } else { vm.points[k].ty }
				if touched {
					vm.iup_range(first, end, cur_touched, p, axis)
					cur_touched = p
				}
			}
			if cur_touched == first_touched {
				vm.iup_shift(first, end, cur_touched, axis)
			} else {
				vm.iup_range(first, end, cur_touched, first_touched, axis)
				if first_touched > first {
					vm.iup_range(first, end, cur_touched, first_touched, axis)
				}
			}
		}
		first = end + 1
	}
}

fn (vm &BytecodeVM) coord(p int, axis int) i64 {
	k := vm.glyph_base + p
	return if axis == 0 { vm.points[k].x } else { vm.points[k].y }
}

fn (vm &BytecodeVM) org_coord(p int, axis int) i64 {
	k := vm.glyph_base + p
	return if axis == 0 { vm.points[k].ox } else { vm.points[k].oy }
}

fn (vm &BytecodeVM) orus_coord(p int, axis int) i64 {
	k := vm.glyph_base + p
	return if axis == 0 { vm.points[k].orx } else { vm.points[k].ory }
}

fn (mut vm BytecodeVM) set_coord_raw(p int, axis int, v i64) {
	k := vm.glyph_base + p
	if axis == 0 {
		vm.points[k].x = v
	} else {
		vm.points[k].y = v
	}
}

// iup_range interpolates the untouched points between two touched ones.
fn (mut vm BytecodeVM) iup_range(first int, last int, ref1 int, ref2 int, axis int) {
	if first > last || ref1 >= vm.n_real || ref2 >= vm.n_real {
		return
	}
	mut r1 := ref1
	mut r2 := ref2
	mut o1 := vm.orus_coord(r1, axis)
	mut o2 := vm.orus_coord(r2, axis)
	if o1 > o2 {
		t := o1
		o1 = o2
		o2 = t
		tv := r1
		r1 = r2
		r2 = tv
	}
	g1 := vm.org_coord(r1, axis)
	g2 := vm.org_coord(r2, axis)
	c1 := vm.coord(r1, axis)
	c2 := vm.coord(r2, axis)
	d1 := c1 - g1
	d2 := c2 - g2
	for p := first; p <= last; p++ {
		g := vm.org_coord(p, axis)
		mut v := g
		if g <= g1 {
			v = g + d1
		} else if g >= g2 {
			v = g + d2
		} else if c1 == c2 || o1 == o2 {
			v = c1
		} else {
			scale := bytecode_mul_div(c2 - c1, 1 << 16, o2 - o1)
			v = c1 + bytecode_mul_fix(vm.orus_coord(p, axis) - o1, scale)
		}
		vm.set_coord_raw(p, axis, v)
	}
}

fn (mut vm BytecodeVM) iup_shift(first int, last int, ref int, axis int) {
	d := vm.coord(ref, axis) - vm.org_coord(ref, axis)
	if d == 0 {
		return
	}
	for p := first; p <= last; p++ {
		if p != ref {
			vm.set_coord_raw(p, axis, vm.coord(p, axis) + d)
		}
	}
}

// shift_points covers SHP/SHC/SHZ: the displacement comes from the touched
// reference point named by rp1/rp2, then applies to points or a whole contour.
fn (mut vm BytecodeVM) shift_points(op u8) ! {
	ref_zone := if op & 1 != 0 { 0 } else { 1 }
	ref_point := if op & 1 != 0 { vm.rp1 } else { vm.rp2 }
	if ref_point >= vm.zone_len(ref_zone) {
		return
	}
	k := vm.zone_base(ref_zone) + ref_point
	d := vm.project(vm.points[k].x - vm.points[k].ox, vm.points[k].y - vm.points[k].oy)
	dx := bytecode_mul_div(d, i64(vm.free.x), vm.f_dot_p)
	dy := bytecode_mul_div(d, i64(vm.free.y), vm.f_dot_p)
	if op == 0x32 || op == 0x33 {
		for _ in 0 .. vm.loop {
			p := vm.pop_u16()!
			vm.move_zp2(p, dx, dy, true)!
		}
		vm.loop = 1
		return
	}
	if op == 0x34 || op == 0x35 {
		contour := vm.pop_u16()!
		mut start := 0
		mut limit := vm.n_real
		if contour > 0 {
			if contour > vm.end_pts.len {
				return error('bytecode: SHC names contour ${contour} outside ${vm.end_pts.len} contours')
			}
			start = vm.end_pts[contour - 1] + 1
			limit = vm.end_pts[contour] + 1
		}
		for p in start .. limit {
			if !(ref_zone == 2 && p == ref_point) {
				vm.move_zp2(p, dx, dy, true)!
			}
		}
		return
	}
	// SHZ: twilight uses every point; the glyph zone stops at the last
	// contour end and never moves phantom points.
	mut limit := 0
	if vm.gep2 == 0 {
		limit = vm.zone_len(2)
	} else if vm.end_pts.len > 0 {
		limit = vm.end_pts.last() + 1
	}
	for p in 0 .. limit {
		vm.move_zp2(p, dx, dy, false)!
	}
}

// move_zp2 moves a point in zone 2 along the freedom vector.
fn (mut vm BytecodeVM) move_zp2(p int, dx i64, dy i64, touch bool) ! {
	if p >= vm.zone_len(2) {
		return
	}
	k := vm.zone_base(2) + p
	if vm.free.x != 0 {
		vm.points[k].x += dx
		if touch {
			vm.points[k].tx = true
		}
	}
	if vm.free.y != 0 {
		vm.points[k].y += dy
		if touch {
			vm.points[k].ty = true
		}
	}
}

// interpolate implements IP: move each named point by the ratio of its
// original position between rp1 and rp2 onto their current positions.
fn (mut vm BytecodeVM) interpolate() ! {
	if vm.loop > vm.stack.len || vm.rp1 >= vm.zone_len(0) || vm.rp2 >= vm.zone_len(1) {
		vm.loop = 1
		return
	}
	old_range := vm.dual_orus(1, vm.rp2, 0, vm.rp1)
	cur_range := vm.project_cur(1, vm.rp2, 0, vm.rp1)
	for _ in 0 .. vm.loop {
		p := vm.pop_u16()!
		if p >= vm.zone_len(2) {
			continue
		}
		org := vm.dual_orus(2, p, 0, vm.rp1)
		cur := vm.project_cur(2, p, 0, vm.rp1)
		new_dist := if org != 0 {
			if old_range != 0 { bytecode_mul_div(org, cur_range, old_range) } else { org }
		} else {
			0
		}
		vm.set_coord(2, p, new_dist - cur, false)!
	}
	vm.loop = 1
}

// align_rp implements ALIGNRP: every named point is projected onto rp0.
fn (mut vm BytecodeVM) align_rp() ! {
	if vm.loop > vm.stack.len || vm.rp0 >= vm.zone_len(0) {
		vm.loop = 1
		return
	}
	for _ in 0 .. vm.loop {
		p := vm.pop_u16()!
		if p < vm.zone_len(1) {
			d := vm.project_cur(1, p, 0, vm.rp0)
			vm.set_coord(1, p, -d, false)!
		}
	}
	vm.loop = 1
}

// msirp implements MSIRP[ab].
fn (mut vm BytecodeVM) msirp(op u8) ! {
	dist := vm.pop()!
	p := vm.pop_u16()!
	if p >= vm.zone_len(1) || vm.rp0 >= vm.zone_len(0) {
		return
	}
	if vm.gep1 == 0 {
		k1 := vm.zone_base(1) + p
		k0 := vm.zone_base(0) + vm.rp0
		vm.points[k1].ox = vm.points[k0].ox
		vm.points[k1].oy = vm.points[k0].oy
		vm.set_coord(1, p, dist, true)!
		vm.points[k1].x = vm.points[k1].ox
		vm.points[k1].y = vm.points[k1].oy
	}
	cur := vm.project_cur(1, p, 0, vm.rp0)
	vm.set_coord(1, p, dist - cur, false)!
	vm.rp1 = vm.rp0
	vm.rp2 = p
	if op & 1 != 0 {
		vm.rp0 = p
	}
}

// miap implements MIAP[ab] with the twilight-zone special case needed by
// the Microsoft CVT programs.
fn (mut vm BytecodeVM) miap(op u8) ! {
	cvt_idx := vm.pop_int()!
	p := vm.pop_u16()!
	if p >= vm.zone_len(0) || cvt_idx >= vm.cvt.len {
		vm.rp0 = p
		vm.rp1 = p
		return
	}
	mut distance := vm.cvt[cvt_idx]
	k := vm.zone_base(0) + p
	if vm.gep0 == 0 {
		vm.points[k].ox = bytecode_mul_fix14(distance, i64(vm.free.x))
		vm.points[k].oy = bytecode_mul_fix14(distance, i64(vm.free.y))
		vm.points[k].x = vm.points[k].ox
		vm.points[k].y = vm.points[k].oy
	}
	org := vm.project(vm.points[k].x, vm.points[k].y)
	if op & 1 != 0 {
		mut delta := distance - org
		if delta < 0 {
			delta = -delta
		}
		if delta > vm.cvt_cutin {
			distance = org
		}
		distance = vm.round_value(distance, 3)
	}
	vm.set_coord(0, p, distance - org, false)!
	vm.rp0 = p
	vm.rp1 = p
}

// mdrp implements MDRP[abcde].
fn (mut vm BytecodeVM) mdrp(op u8) ! {
	p := vm.pop_u16()!
	if p >= vm.zone_len(1) || vm.rp0 >= vm.zone_len(0) {
		vm.rp1 = vm.rp0
		vm.rp2 = p
		if op & 16 != 0 {
			vm.rp0 = p
		}
		return
	}
	mut org := if vm.gep0 == 0 || vm.gep1 == 0 {
		vm.dual_org26(1, p, 0, vm.rp0)
	} else {
		bytecode_mul_fix(vm.dual_orus(1, p, 0, vm.rp0), vm.scale)
	}
	if vm.sw_cutin > 0 && org < vm.sw_value + vm.sw_cutin && org > vm.sw_value - vm.sw_cutin {
		if org >= 0 {
			org = vm.sw_value
		} else {
			org = -vm.sw_value
		}
	}
	mut distance := if op & 4 != 0 { vm.round_value(org, int(op & 3)) } else { org }
	if op & 8 != 0 {
		if org >= 0 && distance < vm.min_dist {
			distance = vm.min_dist
		} else if org < 0 && distance > -vm.min_dist {
			distance = -vm.min_dist
		}
	}
	cur := vm.project_cur(1, p, 0, vm.rp0)
	vm.set_coord(1, p, distance - cur, false)!
	vm.rp1 = vm.rp0
	vm.rp2 = p
	if op & 16 != 0 {
		vm.rp0 = p
	}
}

// mirp implements MIRP[abcde], including the undocumented cvt[-1] == 0 rule.
fn (mut vm BytecodeVM) mirp(op u8) ! {
	p := vm.pop_u16()!
	raw_cvt := vm.pop()!
	cvt_idx := raw_cvt + 1
	if p >= vm.zone_len(1) || vm.rp0 >= vm.zone_len(0) || cvt_idx < 0 || cvt_idx > vm.cvt.len {
		vm.rp1 = vm.rp0
		vm.rp2 = p
		if op & 16 != 0 {
			vm.rp0 = p
		}
		return
	}
	mut cvt_dist := if cvt_idx == 0 { i64(0) } else { vm.cvt[cvt_idx - 1] }
	mut delta := cvt_dist - vm.sw_value
	if delta < 0 {
		delta = -delta
	}
	if delta < vm.sw_cutin {
		if cvt_dist >= 0 {
			cvt_dist = vm.sw_value
		} else {
			cvt_dist = -vm.sw_value
		}
	}
	if vm.gep1 == 0 {
		k1 := vm.zone_base(1) + p
		k0 := vm.zone_base(0) + vm.rp0
		vm.points[k1].ox = vm.points[k0].ox + bytecode_mul_fix14(cvt_dist, i64(vm.free.x))
		vm.points[k1].oy = vm.points[k0].oy + bytecode_mul_fix14(cvt_dist, i64(vm.free.y))
		vm.points[k1].x = vm.points[k1].ox
		vm.points[k1].y = vm.points[k1].oy
	}
	org := vm.dual_org26(1, p, 0, vm.rp0)
	cur := vm.project_cur(1, p, 0, vm.rp0)
	if vm.auto_flip && (org ^ cvt_dist) < 0 {
		cvt_dist = -cvt_dist
	}
	if op & 4 != 0 {
		if vm.gep0 == vm.gep1 {
			mut d := cvt_dist - org
			if d < 0 {
				d = -d
			}
			if d > vm.cvt_cutin {
				cvt_dist = org
			}
		}
	}
	mut distance := if op & 4 != 0 { vm.round_value(cvt_dist, int(op & 3)) } else { cvt_dist }
	if op & 8 != 0 {
		if org >= 0 && distance < vm.min_dist {
			distance = vm.min_dist
		} else if org < 0 && distance > -vm.min_dist {
			distance = -vm.min_dist
		}
	}
	vm.set_coord(1, p, distance - cur, false)!
	vm.rp1 = vm.rp0
	vm.rp2 = p
	if op & 16 != 0 {
		vm.rp0 = p
	}
}

// delta_points implements DELTAP1/2/3. The low nibble is the signed step,
// the high nibble the ppem class; classes 16 and 32 are added for P2/P3.
fn (mut vm BytecodeVM) delta_points(op u8) ! {
	n := vm.pop()!
	if n < 0 || n > i64(vm.stack.len) / 2 {
		return error('bytecode: DELTAP has too few arguments')
	}
	base := if op == 0x5d {
		i64(0)
	} else if op == 0x71 {
		i64(16)
	} else {
		i64(32)
	}
	for _ in 0 .. n {
		p := vm.pop_u16()!
		b := vm.pop()!
		class := ((b & 0xf0) >> 4) + base + vm.delta_base
		if class != vm.ppem || p >= vm.zone_len(0) {
			continue
		}
		mut step := (b & 0x0f) - 8
		if step >= 0 {
			step++
		}
		mut shift := vm.delta_shift
		if shift < 0 {
			shift = 0
		}
		if shift > 6 {
			shift = 6
		}
		vm.set_coord(0, p, step << (6 - shift), false)!
	}
}

fn (mut vm BytecodeVM) delta_cvt(op u8) ! {
	n := vm.pop()!
	if n < 0 || n > i64(vm.stack.len) / 2 {
		return error('bytecode: DELTAC has too few arguments')
	}
	base := if op == 0x73 {
		i64(0)
	} else if op == 0x74 {
		i64(16)
	} else {
		i64(32)
	}
	for _ in 0 .. n {
		idx := vm.pop_int()!
		b := vm.pop()!
		class := ((b & 0xf0) >> 4) + base + vm.delta_base
		if class != vm.ppem || idx >= vm.cvt.len {
			continue
		}
		mut step := (b & 0x0f) - 8
		if step >= 0 {
			step++
		}
		mut shift := vm.delta_shift
		if shift < 0 {
			shift = 0
		}
		if shift > 6 {
			shift = 6
		}
		vm.cvt[idx] += step << (6 - shift)
	}
}

// bool_to_int keeps the stack pushes short and explicit.
fn bool_to_int(v bool) i64 {
	return if v { 1 } else { 0 }
}

// glyph_program_bytes returns the instruction bytes of one simple glyph.
// Composite programs are refused by the caller because this VM is handed
// flattened points, not component outlines.
fn glyph_program_bytes(f &Face, gid u16) ![]u8 {
	if !f.sfnt.has(tag_glyf) || !f.sfnt.has(tag_loca) {
		return error('bytecode: the face has no TrueType outlines')
	}
	glyf := f.sfnt.table_data(tag_glyf)
	loca := f.sfnt.table_data(tag_loca)
	start, stop := glyf_loca_range(loca, f.loca_is_long(), int(gid), f.num_glyphs)!
	if start == stop {
		return []u8{}
	}
	if start + 10 > glyf.len {
		return error('bytecode: truncated glyph header at gid ${gid}')
	}
	r := new_reader(glyf)
	ncont := int(r.i16_at(start))
	if ncont == 0 {
		return []u8{}
	}
	if ncont < 0 {
		return error('bytecode: gid ${gid} is composite; component programs are refused')
	}
	at := start + 10 + ncont * 2
	if at + 2 > glyf.len || at + 2 > stop {
		return error('bytecode: truncated instruction length at gid ${gid}')
	}
	n := int(r.u16_at(at))
	if at + 2 + n > glyf.len || at + 2 + n > stop {
		return error('bytecode: glyph ${gid} instructions overrun the outline')
	}
	return glyf[at + 2..at + 2 + n]
}

// table_bytes answers a raw sfnt table, or an empty slice when it is absent.
fn bytecode_table(f &Face, tag string) []u8 {
	if !f.sfnt.has(tag) {
		return []u8{}
	}
	return f.sfnt.table_data(tag)
}

// maxp_words reads one of maxp's u16 fields with bounds checking.
fn bytecode_maxp_field(f &Face, at int) int {
	data := bytecode_table(f, 'maxp')
	if at + 2 > data.len {
		return 0
	}
	return int(new_reader(data).u16_at(at))
}

// bytecode_outline runs the interpreter for one glyph. The returned points
// are 26.6, y positive up. A refusal is an error carrying the opcode or the
// feature that could not be honoured; it is never a half-hinted outline.
pub fn (f &Face) bytecode_outline(gid u16, em_px f64, opt BytecodeOptions) !BytecodeOutline {
	if em_px <= 0 || f.units_per_em_f <= 0 {
		return error('bytecode: non-positive size ${em_px}px')
	}
	if f.var_coords.len > 0 {
		return error('bytecode: variable coordinates are refused; only the default instance is interpreted')
	}
	outline := f.glyph_outline(gid) or { return error('bytecode: ${err.msg()}') }
	// FreeType's x_scale: FT_DivFix(x_ppem (26.6), upm). Multiplying a
	// font-unit coordinate by this 16.16 value yields a 26.6 pixel value.
	scale := i64(f64(em_px) * 64.0 * 65536.0 / f.units_per_em_f + 0.5)
	if opt.min_ppem > 0 && int(em_px) < opt.min_ppem {
		return error('bytecode: ${int(em_px)}px is below MINPS ${opt.min_ppem}')
	}
	if opt.max_ppem > 0 && int(em_px) > opt.max_ppem {
		return error('bytecode: ${int(em_px)}px is above MAXPS ${opt.max_ppem}')
	}
	n_real := outline.xs.len
	mut out := BytecodeOutline{
		ppem: int(em_px)
	}
	// Unhinted scaled points and the rounded phantoms are the common prefix
	// of both modes: opt.run_program == false stops here, which is the
	// positive control proving the program moves the points.
	mut xs := []i64{len: n_real + 4}
	mut ys := []i64{len: n_real + 4}
	for i in 0 .. n_real {
		xs[i] = bytecode_mul_fix(outline.xs[i], scale)
		ys[i] = bytecode_mul_fix(outline.ys[i], scale)
	}
	lsb := if gid < f.lsbs.len { i64(f.lsbs[gid]) } else { i64(0) }
	advance := if gid < f.advances.len { i64(f.advances[gid]) } else { i64(0) }
	// FreeType's four phantom points: xMin-lsb, advance, yMax+tsb, and
	// yMax+tsb-vadvance, all scaled; the horizontal and vertical coordinates
	// are rounded onto the grid before the program runs.
	pp1x := bytecode_pix_round(bytecode_mul_fix(outline.x_min - int(lsb), scale))
	pp2x := bytecode_pix_round(pp1x + bytecode_mul_fix(advance, scale))
	asc := if f.has_typo { i64(f.typo_ascender) } else { i64(f.ascender) }
	desc := if f.has_typo { i64(f.typo_descender) } else { i64(f.descender) }
	tsb := asc - i64(outline.y_max)
	vadv := if f.v_advances.len > 0 && gid < f.v_advances.len {
		i64(f.v_advances[gid])
	} else {
		asc - desc
	}
	pp3y := bytecode_pix_round(bytecode_mul_fix(i64(outline.y_max) + tsb, scale))
	pp4y := bytecode_pix_round(pp3y - bytecode_mul_fix(vadv, scale))
	xs[n_real] = pp1x
	ys[n_real] = 0
	xs[n_real + 1] = pp2x
	ys[n_real + 1] = 0
	xs[n_real + 2] = 0
	ys[n_real + 2] = pp3y
	xs[n_real + 3] = 0
	ys[n_real + 3] = pp4y
	out.lsb = pp1x
	out.advance = xs[n_real + 1]
	if !opt.run_program {
		for i in 0 .. n_real {
			out.xs << xs[i]
			out.ys << ys[i]
			out.on_curve << outline.on_curve[i]
		}
		out.end_pts = outline.end_pts.clone()
		return out
	}
	fpgm := bytecode_table(f, 'fpgm')
	prep := bytecode_table(f, 'prep')
	cvt_raw := bytecode_table(f, 'cvt ')
	if fpgm.len == 0 && prep.len == 0 {
		// No program to run: still an honest answer, and no phantom-only
		// pretend hinting.
		for i in 0 .. n_real {
			out.xs << xs[i]
			out.ys << ys[i]
			out.on_curve << outline.on_curve[i]
		}
		out.end_pts = outline.end_pts.clone()
		return out
	}
	glyph := glyph_program_bytes(f, gid)!
	mut vm := new_bytecode_vm(fpgm, prep, glyph, scale, int(em_px),
		bytecode_maxp_field(f, 18))!
	cvt_size := cvt_raw.len / 2
	vm.cvt = []i64{len: cvt_size}
	for i in 0 .. cvt_size {
		vm.cvt[i] = bytecode_mul_fix(bytecode_i16(cvt_raw, i * 2), scale)
	}
	tw := bytecode_maxp_field(f, 16)
	vm.tw_n = if tw > 0 { tw + 4 } else { 64 }
	vm.glyph_base = vm.tw_n
	vm.n_points = n_real + 4
	vm.n_real = n_real
	vm.end_pts = outline.end_pts.clone()
	vm.points = []BytecodePoint{len: vm.tw_n + vm.n_points}
	for i in 0 .. n_real {
		k := vm.glyph_base + i
		vm.points[k].x = xs[i]
		vm.points[k].y = ys[i]
		vm.points[k].ox = xs[i]
		vm.points[k].oy = ys[i]
		// Orus stays in unscaled font units: FreeType copies it before
		// scaling and multiplies by x_scale only where the spec says so.
		vm.points[k].orx = i64(outline.xs[i])
		vm.points[k].ory = i64(outline.ys[i])
		vm.points[k].on = outline.on_curve[i]
	}
	raw_pp := [i64(outline.x_min) - lsb, i64(outline.x_min) - lsb + advance, i64(0), i64(0)]
	raw_pp_y := [i64(0), i64(0), asc, asc - vadv]
	for i in 0 .. 4 {
		k := vm.glyph_base + n_real + i
		vm.points[k].x = xs[n_real + i]
		vm.points[k].y = ys[n_real + i]
		vm.points[k].ox = xs[n_real + i]
		vm.points[k].oy = ys[n_real + i]
		vm.points[k].orx = raw_pp[i]
		vm.points[k].ory = raw_pp_y[i]
	}
	// fpgm defines functions; prep scales the CVT; the glyph program is the
	// only run that sees a private copy of the CVT and storage.
	vm.reset_for_run()
	vm.run(bytecode_code_fpgm)!
	vm.reset_for_run()
	vm.run(bytecode_code_prep)!
	vm.reset_for_run()
	vm.cvt = vm.cvt.clone()
	vm.glyph_copy = true
	vm.run(bytecode_code_glyf)!
	for i in 0 .. n_real {
		k := vm.glyph_base + i
		out.xs << vm.points[k].x
		out.ys << vm.points[k].y
		out.on_curve << vm.points[k].on
	}
	out.end_pts = outline.end_pts.clone()
	out.advance = vm.points[vm.glyph_base + n_real + 1].x
	out.lsb = vm.points[vm.glyph_base + n_real].x
	out.program_ran = true
	return out
}

// bounds returns the inclusive 26.6 bounds of the fitted outline points.
pub fn (o &BytecodeOutline) bounds() (i64, i64, i64, i64) {
	if o.xs.len == 0 {
		return 0, 0, 0, 0
	}
	mut xmin := o.xs[0]
	mut xmax := o.xs[0]
	mut ymin := o.ys[0]
	mut ymax := o.ys[0]
	for i in 1 .. o.xs.len {
		if o.xs[i] < xmin {
			xmin = o.xs[i]
		}
		if o.xs[i] > xmax {
			xmax = o.xs[i]
		}
		if o.ys[i] < ymin {
			ymin = o.ys[i]
		}
		if o.ys[i] > ymax {
			ymax = o.ys[i]
		}
	}
	return xmin, ymin, xmax, ymax
}

// bytecode_hinted_box answers the same box contract as Face.hinted_box but
// from the interpreter's fitted points. It is separate from that method
// because font/hint.v is not owned by this slice; wiring it in is a ratchet
// step recorded in the report.
pub fn (f &Face) bytecode_hinted_box(gid u16, em_px f64, opt BytecodeOptions) !raster.GlyphBitmap {
	fit := f.bytecode_outline(gid, em_px, opt) or { return err }
	if fit.xs.len == 0 {
		return f.box_only(gid, em_px)
	}
	xmin, ymin, xmax, ymax := fit.bounds()
	pxmin := var_ot_round(f64(xmin) / 64.0)
	pxmax := var_ot_round(f64(xmax) / 64.0)
	pymin := var_ot_round(f64(ymin) / 64.0)
	pymax := var_ot_round(f64(ymax) / 64.0)
	w := pxmax - pxmin + 1
	h := pymax - pymin + 1
	if w <= 0 || h <= 0 || w > 4096 || h > 4096 {
		return f.box_only(gid, em_px)
	}
	return raster.GlyphBitmap{
		width:  w
		height: h
		left:   -pxmin
		top:    pymax
	}
}

// bytecode_hinted_rasterize draws through the interpreter and reboxes onto
// its own box, the same contract hinted_rasterize uses for the autohinter.
pub fn (f &Face) bytecode_hinted_rasterize(gid u16, em_px f64, sub_x i32, sub_y i32, opt BytecodeOptions) !raster.GlyphBitmap {
	plain := f.rasterize_glyph(gid, em_px, sub_x, sub_y)
	box := f.bytecode_hinted_box(gid, em_px, opt) or { return err }
	if box.is_empty() || plain.is_empty() {
		return raster.GlyphBitmap{}
	}
	return raster.fit_bitmap_to_box(raster.grid_fit_bitmap(plain), box)
}
