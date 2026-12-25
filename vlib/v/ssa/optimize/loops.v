module optimize

import v.ssa

// Natural-loop optimizations. Analysis is rebuilt from the CFG + dominators on
// every iteration because creating a preheader or changing a phi changes both.
// Deliberately conservative scope:
//   - LICM hoists only speculatable, pure, non-memory, non-trapping instructions
//     into a fresh preheader, and only when the header has a single outside
//     predecessor (so the preheader dominates the entire loop body).
//   - IV strength reduction handles `iv = phi(init, iv + const_step)` and
//     replaces `iv * const_stride` uses whose users all live inside the loop.
//     Address arithmetic written as `(iv * elem_size)` followed by
//     `get_element_ptr` is covered by the multiply itself; GEPs taking `iv`
//     directly already use an induction variable and need no reduction.
//   - Constant-trip loop unrolling is skipped: proving a trip count and
//     rewriting exits/phis safely needs analysis beyond this minimal pass.

const max_loop_pass_iterations = 8

// LoopInfo describes one natural loop detected from a CFG back edge.
struct LoopInfo {
	func_id       int
	header        int
	latches       []int
	body          []int // loop blocks in reverse postorder
	body_set      map[int]bool
	outside_preds []int
}

// optimize_loops detects natural loops and conservatively applies LICM and
// induction-variable strength reduction. It returns true iff the module changed.
pub fn optimize_loops(mut m ssa.Module) bool {
	mut any_changed := false
	for _ in 0 .. max_loop_pass_iterations {
		rebuild_use_lists(mut m)
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		mut loops := collect_natural_loops(m, &cfg)
		if loops.len == 0 {
			break
		}
		def_blocks := build_def_blocks(m)
		// Inner loops first so invariant values and IVs of nested loops settle
		// before the enclosing loop is analyzed.
		loops.sort(a.body.len < b.body.len)
		if run_licm(mut m, loops, def_blocks) {
			any_changed = true
			continue
		}
		if run_iv_reduction(mut m, loops, def_blocks) {
			any_changed = true
			continue
		}
		break
	}
	if any_changed {
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)
	}
	return any_changed
}

// run_licm applies hoisting to the first loop with a hoistable instruction.
// At most one loop is changed per call so the caller can rebuild analysis.
fn run_licm(mut m ssa.Module, loops []LoopInfo, def_blocks []int) bool {
	for loop in loops {
		if hoist_loop_invariants(mut m, &loop, def_blocks) {
			return true
		}
	}
	return false
}

// run_iv_reduction applies strength reduction to the first eligible loop.
fn run_iv_reduction(mut m ssa.Module, loops []LoopInfo, def_blocks []int) bool {
	for loop in loops {
		if reduce_loop_iv(mut m, &loop, def_blocks) {
			return true
		}
	}
	return false
}

// collect_natural_loops finds back edges (latch -> header where header
// dominates latch) and builds the natural loop body for each header.
fn collect_natural_loops(m &ssa.Module, cfg &CfgData) []LoopInfo {
	mut loops := []LoopInfo{}
	for fi in 0 .. m.funcs.len {
		func := m.funcs[fi]
		if func.blocks.len == 0 {
			continue
		}
		rpo := function_rpo(m, fi, cfg)
		mut latches_by_header := map[int][]int{}
		for latch in func.blocks {
			if latch < 0 || latch >= m.blocks.len {
				continue
			}
			for succ in cfg.succs[latch] {
				if succ < 0 || succ >= m.blocks.len {
					continue
				}
				if dominates(m, func, succ, latch) {
					mut latches := latches_by_header[succ]
					latches << int(latch)
					latches_by_header[succ] = latches
				}
			}
		}
		for header, latches in latches_by_header {
			mut body_set := map[int]bool{}
			body_set[header] = true
			mut work := latches.clone()
			for work.len > 0 {
				b := work.pop()
				if b in body_set {
					continue
				}
				body_set[b] = true
				for pred in cfg.preds[b] {
					work << int(pred)
				}
			}
			mut body := []int{}
			for b in rpo {
				if b in body_set {
					body << b
				}
			}
			mut outside_preds := []int{}
			for pred in cfg.preds[header] {
				if pred !in body_set {
					outside_preds << int(pred)
				}
			}
			loops << LoopInfo{
				func_id:       fi
				header:        header
				latches:       latches
				body:          body
				body_set:      body_set
				outside_preds: outside_preds
			}
		}
	}
	return loops
}

// function_rpo computes a reverse postorder of a function's reachable blocks.
fn function_rpo(m &ssa.Module, fi int, cfg &CfgData) []int {
	blocks := m.funcs[fi].blocks
	if blocks.len == 0 {
		return []int{}
	}
	mut state := []u8{len: m.blocks.len}
	mut post := []int{}
	mut stack := []int{}
	mut next_succ := []int{}
	entry := int(blocks[0])
	state[entry] = 1
	stack << entry
	next_succ << 0
	for stack.len > 0 {
		top := stack.len - 1
		b := stack[top]
		succs := cfg.succs[b]
		if next_succ[top] < succs.len {
			s := int(succs[next_succ[top]])
			next_succ[top]++
			if s >= 0 && s < state.len && state[s] == 0 {
				state[s] = 1
				stack << s
				next_succ << 0
			}
			continue
		}
		post << b
		stack.delete_last()
		next_succ.delete_last()
	}
	mut order := []int{cap: blocks.len}
	for i := post.len - 1; i >= 0; i-- {
		order << post[i]
	}
	for b in blocks {
		if b >= 0 && b < state.len && state[b] == 0 {
			order << int(b)
		}
	}
	return order
}

// build_def_blocks maps every value with an instruction definition to its block.
fn build_def_blocks(m &ssa.Module) []int {
	mut def := []int{len: m.values.len, init: -1}
	for bi in 0 .. m.blocks.len {
		for val_id in m.blocks[bi].instrs {
			if val_id > 0 && val_id < def.len {
				def[val_id] = bi
			}
		}
	}
	return def
}

// is_always_available reports whether a value is defined outside instructions
// and therefore available wherever its defining scope dominates.
fn is_always_available(v ssa.Value) bool {
	return v.kind in [.constant, .argument, .global, .func_ref, .string_literal, .c_string_literal,
		.basic_block]
}

// is_pure_hoistable reports whether an opcode is speculatable and side-effect
// free. Trapping divisions, memory operations, calls, atomics, phis, and
// terminators are excluded.
fn is_pure_hoistable(op ssa.OpCode) bool {
	return op in [
		.add,
		.sub,
		.mul,
		.umulh,
		.fadd,
		.fsub,
		.fmul,
		.and_,
		.or_,
		.xor,
		.shl,
		.ashr,
		.lshr,
		.eq,
		.ne,
		.lt,
		.gt,
		.le,
		.ge,
		.ult,
		.ugt,
		.ule,
		.uge,
		.neg,
		.trunc,
		.sext,
		.zext,
		.fptoui,
		.fptosi,
		.uitofp,
		.sitofp,
		.bitcast,
		.select,
		.get_element_ptr,
		.extractvalue,
		.insertvalue,
		.struct_init,
		.inline_string_init,
	]
}

fn is_terminator_op(op ssa.OpCode) bool {
	return op in [.ret, .br, .jmp, .switch_, .unreachable]
}

// preheader_predecessor returns the single outside predecessor of the header
// when redirecting its incoming edge into a new preheader is safe, else -1.
fn preheader_predecessor(m &ssa.Module, loop &LoopInfo) int {
	if loop.outside_preds.len != 1 || loop.body.len == 0 {
		return -1
	}
	pre := loop.outside_preds[0]
	if pre < 0 || pre >= m.blocks.len || m.blocks[pre].parent != loop.func_id {
		return -1
	}
	if loop.header == m.funcs[loop.func_id].blocks[0] {
		return -1
	}
	blk := m.blocks[pre]
	if blk.instrs.len == 0 {
		return -1
	}
	term_id := blk.instrs.last()
	if term_id <= 0 || term_id >= m.values.len || m.values[term_id].kind != .instruction {
		return -1
	}
	term := m.instrs[m.values[term_id].index]
	mut edges := 0
	for oi, operand in term.operands {
		if term.is_successor_operand(oi) && int(operand) == loop.header {
			edges++
		}
	}
	if edges != 1 {
		return -1
	}
	return pre
}

// create_preheader inserts a new block between `pre` and `header`, redirecting
// the edge and the header's phi predecessor operand from `pre` to the block.
fn create_preheader(mut m ssa.Module, func_id int, header int, pre int) int {
	ph := m.add_block(func_id, 'loop_preheader_${header}')
	_ = m.add_instr(.jmp, ph, 0, [ssa.ValueID(header)])
	// Keep the preheader directly before the header in the function's layout.
	mut func := m.funcs[func_id]
	func.blocks.delete_last()
	mut insert_at := -1
	for i, b in func.blocks {
		if int(b) == header {
			insert_at = i
			break
		}
	}
	if insert_at < 0 {
		func.blocks << ssa.BlockID(ph)
	} else {
		mut ordered := []ssa.BlockID{cap: func.blocks.len + 1}
		for i in 0 .. insert_at {
			ordered << func.blocks[i]
		}
		ordered << ssa.BlockID(ph)
		for i in insert_at .. func.blocks.len {
			ordered << func.blocks[i]
		}
		func.blocks = ordered
	}
	m.funcs[func_id] = func

	term_id := m.blocks[pre].instrs.last()
	mut term := m.instrs[m.values[term_id].index]
	for oi, operand in term.operands {
		if term.is_successor_operand(oi) && int(operand) == header {
			term.operands[oi] = ssa.ValueID(ph)
		}
	}
	m.instrs[m.values[term_id].index] = term

	for val_id in m.blocks[header].instrs {
		if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
			continue
		}
		idx := m.values[val_id].index
		mut ins := m.instrs[idx]
		if ins.op != .phi {
			break
		}
		for i := 1; i < ins.operands.len; i += 2 {
			if int(ins.operands[i]) == pre {
				ins.operands[i] = ssa.ValueID(ph)
			}
		}
		m.instrs[idx] = ins
	}
	// Dominance until the caller recomputes the CFG and dominators.
	m.blocks[ph].idom = ssa.BlockID(pre)
	return ph
}

// hoist_loop_invariants moves pure loop-invariant instructions into a newly
// created preheader. Uses and definitions keep their original value ids, so
// use-lists stay intact. Returns false when no instruction was hoisted.
fn hoist_loop_invariants(mut m ssa.Module, loop &LoopInfo, def_blocks []int) bool {
	pre := preheader_predecessor(m, loop)
	if pre < 0 {
		return false
	}
	func := m.funcs[loop.func_id]
	mut to_hoist := []ssa.ValueID{}
	mut hoisted := map[int]bool{}

	for blk_id in loop.body {
		if blk_id < 0 || blk_id >= m.blocks.len {
			continue
		}
		for val_id in m.blocks[blk_id].instrs {
			if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
				continue
			}
			idx := m.values[val_id].index
			instr := m.instrs[idx]
			if !is_pure_hoistable(instr.op) {
				continue
			}
			mut invariant := true
			for oi, op_id in instr.operands {
				if !instr.is_value_operand(oi) {
					continue
				}
				if op_id <= 0 || op_id >= m.values.len {
					invariant = false
					break
				}
				def_blk := def_blocks[op_id]
				if def_blk >= 0 && loop.body_set[def_blk] {
					if !hoisted[op_id] {
						invariant = false
						break
					}
					continue
				}
				if is_always_available(m.values[op_id]) {
					continue
				}
				if def_blk >= 0 && dominates(m, func, def_blk, pre) {
					continue
				}
				invariant = false
				break
			}
			if invariant {
				to_hoist << val_id
				hoisted[val_id] = true
			}
		}
	}
	if to_hoist.len == 0 {
		return false
	}

	ph := create_preheader(mut m, loop.func_id, loop.header, pre)
	for val_id in to_hoist {
		idx := m.values[val_id].index
		old_blk_id := m.instrs[idx].block
		mut old_blk := m.blocks[old_blk_id]
		mut pos := -1
		for i, vid in old_blk.instrs {
			if vid == val_id {
				pos = i
				break
			}
		}
		if pos < 0 {
			continue
		}
		old_blk.instrs.delete(pos)
		m.blocks[old_blk_id] = old_blk

		mut ins := m.instrs[idx]
		ins.block = ph
		m.instrs[idx] = ins

		mut ph_blk := m.blocks[ph]
		mut term_at := ph_blk.instrs.len - 1
		if term_at < 0 {
			term_at = 0
		}
		mut moved := []ssa.ValueID{cap: ph_blk.instrs.len + 1}
		for i in 0 .. term_at {
			moved << ph_blk.instrs[i]
		}
		moved << val_id
		for i in term_at .. ph_blk.instrs.len {
			moved << ph_blk.instrs[i]
		}
		ph_blk.instrs = moved
		m.blocks[ph] = ph_blk
	}
	return true
}

// insert_instr_before_term creates an instruction and places it immediately
// before the block's terminator.
fn insert_instr_before_term(mut m ssa.Module, blk_id int, op ssa.OpCode, typ ssa.TypeID, operands []ssa.ValueID) ssa.ValueID {
	val_id := m.add_instr(op, blk_id, typ, operands)
	mut blk := m.blocks[blk_id]
	blk.instrs.delete_last()
	mut idx := blk.instrs.len
	if idx > 0 {
		last_val := blk.instrs.last()
		if last_val > 0 && last_val < m.values.len && m.values[last_val].kind == .instruction
			&& is_terminator_op(m.instrs[m.values[last_val].index].op) {
			idx--
		}
	}
	mut ordered := []ssa.ValueID{cap: blk.instrs.len + 1}
	for i in 0 .. idx {
		ordered << blk.instrs[i]
	}
	ordered << val_id
	for i in idx .. blk.instrs.len {
		ordered << blk.instrs[i]
	}
	blk.instrs = ordered
	m.blocks[blk_id] = blk
	return val_id
}

// kill_instruction removes an instruction value from its block and marks its
// value slot dead so later verifier passes reject accidental references.
fn kill_instruction(mut m ssa.Module, val_id ssa.ValueID) {
	if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
		return
	}
	m.detach_instruction_uses(val_id)
	idx := m.values[val_id].index
	if idx < 0 || idx >= m.instrs.len {
		return
	}
	blk_id := m.instrs[idx].block
	if blk_id >= 0 && blk_id < m.blocks.len {
		mut blk := m.blocks[blk_id]
		for i, vid in blk.instrs {
			if vid == val_id {
				blk.instrs.delete(i)
				break
			}
		}
		m.blocks[blk_id] = blk
	}
	mut dead := m.values[val_id]
	dead.kind = .unknown
	dead.index = -1
	dead.uses = []ssa.ValueID{}
	m.values[val_id] = dead
}

struct IVReduction {
	mul_val     ssa.ValueID
	stride_bits u64
	step_bits   u64
}

// reduce_loop_iv strength-reduces `iv * const_stride` for a basic
// `iv = phi(init, iv + const_step)` induction variable. The auxiliary IV is
// initialized before the loop and stepped alongside the original IV, relying
// on modular integer arithmetic so wrapping matches the original multiply.
fn reduce_loop_iv(mut m ssa.Module, loop &LoopInfo, def_blocks []int) bool {
	header := loop.header
	if header < 0 || header >= m.blocks.len {
		return false
	}
	func := m.funcs[loop.func_id]

	for phi_val in m.blocks[header].instrs {
		if phi_val <= 0 || phi_val >= m.values.len || m.values[phi_val].kind != .instruction {
			continue
		}
		phi_idx := m.values[phi_val].index
		phi_ins := m.instrs[phi_idx]
		if phi_ins.op != .phi || phi_ins.operands.len != 4 {
			continue
		}
		typ := m.values[phi_val].typ
		if !is_reducible_int_type(m, typ) {
			continue
		}
		init_val := phi_ins.operands[0]
		entry_pred := int(phi_ins.operands[1])
		next_val := phi_ins.operands[2]
		latch := int(phi_ins.operands[3])
		if loop.body_set[entry_pred] || !loop.body_set[latch] {
			continue
		}
		if loop.outside_preds.len != 1 || entry_pred != loop.outside_preds[0] {
			continue
		}
		next_def := def_blocks[next_val]
		if next_def < 0 || !loop.body_set[next_def] || !dominates(m, func, next_def, latch) {
			continue
		}
		next_ins := m.instrs[m.values[next_val].index]
		if next_ins.op != .add || next_ins.operands.len != 2
			|| m.values[next_val].typ != typ {
			continue
		}
		mut step_id := ssa.ValueID(0)
		if next_ins.operands[0] == phi_val {
			step_id = next_ins.operands[1]
		} else if next_ins.operands[1] == phi_val {
			step_id = next_ins.operands[0]
		} else {
			continue
		}
		if step_id <= 0 || step_id >= m.values.len || m.values[step_id].kind != .constant {
			continue
		}
		step := integer_constant_value(m, m.values[step_id]) or { continue }
		if step == 0 {
			continue
		}

		// Init must be available before the loop header.
		mut init_const := i64(0)
		mut init_is_const := false
		if is_always_available(m.values[init_val]) {
			if m.values[init_val].kind == .constant {
				init_const = integer_constant_value(m, m.values[init_val]) or { continue }
				init_is_const = true
			}
		} else {
			init_def := def_blocks[init_val]
			if init_def < 0 || loop.body_set[init_def]
				|| !dominates(m, func, init_def, entry_pred) {
				continue
			}
		}

		mut reductions := []IVReduction{}
		for user_id in m.values[phi_val].uses.clone() {
			if user_id <= 0 || user_id >= m.values.len || m.values[user_id].kind != .instruction {
				continue
			}
			user_def := def_blocks[user_id]
			if user_def < 0 || !loop.body_set[user_def] {
				continue
			}
			mul_ins := m.instrs[m.values[user_id].index]
			if mul_ins.op != .mul || mul_ins.operands.len != 2
				|| m.values[user_id].typ != typ {
				continue
			}
			mut stride_id := ssa.ValueID(0)
			if mul_ins.operands[0] == phi_val {
				stride_id = mul_ins.operands[1]
			} else if mul_ins.operands[1] == phi_val {
				stride_id = mul_ins.operands[0]
			} else {
				continue
			}
			if stride_id <= 0 || stride_id >= m.values.len
				|| m.values[stride_id].kind != .constant {
				continue
			}
			stride := integer_constant_value(m, m.values[stride_id]) or { continue }
			if stride == 0 || stride == 1 {
				continue
			}
			// All users of the multiply must be inside the loop so replacing
			// them with the header's auxiliary phi preserves dominance.
			mut uses_in_loop := true
			for mul_user in m.values[user_id].uses {
				mu_def := def_blocks[mul_user]
				if mu_def < 0 || !loop.body_set[mu_def] {
					uses_in_loop = false
					break
				}
			}
			if !uses_in_loop {
				continue
			}
			mut duplicate := false
			for existing in reductions {
				if existing.stride_bits == u64(stride) {
					duplicate = true
					break
				}
			}
			if duplicate {
				continue
			}
			reductions << IVReduction{
				mul_val:     user_id
				stride_bits: u64(stride)
				step_bits:   u64(step)
			}
		}
		if reductions.len == 0 {
			continue
		}

		mut any := false
		for reduction in reductions {
			stride_bits := reduction.stride_bits
			step_bits := reduction.step_bits
			mut aux_init := ssa.ValueID(0)
			if init_is_const {
				bits := canonical_integer_bits(u64(init_const) * stride_bits, m.type_store.types[typ])
				aux_init = m.get_or_add_const(typ, bits.str())
			} else {
				stride_const := m.get_or_add_const(typ,
					canonical_integer_bits(stride_bits, m.type_store.types[typ]).str())
				aux_init = insert_instr_before_term(mut m, entry_pred, .mul, typ, [
					init_val,
					stride_const,
				])
			}
			aux_step_bits := canonical_integer_bits(step_bits * stride_bits, m.type_store.types[typ])
			aux_step := m.get_or_add_const(typ, aux_step_bits.str())

			aux_phi := m.add_instr_front(.phi, header, typ, [])
			m.append_phi_operands(aux_phi, aux_init, ssa.ValueID(entry_pred))
			aux_next := insert_instr_before_term(mut m, next_def, .add, typ, [aux_phi, aux_step])
			m.append_phi_operands(aux_phi, aux_next, ssa.ValueID(latch))

			m.replace_uses(reduction.mul_val, aux_phi)
			kill_instruction(mut m, reduction.mul_val)
			any = true
		}
		if any {
			return true
		}
	}
	return false
}

fn is_reducible_int_type(m &ssa.Module, typ ssa.TypeID) bool {
	if typ <= 0 || typ >= m.type_store.types.len {
		return false
	}
	t := m.type_store.types[typ]
	return t.kind == .int_t && t.width > 0 && t.width <= 64
}
