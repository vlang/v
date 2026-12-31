module optimize

import v.ssa

// Dominator-tree value-range and bounds-check elimination (BCE).
//
// Walks each function's dominator tree in DFS preorder, collecting:
//   1. Non-negative integer facts (constants, zext of narrower ints, and
//      canonical unit-step induction phis guarded by `< nonneg_limit`).
//   2. Relational facts from dominating branch edges (`br cond, t, f` where
//      the successor has that single predecessor edge).
//
// Only branches targeting a `bounds_fail*` block are rewritten to `jmp ok`,
// and only when the failure predicate is proven strictly false. Any unproven,
// negative, off-by-one, or potentially wrapping index retains its trap.

enum BceRelOp {
	lt
	le
	ult
	ule
	eq
	ne
}

struct BceRelFact {
	lhs ssa.ValueID
	rhs ssa.ValueID
	op  BceRelOp
}

struct BceFrame {
	nonneg_mark int
	rel_mark    int
}

struct BceState {
mut:
	nonneg []ssa.ValueID
	rels   []BceRelFact
}

fn (s &BceState) has_nonneg(v ssa.ValueID) bool {
	return v in s.nonneg
}

fn (s &BceState) has_rel(lhs ssa.ValueID, op BceRelOp, rhs ssa.ValueID) bool {
	for r in s.rels {
		if r.lhs == lhs && r.op == op && r.rhs == rhs {
			return true
		}
	}
	return false
}

fn (mut s BceState) push_mark() BceFrame {
	return BceFrame{
		nonneg_mark: s.nonneg.len
		rel_mark:    s.rels.len
	}
}

fn (mut s BceState) pop_mark(frame BceFrame) {
	s.nonneg.trim(frame.nonneg_mark)
	s.rels.trim(frame.rel_mark)
}

fn (mut s BceState) add_nonneg(v ssa.ValueID) {
	if v > 0 && !s.has_nonneg(v) {
		s.nonneg << v
	}
}

fn (mut s BceState) add_rel(lhs ssa.ValueID, op BceRelOp, rhs ssa.ValueID) {
	if lhs > 0 && rhs > 0 && !s.has_rel(lhs, op, rhs) {
		s.rels << BceRelFact{
			lhs: lhs
			rhs: rhs
			op:  op
		}
	}
}

// module_has_bounds_checks provides a fast pre-check so functions without
// bounds checks pay zero dominator recomputation cost.
fn module_has_bounds_checks(m &ssa.Module) bool {
	for fi in 0 .. m.funcs.len {
		for blk_id in m.funcs[fi].blocks {
			if blk_id >= 0 && blk_id < m.blocks.len
				&& m.blocks[blk_id].name.starts_with('bounds_fail') {
				return true
			}
		}
	}
	return false
}

// bce_is_bounds_fail_block reports whether `blk_id` is a cold bounds-panic block.
fn bce_is_bounds_fail_block(m &ssa.Module, blk_id int) bool {
	return blk_id >= 0 && blk_id < m.blocks.len
		&& m.blocks[blk_id].name.starts_with('bounds_fail')
}

// bce_unwrap_ext strips zext/sext casts to expose the underlying integer value.
fn bce_unwrap_ext(m &ssa.Module, v ssa.ValueID) ssa.ValueID {
	mut cur := v
	for _ in 0 .. 4 {
		if cur <= 0 || cur >= m.values.len {
			break
		}
		val := m.values[cur]
		if val.kind != .instruction {
			break
		}
		instr := m.instrs[val.index]
		if instr.op in [.zext, .sext] && instr.operands.len == 1 {
			cur = instr.operands[0]
			continue
		}
		break
	}
	return cur
}

// bce_const_int parses a decimal/hex/octal/binary integer constant value.
fn bce_const_int(m &ssa.Module, v ssa.ValueID) ?i64 {
	if v <= 0 || v >= m.values.len {
		return none
	}
	val := m.values[v]
	if val.kind != .constant {
		return none
	}
	return integer_constant_value(m, val)
}

// bce_is_nonneg reports whether `v` is provably `>= 0` in the current scope.
fn bce_is_nonneg(m &ssa.Module, s &BceState, v ssa.ValueID) bool {
	if v <= 0 || v >= m.values.len {
		return false
	}
	if c := bce_const_int(m, v) {
		return c >= 0
	}
	if s.has_nonneg(v) {
		return true
	}
	val := m.values[v]
	if val.kind == .instruction {
		instr := m.instrs[val.index]
		if instr.op == .zext && instr.operands.len == 1 {
			src_typ := m.values[instr.operands[0]].typ
			dst_typ := val.typ
			if src_typ > 0 && dst_typ > 0 && m.type_store.types[src_typ].kind == .int_t
				&& m.type_store.types[dst_typ].kind == .int_t
				&& m.type_store.types[src_typ].width < m.type_store.types[dst_typ].width {
				return true
			}
		}
		if instr.op == .sext && instr.operands.len == 1 {
			return bce_is_nonneg(m, s, instr.operands[0])
		}
		if instr.op == .and_ && instr.operands.len == 2 {
			if c := bce_const_int(m, instr.operands[1]) {
				if c >= 0 {
					return true
				}
			}
			if c := bce_const_int(m, instr.operands[0]) {
				if c >= 0 {
					return true
				}
			}
		}
	}
	base := bce_unwrap_ext(m, v)
	if base != v && s.has_nonneg(base) {
		return true
	}
	return false
}

// bce_is_canonical_nonneg_iv reports whether `phi_id` is a non-negative unit-step
// induction variable whose initial value is `>= 0` and whose backedge is `phi + 1`,
// and which is guarded by a dominating `< limit` check preventing signed wrap.
fn bce_is_canonical_nonneg_iv(m &ssa.Module, s &BceState, phi_id ssa.ValueID, guard_limit ssa.ValueID) bool {
	if phi_id <= 0 || phi_id >= m.values.len {
		return false
	}
	val := m.values[phi_id]
	if val.kind != .instruction {
		return false
	}
	phi := m.instrs[val.index]
	if phi.op != .phi || phi.operands.len != 4 {
		return false
	}
	// Must be bounded strictly below a valid signed/non-negative limit so `phi + 1`
	// cannot overflow signed i64/i32.
	if !bce_is_nonneg(m, s, guard_limit) {
		typ := m.values[guard_limit].typ
		if typ <= 0 || m.type_store.types[typ].kind != .int_t {
			return false
		}
	}
	// Check both operand orderings: (init, entry), (step, latch) or vice versa.
	for pair in [[0, 2], [2, 0]] {
		init_v := phi.operands[pair[0]]
		step_v := phi.operands[pair[1]]
		init_c := bce_const_int(m, init_v) or { continue }
		if init_c < 0 {
			continue
		}
		if step_v <= 0 || step_v >= m.values.len || m.values[step_v].kind != .instruction {
			continue
		}
		step_instr := m.instrs[m.values[step_v].index]
		if step_instr.op != .add || step_instr.operands.len != 2 {
			continue
		}
		if step_instr.operands[0] == phi_id {
			if c := bce_const_int(m, step_instr.operands[1]) {
				if c == 1 {
					return true
				}
			}
		} else if step_instr.operands[1] == phi_id {
			if c := bce_const_int(m, step_instr.operands[0]) {
				if c == 1 {
					return true
				}
			}
		}
	}
	return false
}

// bce_record_cmp records the relational fact (and induction-variable non-negativity)
// established by taking an edge where `cmp_id` is known to evaluate to `truth`.
fn bce_record_cmp(m &ssa.Module, mut s BceState, cmp_id ssa.ValueID, truth bool) {
	if cmp_id <= 0 || cmp_id >= m.values.len {
		return
	}
	cv := m.values[cmp_id]
	if cv.kind != .instruction {
		return
	}
	cmp := m.instrs[cv.index]
	if cmp.operands.len != 2 {
		return
	}
	mut lhs := cmp.operands[0]
	mut rhs := cmp.operands[1]
	mut op := cmp.op
	if !truth {
		op = match op {
			.lt { ssa.OpCode.ge }
			.le { ssa.OpCode.gt }
			.gt { ssa.OpCode.le }
			.ge { ssa.OpCode.lt }
			.ult { ssa.OpCode.uge }
			.ule { ssa.OpCode.ugt }
			.ugt { ssa.OpCode.ule }
			.uge { ssa.OpCode.ult }
			.eq { ssa.OpCode.ne }
			.ne { ssa.OpCode.eq }
			else { return }
		}
	}
	// Normalize gt/ge/ugt/uge to lt/le/ult/ule by swapping operands.
	match op {
		.gt {
			op = .lt
			lhs, rhs = rhs, lhs
		}
		.ge {
			op = .le
			lhs, rhs = rhs, lhs
		}
		.ugt {
			op = .ult
			lhs, rhs = rhs, lhs
		}
		.uge {
			op = .ule
			lhs, rhs = rhs, lhs
		}
		else {}
	}
	rel := match op {
		.lt { BceRelOp.lt }
		.le { BceRelOp.le }
		.ult { BceRelOp.ult }
		.ule { BceRelOp.ule }
		.eq { BceRelOp.eq }
		.ne { BceRelOp.ne }
		else { return }
	}
	s.add_rel(lhs, rel, rhs)
	base_l := bce_unwrap_ext(m, lhs)
	base_r := bce_unwrap_ext(m, rhs)
	if base_l != lhs || base_r != rhs {
		s.add_rel(base_l, rel, base_r)
	}
	// Derive non-negativity from explicit `0 <= x` / `0 < x` guards.
	if rel in [.lt, .le] {
		if c := bce_const_int(m, lhs) {
			if c >= 0 {
				s.add_nonneg(rhs)
				s.add_nonneg(base_r)
			}
		}
	}
	// Derive non-negativity for canonical `for i := 0; i < limit; i++` loops.
	// Only signed `<` guarantees the counter stays in `[0, max_signed]`.
	if rel == .lt && bce_is_canonical_nonneg_iv(m, &s, base_l, base_r) {
		s.add_nonneg(base_l)
		s.add_nonneg(lhs)
	}
	if rel in [.lt, .ult] {
		if rel == .lt && bce_is_nonneg(m, &s, lhs) {
			// Signed `0 <= lhs < rhs` implies `rhs >= 1 > 0`.
			s.add_nonneg(rhs)
			s.add_nonneg(base_r)
		}
		if bce_is_nonneg(m, &s, lhs) && bce_is_nonneg(m, &s, rhs) {
			s.add_rel(lhs, .ult, rhs)
			s.add_rel(base_l, .ult, base_r)
		}
	}
	// Derive `x >= 0` from `x != 0` when x is already unsigned? No, nonneg only.
	if rel == .eq {
		if bce_is_nonneg(m, &s, rhs) {
			s.add_nonneg(lhs)
			s.add_nonneg(base_l)
		}
		if bce_is_nonneg(m, &s, lhs) {
			s.add_nonneg(rhs)
			s.add_nonneg(base_r)
		}
	}
}

// bce_prove_ult reports whether `idx <u len` is provably true in `s`.
fn bce_prove_ult(m &ssa.Module, s &BceState, idx ssa.ValueID, len ssa.ValueID) bool {
	if s.has_rel(idx, .ult, len) {
		return true
	}
	base_i := bce_unwrap_ext(m, idx)
	base_l := bce_unwrap_ext(m, len)
	if s.has_rel(base_i, .ult, base_l) {
		return true
	}
	// Constant bounds: 0 <= c_idx < c_len.
	if ci := bce_const_int(m, idx) {
		if cl := bce_const_int(m, len) {
			if ci >= 0 && cl >= 0 && ci < cl {
				return true
			}
		}
	}
	// Signed `<` implies unsigned `<` when both operands are proven `>= 0`.
	if (s.has_rel(idx, .lt, len) || s.has_rel(base_i, .lt, base_l))
		&& bce_is_nonneg(m, s, idx) && bce_is_nonneg(m, s, len) {
		return true
	}
	// `idx == 0` and `len > 0` (or `len != 0` since `0 <u len`).
	if ci := bce_const_int(m, idx) {
		if ci == 0 {
			if cl := bce_const_int(m, len) {
				if cl > 0 {
					return true
				}
			}
			if s.has_rel(len, .ne, idx) || s.has_rel(idx, .ne, len)
				|| s.has_rel(base_l, .ne, base_i) || s.has_rel(base_i, .ne, base_l) {
				return true
			}
		}
	}
	return false
}

// bce_bounds_check_always_safe reports whether the branch condition `cond_id`
// (which jumps to `bounds_fail` when true) is provably `false`.
fn bce_bounds_check_always_safe(m &ssa.Module, s &BceState, cond_id ssa.ValueID) bool {
	if cond_id <= 0 || cond_id >= m.values.len {
		return false
	}
	cv := m.values[cond_id]
	if cv.kind != .instruction {
		return false
	}
	cmp := m.instrs[cv.index]
	if cmp.operands.len != 2 {
		return false
	}
	a := cmp.operands[0]
	b := cmp.operands[1]
	return match cmp.op {
		// Standard index check: `uge idx, len` fails when `!(idx <u len)`.
		.uge { bce_prove_ult(m, s, a, b) }
		// ARM64 constant-index check: `ule len, idx` fails when `!(idx <u len)`.
		.ule { bce_prove_ult(m, s, b, a) }
		// Zero-index check: `eq len, 0` fails when `0 <u len`.
		.eq {
			if cb := bce_const_int(m, b) {
				cb == 0 && bce_prove_ult(m, s, b, a)
			} else if ca := bce_const_int(m, a) {
				ca == 0 && bce_prove_ult(m, s, a, b)
			} else {
				false
			}
		}
		// Slice start check: `lt start, 0` fails when `start >= 0`.
		.lt {
			if cb := bce_const_int(m, b) {
				cb == 0 && bce_is_nonneg(m, s, a)
			} else {
				false
			}
		}
		// Slice order / end check: `gt a, b` fails when `a <= b`.
		.gt {
			s.has_rel(a, .le, b) || s.has_rel(a, .lt, b)
				|| s.has_rel(bce_unwrap_ext(m, a), .le, bce_unwrap_ext(m, b))
				|| s.has_rel(bce_unwrap_ext(m, a), .lt, bce_unwrap_ext(m, b))
		}
		else { false }
	}
}

// eliminate_bounds_checks walks each function's dominator tree and replaces
// provably redundant bounds-check branches with unconditional jumps to `ok`.
fn eliminate_bounds_checks(mut m ssa.Module, dom DomInfo, cfg &CfgData) bool {
	mut changed := false
	for fi in 0 .. m.funcs.len {
		func := m.funcs[fi]
		if func.blocks.len == 0 {
			continue
		}
		mut has_fail := false
		for bid in func.blocks {
			if bce_is_bounds_fail_block(m, bid) {
				has_fail = true
				break
			}
		}
		if !has_fail {
			continue
		}
		mut state := BceState{}
		entry := func.blocks[0]
		if entry >= 0 && entry < m.blocks.len {
			if bce_visit_block(mut m, dom, cfg, entry, mut state) {
				changed = true
			}
		}
	}
	return changed
}

fn bce_visit_block(mut m ssa.Module, dom DomInfo, cfg &CfgData, blk_id int, mut state BceState) bool {
	if blk_id < 0 || blk_id >= m.blocks.len {
		return false
	}
	mut changed := false
	instrs := m.blocks[blk_id].instrs
	mut branch_cond := ssa.ValueID(0)
	mut true_blk := -1
	mut false_blk := -1
	if instrs.len > 0 {
		last_id := instrs.last()
		if last_id > 0 && last_id < m.values.len && m.values[last_id].kind == .instruction {
			term := m.instrs[m.values[last_id].index]
			if term.op == .br && term.operands.len == 3 {
				cond := term.operands[0]
				t := int(term.operands[1])
				f := int(term.operands[2])
				if bce_is_bounds_fail_block(m, t) && !bce_is_bounds_fail_block(m, f)
					&& bce_bounds_check_always_safe(m, &state, cond) {
					m.rewrite_instruction(last_id, .jmp, [ssa.ValueID(f)])
					changed = true
				} else {
					branch_cond = cond
					true_blk = t
					false_blk = f
				}
			}
		}
	}
	if blk_id >= dom.dom_tree.len {
		return changed
	}
	for child in dom.dom_tree[blk_id] {
		frame := state.push_mark()
		// Add edge-sensitive fact only when `child` is reached solely from `blk_id`
		// along a single edge (true OR false, not both).
		if branch_cond != 0 && true_blk != false_blk && child < cfg.preds.len
			&& cfg.preds[child].len == 1 && cfg.preds[child][0] == blk_id {
			if child == true_blk {
				bce_record_cmp(m, mut state, branch_cond, true)
			} else if child == false_blk {
				bce_record_cmp(m, mut state, branch_cond, false)
			}
		}
		if bce_visit_block(mut m, dom, cfg, child, mut state) {
			changed = true
		}
		state.pop_mark(frame)
	}
	return changed
}
