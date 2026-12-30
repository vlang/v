module optimize

import v.ssa

// thread_jumps redirects a predecessor edge into a branch block when that edge
// already determines the branch outcome. The condition of the branch block is
// partially evaluated using the predecessor's branch fact and, for phi inputs,
// the value carried on that specific incoming edge. Only branch blocks whose
// instructions are pure and whose defined values stay local are bypassed, so
// skipping them on one path cannot drop a side effect or an SSA definition.
// Returns true iff the module changed.
pub fn thread_jumps(mut m ssa.Module) bool {
	rebuild_use_lists(mut m)
	build_cfg(mut m)

	mut any_changed := false
	for _ in 0 .. jump_thread_max_iterations {
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		mut stepped := false
		for fi in 0 .. m.funcs.len {
			for join in m.funcs[fi].blocks.clone() {
				if thread := jt_find_thread(m, fi, join) {
					if jt_apply_thread(mut m, fi, thread.pred, join, thread.target) {
						stepped = true
						break
					}
				}
			}
			if stepped {
				break
			}
		}
		if !stepped {
			break
		}
		any_changed = true
		jt_cleanup(mut m)
	}
	if any_changed {
		jt_cleanup(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		verify_ssa(m, 'thread_jumps')
	}
	return any_changed
}

const jump_thread_max_iterations = 8
const jump_thread_max_eval_depth = 5
const jump_thread_max_chain_depth = 3

struct JtThread {
	pred   int
	target int
}

// jt_cleanup restores consistent CFG, phi, use-list, and dominator state after
// an edge redirect.
fn jt_cleanup(mut m ssa.Module) {
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	remove_unreachable_blocks(mut m)
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	prune_phi_operands(mut m)
	build_cfg(mut m)
	rebuild_use_lists(mut m)
}

// jt_find_thread looks for one predecessor edge of `join` that fixes the outcome
// of `join`'s conditional branch.
fn jt_find_thread(m &ssa.Module, fi int, join int) ?JtThread {
	if !jt_func_has_block(m, fi, join) || !jt_is_bypassable(m, join) {
		return none
	}
	blk := m.blocks[join]
	if blk.instrs.len < 2 {
		return none
	}
	term_id := blk.instrs.last()
	if term_id <= 0 || term_id >= m.values.len || m.values[term_id].kind != .instruction {
		return none
	}
	term := m.instrs[m.values[term_id].index]
	if term.op != .br || term.operands.len != 3 {
		return none
	}
	yes_blk := int(term.operands[1])
	no_blk := int(term.operands[2])
	if yes_blk == no_blk || !jt_func_has_block(m, fi, yes_blk)
		|| !jt_func_has_block(m, fi, no_blk) {
		return none
	}
	cond := term.operands[0]

	for pred in blk.preds {
		if pred < 0 || pred >= m.blocks.len || !jt_func_has_block(m, fi, pred) {
			continue
		}
		mut known := map[ssa.ValueID]i64{}
		mut known_cmps := map[u64]bool{}
		// Walk back along single-predecessor blocks: a fact learned on an edge
		// into such a block still holds at `join` when the path is unique.
		mut cur := pred
		mut edge_to := join
		mut facts_ok := true
		for _ in 0 .. jump_thread_max_chain_depth {
			// The join's previous iteration says nothing about its new phi inputs.
			if cur == join {
				break
			}
			if m.blocks[cur].instrs.len == 0 {
				facts_ok = false
				break
			}
			cur_term_id := m.blocks[cur].instrs.last()
			if cur_term_id <= 0 || cur_term_id >= m.values.len
				|| m.values[cur_term_id].kind != .instruction {
				facts_ok = false
				break
			}
			cur_term := m.instrs[m.values[cur_term_id].index]
			if cur_term.op == .br && cur_term.operands.len == 3 {
				if int(cur_term.operands[1]) == edge_to && int(cur_term.operands[2]) != edge_to {
					facts_ok = jt_learn_fact(m, cur_term.operands[0], true, mut known,
						mut known_cmps)
				} else if int(cur_term.operands[2]) == edge_to
					&& int(cur_term.operands[1]) != edge_to {
					facts_ok = jt_learn_fact(m, cur_term.operands[0], false, mut known,
						mut known_cmps)
				} else {
					facts_ok = false
				}
			} else if cur_term.op != .jmp || cur_term.operands.len != 1
				|| int(cur_term.operands[0]) != edge_to {
				facts_ok = false
			}
			if !facts_ok || m.blocks[cur].preds.len != 1 || jt_block_has_phi(m, cur) {
				break
			}
			next_pred := m.blocks[cur].preds[0]
			edge_to = cur
			cur = next_pred
		}
		if !facts_ok {
			continue
		}

		mut subst := map[ssa.ValueID]ssa.ValueID{}
		for vid in blk.instrs {
			if vid <= 0 || vid >= m.values.len || m.values[vid].kind != .instruction {
				continue
			}
			phi := m.instrs[m.values[vid].index]
			if phi.op != .phi {
				break
			}
			for i := 1; i < phi.operands.len; i += 2 {
				if int(phi.operands[i]) == pred {
					subst[vid] = phi.operands[i - 1]
				}
			}
		}

		bits := jt_eval_value(m, cond, subst, known, known_cmps, 0) or { continue }
		target := if bits != 0 { yes_blk } else { no_blk }
		return JtThread{
			pred:   pred
			target: target
		}
	}
	return none
}

// jt_func_has_block reports whether blk belongs to function fi.
fn jt_func_has_block(m &ssa.Module, fi int, blk int) bool {
	if fi < 0 || fi >= m.funcs.len || blk < 0 || blk >= m.blocks.len {
		return false
	}
	return blk in m.funcs[fi].blocks
}

// jt_is_bypassable reports whether every non-terminator instruction in blk is
// pure and defines only values used within blk. Skipping such a block along one
// incoming edge cannot remove an observable effect or an external definition.
fn jt_is_bypassable(m &ssa.Module, blk int) bool {
	if blk < 0 || blk >= m.blocks.len || m.blocks[blk].instrs.len == 0 {
		return false
	}
	for val_id in m.blocks[blk].instrs {
		if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
			return false
		}
		instr := m.instrs[m.values[val_id].index]
		if instr.op in [.ret, .br, .jmp, .switch_, .unreachable] {
			return true
		}
		if !jt_pure_op(instr.op) {
			return false
		}
		for user in m.values[val_id].uses {
			if user <= 0 || user >= m.values.len || m.values[user].kind != .instruction {
				return false
			}
			if int(m.instrs[m.values[user].index].block) != blk {
				return false
			}
		}
	}
	return false
}

fn jt_pure_op(op ssa.OpCode) bool {
	return op in [.add, .sub, .mul, .umulh, .sdiv, .udiv, .srem, .urem, .fadd, .fsub, .fmul, .fdiv,
		.frem, .shl, .ashr, .lshr, .and_, .or_, .xor, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge,
		.eq, .ne, .neg, .trunc, .sext, .zext, .fptoui, .fptosi, .uitofp, .sitofp, .bitcast, .phi,
		.select, .extractvalue, .insertvalue, .struct_init, .inline_string_init]
}

// jt_learn_fact records what taking `truth` on a conditional branch tells us
// about the branch condition and any equivalent integer comparisons.
fn jt_learn_fact(m &ssa.Module, cond ssa.ValueID, truth bool, mut known map[ssa.ValueID]i64,
	mut known_cmps map[u64]bool) bool {
	// Only a one-bit condition is exactly 1 on the true edge; a wide integer
	// condition can be any nonzero value. The false edge always means 0.
	mut ok := true
	if cond > 0 && cond < m.values.len {
		typ := m.values[cond].typ
		if typ > 0 && typ < m.type_store.types.len && m.type_store.types[typ].kind == .int_t {
			if !truth {
				ok = jt_note_value(mut known, cond, 0)
			} else if m.type_store.types[typ].width == 1 {
				ok = jt_note_value(mut known, cond, 1)
			}
		}
	}
	if cond <= 0 || cond >= m.values.len || m.values[cond].kind != .instruction {
		return ok
	}
	instr := m.instrs[m.values[cond].index]
	if key := dom_cmp_key(m, instr.op, instr.operands) {
		ok = jt_note_cmp(mut known_cmps, key, truth) && ok
		a, b := instr.operands[0], instr.operands[1]
		inverse := dom_cmp_inverse(instr.op)
		swapped := dom_cmp_swapped(instr.op)
		if k := dom_cmp_key(m, inverse, [a, b]) {
			ok = jt_note_cmp(mut known_cmps, k, !truth) && ok
		}
		if k := dom_cmp_key(m, swapped, [b, a]) {
			ok = jt_note_cmp(mut known_cmps, k, truth) && ok
		}
		if k := dom_cmp_key(m, dom_cmp_inverse(swapped), [b, a]) {
			ok = jt_note_cmp(mut known_cmps, k, !truth) && ok
		}
	}
	// A one-bit value tested as `x == 0` / `x != 0` also fixes `x`.
	if instr.op in [.eq, .ne] && instr.operands.len == 2 {
		lhs := m.values[instr.operands[0]]
		rhs := m.values[instr.operands[1]]
		if lhs.typ > 0 && lhs.typ < m.type_store.types.len
			&& m.type_store.types[lhs.typ].kind == .int_t
			&& m.type_store.types[lhs.typ].width == 1
			&& rhs.kind == .constant && rhs.name == '0' {
			bits := if (instr.op == .eq) == truth { i64(0) } else { i64(1) }
			ok = jt_note_value(mut known, instr.operands[0], bits) && ok
		}
	}
	return ok
}

fn jt_note_value(mut known map[ssa.ValueID]i64, id ssa.ValueID, bits i64) bool {
	if id in known && known[id] != bits {
		return false
	}
	known[id] = bits
	return true
}

fn jt_note_cmp(mut known_cmps map[u64]bool, key u64, truth bool) bool {
	if key in known_cmps && known_cmps[key] != truth {
		return false
	}
	known_cmps[key] = truth
	return true
}

// jt_eval_value partially evaluates a branch condition under the facts carried
// by one predecessor edge. It returns none whenever any operand is unknown.
fn jt_eval_value(m &ssa.Module, id ssa.ValueID, subst map[ssa.ValueID]ssa.ValueID,
	known map[ssa.ValueID]i64, known_cmps map[u64]bool, depth int) ?i64 {
	if depth > jump_thread_max_eval_depth || id <= 0 || id >= m.values.len {
		return none
	}
	mut cur := id
	for step := 0; step < jump_thread_max_eval_depth; step++ {
		next := subst[cur] or { break }
		if next == cur || next <= 0 || next >= m.values.len {
			break
		}
		cur = next
	}
	if cur in known {
		return known[cur]
	}
	val := m.values[cur]
	if val.typ <= 0 || val.typ >= m.type_store.types.len
		|| m.type_store.types[val.typ].kind != .int_t
		|| m.type_store.types[val.typ].width <= 0
		|| m.type_store.types[val.typ].width > 64 {
		return none
	}
	if val.kind == .constant {
		return integer_constant_value(m, val)
	}
	if val.kind != .instruction {
		return none
	}
	instr := m.instrs[val.index]
	if instr.op in [.eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge]
		&& instr.operands.len == 2 {
		if key := dom_cmp_key(m, instr.op, instr.operands) {
			if key in known_cmps {
				return if known_cmps[key] { i64(1) } else { i64(0) }
			}
		}
	}
	if instr.op == .select && instr.operands.len == 3 {
		cond_bits := jt_eval_value(m, instr.operands[0], subst, known, known_cmps, depth + 1) or {
			return none
		}
		pick := instr.operands[if cond_bits != 0 { 1 } else { 2 }]
		return jt_eval_value(m, pick, subst, known, known_cmps, depth + 1)
	}
	if instr.operands.len == 1 && instr.op in [.trunc, .sext, .zext, .bitcast, .neg] {
		return none // casts and negation are left to the regular folding pass
	}
	if instr.operands.len != 2 {
		return none
	}
	lhs := jt_eval_value(m, instr.operands[0], subst, known, known_cmps, depth + 1) or {
		return none
	}
	rhs := jt_eval_value(m, instr.operands[1], subst, known, known_cmps, depth + 1) or {
		return none
	}
	op0 := instr.operands[0]
	if op0 <= 0 || op0 >= m.values.len || m.values[op0].typ <= 0
		|| m.values[op0].typ >= m.type_store.types.len {
		return none
	}
	result := jt_fold_binary(instr.op, lhs, rhs, m.type_store.types[m.values[op0].typ]) or {
		return none
	}
	return canonical_integer_bits(u64(result), m.type_store.types[val.typ])
}

// jt_fold_binary evaluates the integer ops that can appear in a branch
// condition. Division by zero, oversized shifts, and unsupported ops return none.
fn jt_fold_binary(op ssa.OpCode, l i64, r i64, operand_typ ssa.Type) ?i64 {
	return match op {
		.add { i64(u64(l) + u64(r)) }
		.sub { i64(u64(l) - u64(r)) }
		.mul { i64(u64(l) * u64(r)) }
		.and_ { l & r }
		.or_ { l | r }
		.xor { l ^ r }
		.shl {
			if r < 0 || r >= 64 { return none }
			i64(u64(l) << u64(r))
		}
		.ashr {
			if r < 0 || r >= 64 { return none }
			l >> u64(r)
		}
		.lshr {
			if r < 0 || r >= 64 || operand_typ.width <= 0 || operand_typ.width > 64 {
				return none
			}
			width := operand_typ.width
			bits := if width == 64 { u64(l) } else { u64(l) & ((u64(1) << width) - 1) }
			i64(bits >> u64(r))
		}
		.sdiv {
			if r == 0 || (r == -1 && l == min_i64) { return none }
			l / r
		}
		.srem {
			if r == 0 || (r == -1 && l == min_i64) { return none }
			l % r
		}
		.udiv {
			if r == 0 { return none }
			i64(u64(l) / u64(r))
		}
		.urem {
			if r == 0 { return none }
			i64(u64(l) % u64(r))
		}
		.eq {
			if l == r { 1 } else { 0 }
		}
		.ne {
			if l != r { 1 } else { 0 }
		}
		.lt {
			if l < r { 1 } else { 0 }
		}
		.gt {
			if l > r { 1 } else { 0 }
		}
		.le {
			if l <= r { 1 } else { 0 }
		}
		.ge {
			if l >= r { 1 } else { 0 }
		}
		.ult {
			if u64(l) < u64(r) { 1 } else { 0 }
		}
		.ugt {
			if u64(l) > u64(r) { 1 } else { 0 }
		}
		.ule {
			if u64(l) <= u64(r) { 1 } else { 0 }
		}
		.uge {
			if u64(l) >= u64(r) { 1 } else { 0 }
		}
		else { return none }
	}
}

// jt_apply_thread rewires pred's edge into `join` straight to `target` and
// fixes up the phi operands of `join` and `target`. A fresh edge block is
// inserted when the new edge would be critical into a phi block.
fn jt_apply_thread(mut m ssa.Module, fi int, pred int, join int, target int) bool {
	if pred == join || join == target || !jt_func_has_block(m, fi, pred)
		|| !jt_func_has_block(m, fi, join) || !jt_func_has_block(m, fi, target) {
		return false
	}
	term_id := m.blocks[pred].instrs.last()
	if term_id <= 0 || term_id >= m.values.len || m.values[term_id].kind != .instruction {
		return false
	}
	term := m.instrs[m.values[term_id].index]
	mut edges_to_join := 0
	for oi, operand in term.operands {
		if term.is_successor_operand(oi) && int(operand) == join {
			edges_to_join++
		}
	}
	if edges_to_join != 1 {
		return false
	}

	target_has_phi := jt_block_has_phi(m, target)
	mut edge_target := target
	mut new_pred := pred
	if target_has_phi && (pred in m.blocks[target].preds
		|| (m.blocks[pred].succs.len > 1 && m.blocks[target].preds.len > 1)) {
		split := int(m.add_block(fi, 'jt_split_${pred}_${target}'))
		m.add_instr(.jmp, ssa.BlockID(split), 0, [ssa.ValueID(target)])
		edge_target = split
		new_pred = split
	}

	mut rewired := term
	mut rewired_ops := rewired.operands.clone()
	for oi, operand in rewired_ops {
		if rewired.is_successor_operand(oi) && int(operand) == join {
			rewired_ops[oi] = ssa.ValueID(edge_target)
		}
	}
	rewired.operands = rewired_ops
	m.instrs[m.values[term_id].index] = rewired

	// The old `join -> target` edge may still exist from other predecessors, so
	// add an incoming pair for the new predecessor instead of renaming `join`.
	// Pruning after the redirect drops the `join` pair once `join` is dead.
	if target_has_phi {
		for vid in m.blocks[target].instrs.clone() {
			if vid <= 0 || vid >= m.values.len || m.values[vid].kind != .instruction {
				continue
			}
			phi := m.instrs[m.values[vid].index]
			if phi.op != .phi {
				break
			}
			mut incoming := ssa.ValueID(0)
			for i := 1; i < phi.operands.len; i += 2 {
				if int(phi.operands[i]) == join {
					incoming = phi.operands[i - 1]
					break
				}
			}
			if incoming > 0 {
				m.append_phi_operands(vid, incoming, ssa.ValueID(new_pred))
			}
		}
	}

	// `join` loses `pred` as a predecessor; its phis must forget that pair.
	for vid in m.blocks[join].instrs {
		if vid <= 0 || vid >= m.values.len || m.values[vid].kind != .instruction {
			continue
		}
		idx := m.values[vid].index
		mut phi := m.instrs[idx]
		if phi.op != .phi {
			break
		}
		mut kept := []ssa.ValueID{cap: phi.operands.len}
		for i := 0; i + 1 < phi.operands.len; i += 2 {
			if int(phi.operands[i + 1]) != pred {
				kept << phi.operands[i]
				kept << phi.operands[i + 1]
			}
		}
		if kept.len != phi.operands.len {
			phi.operands = kept
			m.instrs[idx] = phi
		}
	}
	return true
}

fn jt_block_has_phi(m &ssa.Module, blk int) bool {
	if blk < 0 || blk >= m.blocks.len {
		return false
	}
	for vid in m.blocks[blk].instrs {
		if vid <= 0 || vid >= m.values.len || m.values[vid].kind != .instruction {
			continue
		}
		if m.instrs[m.values[vid].index].op == .phi {
			return true
		}
	}
	return false
}
