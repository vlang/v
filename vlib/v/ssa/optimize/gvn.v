module optimize

import v.ssa

// Global value numbering over pure instructions, using the dominator tree to
// keep only dominating equivalents available. Value numbers are structural
// keys over (op, result type, canonical operands), where canonical operands
// follow previously established equivalences and interned constants.
// Algebraic identities, copy (.assign) and phi equivalence are handled with
// an explicit dominance check so replacements never violate SSA.

struct GvnFrame {
	block int
mut:
	child    int
	undo_len int
}

struct GvnState {
mut:
	available map[string]ssa.ValueID
	undo      []string
	equiv     map[int]int
	changed   bool
}

// gvn_optimize eliminates redundancies in m with dominator-based value
// numbering and reports whether the module changed.
pub fn gvn_optimize(mut m ssa.Module) bool {
	rebuild_use_lists(mut m)
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)

	mut st := GvnState{
		available: map[string]ssa.ValueID{}
		equiv:     map[int]int{}
	}
	for fi := 0; fi < m.funcs.len; fi++ {
		if m.funcs[fi].blocks.len == 0 {
			continue
		}
		st.available.clear()
		st.undo.clear()
		mut stack := [GvnFrame{
			block: m.funcs[fi].blocks[0]
		}]
		gvn_process_block(mut m, mut st, stack[0].block)
		for stack.len > 0 {
			top := stack.len - 1
			children := m.blocks[stack[top].block].dom_tree
			if stack[top].child < children.len {
				child := int(children[stack[top].child])
				stack[top].child++
				mark := st.undo.len
				gvn_process_block(mut m, mut st, child)
				stack << GvnFrame{
					block:    child
					undo_len: mark
				}
				continue
			}
			for st.undo.len > stack[top].undo_len {
				st.available.delete(st.undo.pop())
			}
			stack.delete_last()
		}
	}

	if st.changed {
		build_cfg(mut m)
		rebuild_use_lists(mut m)
		new_cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &new_cfg)
		verify_ssa(m, 'gvn')
	}
	return st.changed
}

fn gvn_process_block(mut m ssa.Module, mut st GvnState, blk_id int) {
	for val_id in m.blocks[blk_id].instrs {
		if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
			continue
		}
		val := m.values[val_id]
		idx := val.index
		if idx < 0 || idx >= m.instrs.len {
			continue
		}
		instr := m.instrs[idx]
		if instr.atomic_ord != .not_atomic || instr.asm_id != 0 {
			continue
		}
		if instr.op == .assign && instr.operands.len == 2 {
			src := gvn_rep(mut m, mut st, instr.operands[1])
			if src != val_id && gvn_dominates_value(m, src, instr.block) {
				st.equiv[val_id] = src
				gvn_replace(mut m, mut st, val_id, src)
			}
			continue
		}
		if instr.op == .phi {
			gvn_try_phi(mut m, mut st, val_id, instr)
			continue
		}
		if !cse_is_pure(instr.op) {
			continue
		}
		rep := gvn_identity(mut m, mut st, val_id, instr, val.typ)
		if rep > 0 {
			st.equiv[val_id] = rep
			gvn_replace(mut m, mut st, val_id, rep)
			continue
		}
		if instr.operands.len > 4 {
			continue
		}
		mut ops := [4]ssa.ValueID{}
		for oi, op in instr.operands {
			ops[oi] = gvn_rep(mut m, mut st, op)
		}
		if cse_is_commutative(instr.op) && instr.operands.len == 2 && ops[0] > ops[1] {
			tmp := ops[0]
			ops[0] = ops[1]
			ops[1] = tmp
		}
		key := '${int(instr.op)}:${val.typ}:${ops[0]},${ops[1]},${ops[2]},${ops[3]}'
		if existing := st.available[key] {
			if gvn_same_available(mut m, mut st, existing, key) {
				st.equiv[val_id] = existing
				gvn_replace(mut m, mut st, val_id, existing)
				continue
			}
			continue
		}
		st.available[key] = val_id
		st.undo << key
	}
}

fn gvn_replace(mut m ssa.Module, mut st GvnState, val_id ssa.ValueID, rep ssa.ValueID) {
	if val_id == rep || rep <= 0 || rep >= m.values.len {
		return
	}
	if m.values[val_id].uses.len > 0 {
		m.replace_uses(val_id, rep)
		st.changed = true
	}
}

// gvn_rep follows known equivalences and interns constants so that the same
// constant written two ways gets one value number.
fn gvn_rep(mut m ssa.Module, mut st GvnState, id ssa.ValueID) ssa.ValueID {
	if id <= 0 || id >= m.values.len {
		return id
	}
	v := m.values[id]
	if v.kind == .constant {
		return gvn_intern_const(mut m, v)
	}
	if rep := st.equiv[id] {
		if rep != id {
			root := gvn_rep(mut m, mut st, rep)
			st.equiv[id] = root
			return root
		}
	}
	return id
}

fn gvn_intern_const(mut m ssa.Module, v ssa.Value) ssa.ValueID {
	mut name := v.name
	if v.name != 'undef' && v.typ > 0 && v.typ < m.type_store.types.len {
		typ := m.type_store.types[v.typ]
		if typ.kind == .int_t && typ.width > 0 && typ.width <= 64 {
			if bits := integer_constant_value(m, v) {
				name = canonical_integer_bits(u64(bits), typ).str()
			}
		}
	}
	return m.get_or_add_const(v.typ, name)
}

// gvn_same_available checks a lookup hit against the cached instruction's
// canonical operands, avoiding false hits from stale operand references.
fn gvn_same_available(mut m ssa.Module, mut st GvnState, existing ssa.ValueID, key string) bool {
	if existing <= 0 || existing >= m.values.len || m.values[existing].kind != .instruction {
		return false
	}
	val := m.values[existing]
	instr := m.instrs[val.index]
	if instr.operands.len > 4 {
		return false
	}
	mut ops := [4]ssa.ValueID{}
	for oi, op in instr.operands {
		ops[oi] = gvn_rep(mut m, mut st, op)
	}
	if cse_is_commutative(instr.op) && instr.operands.len == 2 && ops[0] > ops[1] {
		tmp := ops[0]
		ops[0] = ops[1]
		ops[1] = tmp
	}
	return '${int(instr.op)}:${val.typ}:${ops[0]},${ops[1]},${ops[2]},${ops[3]}' == key
}

// gvn_try_phi collapses a phi whose incoming values all have the same
// dominating representative.
fn gvn_try_phi(mut m ssa.Module, mut st GvnState, phi_id ssa.ValueID, instr ssa.Instruction) {
	if instr.operands.len == 0 || instr.operands.len % 2 != 0 {
		return
	}
	mut rep := ssa.ValueID(0)
	for i := 0; i < instr.operands.len; i += 2 {
		cand := gvn_rep(mut m, mut st, instr.operands[i])
		if cand == 0 {
			return
		}
		if i == 0 {
			rep = cand
		} else if cand != rep {
			return
		}
	}
	if rep == 0 || rep == phi_id || !gvn_dominates_value(m, rep, instr.block) {
		return
	}
	st.equiv[phi_id] = rep
	gvn_replace(mut m, mut st, phi_id, rep)
}

// gvn_identity applies integer algebraic identities to canonical operands.
fn gvn_identity(mut m ssa.Module, mut st GvnState, _val_id ssa.ValueID, instr ssa.Instruction, result_typ ssa.TypeID) ssa.ValueID {
	if instr.operands.len != 2 || result_typ <= 0 || result_typ >= m.type_store.types.len {
		return 0
	}
	res_typ := m.type_store.types[result_typ]
	if res_typ.kind != .int_t || res_typ.width <= 0 || res_typ.width > 64 {
		return 0
	}
	a := gvn_rep(mut m, mut st, instr.operands[0])
	b := gvn_rep(mut m, mut st, instr.operands[1])
	if a <= 0 || a >= m.values.len || b <= 0 || b >= m.values.len {
		return 0
	}
	at := m.type_store.types[m.values[a].typ]
	bt := m.type_store.types[m.values[b].typ]
	if at.kind != .int_t || bt.kind != .int_t || at.width <= 0 || bt.width <= 0
		|| at.width > 64 || bt.width > 64 {
		return 0
	}
	if a == b {
		match instr.op {
			.sub, .xor { return m.get_or_add_const(result_typ, '0') }
			.and_, .or_ { return a }
			else {}
		}
	}
	a_const := m.values[a].kind == .constant && m.values[a].name != 'undef'
	b_const := m.values[b].kind == .constant && m.values[b].name != 'undef'
	mut const_id := ssa.ValueID(0)
	mut other_id := ssa.ValueID(0)
	mut const_is_rhs := false
	if a_const {
		const_id, other_id = a, b
	} else if b_const {
		const_id, other_id = b, a
		const_is_rhs = true
	} else {
		return 0
	}
	k := integer_constant_value(m, m.values[const_id]) or { return 0 }
	match instr.op {
		.add {
			if k == 0 { return other_id }
		}
		.sub {
			if const_is_rhs && k == 0 { return other_id }
		}
		.mul {
			if k == 0 { return m.get_or_add_const(result_typ, '0') }
			if k == 1 { return other_id }
		}
		.sdiv, .udiv {
			if const_is_rhs && k == 1 { return other_id }
		}
		.and_ {
			if k == 0 { return m.get_or_add_const(result_typ, '0') }
		}
		.or_, .xor {
			if k == 0 { return other_id }
		}
		.shl, .ashr, .lshr {
			if const_is_rhs && k == 0 { return other_id }
		}
		else {}
	}
	return 0
}

fn gvn_dominates_value(m &ssa.Module, val_id ssa.ValueID, blk int) bool {
	if val_id <= 0 || val_id >= m.values.len {
		return false
	}
	val := m.values[val_id]
	if val.kind in [.constant, .argument, .global, .func_ref, .string_literal, .c_string_literal] {
		return true
	}
	if val.kind != .instruction {
		return false
	}
	idx := val.index
	if idx < 0 || idx >= m.instrs.len {
		return false
	}
	return gvn_dominates_block(m, int(m.instrs[idx].block), blk)
}

fn gvn_dominates_block(m &ssa.Module, a int, b int) bool {
	if a == b {
		return true
	}
	if a < 0 || a >= m.blocks.len || b < 0 || b >= m.blocks.len {
		return false
	}
	mut curr := b
	for {
		idom := m.blocks[curr].idom
		if idom < 0 {
			return a == curr
		}
		if idom == curr {
			return a == curr
		}
		if idom == a {
			return true
		}
		curr = idom
	}
}
