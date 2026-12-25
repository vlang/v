module optimize

import math.bits as mathbits
import v.ssa

// Sparse conditional constant propagation. The lattice per SSA value is
// top (not yet known), a single constant, or overdefined. Only edges of
// executable blocks whose branch condition is not top are followed, so a
// branch on a value that resolves to a constant never makes its dead edge
// executable. Analysis is read-only on the module; rewriting happens once
// the worklist has converged.

const sccp_top = 0
const sccp_const = 1
const sccp_overdefined = 2

struct SccpCell {
	state int // sccp_top, sccp_const, sccp_overdefined
	typ   ssa.TypeID
	name  string // canonical constant text (integer bits for int_t)
}

struct SccpEdge {
	from int
	to   int
}

struct SccpState {
	m &ssa.Module
mut:
	cells       []SccpCell
	exec_blocks []bool
	exec_edges  map[u64]bool
	edge_wl     []SccpEdge
	val_wl      []ssa.ValueID
	queued      []bool
	visiting    []bool
}

// sccp_optimize performs sparse conditional constant propagation over m and
// reports whether the module changed. It folds constant branch conditions to
// reachable successors only, simplifies phis with unreachable or constant
// inputs, and replaces SSA values whose lattice cell is a single constant.
pub fn sccp_optimize(mut m ssa.Module) bool {
	rebuild_use_lists(mut m)
	build_cfg(mut m)

	mut st := SccpState{
		m:           &m
		cells:       []SccpCell{len: m.values.len}
		exec_blocks: []bool{len: m.blocks.len}
		exec_edges:  map[u64]bool{}
		queued:      []bool{len: m.values.len}
		visiting:    []bool{len: m.values.len}
	}
	for id := 0; id < m.values.len; id++ {
		v := m.values[id]
		st.cells[id] = match v.kind {
			.constant { sccp_const_cell(m, v) }
			.instruction, .phi_result { SccpCell{ state: sccp_top } }
			else { SccpCell{ state: sccp_overdefined } }
		}
	}
	for fi := 0; fi < m.funcs.len; fi++ {
		if m.funcs[fi].blocks.len == 0 {
			continue
		}
		entry := m.funcs[fi].blocks[0]
		st.exec_blocks[entry] = true
		for vid in m.blocks[entry].instrs {
			st.enqueue(vid)
		}
	}

	for st.edge_wl.len > 0 || st.val_wl.len > 0 {
		for st.edge_wl.len > 0 {
			edge := st.edge_wl.pop()
			if edge.from >= 0 {
				key := sccp_edge_key(edge.from, edge.to)
				if st.exec_edges[key] {
					continue
				}
				st.exec_edges[key] = true
			}
			if !st.exec_blocks[edge.to] {
				st.exec_blocks[edge.to] = true
				for vid in m.blocks[edge.to].instrs {
					st.enqueue(vid)
				}
			} else {
				// A new incoming edge can only lower a phi's lattice value.
				for vid in m.blocks[edge.to].instrs {
					idx := m.values[vid].index
					if idx < 0 || idx >= m.instrs.len || m.instrs[idx].op != .phi {
						break
					}
					st.enqueue(vid)
				}
			}
		}
		if st.val_wl.len == 0 {
			break
		}
		vid := st.val_wl.pop()
		st.queued[vid] = false
		if vid <= 0 || vid >= m.values.len || m.values[vid].kind != .instruction {
			continue
		}
		idx := m.values[vid].index
		if idx < 0 || idx >= m.instrs.len {
			continue
		}
		instr := m.instrs[idx]
		if !st.exec_blocks[instr.block] {
			continue
		}
		next := st.eval_instr(vid, instr)
		old := st.cells[vid]
		merged := sccp_meet(old, next)
		if !sccp_same_cell(old, merged) {
			st.cells[vid] = merged
			st.enqueue_users(vid)
		}
	}

	mut changed := false
	for fi := 0; fi < m.funcs.len; fi++ {
		for blk_id in m.funcs[fi].blocks {
			if !st.exec_blocks[blk_id] {
				changed = true
				continue
			}
			for vid in m.blocks[blk_id].instrs {
				if vid <= 0 || vid >= m.values.len || m.values[vid].kind != .instruction {
					continue
				}
				cell := st.cells[vid]
				if cell.state != sccp_const {
					continue
				}
				instr := m.instrs[m.values[vid].index]
				if instr.op in [.ret, .br, .jmp, .switch_, .unreachable] {
					continue
				}
				cid := m.get_or_add_const(cell.typ, cell.name)
				if cid != vid && m.values[vid].uses.len > 0 {
					m.replace_uses(vid, cid)
					changed = true
				}
			}
			if m.blocks[blk_id].instrs.len == 0 {
				continue
			}
			term_id := m.blocks[blk_id].instrs.last()
			term := m.instrs[m.values[term_id].index]
			if term.op == .br && term.operands.len == 3 {
				cond := st.cells[term.operands[0]]
				if cond.state == sccp_const {
					if bits := sccp_int_cell_bits(m, cond) {
						target := term.operands[if bits != 0 { 1 } else { 2 }]
						m.rewrite_instruction(term_id, .jmp, [target])
						changed = true
					}
				}
			} else if term.op == .switch_ && term.operands.len >= 2
				&& sccp_switch_const_cases(m, term) {
				cond := st.cells[term.operands[0]]
				if cond.state == sccp_const {
					if bits := sccp_int_cell_bits(m, cond) {
						target := sccp_switch_target(m, term, bits)
						m.rewrite_instruction(term_id, .jmp, [target])
						changed = true
					}
				}
			}
		}
	}

	if changed {
		build_cfg(mut m)
		remove_unreachable_blocks(mut m)
		build_cfg(mut m)
		rebuild_use_lists(mut m)
		prune_phi_operands(mut m)
		if simplify_phi_nodes(mut m) {
			build_cfg(mut m)
			rebuild_use_lists(mut m)
		}
		build_cfg(mut m)
		rebuild_use_lists(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		verify_ssa(m, 'sccp')
	}
	return changed
}

fn sccp_const_cell(m &ssa.Module, v ssa.Value) SccpCell {
	if v.name == 'undef' {
		return SccpCell{ state: sccp_overdefined }
	}
	mut name := v.name
	if v.typ > 0 && v.typ < m.type_store.types.len {
		typ := m.type_store.types[v.typ]
		if typ.kind == .int_t && typ.width > 0 && typ.width <= 64 {
			if bits := integer_constant_value(m, v) {
				name = canonical_integer_bits(u64(bits), typ).str()
			}
		}
	}
	return SccpCell{
		state: sccp_const
		typ:   v.typ
		name:  name
	}
}

fn sccp_same_cell(a SccpCell, b SccpCell) bool {
	return a.state == b.state && (a.state != sccp_const
		|| (a.typ == b.typ && a.name == b.name))
}

fn sccp_meet(a SccpCell, b SccpCell) SccpCell {
	if a.state == sccp_top {
		return b
	}
	if b.state == sccp_top {
		return a
	}
	if a.state == sccp_overdefined || b.state == sccp_overdefined {
		return SccpCell{ state: sccp_overdefined }
	}
	if sccp_same_cell(a, b) {
		return a
	}
	return SccpCell{ state: sccp_overdefined }
}

// sccp_int_cell_bits parses the canonical constant text into the bit pattern.
fn sccp_int_cell_bits(m &ssa.Module, c SccpCell) ?i64 {
	if c.state != sccp_const {
		return none
	}
	if c.typ <= 0 || c.typ >= m.type_store.types.len {
		return none
	}
	typ := m.type_store.types[c.typ]
	if typ.kind != .int_t || typ.width <= 0 || typ.width > 64 {
		return none
	}
	if c.name.starts_with('-') {
		return c.name.i64()
	}
	return i64(c.name.parse_uint(10, 64) or { return none })
}

fn sccp_edge_key(from int, to int) u64 {
	return (u64(from) << 32) | u64(to)
}

fn (mut st SccpState) enqueue(vid ssa.ValueID) {
	if vid <= 0 || vid >= st.queued.len || st.queued[vid]
		|| st.m.values[vid].kind != .instruction {
		return
	}
	st.queued[vid] = true
	st.val_wl << vid
}

fn (mut st SccpState) enqueue_users(vid ssa.ValueID) {
	if vid <= 0 || vid >= st.m.values.len || !st.m.values[vid].has_use_list() {
		return
	}
	for user in st.m.values[vid].uses {
		st.enqueue(user)
	}
}

// sccp_ensure resolves an operand's lattice cell on demand, so a terminator
// sees its condition's final value before deciding which edges are executable.
fn (mut st SccpState) ensure(id ssa.ValueID) SccpCell {
	if id <= 0 || id >= st.cells.len {
		return SccpCell{ state: sccp_overdefined }
	}
	cell := st.cells[id]
	if cell.state != sccp_top || st.visiting[id] {
		return cell
	}
	v := st.m.values[id]
	if v.kind != .instruction {
		return cell
	}
	idx := v.index
	if idx < 0 || idx >= st.m.instrs.len {
		return cell
	}
	instr := st.m.instrs[idx]
	if !st.exec_blocks[instr.block] {
		return cell
	}
	st.visiting[id] = true
	next := st.eval_instr(id, instr)
	st.visiting[id] = false
	merged := sccp_meet(cell, next)
	if !sccp_same_cell(cell, merged) {
		st.cells[id] = merged
		st.enqueue_users(id)
	}
	return merged
}

fn (mut st SccpState) eval_instr(vid ssa.ValueID, instr ssa.Instruction) SccpCell {
	m := st.m
	match instr.op {
		.phi {
			mut acc := SccpCell{ state: sccp_top }
			for i := 0; i + 1 < instr.operands.len; i += 2 {
				pred := int(instr.operands[i + 1])
				if pred < 0 || !st.exec_edges[sccp_edge_key(pred, instr.block)] {
					continue
				}
				acc = sccp_meet(acc, st.ensure(instr.operands[i]))
				if acc.state == sccp_overdefined {
					break
				}
			}
			return acc
		}
		.jmp {
			st.enqueue_term(instr.block, instr)
			return SccpCell{ state: sccp_top }
		}
		.br, .switch_ {
			if instr.operands.len > 0 {
				st.ensure(instr.operands[0])
				st.enqueue_term(instr.block, instr)
			}
			return SccpCell{ state: sccp_top }
		}
		else {}
	}

	if instr.op == .assign && instr.operands.len == 2 {
		src := st.ensure(instr.operands[1])
		dest := instr.operands[0]
		if dest > 0 && dest < st.cells.len {
			old := st.cells[dest]
			merged := sccp_meet(old, src)
			if !sccp_same_cell(old, merged) {
				st.cells[dest] = merged
				if dest < st.m.values.len {
					st.enqueue_users(dest)
				}
			}
		}
		return src
	}

	mut cells := []SccpCell{cap: instr.operands.len}
	for oi, op in instr.operands {
		if instr.is_value_operand(oi) {
			cells << st.ensure(op)
		} else {
			cells << SccpCell{ state: sccp_top }
		}
	}
	result_typ := m.values[vid].typ

	if instr.op == .select && cells.len == 3 {
		if bits := sccp_int_cell_bits(m, cells[0]) {
			return cells[if bits != 0 { 1 } else { 2 }]
		}
		return sccp_meet(cells[1], cells[2])
	}

	cell, handled := sccp_algebraic(m, instr, cells, result_typ)
	if handled {
		return cell
	}

	if sccp_can_fold(instr.op) && sccp_all_int_operands(m, instr, cells) {
		mut all_const := cells.len > 0
		for c in cells {
			if c.state != sccp_const {
				all_const = false
				break
			}
		}
		if all_const {
			if folded := sccp_fold(m, instr.op, cells, result_typ) {
				return folded
			}
			return SccpCell{ state: sccp_overdefined }
		}
	}

	if !cse_is_pure(instr.op) && instr.op != .select {
		return SccpCell{ state: sccp_overdefined }
	}
	for c in cells {
		if c.state == sccp_top {
			return SccpCell{ state: sccp_top }
		}
	}
	return SccpCell{ state: sccp_overdefined }
}

fn (mut st SccpState) enqueue_term(blk int, instr ssa.Instruction) {
	m := st.m
	match instr.op {
		.jmp {
			if instr.operands.len == 1 {
				st.add_edge(blk, int(instr.operands[0]))
			}
		}
		.br {
			if instr.operands.len != 3 {
				return
			}
			cond := st.cells[instr.operands[0]]
			if cond.state == sccp_top {
				return
			}
			if cond.state == sccp_const {
				if bits := sccp_int_cell_bits(m, cond) {
					st.add_edge(blk, int(instr.operands[if bits != 0 { 1 } else { 2 }]))
					return
				}
			}
			st.add_edge(blk, int(instr.operands[1]))
			st.add_edge(blk, int(instr.operands[2]))
		}
		.switch_ {
			if instr.operands.len < 2 || !sccp_switch_const_cases(m, instr) {
				return
			}
			cond := st.cells[instr.operands[0]]
			if cond.state == sccp_top {
				return
			}
			if cond.state == sccp_const {
				if bits := sccp_int_cell_bits(m, cond) {
					st.add_edge(blk, int(sccp_switch_target(m, instr, bits)))
					return
				}
			}
			st.add_edge(blk, int(instr.operands[1]))
			for i := 3; i < instr.operands.len; i += 2 {
				st.add_edge(blk, int(instr.operands[i]))
			}
		}
		else {}
	}
}

fn (mut st SccpState) add_edge(from int, to int) {
	if to < 0 || to >= st.exec_blocks.len {
		return
	}
	st.edge_wl << SccpEdge{
		from: from
		to:   to
	}
}

fn sccp_switch_const_cases(m &ssa.Module, instr ssa.Instruction) bool {
	for i := 2; i < instr.operands.len; i += 2 {
		if instr.operands[i] <= 0 || instr.operands[i] >= m.values.len
			|| m.values[instr.operands[i]].kind != .constant {
			return false
		}
	}
	return true
}

fn sccp_switch_target(m &ssa.Module, instr ssa.Instruction, bits i64) ssa.ValueID {
	default_blk := instr.operands[1]
	for i := 2; i + 1 < instr.operands.len; i += 2 {
		case_val := m.values[instr.operands[i]]
		if case_bits := integer_constant_value(m, case_val) {
			if case_bits == bits {
				return instr.operands[i + 1]
			}
		}
	}
	return default_blk
}

fn sccp_can_fold(op ssa.OpCode) bool {
	return op in [.add, .sub, .mul, .umulh, .sdiv, .srem, .udiv, .urem, .and_, .or_, .xor, .shl,
		.ashr, .lshr, .eq, .ne, .lt, .gt, .le, .ge, .ult, .ugt, .ule, .uge]
}

fn sccp_all_int_operands(m &ssa.Module, instr ssa.Instruction, cells []SccpCell) bool {
	if cells.len == 0 || cells.len != instr.operands.len {
		return false
	}
	for i, c in cells {
		mut typ := c.typ
		if typ <= 0 {
			op_id := instr.operands[i]
			if op_id > 0 && op_id < m.values.len {
				typ = m.values[op_id].typ
			}
		}
		if typ <= 0 || typ >= m.type_store.types.len || m.type_store.types[typ].kind != .int_t {
			return false
		}
	}
	return true
}

fn sccp_zero_cell(typ ssa.TypeID) SccpCell {
	return SccpCell{
		state: sccp_const
		typ:   typ
		name:  '0'
	}
}

// sccp_algebraic applies identities that hold even when one operand is not
// known to be constant, such as x * 0 = 0 and x + 0 = x.
fn sccp_algebraic(m &ssa.Module, instr ssa.Instruction, cells []SccpCell, result_typ ssa.TypeID) (SccpCell, bool) {
	if cells.len != 2 || !sccp_all_int_operands(m, instr, cells) {
		return SccpCell{}, false
	}
	typ := m.type_store.types[result_typ]
	if typ.kind != .int_t {
		return SccpCell{}, false
	}
	a := cells[0]
	b := cells[1]
	same := (a.state == sccp_const && b.state == sccp_const && sccp_same_cell(a, b))
		|| (a.state != sccp_const && b.state != sccp_const
			&& instr.operands[0] == instr.operands[1])
	if same {
		match instr.op {
			.sub, .xor { return sccp_zero_cell(result_typ), true }
			.and_, .or_ { return a, true }
			else {}
		}
	}
	if a.state == sccp_const {
		if k := sccp_int_cell_bits(m, a) {
			if k == 0 {
				match instr.op {
					.add, .mul, .or_, .xor { return b, true }
					.and_ { return sccp_zero_cell(result_typ), true }
					else {}
				}
			}
		}
	}
	if b.state == sccp_const {
		k := sccp_int_cell_bits(m, b) or { return SccpCell{}, false }
		match instr.op {
			.add {
				if k == 0 { return a, true }
			}
			.sub {
				if k == 0 { return a, true }
			}
			.mul {
				if k == 0 { return sccp_zero_cell(result_typ), true }
				if k == 1 { return a, true }
			}
			.sdiv, .udiv {
				if k == 1 { return a, true }
			}
			.and_ {
				if k == 0 { return sccp_zero_cell(result_typ), true }
			}
			.or_, .xor {
				if k == 0 { return a, true }
			}
			.shl, .ashr, .lshr {
				if k == 0 { return a, true }
			}
			else {}
		}
	}
	return SccpCell{}, false
}

fn sccp_fold(m &ssa.Module, op ssa.OpCode, cells []SccpCell, result_typ ssa.TypeID) ?SccpCell {
	if cells.len != 2 || result_typ <= 0 || result_typ >= m.type_store.types.len {
		return none
	}
	res_typ := m.type_store.types[result_typ]
	if res_typ.kind != .int_t || res_typ.width <= 0 || res_typ.width > 64 {
		return none
	}
	lhs := sccp_int_cell_bits(m, cells[0])?
	rhs := sccp_int_cell_bits(m, cells[1])?
	lhs_typ := m.type_store.types[cells[0].typ]
	rhs_typ := m.type_store.types[cells[1].typ]
	if op in [.shl, .ashr, .lshr] && (rhs < 0 || rhs >= lhs_typ.width) {
		return none
	}
	if op in [.sdiv, .srem] && rhs == -1 {
		minimum := if lhs_typ.width == 64 { min_i64 } else { -i64(u64(1) << (lhs_typ.width - 1)) }
		if lhs == minimum {
			return none
		}
	}
	mut result := i64(0)
	match op {
		.add { result = i64(u64(lhs) + u64(rhs)) }
		.sub { result = i64(u64(lhs) - u64(rhs)) }
		.mul { result = i64(u64(lhs) * u64(rhs)) }
		.umulh {
			if lhs_typ.width != 64 || rhs_typ.width != 64 { return none }
			high, _ := mathbits.mul_64(u64(lhs), u64(rhs))
			result = i64(high)
		}
		.sdiv {
			if rhs == 0 { return none }
			result = lhs / rhs
		}
		.srem {
			if rhs == 0 { return none }
			result = lhs % rhs
		}
		.udiv {
			if rhs == 0 { return none }
			result = i64(u64(lhs) / u64(rhs))
		}
		.urem {
			if rhs == 0 { return none }
			result = i64(u64(lhs) % u64(rhs))
		}
		.and_ { result = lhs & rhs }
		.or_ { result = lhs | rhs }
		.xor { result = lhs ^ rhs }
		.shl { result = i64(u64(lhs) << u64(rhs)) }
		.ashr { result = lhs >> u64(rhs) }
		.lshr {
			bits := if lhs_typ.width == 64 {
				u64(lhs)
			} else {
				u64(lhs) & ((u64(1) << lhs_typ.width) - 1)
			}
			result = i64(bits >> u64(rhs))
		}
		.eq { result = if lhs == rhs { 1 } else { 0 } }
		.ne { result = if lhs != rhs { 1 } else { 0 } }
		.lt { result = if lhs < rhs { 1 } else { 0 } }
		.gt { result = if lhs > rhs { 1 } else { 0 } }
		.le { result = if lhs <= rhs { 1 } else { 0 } }
		.ge { result = if lhs >= rhs { 1 } else { 0 } }
		.ult { result = if u64(lhs) < u64(rhs) { 1 } else { 0 } }
		.ugt { result = if u64(lhs) > u64(rhs) { 1 } else { 0 } }
		.ule { result = if u64(lhs) <= u64(rhs) { 1 } else { 0 } }
		.uge { result = if u64(lhs) >= u64(rhs) { 1 } else { 0 } }
		else { return none }
	}
	return SccpCell{
		state: sccp_const
		typ:   result_typ
		name:  canonical_integer_bits(u64(result), res_typ).str()
	}
}
