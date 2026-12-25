module optimize

import v.ssa

// Destination propagation, after LLVM's memcpyopt.
//
// A struct literal is built field by field in its own slot and then copied
// whole into where it belongs, such as the payload of an option being
// returned: `return Owner{...}` from a `?Owner` function made two copies of
// the record. When the destination is a fresh local nothing touches before
// the copy, the fields are written straight into it and the copy goes away.

// propagate_copy_destinations applies the rewrite to every native function.
fn propagate_copy_destinations(mut m ssa.Module) {
	if !m.target.uses_native_ssa() {
		return
	}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		// A chain of copies A -> B -> C collapses one link per round.
		for _ in 0 .. 4 {
			if !propagate_one_round(mut m, fi) {
				break
			}
			changed = true
		}
	}
	if changed {
		rebuild_use_lists(mut m)
	}
}

fn propagate_one_round(mut m ssa.Module, fi int) bool {
	mut progressed := false
	for blk in m.funcs[fi].blocks {
		for id in m.blocks[blk].instrs {
			v := m.values[id]
			if v.kind != .instruction {
				continue
			}
			store := m.instrs[v.index]
			if store.op != .store || store.operands.len != 2 {
				continue
			}
			value := store.operands[0]
			dest := store.operands[1]
			vv := m.values[value]
			if vv.kind != .instruction || vv.uses.len != 1 || m.type_store.types[vv.typ].kind != .struct_t {
				continue
			}
			load := m.instrs[vv.index]
			if load.op != .load || load.operands.len != 1 || load.block != blk {
				continue
			}
			src := load.operands[0]
			if try_propagate_copy(mut m, src, dest, value, id) {
				progressed = true
				break
			}
		}
		if progressed {
			break
		}
	}
	return progressed
}

// try_propagate_copy rewrites `store (load src), dest` when `src` is a local
// built before the copy and `dest` is (a constant field of) a fresh local.
fn try_propagate_copy(mut m ssa.Module, src ssa.ValueID, dest ssa.ValueID, load_id ssa.ValueID, store_id ssa.ValueID) bool {
	sv := m.values[src]
	if sv.kind != .instruction || m.instrs[sv.index].op != .alloca
		|| m.instrs[sv.index].operands.len != 0 {
		return false
	}
	// The destination: a local, or a constant field address of one.
	mut root := dest
	mut offset := ssa.ValueID(0)
	dv := m.values[dest]
	if dv.kind != .instruction {
		return false
	}
	dest_ins := m.instrs[dv.index]
	if dest_ins.op == .get_element_ptr {
		if dest_ins.operands.len != 2 || m.values[dest_ins.operands[1]].kind != .constant {
			return false
		}
		root = dest_ins.operands[0]
		offset = dest_ins.operands[1]
	} else if dest_ins.op != .alloca {
		return false
	}
	rv := m.values[root]
	if rv.kind != .instruction || m.instrs[rv.index].op != .alloca
		|| m.instrs[rv.index].operands.len != 0 || root == src {
		return false
	}
	if m.values[dest].typ != sv.typ {
		return false
	}
	copy_block := m.instrs[m.values[store_id].index].block
	// Every other access to the source precedes the copy, so after the copy
	// nothing tells the two apart.
	for use in m.values[src].uses {
		if use == load_id {
			continue
		}
		if !local_use_is_plain(m, src, use, load_id) || !instr_precedes(m, use, load_id) {
			return false
		}
	}
	// The destination is fresh: before the copy, only accesses outside the
	// copied bytes use it, such as the state byte of an option.
	copy_start := if offset != 0 {
		integer_constant_value(m, m.values[offset]) or { return false }
	} else {
		i64(0)
	}
	copy_end := copy_start + m.type_size(m.type_store.types[sv.typ].elem_type)
	// A whole store before a copy that overwrites the entire destination,
	// such as the zero value an `or` result starts with, is dead when every
	// read of the destination comes after the copy.
	mut dead_inits := []ssa.ValueID{}
	if offset == 0 {
		mut reads_follow := true
		for use in m.values[root].uses {
			u := m.instrs[m.values[use].index]
			if use == store_id || instr_precedes(m, store_id, use) {
				continue
			}
			if u.op == .store && u.operands.len == 2 && u.operands[1] == root
				&& u.operands[0] != root {
				dead_inits << use
			} else {
				reads_follow = false
			}
		}
		if !reads_follow {
			dead_inits.clear()
		}
	}
	for use in m.values[root].uses {
		if use == store_id || (offset != 0 && use == dest) || use in dead_inits {
			continue
		}
		// The local moves to the source's allocation, which must come first.
		if !instr_precedes(m, src, use) {
			return false
		}
		if instr_precedes(m, store_id, use) {
			continue
		}
		u := m.values[use]
		if u.kind != .instruction || m.instrs[u.index].op != .get_element_ptr
			|| !local_use_is_plain(m, root, use, store_id) {
			return false
		}
		field_start := integer_constant_value(m, m.values[m.instrs[u.index].operands[1]]) or {
			return false
		}
		field_end := field_start + m.type_size(m.type_store.types[u.typ].elem_type)
		if field_start < copy_end && copy_start < field_end {
			return false
		}
	}
	if offset != 0 {
		for use in m.values[dest].uses {
			if use != store_id && !instr_precedes(m, store_id, use) {
				return false
			}
		}
	}
	for init in dead_inits {
		init_block := m.instrs[m.values[init].index].block
		m.detach_instruction_uses(init)
		m.blocks[init_block].instrs = m.blocks[init_block].instrs.filter(it != init)
	}
	// Move the destination local where the source was allocated, then give
	// the source's accesses its address.
	src_block := m.instrs[sv.index].block
	root_block := m.instrs[rv.index].block
	m.blocks[root_block].instrs = m.blocks[root_block].instrs.filter(it != root)
	at := m.blocks[src_block].instrs.index(src)
	m.blocks[src_block].instrs.insert(at, root)
	m.instrs[rv.index].block = src_block
	mut target := root
	if offset != 0 {
		// The old field address may be defined after the source's uses.
		target = insert_instr_at(mut m, src_block, at + 1, .get_element_ptr, m.values[dest].typ,
			[root, offset])
		m.replace_uses(dest, target)
	}
	m.replace_uses(src, target)
	// The copy now reads and writes the same bytes.
	m.detach_instruction_uses(store_id)
	m.detach_instruction_uses(load_id)
	m.detach_instruction_uses(src)
	m.blocks[copy_block].instrs = m.blocks[copy_block].instrs.filter(it != store_id
		&& it != load_id)
	m.blocks[src_block].instrs = m.blocks[src_block].instrs.filter(it != src)
	return true
}

// local_use_is_plain reports whether a use of a local only loads or stores
// through it, directly or through one constant field address, keeps its
// address to itself, and does so before `before`.
fn local_use_is_plain(m &ssa.Module, local ssa.ValueID, use ssa.ValueID, before ssa.ValueID) bool {
	u := m.values[use]
	if u.kind != .instruction {
		return false
	}
	ins := m.instrs[u.index]
	match ins.op {
		.load {
			return true
		}
		.store {
			return ins.operands.len == 2 && ins.operands[1] == local && ins.operands[0] != local
		}
		.get_element_ptr {
			if ins.operands.len != 2 || ins.operands[0] != local
				|| m.values[ins.operands[1]].kind != .constant {
				return false
			}
			for reader in u.uses {
				r := m.values[reader]
				if r.kind != .instruction || !instr_precedes(m, reader, before) {
					return false
				}
				op := m.instrs[r.index]
				if op.op == .load {
					continue
				}
				if op.op != .store || op.operands.len != 2 || op.operands[1] != use
					|| op.operands[0] == use {
					return false
				}
			}
			return true
		}
		else {
			return false
		}
	}
}

// instr_precedes reports whether `first` runs before `later` on every path:
// its block dominates the other, and in one block it comes earlier. An
// instruction precedes itself.
fn instr_precedes(m &ssa.Module, first ssa.ValueID, later ssa.ValueID) bool {
	if first == later {
		return true
	}
	fb := m.instrs[m.values[first].index].block
	lb := m.instrs[m.values[later].index].block
	if fb != lb {
		return block_dominates(m, fb, lb) && !block_dominates(m, lb, fb)
	}
	return comes_after(m, fb, first, later)
}

// duplicate_phi_returns returns from each predecessor of a block that only
// returns a phi, as tail duplication does in GCC and LLVM. Phi elimination
// would otherwise copy every incoming value into the phi's home first, a
// whole struct copy for an aggregate result, before the return copied it
// again.
fn duplicate_phi_returns(mut m ssa.Module) {
	if !m.target.uses_native_ssa() {
		return
	}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		for blk in m.funcs[fi].blocks {
			ids := m.blocks[blk].instrs
			if ids.len != 2 {
				continue
			}
			pv := m.values[ids[0]]
			rv := m.values[ids[1]]
			if pv.kind != .instruction || rv.kind != .instruction {
				continue
			}
			phi := m.instrs[pv.index]
			ret := m.instrs[rv.index]
			if phi.op != .phi || ret.op != .ret || ret.operands.len != 1 || ret.operands[0] != ids[0] {
				continue
			}
			mut kept := []ssa.ValueID{}
			for i := 0; i + 1 < phi.operands.len; i += 2 {
				value := phi.operands[i]
				pred := int(phi.operands[i + 1])
				pred_ids := m.blocks[pred].instrs
				if pred_ids.len > 0 {
					last := m.values[pred_ids.last()]
					if last.kind == .instruction {
						term := m.instrs[last.index]
						if term.op == .jmp && term.operands.len == 1 && int(term.operands[0]) == blk {
							m.rewrite_instruction(pred_ids.last(), .ret, [value])
							changed = true
							continue
						}
					}
				}
				kept << value
				kept << phi.operands[i + 1]
			}
			if kept.len != phi.operands.len {
				m.rewrite_instruction(ids[0], .phi, kept)
			}
		}
	}
	if changed {
		build_cfg(mut m)
		// Keep the dominator tree the verifier reads in step with the edges.
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)
	}
}
