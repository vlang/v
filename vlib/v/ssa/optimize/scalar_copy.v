module optimize

import v.ssa

// Fixed-size copies into or out of a scalar local, after LLVM's InstCombine.
//
// `vmemcpy(&word, p, 8)` stays a call to memcpy and keeps `word` in memory.
// A copy of exactly the local's size becomes a load and a store, which
// mem2reg can then promote. The null page checks the inlined vmemcpy runs on
// its pointers are always false for the address of a local.

// alloca_root returns the local a pointer is a (bit)cast of, or 0.
fn alloca_root(m &ssa.Module, id ssa.ValueID) ssa.ValueID {
	mut cur := id
	for _ in 0 .. 4 {
		v := m.values[cur]
		if v.kind != .instruction {
			return 0
		}
		ins := m.instrs[v.index]
		if ins.op == .alloca {
			return cur
		}
		if ins.op != .bitcast || ins.operands.len != 1 {
			return 0
		}
		cur = ins.operands[0]
	}
	return 0
}

// constant_through_casts reads an integer constant behind width casts, which
// promoted arguments of inlined calls still carry.
fn constant_through_casts(m &ssa.Module, id ssa.ValueID) ?i64 {
	mut cur := id
	for _ in 0 .. 4 {
		v := m.values[cur]
		if v.kind == .constant {
			return integer_constant_value(m, v)
		}
		if v.kind != .instruction {
			return none
		}
		ins := m.instrs[v.index]
		if ins.op !in [.bitcast, .zext, .sext] || ins.operands.len != 1 {
			return none
		}
		cur = ins.operands[0]
	}
	return none
}

// scalar_slot_type returns the element type of a local that holds one scalar
// of exactly `size` bytes, or 0.
fn scalar_slot_type(m &ssa.Module, slot ssa.ValueID, size i64) ssa.TypeID {
	if slot == 0 || m.instrs[m.values[slot].index].operands.len != 0 {
		return 0
	}
	ptr := m.type_store.types[m.values[slot].typ]
	if ptr.kind != .ptr_t || !memory_is_scalar(m, ptr.elem_type)
		|| m.type_size(ptr.elem_type) != size {
		return 0
	}
	return ptr.elem_type
}

// insert_instr_at adds an instruction at position `at` of a block.
fn insert_instr_at(mut m ssa.Module, blk ssa.BlockID, at int, op ssa.OpCode, typ ssa.TypeID, operands []ssa.ValueID) ssa.ValueID {
	id := m.add_instr(op, blk, typ, operands)
	count := m.blocks[blk].instrs.len
	m.blocks[blk].instrs.trim(count - 1)
	m.blocks[blk].instrs.insert(at, id)
	return id
}

// lower_scalar_copies rewrites native scalar-sized memcpy calls on locals and
// folds null page tests of local addresses. It runs after mem2reg, when
// inlined arguments name their locals directly. Use lists must be current.
fn lower_scalar_copies(mut m ssa.Module) bool {
	if !m.target.uses_native_ssa() {
		return false
	}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		for blk_id in m.funcs[fi].blocks {
			mut i := 0
			for i < m.blocks[blk_id].instrs.len {
				val_id := m.blocks[blk_id].instrs[i]
				i++
				v := m.values[val_id]
				if v.kind != .instruction {
					continue
				}
				instr := m.instrs[v.index]
				if instr.op in [.ult, .uge] && instr.operands.len == 2 {
					limit := integer_constant_value(m, m.values[instr.operands[1]]) or { continue }
					// The first pages are never mapped, so no local lives there.
					if limit > 0 && limit <= 65536 && alloca_root(m, instr.operands[0]) != 0 {
						m.replace_uses(val_id, m.get_or_add_const(v.typ, if instr.op == .ult {
							'0'
						} else {
							'1'
						}))
						changed = true
					}
					continue
				}
				if instr.op != .call || instr.operands.len != 4 {
					continue
				}
				callee := m.values[instr.operands[0]]
				if callee.kind != .func_ref || callee.name !in ['memcpy', 'memmove']
					|| callee.index < 0 || callee.index >= m.funcs.len
					|| m.funcs[callee.index].blocks.len != 0 {
					continue
				}
				size := constant_through_casts(m, instr.operands[3]) or { continue }
				dst := instr.operands[1]
				src := instr.operands[2]
				dst_slot := alloca_root(m, dst)
				src_slot := alloca_root(m, src)
				mut elem := scalar_slot_type(m, dst_slot, size)
				into_local := elem != 0
				if !into_local {
					elem = scalar_slot_type(m, src_slot, size)
					if elem == 0 {
						continue
					}
				}
				ptr := m.type_store.get_ptr(elem)
				at := i - 1
				// memcpy returns its destination.
				if v.uses.len != 0 {
					if m.values[dst].typ != v.typ {
						continue
					}
					m.replace_uses(val_id, dst)
				}
				m.detach_instruction_uses(val_id)
				m.blocks[blk_id].instrs.delete(at)
				if into_local {
					from := insert_instr_at(mut m, blk_id, at, .bitcast, ptr, [src])
					word := insert_instr_at(mut m, blk_id, at + 1, .load, elem, [from])
					insert_instr_at(mut m, blk_id, at + 2, .store, 0, [word, dst_slot])
				} else {
					word := insert_instr_at(mut m, blk_id, at, .load, elem, [src_slot])
					to := insert_instr_at(mut m, blk_id, at + 1, .bitcast, ptr, [dst])
					insert_instr_at(mut m, blk_id, at + 2, .store, 0, [word, to])
				}
				i = at + 3
				changed = true
			}
		}
	}
	return changed
}
