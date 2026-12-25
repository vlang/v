module optimize

import v.ssa

// sroa performs scalar replacement of aggregates. A small, non-escaping
// struct/array alloca accessed only by constant-offset scalar field or element
// addresses is split into one scalar alloca per accessed piece; each new alloca
// has only direct loads and stores, so a subsequent mem2reg run can promote the
// pieces to SSA registers. Slots with no readable bytes are also dropped.
//
// Supported subset:
//   - fixed-size alloca (no operands) of a struct_t or array_t,
//     size <= sroa_max_slot_size and at most sroa_max_pieces distinct pieces;
//   - roots.escaped[slot] == false;
//   - every use of slot is a get_element_ptr with a constant integer byte
//     offset and a scalar pointee type, whose only users are loads/stores of
//     exactly that scalar type;
//   - pieces are pairwise non-overlapping and fit inside the slot.
//
// Conservatively skipped: whole-aggregate loads/stores, nested aggregate
// fields, non-constant offsets, GEP chains, bitcasts, type-punned field reads,
// atomic/volatile accesses, and escaping slots. Those remain intact for the
// generic memory pass instead of risking a partial split.
pub fn sroa(mut m ssa.Module) bool {
	build_cfg(mut m)
	rebuild_use_lists(mut m)
	mut roots := MemoryRoots{
		root:       []int{len: m.values.len}
		escaped:    []bool{len: m.values.len}
		read:       []bool{len: m.values.len}
		field_base: []int{len: m.values.len}
		field_off:  []i64{len: m.values.len}
		field_size: []int{len: m.values.len}
	}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		if m.funcs[fi].blocks.len == 0 {
			continue
		}
		memory_roots(m, fi, mut roots)
		if sroa_function(mut m, fi, &roots) {
			changed = true
			rebuild_use_lists(mut m)
		}
	}
	if changed {
		rebuild_use_lists(mut m)
	}
	return changed
}

const sroa_max_slot_size = 64
const sroa_max_pieces = 8

struct SroaPiece {
mut:
	offset int
	size   int
	typ    ssa.TypeID
	alloc  ssa.ValueID
}

fn sroa_is_aggregate_alloca(m &ssa.Module, slot ssa.ValueID) bool {
	if slot <= 0 || int(slot) >= m.values.len || m.values[slot].kind != .instruction {
		return false
	}
	ins := m.instrs[m.values[slot].index]
	if ins.op != .alloca || ins.operands.len != 0 {
		return false
	}
	ptr := m.type_store.types[ins.typ]
	if ptr.kind != .ptr_t || ptr.elem_type <= 0 || int(ptr.elem_type) >= m.type_store.types.len {
		return false
	}
	elem := m.type_store.types[ptr.elem_type]
	if elem.kind !in [.struct_t, .array_t] {
		return false
	}
	size := m.type_size(ptr.elem_type)
	return size > 0 && size <= sroa_max_slot_size
}

// sroa_collect checks whether `slot` can be split and returns the scalar pieces
// together with their constant-offset GEPs and the GEPs' byte offsets.
fn sroa_collect(m &ssa.Module, slot ssa.ValueID) ([]SroaPiece, []ssa.ValueID, []i64, bool) {
	mut pieces := []SroaPiece{}
	mut geps := []ssa.ValueID{}
	mut gep_offs := []i64{}
	if !sroa_is_aggregate_alloca(m, slot) {
		return pieces, geps, gep_offs, false
	}
	slot_size := m.type_size(m.type_store.types[m.instrs[m.values[slot].index].typ].elem_type)
	for use in m.values[slot].uses {
		if use <= 0 || int(use) >= m.values.len || m.values[use].kind != .instruction {
			return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
		}
		uv := m.values[use]
		gep := m.instrs[uv.index]
		if gep.op != .get_element_ptr || gep.operands.len != 2 || gep.operands[0] != slot {
			return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
		}
		off := integer_constant_value(m, m.values[gep.operands[1]]) or {
			return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
		}
		gep_typ := m.type_store.types[uv.typ]
		if gep_typ.kind != .ptr_t || gep_typ.elem_type <= 0
			|| int(gep_typ.elem_type) >= m.type_store.types.len {
			return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
		}
		field_typ := gep_typ.elem_type
		if !memory_is_scalar(m, field_typ) {
			return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
		}
		size := m.type_size(field_typ)
		if size !in [1, 2, 4, 8] || off < 0 || off + size > slot_size {
			return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
		}
		for reader in uv.uses {
			if reader <= 0 || int(reader) >= m.values.len || m.values[reader].kind != .instruction {
				return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
			}
			op := m.instrs[m.values[reader].index]
			if op.op == .load {
				if op.operands.len != 1 || op.operands[0] != use
					|| m.values[reader].typ != field_typ {
					return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
				}
			} else if op.op == .store {
				if op.operands.len != 2 || op.operands[1] != use
					|| op.operands[0] == use || m.values[op.operands[0]].typ != field_typ {
					return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
				}
			} else {
				return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
			}
		}
		mut shared := false
		for piece in pieces {
			if piece.offset == int(off) {
				if piece.typ != field_typ {
					return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
				}
				shared = true
			} else if int(off) < piece.offset + piece.size && piece.offset < int(off) + size {
				return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
			}
		}
		geps << use
		gep_offs << off
		if !shared {
			pieces << SroaPiece{
				offset: int(off)
				size:   size
				typ:    field_typ
			}
		}
	}
	if pieces.len == 0 || pieces.len > sroa_max_pieces {
		return []SroaPiece{}, []ssa.ValueID{}, []i64{}, false
	}
	return pieces, geps, gep_offs, true
}

// sroa_drop_dead_slots removes stores to non-escaping aggregate slots that no
// load can observe, together with those slots and their field addresses.
fn sroa_drop_dead_slots(m &ssa.Module, fi int, roots &MemoryRoots) map[ssa.ValueID]bool {
	mut dead := map[ssa.ValueID]bool{}
	mut read := []bool{len: m.values.len}
	for blk in m.funcs[fi].blocks {
		for val_id in m.blocks[blk].instrs {
			v := m.values[val_id]
			if v.kind != .instruction || m.instrs[v.index].op != .load {
				continue
			}
			addr := m.instrs[v.index].operands[0]
			if addr > 0 && int(addr) < roots.root.len && roots.root[addr] != 0 {
				read[roots.root[addr]] = true
			}
		}
	}
	for blk in m.funcs[fi].blocks {
		for val_id in m.blocks[blk].instrs {
			v := m.values[val_id]
			if v.kind != .instruction || m.instrs[v.index].op != .alloca {
				continue
			}
			if read[val_id] || roots.escaped[val_id] || !sroa_is_aggregate_alloca(m, val_id) {
				continue
			}
			dead[val_id] = true
			for blk2 in m.funcs[fi].blocks {
				for id in m.blocks[blk2].instrs {
					iv := m.values[id]
					if iv.kind != .instruction {
						continue
					}
					ins := m.instrs[iv.index]
					if ins.op !in [.store, .get_element_ptr] || ins.operands.len < 2 {
						continue
					}
					addr := if ins.op == .store { ins.operands[1] } else { ins.operands[0] }
					root := if addr > 0 && int(addr) < roots.root.len {
						roots.root[addr]
					} else {
						0
					}
					if root == val_id {
						dead[id] = true
					}
				}
			}
		}
	}
	return dead
}

fn sroa_function(mut m ssa.Module, fi int, roots &MemoryRoots) bool {
	mut dead := sroa_drop_dead_slots(m, fi, roots)
	mut slots := []ssa.ValueID{}
	for blk in m.funcs[fi].blocks {
		for val_id in m.blocks[blk].instrs {
			if dead[val_id] {
				continue
			}
			v := m.values[val_id]
			if v.kind == .instruction && m.instrs[v.index].op == .alloca
				&& !roots.escaped[val_id] && sroa_is_aggregate_alloca(m, val_id) {
				slots << val_id
			}
		}
	}
	for slot in slots {
		if dead[slot] {
			continue
		}
		mut pieces, geps, gep_offs, ok := sroa_collect(m, slot)
		if !ok {
			continue
		}
		slot_blk := m.instrs[m.values[slot].index].block
		mut at := m.blocks[slot_blk].instrs.index(slot) + 1
		for i in 0 .. pieces.len {
			ptr_typ := m.type_store.get_ptr(pieces[i].typ)
			pieces[i].alloc = insert_instr_at(mut m, slot_blk, at, .alloca, ptr_typ, [])
			at++
		}
		for i, gep in geps {
			dead[gep] = true
			// Redirect every GEP, including duplicate offsets sharing a piece.
			for piece in pieces {
				if piece.offset == int(gep_offs[i]) {
					m.replace_uses(gep, piece.alloc)
					break
				}
			}
		}
		dead[slot] = true
	}
	if dead.len == 0 {
		return false
	}
	for id, _ in dead {
		m.detach_instruction_uses(id)
	}
	for blk in m.funcs[fi].blocks {
		m.blocks[blk].instrs = m.blocks[blk].instrs.filter(it !in dead)
	}
	return true
}
