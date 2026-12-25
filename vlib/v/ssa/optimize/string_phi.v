module optimize

import v.ssa

// Scalar replacement of string phis, after LLVM's SROA.
//
// `t := n.text()` with an inlined accessor merges its returns in a phi of
// the 24-byte string type. Phi elimination copied the whole string on every
// incoming edge, and `t.len` was then read back through a stack slot. A
// string phi whose incoming values are literals built in place
// (`inline_string_init`) or loads now becomes three scalar phis, one per
// field, which can live in registers.

// string_fields returns the field offsets and types of a small struct whose
// fields are all scalars: the native string layout {str, len, is_lit}, and
// options and results of a scalar (state, payload), which inlined `?T`
// helpers merge in the same way. Other types give none.
fn string_fields(m &ssa.Module, typ ssa.TypeID) ?([]i64, []ssa.TypeID) {
	if typ <= 0 || typ >= m.type_store.types.len {
		return none
	}
	t := m.type_store.types[typ]
	if t.kind != .struct_t || t.fields.len == 0 || t.fields.len > 4 || m.type_size(typ) > 32 {
		return none
	}
	mut offsets := []i64{cap: t.fields.len}
	for i in 0 .. t.fields.len {
		if !memory_is_scalar(m, t.fields[i]) {
			return none
		}
		offsets << i64(m.struct_field_offset(typ, i))
	}
	return offsets, t.fields
}

// split_string_phis applies the rewrite to every native function.
fn split_string_phis(mut m ssa.Module) {
	if !m.target.uses_native_ssa() {
		return
	}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		for blk in m.funcs[fi].blocks {
			for id in m.blocks[blk].instrs.clone() {
				v := m.values[id]
				if v.kind != .instruction || m.instrs[v.index].op != .phi {
					continue
				}
				if split_string_phi(mut m, int(blk), id) {
					changed = true
				}
			}
		}
	}
	if changed {
		rebuild_use_lists(mut m)
	}
}

fn split_string_phi(mut m ssa.Module, blk int, phi_id ssa.ValueID) bool {
	offsets, types := string_fields(m, m.values[phi_id].typ) or { return false }
	n := offsets.len
	is_string := m.type_store.types[m.values[phi_id].typ].field_names == ['str', 'len', 'is_lit']
	phi := m.instrs[m.values[phi_id].index]
	if phi.operands.len < 4 {
		return false
	}
	// Other structs cannot be rebuilt from their field phis: every use must
	// be a store into a slot that is read field by field.
	if !is_string {
		for use in m.values[phi_id].uses {
			u := m.values[use]
			if u.kind != .instruction {
				return false
			}
			st := m.instrs[u.index]
			if st.op != .store || st.operands.len != 2 || st.operands[0] != phi_id {
				return false
			}
			init := single_store_struct_slot(m, st.operands[1]) or { return false }
			if init != use || !slot_reads_only_fields(m, st.operands[1], use, offsets, types) {
				return false
			}
		}
	}
	// Every incoming value must expose its fields without a memory copy.
	for i := 0; i + 1 < phi.operands.len; i += 2 {
		iv := m.values[phi.operands[i]]
		if iv.kind != .instruction {
			return false
		}
		ins := m.instrs[iv.index]
		if !(is_string && ins.op == .inline_string_init && ins.operands.len == 3)
			&& !(ins.op == .load && ins.operands.len == 1) {
			return false
		}
	}
	// The fields of each incoming value, by operand position.
	mut fields := [][]ssa.ValueID{len: n}
	for i := 0; i + 1 < phi.operands.len; i += 2 {
		incoming := phi.operands[i]
		ins := m.instrs[m.values[incoming].index]
		if ins.op == .inline_string_init {
			for f in 0 .. n {
				fields[f] << ins.operands[f]
			}
			continue
		}
		// Load the fields right after the whole load; memory is the same there.
		src := ins.operands[0]
		lb := ins.block
		mut at := m.blocks[lb].instrs.index(incoming) + 1
		for f in 0 .. n {
			addr := insert_instr_at(mut m, lb, at, .get_element_ptr, m.type_store.get_ptr(types[f]),
				[src, m.get_or_add_const(m.type_store.get_int(64), '${offsets[f]}')])
			value := insert_instr_at(mut m, lb, at + 1, .load, types[f], [addr])
			at += 2
			fields[f] << value
		}
	}
	// One phi per field, at the top of the block.
	mut field_phis := []ssa.ValueID{cap: n}
	for f := n - 1; f >= 0; f-- {
		mut ops := []ssa.ValueID{cap: phi.operands.len}
		for i := 0; i + 1 < phi.operands.len; i += 2 {
			ops << fields[f][i / 2]
			ops << phi.operands[i + 1]
		}
		field_phis.prepend(m.add_instr_front(.phi, blk, types[f], ops))
	}
	// Field reads through a slot written once from the phi take the field
	// phis directly; anything else gets the string rebuilt from them.
	mut dead := map[ssa.ValueID]bool{}
	for use in m.values[phi_id].uses.clone() {
		u := m.values[use]
		if u.kind != .instruction {
			continue
		}
		st := m.instrs[u.index]
		if st.op != .store || st.operands.len != 2 || st.operands[0] != phi_id {
			continue
		}
		slot := st.operands[1]
		init := single_store_struct_slot(m, slot) or { continue }
		if init != use || !slot_reads_only_fields(m, slot, use, offsets, types) {
			continue
		}
		for su in m.values[slot].uses {
			if su == use {
				continue
			}
			gep := m.instrs[m.values[su].index]
			offset := integer_constant_value(m, m.values[gep.operands[1]]) or { continue }
			f := offsets.index(offset)
			for reader in m.values[su].uses {
				m.replace_uses(reader, field_phis[f])
				dead[reader] = true
			}
			dead[su] = true
		}
		dead[use] = true
		dead[slot] = true
	}
	if m.values[phi_id].uses.any(!(it in dead)) {
		// Rebuild the string for its remaining users, after the phis.
		mut first := 0
		ids := m.blocks[blk].instrs
		for first < ids.len && m.values[ids[first]].kind == .instruction
			&& m.instrs[m.values[ids[first]].index].op == .phi {
			first++
		}
		rebuilt := insert_instr_at(mut m, blk, first, .inline_string_init, m.values[phi_id].typ,
			field_phis)
		for use in m.values[phi_id].uses.clone() {
			if use in dead {
				continue
			}
			mut ins := m.instrs[m.values[use].index]
			for oi in 0 .. ins.operands.len {
				if ins.operands[oi] == phi_id && ins.is_value_operand(oi) {
					m.instrs[m.values[use].index].operands[oi] = rebuilt
				}
			}
		}
	}
	dead[phi_id] = true
	// A whole load that only fed the phi is dead now; leaving it would keep
	// its slot looking read and block forwarding of the field stores.
	for i := 0; i + 1 < phi.operands.len; i += 2 {
		incoming := phi.operands[i]
		iv := m.values[incoming]
		if iv.kind == .instruction && m.instrs[iv.index].op == .load
			&& iv.uses.all(it == phi_id || it in dead) {
			dead[incoming] = true
		}
	}
	for id, _ in dead {
		m.detach_instruction_uses(id)
	}
	for b in m.funcs[m.blocks[blk].parent].blocks {
		m.blocks[b].instrs = m.blocks[b].instrs.filter(it !in dead)
	}
	return true
}

// slot_reads_only_fields reports whether a slot's uses, besides its store,
// are constant field addresses of the string fields read with their types.
fn slot_reads_only_fields(m &ssa.Module, slot ssa.ValueID, store ssa.ValueID, offsets []i64, types []ssa.TypeID) bool {
	// Only a private local holds nothing but the phi; a field of a param or
	// a global must keep its store.
	sv := m.values[slot]
	if sv.kind != .instruction || m.instrs[sv.index].op != .alloca {
		return false
	}
	store_block := m.instrs[m.values[store].index].block
	store_pos := m.blocks[store_block].instrs.index(store)
	for use in m.values[slot].uses {
		if use == store {
			continue
		}
		u := m.values[use]
		gep := m.instrs[u.index]
		if gep.op != .get_element_ptr || gep.operands.len != 2 {
			return false
		}
		offset := integer_constant_value(m, m.values[gep.operands[1]]) or { return false }
		f := offsets.index(offset)
		if f < 0 {
			return false
		}
		for reader in u.uses {
			r := m.values[reader]
			if r.kind != .instruction || m.instrs[r.index].op != .load || r.typ != types[f] {
				return false
			}
			// Each read must see this store: a read the store does not
			// dominate sees an older value or none.
			rb := m.instrs[r.index].block
			if rb == store_block {
				if m.blocks[rb].instrs.index(reader) < store_pos {
					return false
				}
			} else if !block_dominates(m, store_block, rb) {
				return false
			}
		}
	}
	return true
}
