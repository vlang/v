module arm64

import v.ssa

// A return block can build a fresh struct directly in the caller's x8 buffer.
// Only consider a local defined in this block. Its address cannot reach a
// successor, and the final load is already known to feed just the return.
fn (mut g Gen) forward_local_return(ids []ssa.ValueID) {
	if ids.len < 4 { return }
	load_id := ids[ids.len - 2]
	if g.value_home_reg(load_id) != folded_copy_home { return }
	ret := g.m.values[ids.last()]
	if ret.kind != .instruction || g.m.instrs[ret.index].op != .ret { return }
	load := g.m.instrs[g.m.values[load_id].index]
	if load.atomic_ord != .not_atomic || load.typ != g.cur_func_ret_type { return }
	slot := load.operands[0]
	if g.ptr_elem_type(slot) != g.cur_func_ret_type || g.m.type_align(g.cur_func_ret_type) > 16 {
		return
	}
	mut stores := 0
	for i := ids.len - 3; i >= 0; i-- {
		id := ids[i]
		v := g.m.values[id]
		if v.kind != .instruction { return }
		inst := g.m.instrs[v.index]
		if inst.atomic_ord != .not_atomic { return }
		if id == slot {
			if inst.op != .alloca || inst.operands.len != 0 || stores == 0 { return }
			// A preceding producer may already write into this local's frame slot.
			if i > 0 && g.value_home_reg(ids[i - 1]) == init_copy_home { return }
			g.regalloc_assign_home(slot, return_buffer_home, 0)
			g.regalloc_assign_home(load_id, return_buffer_home, 0)
			return
		}
		// Permit a nested local (e.g. an option payload), but no calls,
		// escaping addresses or reads through a potential alias of x8.
		match inst.op {
			.alloca {
				if inst.operands.len != 0 { return }
			}
			.get_element_ptr {
				if inst.operands.len != 2 || g.m.values[inst.operands[1]].kind != .constant
					|| !g.is_local_alloca(inst.operands[0]) {
					return
				}
			}
			.load {
				if inst.operands.len != 1 || inst.operands[0] == slot
					|| !g.is_local_alloca(inst.operands[0]) {
					return
				}
			}
			.add, .sub, .mul, .and_, .or_, .xor, .trunc, .zext, .sext {
				for operand in inst.operands {
					if g.is_result_address(operand, slot) { return }
				}
			}
			.store {
				if inst.operands.len != 2 { return }
				base := g.return_store_base(inst, slot) or { return }
				if base == slot {
					stores++
					// A spilled result pointer needs reloading for each store.
					if g.cur_func_sret_reg == 0 && stores > 3 { return }
				}
			}
			else { return }
		}
	}
}

fn (g &Gen) is_local_alloca(id ssa.ValueID) bool {
	v := g.m.values[id]
	return v.kind == .instruction && g.m.instrs[v.index].op == .alloca
}

// Check the actual byte range, including aggregate payloads. A stack
// allocation may have padding that is unavailable in the return buffer.
fn (g &Gen) return_store_base(store ssa.Instruction, slot ssa.ValueID) ?ssa.ValueID {
	src, dst := store.operands[0], store.operands[1]
	if g.is_result_address(src, slot) { return none }
	value := g.m.values[src]
	mut base := dst
	mut offset := u32(0)
	ptr := g.m.values[dst]
	if ptr.kind != .instruction { return none }
	addr := g.m.instrs[ptr.index]
	if addr.op == .get_element_ptr {
		if addr.operands.len != 2 { return none }
		base = addr.operands[0]
		offset = g.unsigned_imm12(addr.operands[1]) or { return none }
	}
	if !g.is_local_alloca(base) { return none }
	if base == slot {
		width := g.m.type_size(g.ptr_elem_type(dst))
		if width <= 0 || int(offset) + width > g.m.type_size(g.cur_func_ret_type)
			|| (width < 8 && width !in [1, 2, 4])
			|| (g.is_aggregate_type(value.typ) && g.m.type_size(value.typ) > width) {
			return none
		}
	}
	return base
}

// Only direct field projections are admitted by forward_local_return.
fn (g &Gen) is_result_address(id ssa.ValueID, slot ssa.ValueID) bool {
	if id == slot { return true }
	v := g.m.values[id]
	if v.kind != .instruction { return false }
	inst := g.m.instrs[v.index]
	return inst.op == .get_element_ptr && inst.operands.len == 2 && inst.operands[0] == slot
}

fn (g &Gen) is_local_field(id ssa.ValueID) bool {
	v := g.m.values[id]
	if v.kind != .instruction { return false }
	inst := g.m.instrs[v.index]
	return inst.op == .get_element_ptr && inst.operands.len == 2
		&& g.is_local_alloca(inst.operands[0])
}
