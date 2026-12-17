module optimize

import v.ssa

// Load forwarding for immutable struct copies, after LLVM's SROA and LICM.
//
// A by-value string or array parameter is stored to a private slot, and
// every `s.len` or `a.data` is a load from that slot, inside loops included.
// When the slot is written once and its address never escapes, every field
// read sees the initial bytes. Load each read field once after the store;
// the value can then live in a register instead of being reloaded.

struct FieldGroup {
	offset i64
	typ    ssa.TypeID
mut:
	loads    []ssa.ValueID
	in_loop  bool
	template ssa.ValueID // one of the original GEPs, for its offset operand and type
}

// A forwarded copy keeps at most this many fields in registers.
const hoist_forward_fields = 6

// hoist_immutable_struct_fields applies the forwarding to every ARM64 function.
fn hoist_immutable_struct_fields(mut m ssa.Module) {
	if m.target.arch != 'arm64' {
		return
	}
	mut in_loop := []int{len: m.blocks.len}
	mut stamp := 0
	mut work := []int{}
	mut changed := false
	mut groups := []FieldGroup{}
	mut dead := map[ssa.ValueID]bool{}
	for fi in 0 .. m.funcs.len {
		func := m.funcs[fi]
		if func.blocks.len < 2 {
			continue
		}
		entry := func.blocks[0]
		if m.blocks[entry].preds.len != 0 {
			continue
		}
		// Collect the candidate slots first; most functions have none.
		mut slots := []ssa.ValueID{}
		for blk in func.blocks {
			for id in m.blocks[blk].instrs {
				v := m.values[id]
				if v.kind != .instruction || m.instrs[v.index].op != .alloca
					|| m.instrs[v.index].operands.len != 0 {
					continue
				}
				ptr := m.type_store.types[v.typ]
				if ptr.kind != .ptr_t || ptr.elem_type <= 0
					|| m.type_store.types[ptr.elem_type].kind != .struct_t {
					continue
				}
				slots << id
			}
		}
		if slots.len == 0 {
			continue
		}
		// Mark the blocks of natural loops: a back edge u -> h where h dominates u.
		stamp++
		for h in func.blocks {
			for u in m.blocks[h].preds {
				if !block_dominates(m, h, u) {
					continue
				}
				work.clear()
				work << u
				in_loop[h] = stamp
				for work.len > 0 {
					b := work.pop()
					if b < 0 || b >= m.blocks.len || in_loop[b] == stamp {
						continue
					}
					in_loop[b] = stamp
					for p in m.blocks[b].preds {
						work << p
					}
				}
			}
		}
		for slot in slots {
			init := single_store_struct_slot(m, slot) or { continue }
			init_block := m.instrs[m.values[init].index].block
			// A copy of `*src` read only field by field needs none of its
			// other bytes: load those fields from `src` at the copy instead.
			mut src := ssa.ValueID(0)
			copied := m.values[m.instrs[m.values[init].index].operands[0]]
			if copied.kind == .instruction && m.instrs[copied.index].op == .load
				&& m.instrs[copied.index].operands.len == 1
				&& memory_unchanged_between(m, init_block, m.instrs[m.values[init].index].operands[0], init) {
				src = m.instrs[copied.index].operands[0]
			}
			groups.clear()
			for use in m.values[slot].uses {
				u := m.values[use]
				if u.kind != .instruction {
					continue
				}
				gep := m.instrs[u.index]
				if gep.op != .get_element_ptr {
					if use != init {
						src = 0
					}
					continue
				}
				offset := integer_constant_value(m, m.values[gep.operands[1]]) or {
					src = 0
					continue
				}
				ptr := m.type_store.types[u.typ]
				if ptr.kind != .ptr_t || !memory_is_scalar(m, ptr.elem_type) {
					src = 0
					continue
				}
				mut gi := -1
				for i, g in groups {
					if g.offset == offset && g.typ == u.typ {
						gi = i
						break
					}
				}
				if gi < 0 {
					groups << FieldGroup{
						offset:   offset
						typ:      u.typ
						template: use
					}
					gi = groups.len - 1
				}
				for reader in u.uses {
					r := m.values[reader]
					if r.kind != .instruction || m.instrs[r.index].op != .load
						|| r.typ != ptr.elem_type {
						src = 0
						continue
					}
					groups[gi].loads << reader
					if in_loop[m.instrs[r.index].block] == stamp {
						groups[gi].in_loop = true
					}
				}
			}
			mut at := m.blocks[init_block].instrs.index(init)
			if at < 0 {
				continue
			}
			// Replacing every read lets the copy die; keep wide records copied.
			forward := src != 0 && groups.len <= hoist_forward_fields
			if !forward && m.instrs[m.values[slot].index].block != entry {
				continue
			}
			base := if forward { src } else { slot }
			for g in groups {
				// A single read outside loops gains nothing from a register.
				if g.loads.len == 0 || (!forward && g.loads.len < 2 && !g.in_loop) {
					continue
				}
				template := m.instrs[m.values[g.template].index]
				elem := m.type_store.types[g.typ].elem_type
				addr := m.add_instr(.get_element_ptr, init_block, g.typ, [base, template.operands[1]])
				value := m.add_instr(.load, init_block, elem, [addr])
				// add_instr appended both; move them right after the initializer.
				count := m.blocks[init_block].instrs.len
				m.blocks[init_block].instrs.trim(count - 2)
				m.blocks[init_block].instrs.insert(at + 1, addr)
				m.blocks[init_block].instrs.insert(at + 2, value)
				at += 2
				for load in g.loads {
					m.replace_uses(load, value)
					if forward {
						dead[load] = true
					}
				}
				changed = true
			}
			if forward {
				// Nothing reads the copy now: drop it with its field addresses.
				for use in m.values[slot].uses {
					dead[use] = true
				}
				dead[slot] = true
				value := m.instrs[m.values[init].index].operands[0]
				if m.values[value].uses.len == 1 {
					dead[value] = true
				}
			}
		}
		if dead.len > 0 {
			// Use lists still name the removed instructions.
			changed = true
			for blk in func.blocks {
				m.blocks[blk].instrs = m.blocks[blk].instrs.filter(it !in dead)
			}
			dead.clear()
		}
	}
	if changed {
		rebuild_use_lists(mut m)
	}
}

// block_dominates reports whether block `a` dominates block `b`.
fn block_dominates(m &ssa.Module, a int, b int) bool {
	mut block := b
	for {
		if block == a {
			return true
		}
		if block < 0 || block >= m.blocks.len {
			return false
		}
		next := m.blocks[block].idom
		if next == block || next < 0 {
			return false
		}
		block = next
	}
	return false
}

// single_store_struct_slot returns the only store to a private struct slot
// whose other uses read it, directly or through constant field addresses.
// The store must dominate those reads. Unlike immutable_struct_init the slot
// may live in any block: each read sees the latest execution of the store.
fn single_store_struct_slot(m &ssa.Module, slot ssa.ValueID) ?ssa.ValueID {
	v := m.values[slot]
	if v.uses.len > 64 {
		return none
	}
	mut init := ssa.ValueID(0)
	for id in v.uses {
		u := m.values[id]
		if u.kind != .instruction {
			return none
		}
		op := m.instrs[u.index]
		match op.op {
			.store {
				if init != 0 || op.operands.len != 2 || op.operands[1] != slot
					|| op.operands[0] == slot {
					return none
				}
				init = id
			}
			.get_element_ptr {
				if op.operands.len != 2 || op.operands[0] != slot || op.operands[1] == slot {
					return none
				}
				for use in u.uses {
					reader := m.values[use]
					if reader.kind != .instruction || m.instrs[reader.index].op != .load {
						return none
					}
				}
			}
			.load {}
			else {
				return none
			}
		}
	}
	if init == 0 {
		return none
	}
	block := m.instrs[m.values[init].index].block
	for id in v.uses {
		if id == init {
			continue
		}
		mut b := m.instrs[m.values[id].index].block
		if b != block && !block_dominates(m, block, b) {
			return none
		}
		if b == block {
			// Field reads go through their GEP; check the readers' order.
			for reader in instruction_readers(m, id) {
				if m.instrs[m.values[reader].index].block == block
					&& !comes_after(m, block, init, reader) {
					return none
				}
			}
			if m.instrs[m.values[id].index].op == .load && !comes_after(m, block, init, id) {
				return none
			}
		}
	}
	// Readers of field addresses in other blocks must also be dominated.
	for id in v.uses {
		if m.instrs[m.values[id].index].op != .get_element_ptr {
			continue
		}
		for reader in m.values[id].uses {
			b := m.instrs[m.values[reader].index].block
			if b != block && !block_dominates(m, block, b) {
				return none
			}
			if b == block && !comes_after(m, block, init, reader) {
				return none
			}
		}
	}
	return init
}

fn instruction_readers(m &ssa.Module, id ssa.ValueID) []ssa.ValueID {
	if m.instrs[m.values[id].index].op != .get_element_ptr {
		return []
	}
	return m.values[id].uses
}

// memory_unchanged_between reports whether `first` precedes `later` in
// `block` with no instruction between them that may write memory, so a
// load from the address `first` read returns the same bytes at `later`.
fn memory_unchanged_between(m &ssa.Module, block int, first ssa.ValueID, later ssa.ValueID) bool {
	if m.values[first].kind != .instruction || m.instrs[m.values[first].index].block != block {
		return false
	}
	mut seen := false
	for id in m.blocks[block].instrs {
		if id == later {
			return seen
		}
		if id == first {
			seen = true
			continue
		}
		if !seen {
			continue
		}
		v := m.values[id]
		if v.kind != .instruction {
			continue
		}
		op := m.instrs[v.index].op
		if op == .store || memory_operation_may_write(op) {
			return false
		}
	}
	return false
}

// comes_after reports whether `later` follows `first` in `block`.
fn comes_after(m &ssa.Module, block int, first ssa.ValueID, later ssa.ValueID) bool {
	for id in m.blocks[block].instrs {
		if id == first {
			return true
		}
		if id == later {
			return false
		}
	}
	return false
}
