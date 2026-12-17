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
		for id in m.blocks[entry].instrs {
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
			init := immutable_struct_init(m, slot, entry) or { continue }
			init_block := m.instrs[m.values[init].index].block
			groups.clear()
			for use in m.values[slot].uses {
				u := m.values[use]
				if u.kind != .instruction {
					continue
				}
				gep := m.instrs[u.index]
				if gep.op != .get_element_ptr {
					continue
				}
				offset := integer_constant_value(m, m.values[gep.operands[1]]) or { continue }
				ptr := m.type_store.types[u.typ]
				if ptr.kind != .ptr_t || !memory_is_scalar(m, ptr.elem_type) {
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
			for g in groups {
				// A single read outside loops gains nothing from a register.
				if g.loads.len == 0 || (g.loads.len < 2 && !g.in_loop) {
					continue
				}
				template := m.instrs[m.values[g.template].index]
				elem := m.type_store.types[g.typ].elem_type
				addr := m.add_instr(.get_element_ptr, init_block, g.typ, [slot, template.operands[1]])
				value := m.add_instr(.load, init_block, elem, [addr])
				// add_instr appended both; move them right after the initializer.
				count := m.blocks[init_block].instrs.len
				m.blocks[init_block].instrs.trim(count - 2)
				m.blocks[init_block].instrs.insert(at + 1, addr)
				m.blocks[init_block].instrs.insert(at + 2, value)
				at += 2
				for load in g.loads {
					m.replace_uses(load, value)
				}
				changed = true
			}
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
