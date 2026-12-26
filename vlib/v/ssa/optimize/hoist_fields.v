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

// hoist_immutable_struct_fields applies the forwarding to every native function.
fn hoist_immutable_struct_fields(mut m ssa.Module) {
	if !m.target.uses_native_ssa() {
		return
	}
	mut in_loop := []int{len: m.blocks.len}
	mut stamp := 0
	mut work := []int{}
	mut changed := false
	mut groups := []FieldGroup{}
	mut dead := map[ssa.ValueID]bool{}
	mut whole_loads := []ssa.ValueID{}
	mut field_reads := []ssa.ValueID{}
	mut field_read_addrs := []ssa.ValueID{}
	for fi in 0 .. m.funcs.len {
		func := m.funcs[fi]
		// Even without a loop, a field read can replace a whole struct copy.
		if func.blocks.len == 0 {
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
		// Forwarding a copy of a copy leaves the outer copy read only by
		// fields, so repeat until no copy is dropped.
		for _ in 0 .. 4 {
			mut forwarded := false
			for slot in slots {
				if slot in dead {
					continue
				}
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
				whole_loads.clear()
				field_reads.clear()
				field_read_addrs.clear()
				slot_elem := m.type_store.types[m.values[slot].typ].elem_type
				for use in m.values[slot].uses {
					u := m.values[use]
					if u.kind != .instruction {
						continue
					}
					gep := m.instrs[u.index]
					if gep.op != .get_element_ptr {
						if use != init {
							// A whole read can take the source itself while it is unchanged.
							if gep.op == .load && u.typ == slot_elem {
								whole_loads << use
							} else {
								src = 0
							}
						}
						continue
					}
					offset := integer_constant_value(m, m.values[gep.operands[1]]) or {
						src = 0
						continue
					}
					ptr := m.type_store.types[u.typ]
					if ptr.kind == .ptr_t && ptr.elem_type > 0
						&& m.type_store.types[ptr.elem_type].kind == .struct_t {
						// A nested record, such as a string field, read whole: like a
						// whole read, it can load from the unchanged source in place.
						for reader in u.uses {
							r := m.values[reader]
							if r.kind != .instruction || m.instrs[r.index].op != .load
								|| r.typ != ptr.elem_type {
								src = 0
								break
							}
							field_reads << reader
							field_read_addrs << use
						}
						continue
					}
					if ptr.kind != .ptr_t || !memory_is_scalar(m, ptr.elem_type) {
						src = 0
						continue
					}
					field_size := m.type_size(ptr.elem_type)
					for reader in u.uses {
						r := m.values[reader]
						// A field may be read as another scalar of the same size
						// (an enum as its integer type); keep each reader's type.
						if r.kind != .instruction || m.instrs[r.index].op != .load
							|| !memory_is_scalar(m, r.typ) || m.type_size(r.typ) != field_size {
							src = 0
							continue
						}
						addr_typ := if r.typ == ptr.elem_type {
							u.typ
						} else {
							m.type_store.get_ptr(r.typ)
						}
						mut gi := -1
						for i, g in groups {
							if g.offset == offset && g.typ == addr_typ {
								gi = i
								break
							}
						}
						if gi < 0 {
							groups << FieldGroup{
								offset:   offset
								typ:      addr_typ
								template: use
							}
							gi = groups.len - 1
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
				if src != 0 {
					copied_id := m.instrs[m.values[init].index].operands[0]
					for wl in whole_loads {
						if !memory_unchanged_between(m, m.instrs[m.values[wl].index].block,
							copied_id, wl) {
							src = 0
							break
						}
					}
					for fr in field_reads {
						if src == 0 {
							break
						}
						if !memory_unchanged_between(m, m.instrs[m.values[fr].index].block,
							copied_id, fr) {
							src = 0
						}
					}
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
					addr := m.add_instr(.get_element_ptr, init_block, g.typ, [base,
						template.operands[1]])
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
					// Whole reads load the unchanged source right where they were.
					for wl in whole_loads {
						wl_block := m.instrs[m.values[wl].index].block
						pos := m.blocks[wl_block].instrs.index(wl)
						fresh := insert_instr_at(mut m, wl_block, pos, .load, m.values[wl].typ, [
							src,
						])
						m.replace_uses(wl, fresh)
						dead[wl] = true
					}
					for i, fr in field_reads {
						fr_block := m.instrs[m.values[fr].index].block
						pos := m.blocks[fr_block].instrs.index(fr)
						old_addr := m.instrs[m.values[field_read_addrs[i]].index]
						addr := insert_instr_at(mut m, fr_block, pos, .get_element_ptr,
							m.values[field_read_addrs[i]].typ, [src, old_addr.operands[1]])
						fresh := insert_instr_at(mut m, fr_block, pos + 1, .load, m.values[fr].typ,
							[addr])
						m.replace_uses(fr, fresh)
						dead[fr] = true
					}
					// Nothing reads the copy now: drop it with its field addresses.
					for use in m.values[slot].uses {
						dead[use] = true
					}
					dead[slot] = true
					value := m.instrs[m.values[init].index].operands[0]
					if m.values[value].uses.len == 1 {
						dead[value] = true
					}
					forwarded = true
				}
			}
			if dead.len > 0 {
				changed = true
				// Keep use lists exact for the next round.
				for id, _ in dead {
					m.detach_instruction_uses(id)
				}
				for blk in func.blocks {
					m.blocks[blk].instrs = m.blocks[blk].instrs.filter(it !in dead)
				}
				slots = slots.filter(it !in dead)
				dead.clear()
			}
			if !forwarded {
				break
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

// memory_unchanged_between reports whether nothing may write memory after
// `first` and before `later`, so a load from the address `first` read returns
// the same bytes at `later`. `later` is in `block`. Across blocks, `first`'s
// block must dominate it and the check covers every block on a path between
// them, as dominance-based GVN does for loads. A path that runs through
// `block` again without passing `first` makes the answer false.
fn memory_unchanged_between(m &ssa.Module, block int, first ssa.ValueID, later ssa.ValueID) bool {
	return memory_unchanged_ignoring(m, block, first, later, 0)
}

// memory_unchanged_ignoring is memory_unchanged_between that also accepts the
// store `ignore`, which is known not to write the loaded memory.
fn memory_unchanged_ignoring(m &ssa.Module, block int, first ssa.ValueID, later ssa.ValueID, ignore ssa.ValueID) bool {
	if m.values[first].kind != .instruction {
		return false
	}
	// Stores to this function's locals cannot reach memory outside them.
	src := m.instrs[m.values[first].index].operands[0]
	src_root := pointer_root(m, src)
	first_block := m.instrs[m.values[first].index].block
	if first_block == block {
		return no_memory_write_in(m, block, first, later, src_root, ignore)
	}
	if !block_dominates(m, first_block, block)
		|| !no_memory_write_in(m, first_block, first, 0, src_root, ignore)
		|| !no_memory_write_in(m, block, 0, later, src_root, ignore) {
		return false
	}
	mut work := m.blocks[block].preds.clone()
	mut seen := map[int]bool{}
	for work.len > 0 {
		b := int(work.pop())
		if b == first_block || seen[b] {
			continue
		}
		if b == block || seen.len >= 64 || !no_memory_write_in(m, b, 0, 0, src_root, ignore) {
			return false
		}
		seen[b] = true
		work << m.blocks[b].preds
	}
	return true
}

// no_memory_write_in reports whether no instruction of `block` after `from`
// (or from its start for 0) and before `to` (or to its end for 0) may write memory.
fn no_memory_write_in(m &ssa.Module, block int, from ssa.ValueID, to ssa.ValueID, src_root ssa.ValueID, ignore ssa.ValueID) bool {
	mut active := from == 0
	for id in m.blocks[block].instrs {
		if id == to && to != 0 {
			return active
		}
		if id == from && from != 0 {
			active = true
			continue
		}
		if !active {
			continue
		}
		v := m.values[id]
		if v.kind != .instruction {
			continue
		}
		ins := m.instrs[v.index]
		if ins.op == .store {
			if id == ignore || (ins.operands.len == 2
				&& stores_to_other_local(m, ins.operands[1], src_root)) {
				continue
			}
			return false
		}
		if memory_operation_may_write(ins.op) {
			return false
		}
	}
	return to == 0 && active
}

// pointer_root follows address arithmetic and casts back to the value a
// pointer is derived from.
fn pointer_root(m &ssa.Module, ptr ssa.ValueID) ssa.ValueID {
	mut cur := ptr
	for _ in 0 .. 8 {
		v := m.values[cur]
		if v.kind != .instruction {
			return cur
		}
		ins := m.instrs[v.index]
		if ins.op !in [.get_element_ptr, .bitcast, .add] || ins.operands.len == 0 {
			return cur
		}
		cur = ins.operands[0]
	}
	return cur
}

// stores_to_other_local reports whether `address` points into a local of the
// function that cannot be the memory behind `src_root`: the source comes
// from an argument, a global or a different local.
fn stores_to_other_local(m &ssa.Module, address ssa.ValueID, src_root ssa.ValueID) bool {
	root := pointer_root(m, address)
	r := m.values[root]
	if r.kind != .instruction || m.instrs[r.index].op != .alloca || root == src_root {
		return false
	}
	s := m.values[src_root]
	if s.kind in [.argument, .global] {
		return true
	}
	if s.kind == .instruction && m.instrs[s.index].op == .alloca {
		return true
	}
	// No pointer can reach a local whose address is only used to access it.
	return alloca_does_not_escape(m, root, 0)
}

// alloca_does_not_escape reports whether a local's address is used only to
// load or store through it, directly or via field addresses.
fn alloca_does_not_escape(m &ssa.Module, ptr ssa.ValueID, depth int) bool {
	if depth > 2 || m.values[ptr].uses.len > 64 {
		return false
	}
	for use in m.values[ptr].uses {
		u := m.values[use]
		if u.kind != .instruction {
			return false
		}
		ins := m.instrs[u.index]
		match ins.op {
			.load {}
			.store {
				if ins.operands.len != 2 || ins.operands[0] == ptr {
					return false
				}
			}
			.get_element_ptr {
				if ins.operands[0] != ptr || !alloca_does_not_escape(m, use, depth + 1) {
					return false
				}
			}
			else {
				return false
			}
		}
	}
	return true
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

// Native map lookups that only read the memory their key pointer points to, write nothing a key could live in and keep no
// pointer to it. Insertions and deletions may write the very storage a key
// was copied from, so they keep their copies.
const readonly_pointer_arg_fns = ['map__get', 'map__get_check', 'map__get_key_check', 'map__exists',
	'v_map_find']

// forward_readonly_call_args passes a source in place of a fresh copy that
// only feeds a read-only pointer argument, as LLVM's memcpyopt does for
// readonly arguments. `m[node.value]` copied the key to a temporary slot for
// the lookup; the lookup now reads the key where it already is.
fn forward_readonly_call_args(mut m ssa.Module) {
	if !m.target.uses_native_ssa() {
		return
	}
	mut changed := false
	mut dead := map[ssa.ValueID]bool{}
	for fi in 0 .. m.funcs.len {
		for blk in m.funcs[fi].blocks {
			for id in m.blocks[blk].instrs {
				v := m.values[id]
				if v.kind != .instruction {
					continue
				}
				call := m.instrs[v.index]
				if call.op != .call || call.operands.len < 3 {
					continue
				}
				callee := m.values[call.operands[0]]
				if callee.kind != .func_ref || callee.name !in readonly_pointer_arg_fns {
					continue
				}
				// Only the key: map__get returns its default value pointer itself.
				for ai in 2 .. 3 {
					slot := call.operands[ai]
					sv := m.values[slot]
					if sv.kind != .instruction || m.instrs[sv.index].op != .alloca
						|| m.instrs[sv.index].operands.len != 0 || sv.uses.len != 2 {
						continue
					}
					mut init := ssa.ValueID(0)
					for use in sv.uses {
						if use == id {
							continue
						}
						u := m.instrs[m.values[use].index]
						if u.op == .store && u.operands.len == 2 && u.operands[1] == slot
							&& u.operands[0] != slot {
							init = use
						}
					}
					if init == 0 {
						continue
					}
					copied := m.instrs[m.values[init].index].operands[0]
					cv := m.values[copied]
					if cv.kind != .instruction || m.instrs[cv.index].op != .load
						|| m.instrs[cv.index].operands.len != 1 {
						continue
					}
					src := m.instrs[cv.index].operands[0]
					if m.values[src].typ != sv.typ
						|| !memory_unchanged_ignoring(m, blk, copied, id, init) {
						continue
					}
					m.instrs[v.index].operands[ai] = src
					dead[init] = true
					dead[slot] = true
					if cv.uses.len == 1 {
						dead[copied] = true
					}
					changed = true
				}
			}
		}
		if dead.len > 0 {
			for id, _ in dead {
				m.detach_instruction_uses(id)
			}
			for blk in m.funcs[fi].blocks {
				m.blocks[blk].instrs = m.blocks[blk].instrs.filter(it !in dead)
			}
			dead.clear()
		}
	}
	if changed {
		rebuild_use_lists(mut m)
	}
}
