module optimize

import v.ssa

// Large by-value parameters read in place on ARM64.
//
// The AArch64 PCS passes a struct larger than 16 bytes as a pointer, and the
// callee copied the pointed-to bytes into its frame before reading any of
// them. The copy keeps the value fixed while the function runs, but it is not
// needed when every read happens before anything may write memory: until
// then the caller's bytes are the value. Such a parameter becomes a pointer,
// so the incoming register is used directly and the prologue copy goes away.
// Callers are unchanged: they pass the same address.

// by_ref_param_candidate reports whether a parameter type is passed as a
// plain pointer: large, and not one of the string or array descriptors that
// direct calls pass in several registers instead.
fn by_ref_param_candidate(m &ssa.Module, typ ssa.TypeID) bool {
	if typ <= 0 || typ >= m.type_store.types.len {
		return false
	}
	t := m.type_store.types[typ]
	if t.kind != .struct_t || m.type_size(typ) <= 16 {
		return false
	}
	size := m.type_size(typ)
	if (size == 24 && t.field_names == ['str', 'len', 'is_lit'])
		|| (size == 48 && t.field_names == ['data', 'offset', 'len', 'cap', 'flags', 'element_size']) {
		return false
	}
	return true
}

// may_write_caller_memory reports whether an instruction may change memory
// outside this function's own locals.
fn may_write_caller_memory(m &ssa.Module, ins ssa.Instruction) bool {
	if ins.op == .store {
		if ins.operands.len != 2 {
			return true
		}
		root := pointer_root(m, ins.operands[1])
		r := m.values[root]
		return !(r.kind == .instruction && m.instrs[r.index].op == .alloca)
	}
	return memory_operation_may_write(ins.op)
}

// pass_large_params_by_reference applies the rewrite to every ARM64 function.
fn pass_large_params_by_reference(mut m ssa.Module) {
	if m.target.arch != 'arm64' {
		return
	}
	mut tainted := []bool{len: m.blocks.len}
	mut writes := []bool{len: m.blocks.len}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		func := m.funcs[fi]
		if func.blocks.len == 0 || func.is_c_extern || func.is_variadic || func.name == 'main'
			|| func.name in m.export_c_names || func.name in m.export_aliases {
			continue
		}
		entry := func.blocks[0]
		if m.blocks[entry].preds.len != 0 {
			continue
		}
		mut candidates := []int{}
		for pi, p in func.params {
			pv := m.values[p]
			if pv.kind == .argument && by_ref_param_candidate(m, pv.typ) && pv.uses.len == 1 {
				candidates << pi
			}
		}
		if candidates.len == 0 {
			continue
		}
		// A block is tainted when some path from the entry to it may already
		// have written memory outside the locals.
		for b in func.blocks {
			tainted[b] = false
			writes[b] = false
			for id in m.blocks[b].instrs {
				v := m.values[id]
				if v.kind == .instruction && may_write_caller_memory(m, m.instrs[v.index]) {
					writes[b] = true
					break
				}
			}
		}
		mut grew := true
		for grew {
			grew = false
			for b in func.blocks {
				if tainted[b] {
					continue
				}
				for p in m.blocks[b].preds {
					if tainted[p] || writes[p] {
						tainted[b] = true
						grew = true
						break
					}
				}
			}
		}
		for pi in candidates {
			p := func.params[pi]
			init := m.values[p].uses[0]
			iv := m.values[init]
			if iv.kind != .instruction {
				continue
			}
			store := m.instrs[iv.index]
			if store.op != .store || store.operands.len != 2 || store.operands[0] != p
				|| store.block != entry {
				continue
			}
			slot := store.operands[1]
			sv := m.values[slot]
			if sv.kind != .instruction || m.instrs[sv.index].op != .alloca {
				continue
			}
			if (single_store_struct_slot(m, slot) or { continue }) != init {
				continue
			}
			if !reads_precede_writes(m, slot, init, tainted) {
				continue
			}
			ptr := m.values[slot].typ
			m.detach_instruction_uses(init)
			m.blocks[entry].instrs = m.blocks[entry].instrs.filter(it != init && it != slot)
			m.values[p].typ = ptr
			m.replace_uses(slot, p)
			changed = true
		}
	}
	if changed {
		rebuild_use_lists(mut m)
	}
}

// reads_precede_writes reports whether every read of `slot`, directly or
// through a field address, happens before anything may write memory outside
// the locals.
fn reads_precede_writes(m &ssa.Module, slot ssa.ValueID, init ssa.ValueID, tainted []bool) bool {
	for use in m.values[slot].uses {
		if use == init {
			continue
		}
		u := m.values[use]
		if m.instrs[u.index].op == .load {
			if !read_is_clean(m, use, tainted) {
				return false
			}
			continue
		}
		for reader in u.uses {
			if !read_is_clean(m, reader, tainted) {
				return false
			}
		}
	}
	return true
}

fn read_is_clean(m &ssa.Module, read ssa.ValueID, tainted []bool) bool {
	block := m.instrs[m.values[read].index].block
	if tainted[block] {
		return false
	}
	for id in m.blocks[block].instrs {
		if id == read {
			return true
		}
		v := m.values[id]
		if v.kind == .instruction && may_write_caller_memory(m, m.instrs[v.index]) {
			return false
		}
	}
	return false
}
