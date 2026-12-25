module optimize

import v.ssa

// specialize_constant_args clones a small direct-call callee for call sites that
// pass SSA constants, binds those constants as fixed values inside the clone,
// and redirects the call to the clone. Constant folding and dead-code elimination
// downstream then remove the branches that depended on the argument. Code growth
// is bounded per callee and per module, and recursive, cyclic, unavailable, and
// unsupported callees are left alone. Returns true iff the module changed.
pub fn specialize_constant_args(mut m ssa.Module) bool {
	rebuild_use_lists(mut m)
	build_cfg(mut m)

	func_count := m.funcs.len
	if func_count == 0 {
		return false
	}

	// Snapshot the direct-call graph before adding clones. A callee that can
	// reach itself (directly or through another function) is not specialized:
	// its body could call the clone or recurse through the original.
	mut callees := [][]int{len: func_count}
	for fi in 0 .. func_count {
		for blk_id in m.funcs[fi].blocks {
			if blk_id < 0 || blk_id >= m.blocks.len {
				continue
			}
			for val_id in m.blocks[blk_id].instrs {
				if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
					continue
				}
				if target := direct_callee(m, val_id) {
					if !arr_contains(callees[fi], target) {
						callees[fi] << target
					}
				}
			}
		}
	}
	mut cyclic_flags := []i8{len: func_count, init: -1}
	mut costs := []int{len: func_count, init: -2}
	mut spec_cache := map[string]int{}
	mut clones_per_callee := []int{len: func_count}
	mut clone_refs := []ssa.ValueID{len: func_count}
	mut added_instrs := 0
	mut total_clones := 0
	mut changed := false

	for fi in 0 .. func_count {
		for blk_id in m.funcs[fi].blocks {
			if blk_id < 0 || blk_id >= m.blocks.len {
				continue
			}
			for val_id in m.blocks[blk_id].instrs.clone() {
				if val_id <= 0 || val_id >= m.values.len || m.values[val_id].kind != .instruction {
					continue
				}
				callee := direct_callee(m, val_id) or { continue }
				cost := spec_callee_cost(m, callee, callees, mut cyclic_flags, mut costs)
				if cost < 0 || cost > specialize_budget {
					continue
				}
				if added_instrs + cost > specialize_max_total_instrs {
					continue
				}
				instr := m.instrs[m.values[val_id].index]
				params := m.funcs[callee].params
				if instr.operands.len - 1 != params.len {
					continue
				}
				mut bound_flags := []bool{len: params.len}
				mut const_args := []ssa.ValueID{len: params.len}
				mut unbound_args := []ssa.ValueID{}
				mut has_const := false
				for pi, param in params {
					arg := instr.operands[pi + 1]
					arg_val := m.values[arg]
					if arg_val.kind == .constant && arg_val.name != 'undef'
						&& arg_val.typ == m.values[param].typ
						&& arg_val.typ > 0 && arg_val.typ < m.type_store.types.len
						&& m.type_store.types[arg_val.typ].kind == .int_t {
						bound_flags[pi] = true
						const_args[pi] = arg
						has_const = true
					} else {
						unbound_args << arg
					}
				}
				if !has_const {
					continue
				}
				mut key := '${callee}'
				for pi, is_bound in bound_flags {
					if is_bound {
						c := m.values[const_args[pi]]
						key += '|${pi}:${c.typ}:${c.name}'
					}
				}
				clone := spec_cache[key] or {
					if clones_per_callee[callee] >= specialize_max_clones_per_callee
						|| total_clones >= specialize_max_clones {
						continue
					}
					new_clone := spec_create_clone(mut m, callee, bound_flags, const_args) or {
						continue
					}
					spec_cache[key] = new_clone
					clones_per_callee[callee]++
					total_clones++
					clone_refs[callee] = 0
					added_instrs += cost
					new_clone
				}
				mut ref := clone_refs[callee]
				if ref == 0 || ref >= m.values.len || m.values[ref].kind != .func_ref
					|| m.values[ref].index != clone {
					orig_ref := m.values[instr.operands[0]]
					ref = m.add_value(.func_ref, orig_ref.typ, m.funcs[clone].name, clone)
					clone_refs[callee] = ref
				}
				mut new_ops := []ssa.ValueID{cap: unbound_args.len + 1}
				new_ops << ref
				new_ops << unbound_args
				m.rewrite_instruction(val_id, .call, new_ops)
				changed = true
			}
		}
	}

	if changed {
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)
		verify_ssa(m, 'specialize_constant_args')
	}
	return changed
}

const specialize_budget = 50
const specialize_max_clones_per_callee = 3
const specialize_max_total_instrs = 400
const specialize_max_clones = 24

// spec_callee_cost returns the cloned-body cost for a non-cyclic direct callee,
// or -1 when it cannot be specialized. Costs are cached across the pass.
fn spec_callee_cost(m &ssa.Module, ci int, callees [][]int, mut cyclic_flags []i8,
	mut costs []int) int {
	if ci < 0 || ci >= m.funcs.len {
		return -1
	}
	if costs[ci] == -2 {
		cost, _ := inline_function_cost(m, ci)
		costs[ci] = cost
	}
	cost := costs[ci]
	if cost < 0 || cost > specialize_budget {
		return -1
	}
	if m.arm64_bit_counts.len > 0 && m.funcs[ci].name in m.arm64_bit_counts {
		return -1
	}
	if cyclic_flags[ci] == -1 {
		cyclic_flags[ci] = if spec_reaches_self(callees, ci) { 1 } else { 0 }
	}
	if cyclic_flags[ci] == 1 {
		return -1
	}
	return cost
}

// spec_reaches_self reports whether following direct-call edges from `start`
// can return to `start`.
fn spec_reaches_self(callees [][]int, start int) bool {
	mut seen := []bool{len: callees.len}
	mut work := callees[start].clone()
	for work.len > 0 {
		cur := work.pop()
		if cur < 0 || cur >= callees.len {
			continue
		}
		if cur == start {
			return true
		}
		if seen[cur] {
			continue
		}
		seen[cur] = true
		work << callees[cur]
	}
	return false
}

// spec_create_clone materializes a new function with the callee's CFG and
// instructions, with `bound_flags[pi]` parameters substituted by `const_args[pi]`.
// Remaining parameters keep their order and become the clone's parameters.
fn spec_create_clone(mut m ssa.Module, callee int, bound_flags []bool,
	const_args []ssa.ValueID) ?int {
	original := m.funcs[callee]
	mut clone_name := '${original.name}.spec_${m.funcs.len}'
	for existing, _ in m.func_index {
		if existing == clone_name {
			clone_name += '_'
		}
	}
	clone := m.add_function(clone_name, original.typ)
	mut cf := m.funcs[clone]
	cf.is_variadic = original.is_variadic
	cf.variadic_start = original.variadic_start
	cf.linkage = original.linkage
	cf.call_conv = original.call_conv
	m.funcs[clone] = cf

	mut value_map := map[int]ssa.ValueID{}
	for pi, param in original.params {
		if bound_flags[pi] {
			value_map[int(param)] = const_args[pi]
			continue
		}
		pv := m.values[param]
		new_param := m.add_value(.argument, pv.typ, pv.name, m.funcs[clone].params.len)
		m.func_add_param(clone, new_param)
		value_map[int(param)] = new_param
	}

	mut block_map := map[int]int{}
	for old_block in original.blocks {
		if old_block < 0 || old_block >= m.blocks.len {
			return none
		}
		duplicate := int(m.add_block(clone, '${m.blocks[old_block].name}.spec'))
		block_map[old_block] = duplicate
	}

	// First pass: create a fresh instruction for each original value, preserving
	// block order and instruction metadata. Operands are remapped in the second
	// pass so forward and backward references (including phis) resolve uniformly.
	mut copied := [][]ssa.ValueID{}
	mut originals := [][]ssa.ValueID{}
	for old_block in original.blocks {
		mut blk_copied := []ssa.ValueID{}
		mut blk_originals := []ssa.ValueID{}
		for old_id in m.blocks[old_block].instrs.clone() {
			if old_id <= 0 || old_id >= m.values.len || m.values[old_id].kind != .instruction {
				continue
			}
			old := m.instrs[m.values[old_id].index]
			new_id := spec_add_cloned_instr(mut m, block_map[old_block] or { return none }, old)
			value_map[int(old_id)] = new_id
			blk_copied << new_id
			blk_originals << old_id
			if old.op in [.ret, .br, .jmp, .switch_, .unreachable] {
				break
			}
		}
		copied << blk_copied
		originals << blk_originals
	}

	for bi in 0 .. original.blocks.len {
		for vi, new_id in copied[bi] {
			old := m.instrs[m.values[originals[bi][vi]].index]
			mut fresh := m.instrs[m.values[new_id].index]
			for oi, operand in old.operands {
				fresh.operands[oi] = if old.is_value_operand(oi) {
					value_map[int(operand)] or { operand }
				} else {
					ssa.ValueID(block_map[int(operand)] or { int(operand) })
				}
			}
			m.instrs[m.values[new_id].index] = fresh
		}
	}
	return clone
}

// spec_add_cloned_instr appends an unfilled copy of `old` to `blk`. It constructs
// the instruction directly so compact-integer load/store expansion cannot replace
// the returned value with a different instruction sequence.
fn spec_add_cloned_instr(mut m ssa.Module, blk int, old ssa.Instruction) ssa.ValueID {
	instr_idx := m.instrs.len
	m.instrs << ssa.Instruction{
		op:         old.op
		operands:   []ssa.ValueID{len: old.operands.len}
		block:      ssa.BlockID(blk)
		typ:        old.typ
		pos:        old.pos
		atomic_ord: old.atomic_ord
		inline:     old.inline
		asm_id:     old.asm_id
	}
	val_id := m.add_value(.instruction, old.typ, '', instr_idx)
	mut block := m.blocks[blk]
	block.instrs << val_id
	m.blocks[blk] = block
	return val_id
}
