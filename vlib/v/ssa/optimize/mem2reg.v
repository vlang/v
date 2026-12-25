module optimize

import v.ssa

// --- Mem2Reg (promote allocas to SSA values + phi nodes) ---
// Phi predecessor operands store raw block ids, matching the rest of the v3
// SSA (and the arm64 backend's emit_phi_edge_copies). Per-alloca analysis data
// uses compact slots so one small promotable set does not allocate by the
// module's complete value namespace.
struct Mem2RegCtx {
mut:
	alloc_ids      []int         // compact slot -> alloca value id
	alloc_slots    map[int]int   // alloca value id -> compact slot
	defs           [][]int       // compact slot -> blocks storing to it
	phi_placements map[int][]int // block_id -> compact slots needing a phi here
	phi_vals       map[int][]int // block_id -> parallel phi value ids
	stacks         [][]int       // compact slot -> reaching-definition stack
	phi_blocks     []int
}

// array2d_append supports array2d append handling for optimize.
fn array2d_append(mut arr [][]int, idx int, val int) {
	mut inner := arr[idx]
	inner << val
	arr[idx] = inner
}

// map2d_append appends a value to the slice stored under a sparse integer key.
fn map2d_append(mut arr map[int][]int, idx int, val int) {
	mut inner := arr[idx]
	inner << val
	arr[idx] = inner
}

// promote_memory_to_register promotes scalar allocas to SSA registers, inserting
// phi nodes at dominance frontiers and renaming load/store chains.
fn promote_memory_to_register(mut m ssa.Module, dom DomInfo, cfg &CfgData) {
	n_blocks := m.blocks.len
	mut df := [][]int{len: n_blocks}
	mut df_blocks := []int{}
	mut def_stamp := []int{len: n_blocks}
	mut live_stamp := []int{len: n_blocks}
	mut live_work := []int{}
	mut has_phi_stamp := []int{len: n_blocks}
	// Block ids are unique across functions, so these are never reset.
	mut last_frontier_target := []int{len: n_blocks, init: -1}
	mut visited := []bool{len: n_blocks}
	mut stamp := 0

	for fi in 0 .. m.funcs.len {
		mut promotable := []int{}
		mut fields := []FieldSlot{}
		func := m.funcs[fi]
		if m.target.uses_native_ssa() { share_struct_slots(mut m, &func) }
		// First assign a compact slot to every promotable alloca.
		for blk_id in func.blocks {
			blk := m.blocks[blk_id]
			for vi, val_id in blk.instrs {
				val := m.values[val_id]
				if val.kind != .instruction {
					continue
				}
				instr := m.instrs[val.index]
				if instr.op == .alloca {
					ok, reason := is_promotable(m, val_id, blk_id == func.blocks[0], vi)
					if ok {
						promotable << val_id
					} else if m.target.uses_native_ssa() && instr.operands.len == 0 {
						start := fields.len
						if !collect_field_slots(m, val_id, mut fields) {
							fields.trim(start)
							m.fallbacks.record('mem2reg', reason, func.name, '', 0)
							continue
						}
						for field in fields[start..] {
							if field.address == field.representative {
								promotable << field.address
							}
						}
					} else {
						m.fallbacks.record('mem2reg', reason, func.name, '', 0)
					}
				}
			}
		}
		if promotable.len == 0 {
			continue
		}
		mut ctx := Mem2RegCtx{
			alloc_ids:      promotable
			alloc_slots:    map[int]int{}
			defs:           [][]int{len: promotable.len}
			phi_placements: map[int][]int{}
			phi_vals:       map[int][]int{}
			stacks:         [][]int{len: promotable.len}
			phi_blocks:     []int{}
		}
		for slot, alloc_id in promotable {
			ctx.alloc_slots[alloc_id] = slot
		}
		// All addresses of one field share the same reaching definition.
		for field in fields {
			ctx.alloc_slots[field.address] = ctx.alloc_slots[field.representative]
		}
		// Collect definition blocks without linear duplicate scans. Instructions
		// from one block are contiguous, so one last-block stamp per slot suffices.
		mut incoming_reads := [][]int{len: promotable.len}
		mut last_def_block := []int{len: promotable.len, init: -1}
		for blk_id in func.blocks {
			for val_id in m.blocks[blk_id].instrs {
				val := m.values[val_id]
				if val.kind != .instruction {
					continue
				}
				instr := m.instrs[val.index]
				// Only a load before the first store needs the incoming value.
				if instr.op == .load && instr.operands.len > 0 {
					if slot := ctx.alloc_slots[instr.operands[0]] {
						if last_def_block[slot] != blk_id {
							array2d_append(mut incoming_reads, slot, blk_id)
						}
					}
					continue
				}
				if instr.op != .store || instr.operands.len < 2 {
					continue
				}
				if slot := ctx.alloc_slots[instr.operands[1]] {
					if last_def_block[slot] != blk_id {
						array2d_append(mut ctx.defs, slot, blk_id)
						last_def_block[slot] = blk_id
					}
				}
			}
		}

		compute_dominance_frontier_flat(m, fi, &dom, cfg, mut df, mut df_blocks, mut last_frontier_target)

		// Insert phis at iterated dominance frontiers of each promotable alloca.
		for slot in 0 .. promotable.len {
			stamp++
			// Pruned SSA. Walk backwards from exposed loads, stopping at
			// definitions. A block that both reads and writes is itself a seed.
			if incoming_reads[slot].len == 0 || ctx.defs[slot].len == 0
				|| (ctx.defs[slot].len == 1 && df[ctx.defs[slot][0]].len == 0) {
				continue
			}
			for block in ctx.defs[slot] {
				def_stamp[block] = stamp
			}
			for block in incoming_reads[slot] {
				if live_stamp[block] != stamp {
					live_stamp[block] = stamp
					live_work << block
				}
			}
			for live_work.len > 0 {
				block := live_work.pop()
				for pred in cfg.preds[block] {
					if def_stamp[pred] != stamp && live_stamp[pred] != stamp {
						live_stamp[pred] = stamp
						live_work << pred
					}
				}
			}
			mut worklist := ctx.defs[slot].clone()
			for worklist.len > 0 {
				b := worklist.pop()
				if b < 0 || b >= n_blocks {
					continue
				}
				for d in df[b] {
					if live_stamp[d] == stamp && has_phi_stamp[d] != stamp {
						first_phi_in_block := ctx.phi_placements[d].len == 0
						map2d_append(mut ctx.phi_placements, d, slot)
						if first_phi_in_block {
							ctx.phi_blocks << d
						}
						has_phi_stamp[d] = stamp
						if def_stamp[d] != stamp {
							worklist << d
						}
					}
				}
			}
		}

		// Materialize the phi instructions (empty operands, filled during rename).
		for blk_id in ctx.phi_blocks {
			for slot in ctx.phi_placements[blk_id] {
				alloc_id := ctx.alloc_ids[slot]
				alloc_val := m.values[alloc_id]
				alloc_typ := m.type_store.types[alloc_val.typ]
				typ := alloc_typ.elem_type
				phi_val := m.add_instr_front(.phi, blk_id, typ, [])
				mut pv := m.values[phi_val]
				pv.name = '${alloc_val.name}.phi_${blk_id}'
				m.values[phi_val] = pv
				map2d_append(mut ctx.phi_vals, blk_id, phi_val)
			}
		}

		// Rename: walk the dominator tree, threading reaching definitions.
		if func.blocks.len > 0 {
			rename_blocks(mut m, func.blocks[0], mut ctx, dom, cfg, mut visited)
		}
		for d in df_blocks {
			df[d] = []
		}
		df_blocks = []
	}
	// Rename batches thousands of operand rewrites and instruction removals.
	// Updating unique use lists after every step is quadratic for common values;
	// rebuild the complete use-def chains once after all functions are promoted.
	rebuild_use_lists(mut m)
}

// A private struct can share its source slot when its only write initializes
// it and all other accesses are reads of the value or its fields.
fn immutable_struct_init(m &ssa.Module, slot ssa.ValueID, entry int) ?ssa.ValueID {
	v := m.values[slot]
	if v.kind != .instruction || v.uses.len > 32 { return none }
	alloc := m.instrs[v.index]
	if alloc.op != .alloca || alloc.block != entry || alloc.operands.len != 0 { return none }
	mut init := ssa.ValueID(0)
	for id in v.uses {
		u := m.values[id]
		if u.kind != .instruction { return none }
		op := m.instrs[u.index]
		match op.op {
			.store {
				if init != 0 || op.operands[1] != slot || op.operands[0] == slot { return none }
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
			else { return none }
		}
	}
	if init == 0 { return none }
	// The initializer must dominate every read, including on loop backedges.
	block := m.instrs[m.values[init].index].block
	for id in v.uses {
		if id == init { continue }
		mut b := m.instrs[m.values[id].index].block
		for b != block {
			if b < 0 || m.blocks[b].idom == b { return none }
			b = m.blocks[b].idom
		}
	}
	for id in m.blocks[block].instrs {
		if id == init { return init }
		if id in v.uses { return none }
	}
	return none
}

// Inlining a by-value parameter can leave a load and a store between two
// immutable slots of identical type. Redirect the reads before promotion.
fn share_struct_slots(mut m ssa.Module, f &ssa.Function) {
	if f.blocks.len == 0 { return }
	entry := f.blocks[0]
	if m.blocks[entry].preds.len != 0 { return }
	for bid in f.blocks {
		for i := m.blocks[bid].instrs.len - 1; i >= 0; i-- {
			id := m.blocks[bid].instrs[i]
			v := m.values[id]
			if v.kind != .instruction { continue }
			store := m.instrs[v.index]
			if store.op != .store { continue }
			value := m.values[store.operands[0]]
			if value.kind != .instruction || m.type_store.types[value.typ].kind != .struct_t {
				continue
			}
			load := m.instrs[value.index]
			if load.op != .load { continue }
			src := load.operands[0]
			dst := store.operands[1]
			if src == dst || m.values[src].typ != m.values[dst].typ { continue }
			ptr := m.type_store.types[m.values[src].typ]
			if ptr.kind != .ptr_t || ptr.elem_type != value.typ { continue }
			if (immutable_struct_init(m, dst, entry) or { continue }) != id { continue }
			// A store in a loop could change the source after the copy.
			init := immutable_struct_init(m, src, entry) or { continue }
			if m.instrs[m.values[init].index].block != entry { continue }
			m.detach_instruction_uses(id)
			m.blocks[bid].instrs.delete(i)
			m.replace_uses(dst, src)
		}
	}
}

struct FieldSlot {
	address        int
	representative int
	offset         int
	size           int
}

// Split small private aggregates into independent SSA variables. Keep the
// original GEPs until DCE so no address needs to move across a control edge.
fn collect_field_slots(m &ssa.Module, id int, mut fields []FieldSlot) bool {
	local := m.values[id]
	if local.uses.len == 0 || local.uses.len > 32 { return false }
	ptr := m.type_store.types[local.typ]
	if ptr.kind != .ptr_t || m.type_store.types[ptr.elem_type].kind != .struct_t { return false }
	start := fields.len
	for addr in local.uses {
		v := m.values[addr]
		if v.kind != .instruction { return false }
		gep := m.instrs[v.index]
		if gep.op != .get_element_ptr || gep.operands.len != 2 || gep.operands[0] != id {
			return false
		}
		index := m.values[gep.operands[1]]
		if index.kind != .constant { return false }
		offset := integer_constant_value(m, index) or { return false }
		typ := m.type_store.types[v.typ]
		if typ.kind != .ptr_t || !memory_is_scalar(m, typ.elem_type) { return false }
		size := m.type_size(typ.elem_type)
		if size !in [1, 2, 4, 8] || offset < 0 || offset > m.type_size(ptr.elem_type) - size {
			return false
		}
		for use in v.uses {
			user := m.values[use]
			if user.kind != .instruction { return false }
			op := m.instrs[user.index]
			if op.op == .load && op.operands.len == 1 && user.typ == typ.elem_type { continue }
			if op.op != .store || op.operands.len != 2 || op.operands[1] != addr
				|| op.operands[0] == addr || m.values[op.operands[0]].typ != typ.elem_type {
				return false
			}
		}
		mut representative := int(addr)
		for field in fields[start..] {
			if offset == field.offset && m.values[field.address].typ == v.typ {
				representative = field.representative
				break
			}
			if offset < field.offset + field.size && field.offset < offset + size { return false }
		}
		fields << FieldSlot{ address: int(addr), representative: representative, offset: int(offset), size: size }
	}
	return true
}

// is_promotable requires direct, non-escaping accesses. Native backends can also
// forward immutable pointers and structs when the initializer dominates all reads.
// The second result is the short reason when the alloca is not promotable.
fn is_promotable(m &ssa.Module, alloc_id int, entry bool, position int) (bool, string) {
	alloc := m.values[alloc_id]
	mut elem := ssa.TypeID(0)
	if alloc.typ > 0 && alloc.typ < m.type_store.types.len {
		typ := m.type_store.types[alloc.typ]
		if typ.kind == .ptr_t && typ.elem_type > 0 && typ.elem_type < m.type_store.types.len {
			elem = typ.elem_type
		}
	}
	if elem != 0 && m.type_store.types[elem].kind == .array_t {
		return false, 'alloca backed by pointer/array/struct'
	}
	// Native SSA promotes reassigned pointer locals like scalars, so loop cursors
	// such as `p = p.next` live in registers. Structs keep the single-store rule.
	ptr_local := elem != 0 && m.type_store.types[elem].kind == .ptr_t
	if ptr_local && (!m.target.uses_native_ssa() || m.instrs[alloc.index].operands.len != 0) {
		return false, 'alloca backed by pointer/array/struct'
	}
	single_store := elem != 0 && m.type_store.types[elem].kind == .struct_t
	if single_store && (!m.target.uses_native_ssa() || m.instrs[alloc.index].operands.len != 0) {
		return false, 'alloca backed by pointer/array/struct'
	}
	mut initializer := ssa.ValueID(0)
	mut init_block := -1
	for u in m.values[alloc_id].uses {
		if u >= m.values.len {
			continue
		}
		user := m.values[u]
		if user.kind != .instruction {
			return false, 'alloca has non-instruction user'
		}
		instr := m.instrs[user.index]
		match instr.op {
			.load {
				if instr.operands.len == 0 || instr.operands[0] != alloc_id
					|| ((single_store || ptr_local) && user.typ != elem) {
					return false, 'alloca use is not a direct load/store'
				}
			}
			.store {
				if instr.operands.len < 2 || instr.operands[1] != alloc_id {
					return false, 'alloca use is not a direct load/store'
				}
				if ptr_local && (instr.operands.len != 2 || instr.operands[0] == alloc_id
					|| m.values[instr.operands[0]].typ != elem) {
					return false, 'alloca use is not a direct load/store'
				}
				if single_store {
					src := m.values[instr.operands[0]]
					if initializer != 0
						|| instr.operands.len != 2 || instr.operands[0] == alloc_id || src.typ != elem
						|| (m.type_store.types[elem].kind == .struct_t && src.kind !in [
							.argument,
							.instruction,
						]) {
						return false, 'struct slot store is not a single initializer'
					}
					initializer = u
					init_block = instr.block
				}
			}
			else {
				return false, 'alloca use is not a direct load/store'
			}
		}
	}
	if single_store {
		if initializer == 0 { return false, 'struct slot never initialized' }
		// A branch or loop can create a fresh local on each visit. Require
		// immediate initialization on every path through the allocation.
		if !entry {
			block := m.instrs[alloc.index].block
			ids := m.blocks[block].instrs
			if init_block != block || position + 1 >= ids.len || ids[position + 1] != initializer {
				return false, 'struct slot not initialized at allocation'
			}
		}
		// Inlining hoists the slot, but its only store can stay inside
		// the caller's branch. Check dominance there as well as local order.
		mut local_read := false
		for u in alloc.uses {
			if u == initializer { continue }
			mut block := m.instrs[m.values[u].index].block
			if block == init_block {
				local_read = true
				continue
			}
			if entry && init_block == m.instrs[alloc.index].block { continue }
			for block != init_block {
				if block < 0 || m.blocks[block].idom == block {
					return false, 'struct slot initializer does not dominate reads'
				}
				block = m.blocks[block].idom
			}
		}
		if local_read {
			ids := m.blocks[init_block].instrs
			start := if init_block == m.instrs[alloc.index].block { position + 1 } else { 0 }
			for i in start .. ids.len {
				if ids[i] == initializer { return true, '' }
				if ids[i] in alloc.uses { return false, 'struct slot read before initialization' }
			}
			return false, 'struct slot read before initialization'
		}
	}
	return true, ''
}

// compute_dominance_frontier_flat supports compute dominance frontier flat handling for optimize.
fn compute_dominance_frontier_flat(m &ssa.Module, func_idx int, dom &DomInfo, cfg &CfgData, mut df [][]int, mut df_blocks []int, mut last_frontier_target []int) {
	func := m.funcs[func_idx]
	for blk_id in func.blocks {
		if blk_id < 0 || blk_id >= m.blocks.len {
			continue
		}
		num_preds := cfg.preds[blk_id].len
		if num_preds >= 2 {
			for pi in 0 .. num_preds {
				mut runner := cfg.preds[blk_id][pi]
				idom := dom.idom[blk_id]
				for runner != -1 && runner != idom {
					if runner < 0 || runner >= m.blocks.len {
						break
					}
					if last_frontier_target[runner] != blk_id {
						first_frontier_for_block := df[runner].len == 0
						array2d_append(mut df, runner, blk_id)
						last_frontier_target[runner] = blk_id
						if first_frontier_for_block {
							df_blocks << runner
						}
					}
					if runner == dom.idom[runner] {
						break
					}
					runner = dom.idom[runner]
				}
			}
		}
	}
}

// replace_uses_without_use_update rewrites operands while deferring use-list
// maintenance to the single rebuild at the end of mem2reg.
fn replace_uses_without_use_update(mut m ssa.Module, old_id ssa.ValueID, new_id ssa.ValueID) {
	if old_id == new_id || old_id <= 0 || old_id >= m.values.len || new_id <= 0
		|| new_id >= m.values.len {
		return
	}
	users := m.values[old_id].uses.clone()
	for user_id in users {
		if user_id <= 0 || user_id >= m.values.len {
			continue
		}
		val := m.values[user_id]
		if val.kind != .instruction {
			continue
		}
		mut instr := m.instrs[val.index]
		mut changed := false
		for i in 0 .. instr.operands.len {
			if instr.is_value_operand(i) && instr.operands[i] == old_id {
				instr.operands[i] = new_id
				changed = true
			}
		}
		if changed {
			m.instrs[val.index] = instr
		}
	}
}

// RenameFrame represents rename frame data used by optimize.
struct RenameFrame {
mut:
	blk_id        int
	child_idx     int
	pushed_allocs []int
	processed     bool
}

// rename_blocks supports rename blocks handling for optimize.
fn rename_blocks(mut m ssa.Module, root_blk int, mut ctx Mem2RegCtx, dom DomInfo, cfg &CfgData, mut visited []bool) {
	mut work := []RenameFrame{}
	work << RenameFrame{
		blk_id: root_blk
	}

	for work.len > 0 {
		fi := work.len - 1
		blk_id := work[fi].blk_id

		if !work[fi].processed {
			if blk_id >= 0 && blk_id < visited.len && visited[blk_id] {
				work.pop()
				continue
			}
			if blk_id >= 0 && blk_id < visited.len {
				visited[blk_id] = true
			}
			mut frame2 := work[fi]
			frame2.processed = true
			work[fi] = frame2

			// 1. Push phis defined in this block.
			placements := ctx.phi_placements[blk_id] or { []int{} }
			phi_vals := ctx.phi_vals[blk_id] or { []int{} }
			if placements.len > 0 {
				n_phi := placements.len
				for pai in 0 .. n_phi {
					slot := placements[pai]
					if pai < phi_vals.len {
						phi_val_id := phi_vals[pai]
						array2d_append(mut ctx.stacks, slot, phi_val_id)
						mut wf := work[fi]
						wf.pushed_allocs << slot
						work[fi] = wf
					}
				}
			}

			// 2. Process instructions and compact the block once. Removed memory
			// operations become unreachable value tombstones instead of pretending
			// to be empty bitcasts.
			blk2 := m.blocks[blk_id]
			mut kept_instrs := []ssa.ValueID{cap: blk2.instrs.len}
			for val_id in blk2.instrs {
				val := m.values[val_id]
				if val.kind != .instruction {
					kept_instrs << val_id
					continue
				}
				instr := m.instrs[val.index]
				mut remove := false
				if instr.op == .store {
					if instr.operands.len >= 2 {
						if slot := ctx.alloc_slots[instr.operands[1]] {
							array2d_append(mut ctx.stacks, slot, instr.operands[0])
							mut wf := work[fi]
							wf.pushed_allocs << slot
							work[fi] = wf
							remove = true
						}
					}
				} else if instr.op == .load {
					if instr.operands.len > 0 {
						if slot := ctx.alloc_slots[instr.operands[0]] {
							stack := ctx.stacks[slot]
							mut repl := 0
							if stack.len > 0 {
								repl = stack.last()
							} else {
								repl = m.get_or_add_const(val.typ, 'undef')
							}
							replace_uses_without_use_update(mut m, val_id, repl)
							remove = true
						}
					}
				} else if instr.op == .alloca {
					if _ := ctx.alloc_slots[val_id] {
						remove = true
					}
				}
				if remove {
					mut dead := m.values[val_id]
					dead.kind = .unknown
					dead.uses = []ssa.ValueID{}
					m.values[val_id] = dead
				} else {
					kept_instrs << val_id
				}
			}
			if kept_instrs.len != blk2.instrs.len {
				mut compacted := m.blocks[blk_id]
				compacted.instrs = kept_instrs
				m.blocks[blk_id] = compacted
			}

			// 3. Fill phi operands in CFG successors (raw block id as predecessor).
			for succ_id in cfg.succs[blk_id] {
				succ_placements := ctx.phi_placements[succ_id] or { []int{} }
				succ_phi_vals := ctx.phi_vals[succ_id] or { []int{} }
				if succ_placements.len > 0 {
					n_succ_phi := succ_placements.len
					for spai in 0 .. n_succ_phi {
						slot := succ_placements[spai]
						if spai < succ_phi_vals.len {
							vid := succ_phi_vals[spai]
							phi_val := if ctx.stacks[slot].len > 0 {
								ctx.stacks[slot].last()
							} else {
								alloc_id := ctx.alloc_ids[slot]
								alloc_v := m.values[alloc_id]
								alloc_typ := m.type_store.types[alloc_v.typ]
								m.get_or_add_const(alloc_typ.elem_type, 'undef')
							}
							m.append_phi_operands(vid, phi_val, blk_id)
						}
					}
				}
			}
		}

		// 4. Recurse into dominator-tree children.
		n_children := dom.dom_tree[blk_id].len
		child_idx := work[fi].child_idx
		if child_idx < n_children {
			child := dom.dom_tree[blk_id][child_idx]
			mut frame := work[fi]
			frame.child_idx++
			work[fi] = frame
			work << RenameFrame{
				blk_id: child
			}
		} else {
			// 5. Pop reaching definitions pushed in this block.
			for i := work[fi].pushed_allocs.len - 1; i >= 0; i-- {
				slot := work[fi].pushed_allocs[i]
				mut s := ctx.stacks[slot]
				s.pop()
				ctx.stacks[slot] = s
			}
			work.pop()
		}
	}
}
