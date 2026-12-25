module optimize

import v.ssa

// Memory optimizations, after the `(Load (Store ...))` rules of Go's
// cmd/compile/internal/ssa/_gen/generic.rules:
//
// - a load after a store or load of the same address, with nothing in between
//   that may write it, reuses that value;
// - a store overwritten before anything can read it is dropped;
// - stores to a stack slot that is never read and whose address never escapes
//   are dropped.
//
// Zig leaves this to LLVM. Forward values along single-predecessor edges.
// Store elimination stays local to each block.

// MemoryRoots holds, indexed by value, the alloca each pointer derives from, and
// by alloca whether it escapes or is read. The arrays are reused across
// functions and cleared through `touched`.
struct MemoryRoots {
mut:
	root    []int
	escaped []bool
	read    []bool
	touched []int
	// A constant-offset field address: its base pointer, byte offset and
	// access size. field_size 0 means unknown.
	field_base []int
	field_off  []i64
	field_size []int
}

// The per-block tables stay small on purpose: a huge initializer function has
// thousands of stores, and only recent ones are worth remembering.
const memory_tracked_addresses = 32

struct MemoryEntry {
	address int
	value   ssa.ValueID
}

fn memory_is_scalar(m &ssa.Module, typ ssa.TypeID) bool {
	if typ <= 0 || int(typ) >= m.type_store.types.len {
		return false
	}
	return m.type_store.types[typ].kind !in [.struct_t, .array_t] && m.type_size(typ) <= 8
}

// memory_note_field records that pointer `id` addresses `base + off` with the
// size of the type it points to.
fn memory_note_field(m &ssa.Module, mut r MemoryRoots, id int, base int, off i64) {
	t := m.values[id].typ
	if t <= 0 || t >= m.type_store.types.len || m.type_store.types[t].kind != .ptr_t {
		return
	}
	elem := m.type_store.types[t].elem_type
	if elem <= 0 {
		return
	}
	size := m.type_size(elem)
	if size <= 0 || off < 0 {
		return
	}
	// The alloca itself is its own base at offset 0.
	r.field_base[id] = if id == base { id } else { base }
	r.field_off[id] = off
	r.field_size[id] = size
}

// memory_roots finds, for each pointer, the alloca it is derived from and which
// allocas may be reachable from elsewhere.
fn memory_roots(m &ssa.Module, fi int, mut r MemoryRoots) {
	for val_id in r.touched {
		r.root[val_id] = 0
		r.escaped[val_id] = false
		r.read[val_id] = false
		r.field_size[val_id] = 0
	}
	r.touched.clear()
	// The blocks of a function need not be stored in dominance order, so a
	// derived pointer can come before its base: propagate to a fixed point.
	// Each pass that changes something roots at least one more pointer, and
	// a pointer's root never changes once set (SSA defines it once).
	mut changed := true
	for changed {
		changed = false
		for blk_id in m.funcs[fi].blocks {
			for val_id in m.blocks[blk_id].instrs {
				if r.root[int(val_id)] != 0 {
					continue
				}
				val := m.values[val_id]
				if val.kind != .instruction {
					continue
				}
				instr := m.instrs[val.index]
				match instr.op {
					.alloca {
						r.root[int(val_id)] = int(val_id)
						r.touched << int(val_id)
						changed = true
						memory_note_field(m, mut r, int(val_id), int(val_id), 0)
					}
					.get_element_ptr, .bitcast {
						if instr.operands.len == 0 {
							continue
						}
						operand := int(instr.operands[0])
						if operand <= 0 || operand >= r.root.len {
							continue
						}
						base := r.root[operand]
						if base != 0 {
							r.root[int(val_id)] = base
							r.touched << int(val_id)
							changed = true
							if instr.op == .get_element_ptr && instr.operands.len == 2 {
								if off := integer_constant_value(m, m.values[instr.operands[1]]) {
									memory_note_field(m, mut r, int(val_id), operand, off)
								}
							}
						}
					}
					else {}
				}
			}
		}
	}
	for blk_id in m.funcs[fi].blocks {
		for val_id in m.blocks[blk_id].instrs {
			val := m.values[val_id]
			if val.kind != .instruction {
				continue
			}
			instr := m.instrs[val.index]
			for oi, operand in instr.operands {
				if !instr.is_value_operand(oi) || int(operand) <= 0 || int(operand) >= r.root.len {
					continue
				}
				base := r.root[int(operand)]
				if base == 0 {
					continue
				}
				match instr.op {
					.load {
						r.read[base] = true
					}
					.get_element_ptr, .bitcast {
						if oi != 0 {
							r.escaped[base] = true
						}
					}
					.store {
						if oi == 0 {
							r.escaped[base] = true
						}
					}
					else {
						r.escaped[base] = true
					}
				}
			}
		}
	}
}

// memory_may_alias is conservative: only two distinct slots, or a slot whose
// address never escapes against anything else, are known apart.
fn memory_may_alias(r &MemoryRoots, a int, b int) bool {
	if a == b {
		return true
	}
	// Disjoint fields of one base pointer.
	if a > 0 && b > 0 && a < r.field_size.len && b < r.field_size.len && r.field_size[a] > 0
		&& r.field_size[b] > 0 && r.field_base[a] == r.field_base[b] {
		if r.field_off[a] + r.field_size[a] <= r.field_off[b]
			|| r.field_off[b] + r.field_size[b] <= r.field_off[a] {
			return false
		}
	}
	root_a := if a > 0 && a < r.root.len { r.root[a] } else { 0 }
	root_b := if b > 0 && b < r.root.len { r.root[b] } else { 0 }
	if root_a != 0 && root_b != 0 {
		return root_a == root_b
	}
	if root_a != 0 && !r.escaped[root_a] {
		return false
	}
	if root_b != 0 && !r.escaped[root_b] {
		return false
	}
	return true
}

fn optimize_memory(mut m ssa.Module) {
	mut roots := MemoryRoots{
		root:       []int{len: m.values.len}
		escaped:    []bool{len: m.values.len}
		read:       []bool{len: m.values.len}
		field_base: []int{len: m.values.len}
		field_off:  []i64{len: m.values.len}
		field_size: []int{len: m.values.len}
	}
	mut outgoing := map[int][]MemoryEntry{}
	mut known := []MemoryEntry{cap: memory_tracked_addresses}
	mut pending := []MemoryEntry{cap: memory_tracked_addresses}
	mut dead := []ssa.ValueID{}
	mut dead_flag := []bool{len: m.values.len}
	// One flag per fallback reason, so each is recorded once per function.
	mut reported := []bool{len: 2}
	for fi in 0 .. m.funcs.len {
		if m.funcs[fi].blocks.len == 0 {
			continue
		}
		memory_roots(m, fi, mut roots)
		outgoing.clear()
		reported[0] = false
		reported[1] = false
		// A block inherits what all its predecessors know at their ends, so
		// visit blocks in reverse postorder, not in layout order (which can
		// place a successor first). A loop header's back edge comes later and
		// leaves it nothing to inherit.
		order := memory_block_order(m, fi)
		for blk_id in order {
			known.clear()
			if m.target.uses_native_ssa() && blk_id != int(m.funcs[fi].blocks[0]) {
				memory_join_known(m, blk_id, &outgoing, mut known)
			}
			pending.clear()
			optimize_memory_block(mut m, fi, blk_id, &roots, mut known, mut pending, mut dead, mut
				dead_flag, mut reported)
			if m.target.uses_native_ssa() {
				outgoing[blk_id] = known.clone()
			}
		}
		// Forwarding can leave a slot's loads without uses: only loads that are
		// still used read it now.
		if m.target.uses_native_ssa() {
			for val_id in roots.touched {
				roots.read[val_id] = false
			}
			for blk_id in m.funcs[fi].blocks {
				for val_id in m.blocks[blk_id].instrs {
					val := m.values[val_id]
					if val.kind != .instruction || m.instrs[val.index].op != .load
						|| val.uses.len == 0 {
						continue
					}
					address := int(m.instrs[val.index].operands[0])
					if address > 0 && address < roots.root.len && roots.root[address] != 0 {
						roots.read[roots.root[address]] = true
					}
				}
			}
		}
		// Stores to slots nothing can ever read.
		for blk_id in m.funcs[fi].blocks {
			for val_id in m.blocks[blk_id].instrs {
				val := m.values[val_id]
				if val.kind != .instruction || m.instrs[val.index].op != .store {
					continue
				}
				address := int(m.instrs[val.index].operands[1])
				base := if address > 0 && address < roots.root.len {
					roots.root[address]
				} else {
					0
				}
				if base != 0 && !roots.escaped[base] && !roots.read[base] && !dead_flag[val_id] {
					dead_flag[val_id] = true
					dead << val_id
				}
			}
		}
		if dead.len == 0 {
			continue
		}
		for blk_id in m.funcs[fi].blocks {
			mut kept := []ssa.ValueID{cap: m.blocks[blk_id].instrs.len}
			for val_id in m.blocks[blk_id].instrs {
				if dead_flag[val_id] {
					m.detach_instruction_uses(val_id)
				} else {
					kept << val_id
				}
			}
			m.blocks[blk_id].instrs = kept
		}
		for val_id in dead {
			dead_flag[val_id] = false
		}
		dead.clear()
	}
}

fn memory_operation_may_write(op ssa.OpCode) bool {
	// A started thread or coroutine may read what was stored before it starts.
	return op in [.call, .call_indirect, .call_sret, .atomic_load, .atomic_store, .atomic_xchg,
		.atomic_add, .atomic_sub, .cmpxchg, .fence, .inline_asm, .heap_alloc, .go_call, .spawn_call]
}

// memory_forget removes the entries `address` may overwrite.
fn memory_forget(roots &MemoryRoots, mut entries []MemoryEntry, address int, keep_exact bool) {
	mut out := 0
	for entry in entries {
		if memory_may_alias(roots, entry.address, address) && !(keep_exact && entry.address == address) {
			continue
		}
		entries[out] = entry
		out++
	}
	entries.trim(out)
}

fn memory_lookup(entries []MemoryEntry, address int) ?ssa.ValueID {
	for entry in entries {
		if entry.address == address {
			return entry.value
		}
	}
	return none
}

// memory_remember adds an entry and reports whether the table overflowed and
// was cleared first.
fn memory_remember(mut entries []MemoryEntry, address int, value ssa.ValueID) bool {
	mut overflowed := false
	if entries.len >= memory_tracked_addresses {
		entries.clear()
		overflowed = true
	}
	entries << MemoryEntry{
		address: address
		value:   value
	}
	return overflowed
}

// memory_forget_escaping drops the entries a call may overwrite and returns
// how many were dropped.
fn memory_forget_escaping(roots &MemoryRoots, mut entries []MemoryEntry) int {
	before := entries.len
	mut out := 0
	for entry in entries {
		base := if entry.address > 0 && entry.address < roots.root.len {
			roots.root[entry.address]
		} else {
			0
		}
		if base != 0 && !roots.escaped[base] {
			entries[out] = entry
			out++
		}
	}
	entries.trim(out)
	return before - out
}

const memory_fallback_overflow = 0
const memory_fallback_may_write = 1

// record_memory_fallback notes a memory-pass bail-out once per function and
// reason, so a large function cannot flood the log.
fn record_memory_fallback(mut m ssa.Module, fi int, kind int, mut reported []bool) {
	if !m.fallbacks.enabled || reported[kind] {
		return
	}
	reported[kind] = true
	reason := if kind == memory_fallback_overflow {
		'tracked address table overflow'
	} else {
		'may-write invalidation'
	}
	m.fallbacks.record('memory', reason, m.funcs[fi].name, '', 0)
}

fn optimize_memory_block(mut m ssa.Module, fi int, blk_id int, roots &MemoryRoots, mut known []MemoryEntry, mut pending []MemoryEntry, mut dead []ssa.ValueID, mut dead_flag []bool, mut reported []bool) {
	for val_id in m.blocks[blk_id].instrs {
		val := m.values[val_id]
		if val.kind != .instruction {
			continue
		}
		instr := m.instrs[val.index]
		match instr.op {
			.load {
				address := int(instr.operands[0])
				memory_forget(roots, mut pending, address, false)
				if !memory_is_scalar(m, val.typ) {
					continue
				}
				if existing := memory_lookup(known, address) {
					if m.values[existing].typ == val.typ {
						m.replace_uses(val_id, existing)
						continue
					}
					// A stored integer constant reads back as the same bits in
					// another integer type of its size (a bool in an i8 field).
					ev := m.values[existing]
					if ev.kind == .constant && m.type_store.types[ev.typ].kind == .int_t
						&& m.type_store.types[val.typ].kind == .int_t {
						// The store wrote the low bytes of the constant; a small
						// non-negative value reads back unchanged.
						bits := 8 * m.type_size(val.typ)
						c := ev.name.i64()
						if ev.name == c.str() && c >= 0 && (bits >= 64 || c < (i64(1) << (bits - 1))) {
							m.replace_uses(val_id, m.get_or_add_const(val.typ, ev.name))
							continue
						}
					}
				}
				if memory_remember(mut known, address, val_id) {
					record_memory_fallback(mut m, fi, memory_fallback_overflow, mut reported)
				}
			}
			.store {
				stored := instr.operands[0]
				address := int(instr.operands[1])
				memory_forget(roots, mut known, address, false)
				if !memory_is_scalar(m, m.values[stored].typ) {
					memory_forget(roots, mut pending, address, false)
					continue
				}
				if previous := memory_lookup(pending, address) {
					// Only a store that covers every byte of the earlier one
					// makes it dead: `store i8` keeps the rest of a `store i64`.
					previous_value := m.instrs[m.values[previous].index].operands[0]
					if m.type_size(m.values[stored].typ) >= m.type_size(m.values[previous_value].typ)
						&& !dead_flag[int(previous)] {
						dead_flag[int(previous)] = true
						dead << previous
					}
				}
				memory_forget(roots, mut pending, address, false)
				mut overflowed := memory_remember(mut pending, address, val_id)
				if memory_remember(mut known, address, stored) {
					overflowed = true
				}
				if overflowed {
					record_memory_fallback(mut m, fi, memory_fallback_overflow, mut reported)
				}
			}
			else {
				if memory_operation_may_write(instr.op) {
					if _ := m.arm64_bit_count(instr) {
						continue
					}
					mut dropped := memory_forget_escaping(roots, mut known)
					dropped += memory_forget_escaping(roots, mut pending)
					if dropped > 0 {
						record_memory_fallback(mut m, fi, memory_fallback_may_write, mut reported)
					}
				}
			}
		}
	}
}

// memory_join_known fills `known` with the entries every predecessor of
// `blk_id` holds at its end with the same value. A value available at the end
// of every predecessor is defined in a block that dominates them all, so it
// dominates the join too. A predecessor not visited yet (a back edge) knows
// nothing.
fn memory_join_known(m &ssa.Module, blk_id int, outgoing &map[int][]MemoryEntry, mut known []MemoryEntry) {
	preds := m.blocks[blk_id].preds
	if preds.len == 0 {
		return
	}
	first := outgoing[int(preds[0])] or { return }
	for entry in first {
		mut everywhere := true
		for i in 1 .. preds.len {
			other := outgoing[int(preds[i])] or { return }
			if !memory_has_entry(other, entry) {
				everywhere = false
				break
			}
		}
		if everywhere {
			known << entry
		}
	}
}

fn memory_has_entry(entries []MemoryEntry, entry MemoryEntry) bool {
	for e in entries {
		if e.address == entry.address && e.value == entry.value {
			return true
		}
	}
	return false
}

// memory_block_order lists a function's blocks in reverse postorder: each
// block comes after its immediate dominator and after every predecessor that
// does not reach it through a back edge. Blocks the walk does not reach keep
// layout order at the end.
fn memory_block_order(m &ssa.Module, fi int) []int {
	blocks := m.funcs[fi].blocks
	mut order := []int{cap: blocks.len}
	if !m.target.uses_native_ssa() || blocks.len == 0 {
		for b in blocks {
			order << int(b)
		}
		return order
	}
	mut seen := map[int]bool{}
	mut post := []int{cap: blocks.len}
	mut stack := [int(blocks[0])]
	mut next_succ := [0]
	seen[int(blocks[0])] = true
	for stack.len > 0 {
		top := stack.len - 1
		b := stack[top]
		succs := m.blocks[b].succs
		if next_succ[top] < succs.len {
			s := int(succs[next_succ[top]])
			next_succ[top]++
			if !seen[s] {
				seen[s] = true
				stack << s
				next_succ << 0
			}
			continue
		}
		post << b
		stack.delete_last()
		next_succ.delete_last()
	}
	for i := post.len - 1; i >= 0; i-- {
		order << post[i]
	}
	for b in blocks {
		if !seen[int(b)] {
			order << int(b)
		}
	}
	return order
}
