module optimize

import v.ssa

// memory_o3 optimizes memory operations across basic blocks. It complements
// optimize_memory (which is per-block / arm64-only for its cross-block part)
// with a dominance-aware forward dataflow over RPO:
//
//   - store-to-load forwarding along dominating paths,
//   - redundant load elimination across blocks,
//   - dead store elimination for stores fully overwritten before any read,
//   - dead stores to non-escaping alloca slots with no remaining reads.
//
// The state at each block is the intersection of its predecessors' states, so
// a value is only forwarded when every path into the use carries that value.
// Iterating to a fixed point keeps loop backedges from fabricating a value that
// a later iteration overwrites. Only scalar accesses are forwarded; aggregate
// whole-value copies and opaque/atomic/call memory are left alone.
pub fn memory_o3(mut m ssa.Module) bool {
	build_cfg(mut m)
	cfg := cfg_data_from_module(m)
	compute_dominators(mut m, &cfg)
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
		if o3_optimize_function(mut m, fi, &roots) {
			changed = true
		}
	}
	if changed {
		rebuild_use_lists(mut m)
	}
	return changed
}

const o3_max_entries = 48

// O3Range is the byte range an access touches. root is the alloca it derives
// from (0 when there is no known alloca root), offset is the constant byte
// offset from that root (-1 when unknown), size is the access width in bytes,
// and ptr discriminates exact addresses when root == 0.
struct O3Range {
mut:
	root   int
	offset i64
	size   int
	ptr    ssa.ValueID
}

struct O3Entry {
mut:
	range O3Range
	typ   ssa.TypeID
	value ssa.ValueID
}

// A pending store whose bytes have not yet been read or overwritten.
struct O3Pending {
mut:
	range O3Range
	store ssa.ValueID
}

struct O3Forward {
mut:
	load  ssa.ValueID
	value ssa.ValueID
	typ   ssa.TypeID
	delta i64 // byte offset from the known entry to the load
}

fn o3_rpo(m &ssa.Module, fi int) []int {
	blocks := m.funcs[fi].blocks
	mut seen := map[int]bool{}
	mut post := []int{cap: blocks.len}
	mut stack := []int{cap: blocks.len}
	mut next_succ := []int{cap: blocks.len}
	if blocks.len > 0 {
		stack << int(blocks[0])
		next_succ << 0
		seen[int(blocks[0])] = true
	}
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
	mut order := []int{cap: blocks.len}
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

// o3_address_range resolves an address to an alloca root plus a constant byte
// offset. Non-escaping allocas cannot be reached by unknown pointers, so this
// gives precise disjointness for struct fields and array elements.
fn o3_address_range(m &ssa.Module, roots &MemoryRoots, addr ssa.ValueID, size int) O3Range {
	mut rng := O3Range{
		root:   0
		offset: 0
		size:   size
		ptr:    addr
	}
	if addr <= 0 || int(addr) >= roots.root.len {
		return rng
	}
	root := roots.root[addr]
	if root == 0 {
		return rng
	}
	rng.root = root
	rng.ptr = 0
	mut cur := addr
	mut off := i64(0)
	for _ in 0 .. 16 {
		if cur == root {
			rng.offset = off
			return rng
		}
		if cur <= 0 || int(cur) >= m.values.len || m.values[cur].kind != .instruction {
			rng.offset = -1
			return rng
		}
		ins := m.instrs[m.values[cur].index]
		if ins.op == .get_element_ptr && ins.operands.len == 2 {
			if delta := integer_constant_value(m, m.values[ins.operands[1]]) {
				off += delta
				cur = ins.operands[0]
				continue
			}
			rng.offset = -1
			return rng
		}
		if ins.op == .bitcast && ins.operands.len >= 1 {
			cur = ins.operands[0]
			continue
		}
		rng.offset = -1
		return rng
	}
	rng.offset = -1
	return rng
}

fn o3_ranges_may_alias(roots &MemoryRoots, a O3Range, b O3Range) bool {
	if a.root != 0 && b.root != 0 {
		if a.root != b.root {
			return false
		}
		if a.offset < 0 || b.offset < 0 || a.size <= 0 || b.size <= 0 {
			return true
		}
		return !(a.offset + a.size <= b.offset || b.offset + b.size <= a.offset)
	}
	if a.root != 0 && !roots.escaped[a.root] {
		return false
	}
	if b.root != 0 && !roots.escaped[b.root] {
		return false
	}
	return true
}

// o3_full_cover reports whether `written` replaces every byte of `older`.
fn o3_full_cover(older O3Range, written O3Range) bool {
	if older.root != written.root || older.offset < 0 || written.offset < 0
		|| older.size <= 0 || written.size <= 0 {
		return false
	}
	if older.root == 0 && older.ptr != written.ptr {
		return false
	}
	return written.offset <= older.offset && older.offset + older.size <= written.offset +
		written.size
}

// o3_extract_const_bits returns the constant's bytes at `delta` canonicalized
// to `load_typ`, or none when shifting/truncating would lose bits.
fn o3_extract_const_bits(m &ssa.Module, value ssa.ValueID, delta i64, load_typ ssa.TypeID) ?i64 {
	if value <= 0 || int(value) >= m.values.len || delta < 0 || delta >= 8 {
		return none
	}
	v := m.values[value]
	if v.kind != .constant || v.typ <= 0 || int(v.typ) >= m.type_store.types.len
		|| load_typ <= 0 || int(load_typ) >= m.type_store.types.len {
		return none
	}
	if m.type_store.types[v.typ].kind != .int_t || m.type_store.types[load_typ].kind != .int_t {
		return none
	}
	bits := integer_constant_value(m, v) or { return none }
	shifted := u64(bits) >> (u64(delta) * 8)
	canonical := canonical_integer_bits(shifted, m.type_store.types[load_typ])
	if i64(shifted) != canonical {
		return none
	}
	return canonical
}

// o3_lookup_known finds a stored or loaded value covering the load's exact
// bytes. A wider covering store may forward a scalar constant narrowed to the
// load's type, provided the bit pattern is unchanged.
fn o3_lookup_known(m &ssa.Module, known []O3Entry, rng O3Range, load_typ ssa.TypeID, load_id ssa.ValueID) ?O3Forward {
	if !memory_is_scalar(m, load_typ) || rng.offset < 0 {
		return none
	}
	for entry in known {
		if entry.range.root != rng.root || entry.range.offset < 0
			|| (rng.root == 0 && entry.range.ptr != rng.ptr) {
			continue
		}
		delta := rng.offset - entry.range.offset
		if delta < 0 || rng.offset + rng.size > entry.range.offset + entry.range.size {
			continue
		}
		if entry.typ == load_typ && delta == 0 && entry.range.size == rng.size {
			return O3Forward{
				load:  load_id
				value: entry.value
				typ:   entry.typ
				delta: 0
			}
		}
		if _ := o3_extract_const_bits(m, entry.value, delta, load_typ) {
			return O3Forward{
				load:  load_id
				value: entry.value
				typ:   entry.typ
				delta: delta
			}
		}
	}
	return none
}

fn o3_forget_known(roots &MemoryRoots, mut known []O3Entry, rng O3Range) {
	mut out := 0
	for entry in known {
		if !o3_ranges_may_alias(roots, entry.range, rng) {
			known[out] = entry
			out++
		}
	}
	known.trim(out)
}

fn o3_remember_known(mut known []O3Entry, entry O3Entry) {
	if known.len >= o3_max_entries {
		known.clear()
	}
	known << entry
}

fn o3_forget_escaping_entries(roots &MemoryRoots, mut known []O3Entry, mut pending []O3Pending) {
	mut ko := 0
	for entry in known {
		if entry.range.root != 0 && !roots.escaped[entry.range.root] {
			known[ko] = entry
			ko++
		}
	}
	known.trim(ko)
	mut po := 0
	for p in pending {
		if p.range.root != 0 && !roots.escaped[p.range.root] {
			pending[po] = p
			po++
		}
	}
	pending.trim(po)
}

fn o3_same_entries(a []O3Entry, b []O3Entry) bool {
	if a.len != b.len {
		return false
	}
	for i, e in a {
		o := b[i]
		if e.value != o.value || e.typ != o.typ || e.range.root != o.range.root
			|| e.range.offset != o.range.offset || e.range.size != o.range.size
			|| e.range.ptr != o.range.ptr {
			return false
		}
	}
	return true
}

fn o3_same_pending(a []O3Pending, b []O3Pending) bool {
	if a.len != b.len {
		return false
	}
	for i, p in a {
		o := b[i]
		if p.store != o.store || p.range.root != o.range.root
			|| p.range.offset != o.range.offset || p.range.size != o.range.size
			|| p.range.ptr != o.range.ptr {
			return false
		}
	}
	return true
}

fn o3_join_known(m &ssa.Module, blk int, outs [][]O3Entry) []O3Entry {
	preds := m.blocks[blk].preds
	mut res := []O3Entry{}
	if preds.len == 0 {
		return res
	}
	for entry in outs[int(preds[0])] {
		mut everywhere := true
		for i in 1 .. preds.len {
			if !o3_known_has(outs[int(preds[i])], entry) {
				everywhere = false
				break
			}
		}
		if everywhere {
			res << entry
		}
	}
	return res
}

fn o3_known_has(entries []O3Entry, want O3Entry) bool {
	for e in entries {
		if e.value == want.value && e.typ == want.typ && e.range.root == want.range.root
			&& e.range.offset == want.range.offset && e.range.size == want.range.size
			&& e.range.ptr == want.range.ptr {
			return true
		}
	}
	return false
}

fn o3_join_pending(m &ssa.Module, blk int, outs [][]O3Pending) []O3Pending {
	preds := m.blocks[blk].preds
	mut res := []O3Pending{}
	if preds.len == 0 {
		return res
	}
	for p in outs[int(preds[0])] {
		mut everywhere := true
		for i in 1 .. preds.len {
			if !o3_pending_has(outs[int(preds[i])], p) {
				everywhere = false
				break
			}
		}
		if everywhere {
			res << p
		}
	}
	return res
}

fn o3_pending_has(entries []O3Pending, want O3Pending) bool {
	for p in entries {
		if p.store == want.store && p.range.root == want.range.root
			&& p.range.offset == want.range.offset && p.range.size == want.range.size
			&& p.range.ptr == want.range.ptr {
			return true
		}
	}
	return false
}

fn o3_walk_block(m &ssa.Module, blk int, roots &MemoryRoots, in_known []O3Entry, in_pending []O3Pending, mut forwards []O3Forward, mut dead []ssa.ValueID) ([]O3Entry, []O3Pending) {
	mut known := in_known.clone()
	mut pending := in_pending.clone()
	for val_id in m.blocks[blk].instrs {
		v := m.values[val_id]
		if v.kind != .instruction {
			continue
		}
		ins := m.instrs[v.index]
		match ins.op {
			.load {
				if ins.operands.len != 1 {
					continue
				}
				size := m.type_size(v.typ)
				rng := o3_address_range(m, roots, ins.operands[0], size)
				// Any pending store overlapping this read is observable.
				o3_pending_read(roots, mut pending, rng)
				if !memory_is_scalar(m, v.typ) {
					continue
				}
				if cand := o3_lookup_known(m, known, rng, v.typ, val_id) {
					forwards << cand
				} else {
					o3_remember_known(mut known, O3Entry{
						range: rng
						typ:   v.typ
						value: val_id
					})
				}
			}
			.store {
				if ins.operands.len != 2 {
					continue
				}
				stored := ins.operands[0]
				size := m.type_size(m.values[stored].typ)
				rng := o3_address_range(m, roots, ins.operands[1], size)
				o3_forget_known(roots, mut known, rng)
				o3_pending_overwrite(m, blk, roots, mut pending, rng, val_id, mut dead)
				if memory_is_scalar(m, m.values[stored].typ) {
					o3_remember_known(mut known, O3Entry{
						range: rng
						typ:   m.values[stored].typ
						value: stored
					})
				}
			}
			else {
				if ins.op == .inline_asm {
					known.clear()
					pending.clear()
					continue
				}
				if memory_operation_may_write(ins.op) {
					if _ := m.arm64_bit_count(ins) {
						// A direct math.bits lowering has no memory effect.
						continue
					}
					o3_forget_escaping_entries(roots, mut known, mut pending)
				}
			}
		}
	}
	return known, pending
}

// o3_pending_read drops pending stores that a load may read.
fn o3_pending_read(roots &MemoryRoots, mut pending []O3Pending, rng O3Range) {
	mut out := 0
	for p in pending {
		if !o3_ranges_may_alias(roots, p.range, rng) {
			pending[out] = p
			out++
		}
	}
	pending.trim(out)
}

// o3_overwrite_guaranteed checks that execution reaches the overwrite block
// before exiting or executing the original store again.
fn o3_overwrite_guaranteed(m &ssa.Module, a int, b int) bool {
	if a == b {
		return true
	}
	mut seen := map[int]bool{}
	mut work := [b]
	seen[b] = true
	for work.len > 0 {
		cur := work.pop()
		succs := m.blocks[cur].succs
		if succs.len == 0 {
			return false
		}
		for s in succs {
			// Another iteration can observe the store before the exit overwrite.
			if int(s) == b {
				return false
			}
			if int(s) == a || seen[int(s)] {
				continue
			}
			seen[int(s)] = true
			work << int(s)
		}
	}
	return true
}

// o3_pending_overwrite retires pending stores covered by a new store. A store
// fully covering an earlier pending store makes it dead only when the covering
// block post-dominates the store's block, so a read on another branch is safe.
fn o3_pending_overwrite(m &ssa.Module, blk int, roots &MemoryRoots, mut pending []O3Pending, rng O3Range, store ssa.ValueID, mut dead []ssa.ValueID) {
	mut out := 0
	for p in pending {
		if o3_full_cover(p.range, rng) {
			def_blk := m.instrs[m.values[p.store].index].block
			if p.store != store && o3_overwrite_guaranteed(m, blk, def_blk) {
				dead << p.store
			}
		} else if !o3_ranges_may_alias(roots, p.range, rng) {
			pending[out] = p
			out++
		}
	}
	pending.trim(out)
	if rng.offset >= 0 && rng.size > 0 {
		pending << O3Pending{
			range: rng
			store: store
		}
	}
}

// o3_value_dominates_load checks the SSA dominance requirement before replacing
// a load with an earlier value.
fn o3_value_dominates_load(m &ssa.Module, value ssa.ValueID, load_id ssa.ValueID) bool {
	if value <= 0 || int(value) >= m.values.len || m.values[value].kind != .instruction {
		return true
	}
	def_idx := m.values[value].index
	use_idx := m.values[load_id].index
	def_blk := m.instrs[def_idx].block
	use_blk := m.instrs[use_idx].block
	if def_blk == use_blk {
		if m.instrs[def_idx].op == .phi {
			return true
		}
		return m.blocks[def_blk].instrs.index(value) < m.blocks[use_blk].instrs.index(load_id)
	}
	return block_dominates(m, def_blk, use_blk)
}

fn o3_optimize_function(mut m ssa.Module, fi int, roots &MemoryRoots) bool {
	order := o3_rpo(m, fi)
	mut known := [][]O3Entry{len: m.blocks.len}
	mut pending := [][]O3Pending{len: m.blocks.len}
	mut forwards := []O3Forward{}
	mut dead := []ssa.ValueID{}
	mut converged := false
	max_iter := 8 * order.len + 16
	for _ in 0 .. max_iter {
		forwards.clear()
		dead.clear()
		mut step_changed := false
		for blk in order {
			in_known := o3_join_known(m, blk, known)
			in_pending := o3_join_pending(m, blk, pending)
			out_k, out_p := o3_walk_block(m, blk, roots, in_known, in_pending, mut forwards,
				mut dead)
			if !o3_same_entries(out_k, known[blk]) || !o3_same_pending(out_p, pending[blk]) {
				step_changed = true
			}
			known[blk] = out_k
			pending[blk] = out_p
		}
		if !step_changed {
			converged = true
			break
		}
	}
	mut remove := map[ssa.ValueID]bool{}
	if converged {
		// Apply forwards in instruction order; every candidate was produced by
		// the stable fixed-point state and must still dominate its load.
		for cand in forwards {
			if remove[cand.load] || remove[cand.value] {
				continue
			}
			if !o3_value_dominates_load(m, cand.value, cand.load) {
				continue
			}
			load_val := m.values[cand.load]
			mut repl := cand.value
			if cand.delta != 0 || cand.typ != load_val.typ {
				bits := o3_extract_const_bits(m, cand.value, cand.delta, load_val.typ) or {
					continue
				}
				repl = m.get_or_add_const(load_val.typ, bits.str())
			}
			m.replace_uses(cand.load, repl)
			remove[cand.load] = true
		}
		for id in dead {
			if id > 0 && int(id) < m.values.len && m.values[id].kind == .instruction
				&& m.instrs[m.values[id].index].op == .store {
				remove[id] = true
			}
		}
	}
	// Drop stores to non-escaping slots no remaining load can observe. Recount
	// reads after forwarding, since forwarded loads no longer read their slots.
	mut read := []bool{len: m.values.len}
	for blk_id in m.funcs[fi].blocks {
		for val_id in m.blocks[blk_id].instrs {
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
	for blk_id in m.funcs[fi].blocks {
		for val_id in m.blocks[blk_id].instrs {
			v := m.values[val_id]
			if v.kind != .instruction || m.instrs[v.index].op != .store {
				continue
			}
			ins := m.instrs[v.index]
			if ins.operands.len != 2 {
				continue
			}
			addr := ins.operands[1]
			if addr <= 0 || int(addr) >= roots.root.len {
				continue
			}
			base := roots.root[addr]
			if base != 0 && !roots.escaped[base] && !read[base] {
				remove[val_id] = true
			}
		}
	}
	if remove.len == 0 {
		return false
	}
	for blk_id in m.funcs[fi].blocks {
		mut kept := []ssa.ValueID{cap: m.blocks[blk_id].instrs.len}
		for val_id in m.blocks[blk_id].instrs {
			if remove[val_id] {
				m.detach_instruction_uses(val_id)
			} else {
				kept << val_id
			}
		}
		m.blocks[blk_id].instrs = kept
	}
	return true
}
