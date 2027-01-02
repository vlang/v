module optimize

import v.ssa

// Balanced dispatch for equality chains, after LLVM's switch lowering.
//
// The builder lowers `match` to a chain of `x == c` tests, so a sum type
// value with fifteen variants could pass fourteen comparisons before its arm.
// Without a jump table in the backend, a chain of four or more tests on one
// value becomes a binary search: `x < pivot` splits the sorted cases until a
// few equality tests remain, as LLVM lowers a switch it cannot table.

struct SwitchCase {
	value  i64
	konst  ssa.ValueID
	target ssa.BlockID
}

// Below this many tests a chain stays linear.
const switch_tree_min_cases = 4
// A leaf keeps up to this many equality tests.
const switch_tree_leaf_cases = 2
// Maximum span for lowering dense wasm equality chains to SSA switch (br_table).
const wasm_switch_max_span = 256

// balance_equality_chains rewrites equality chains for native targets (as
// balanced decision trees) and for wasm32 (as dense SSA switch instructions
// that lower to WASM br_table).
fn balance_equality_chains(mut m ssa.Module) {
	is_wasm := m.target.is_wasm()
	if !m.target.uses_native_ssa() && !is_wasm {
		return
	}
	mut changed := false
	for fi in 0 .. m.funcs.len {
		mut in_chain := map[int]bool{}
		blocks := m.funcs[fi].blocks.clone()
		for blk in blocks {
			if in_chain[int(blk)] {
				continue
			}
			x, cases, default, chain := equality_chain(m, int(blk)) or { continue }
			if cases.len < switch_tree_min_cases || !switch_phis_can_follow(m, cases, default, chain) {
				continue
			}
			if is_wasm {
				if !build_wasm_dense_switch(mut m, x, cases, default, chain) {
					continue
				}
				for b in chain {
					in_chain[b] = true
				}
				changed = true
				continue
			}
			for b in chain {
				in_chain[b] = true
			}
			mut by_value := []SwitchOrder{cap: cases.len}
			for i, c in cases {
				by_value << SwitchOrder{
					value: c.value
					index: i
				}
			}
			by_value.sort(a.value < b.value)
			sorted := by_value.map(it.index)
			mut tree := SwitchTree{
				leaf_of: []ssa.BlockID{len: cases.len}
			}
			root := build_membership_test(mut m, fi, x, cases, default, mut tree) or {
				build_switch_tree(mut m, fi, x, cases, sorted, default, mut tree)
			}
			// The phis of the targets and the default now see the leaves as
			// predecessors instead of the chain blocks.
			for i, c in cases {
				rekey_phi_incoming(mut m, int(c.target), chain[i], [tree.leaf_of[i]])
			}
			rekey_phi_incoming(mut m, int(default), chain.last(), tree.default_preds)
			// The head jumps into the tree; the rest of the chain is now
			// unreachable and goes with the cleanup pass.
			head := chain[0]
			last := m.blocks[head].instrs.last()
			m.rewrite_instruction(last, .jmp, [ssa.ValueID(root)])
			changed = true
		}
	}
	if changed {
		build_cfg(mut m)
		cfg := cfg_data_from_module(m)
		compute_dominators(mut m, &cfg)
		rebuild_use_lists(mut m)
	}
}

fn build_wasm_dense_switch(mut m ssa.Module, x ssa.ValueID, cases []SwitchCase, default ssa.BlockID, chain []int) bool {
	mut min_val := cases[0].value
	mut max_val := cases[0].value
	mut seen_targets := map[int]bool{}
	for c in cases {
		if c.value < min_val {
			min_val = c.value
		}
		if c.value > max_val {
			max_val = c.value
		}
		t := int(c.target)
		if t in seen_targets {
			for id in m.blocks[t].instrs {
				v := m.values[id]
				if v.kind == .instruction && m.instrs[v.index].op == .phi {
					return false
				}
			}
		}
		seen_targets[t] = true
	}
	diff := u64(max_val) - u64(min_val)
	if diff >= u64(wasm_switch_max_span) {
		return false
	}
	span := int(diff) + 1
	if cases.len * 2 < span {
		return false
	}
	head := chain[0]
	for i, c in cases {
		rekey_phi_incoming(mut m, int(c.target), chain[i], [ssa.BlockID(head)])
	}
	rekey_phi_incoming(mut m, int(default), chain.last(), [ssa.BlockID(head)])
	mut ops := []ssa.ValueID{cap: 2 + cases.len * 2}
	ops << x
	ops << ssa.ValueID(default)
	for c in cases {
		ops << c.konst
		ops << ssa.ValueID(c.target)
	}
	last := m.blocks[head].instrs.last()
	m.rewrite_instruction(last, .switch_, ops)
	return true
}

// equality_chain follows `br (x == c), target, next` from `head` through
// blocks that only test the same `x` against another constant.
fn equality_chain(m &ssa.Module, head int) ?(ssa.ValueID, []SwitchCase, ssa.BlockID, []int) {
	mut cases := []SwitchCase{}
	mut chain := []int{}
	mut x := ssa.ValueID(0)
	mut blk := head
	mut seen := map[i64]bool{}
	for {
		// Forwarded loads stay in place, unused, until the cleanup pass.
		ids := live_instrs(m, blk)
		if ids.len < 2 || (blk != head && ids.len != 2) {
			break
		}
		if blk != head && (m.blocks[blk].preds.len != 1 || int(m.blocks[blk].preds[0]) != chain.last()) {
			break
		}
		bv := m.values[ids.last()]
		cv := m.values[ids[ids.len - 2]]
		if bv.kind != .instruction || cv.kind != .instruction {
			break
		}
		br := m.instrs[bv.index]
		cmp := m.instrs[cv.index]
		if br.op != .br || br.operands.len != 3 || br.operands[0] != ids[ids.len - 2]
			|| cmp.op != .eq || cmp.operands.len != 2 || cv.uses.len != 1 {
			break
		}
		if x == 0 {
			x = cmp.operands[0]
			xt := m.type_store.types[m.values[x].typ]
			if xt.kind != .int_t {
				return none
			}
		} else if cmp.operands[0] != x {
			break
		}
		k := m.values[cmp.operands[1]]
		if k.kind != .constant {
			break
		}
		value := integer_constant_value(m, k) or { break }
		if seen[value] {
			break
		}
		seen[value] = true
		cases << SwitchCase{
			value:  value
			konst:  cmp.operands[1]
			target: ssa.BlockID(br.operands[1])
		}
		chain << blk
		blk = int(br.operands[2])
		if blk in chain {
			break
		}
	}
	if cases.len == 0 {
		return none
	}
	return x, cases, ssa.BlockID(blk), chain
}

// switch_phis_can_follow reports whether the phis of the case targets and
// the default can take their incoming values from the new leaf blocks: no
// value may come from a chain block other than the head, which dominates
// the whole tree, and the default must not also be a case target.
fn switch_phis_can_follow(m &ssa.Module, cases []SwitchCase, default ssa.BlockID, chain []int) bool {
	mut targets := []int{cap: cases.len + 1}
	for c in cases {
		if c.target == default {
			return false
		}
		targets << int(c.target)
	}
	targets << int(default)
	for t in targets {
		for id in m.blocks[t].instrs {
			v := m.values[id]
			if v.kind != .instruction || m.instrs[v.index].op != .phi {
				continue
			}
			phi := m.instrs[v.index]
			for i := 0; i + 1 < phi.operands.len; i += 2 {
				if int(phi.operands[i + 1]) !in chain {
					continue
				}
				incoming := m.values[phi.operands[i]]
				if incoming.kind == .instruction
					&& m.instrs[incoming.index].block in chain[1..] {
					return false
				}
			}
		}
	}
	return true
}

// rekey_phi_incoming makes the phis of `block` take the value they took from
// `old_pred` from each of `new_preds` instead.
fn rekey_phi_incoming(mut m ssa.Module, block int, old_pred int, new_preds []ssa.BlockID) {
	for id in m.blocks[block].instrs {
		v := m.values[id]
		if v.kind != .instruction || m.instrs[v.index].op != .phi {
			continue
		}
		phi := m.instrs[v.index]
		mut ops := []ssa.ValueID{cap: phi.operands.len + 2 * new_preds.len}
		for i := 0; i + 1 < phi.operands.len; i += 2 {
			if int(phi.operands[i + 1]) == old_pred {
				for p in new_preds {
					ops << phi.operands[i]
					ops << ssa.ValueID(p)
				}
				continue
			}
			ops << phi.operands[i]
			ops << phi.operands[i + 1]
		}
		m.rewrite_instruction(id, .phi, ops)
	}
}

// SwitchOrder pairs a case value with its position in the chain.
struct SwitchOrder {
	value i64
	index int
}

// SwitchTree records which new blocks branch to each case and to the default.
struct SwitchTree {
mut:
	leaf_of       []ssa.BlockID
	default_preds []ssa.BlockID
}

// A set of small integers with a common destination fits in one word.
// ARM64 lowers lshr with an unsigned bounds check, so negative inputs and
// counts of 64 or more give zero instead of wrapping modulo 64.
fn build_membership_test(mut m ssa.Module, fi int, x ssa.ValueID, cases []SwitchCase, default ssa.BlockID, mut tree SwitchTree) ?ssa.BlockID {
	target := cases[0].target
	mut mask := u64(0)
	for c in cases {
		if c.target != target || c.value < 0 || c.value >= 64 {
			return none
		}
		mask |= u64(1) << c.value
	}
	// Distinct hits may supply different values to a phi.
	for id in m.blocks[target].instrs {
		v := m.values[id]
		if v.kind == .instruction && m.instrs[v.index].op == .phi {
			return none
		}
	}
	word := m.type_store.get_uint(64)
	leaf := m.add_block(fi, 'switch_mask')
	bits := m.get_or_add_const(word, mask.str())
	shifted := m.add_instr(.lshr, leaf, word, [bits, x])
	low := m.add_instr(.and_, leaf, word, [shifted, m.get_or_add_const(word, '1')])
	hit := m.add_instr(.ne, leaf, m.type_store.get_int(1), [low, m.get_or_add_const(word, '0')])
	m.add_instr(.br, leaf, 0, [hit, ssa.ValueID(target), ssa.ValueID(default)])
	for i in 0 .. cases.len {
		tree.leaf_of[i] = leaf
	}
	tree.default_preds << leaf
	return leaf
}

// build_switch_tree returns the root of a search over the cases listed by
// `order`, sorted by value, and records the new edges in `tree`.
fn build_switch_tree(mut m ssa.Module, fi int, x ssa.ValueID, cases []SwitchCase, order []int, default ssa.BlockID, mut tree SwitchTree) ssa.BlockID {
	bit := m.type_store.get_int(1)
	if order.len <= switch_tree_leaf_cases {
		// Test the remaining cases in order; the last miss is the default.
		mut next := default
		for i := order.len - 1; i >= 0; i-- {
			c := cases[order[i]]
			leaf := m.add_block(fi, 'switch_leaf')
			hit := m.add_instr(.eq, leaf, bit, [x, c.konst])
			m.add_instr(.br, leaf, 0, [hit, ssa.ValueID(c.target), ssa.ValueID(next)])
			tree.leaf_of[order[i]] = leaf
			if next == default {
				tree.default_preds << leaf
			}
			next = leaf
		}
		return next
	}
	mid := order.len / 2
	node := m.add_block(fi, 'switch_split')
	left := build_switch_tree(mut m, fi, x, cases, order[..mid], default, mut tree)
	right := build_switch_tree(mut m, fi, x, cases, order[mid..], default, mut tree)
	below := m.add_instr(.lt, node, bit, [x, cases[order[mid]].konst])
	m.add_instr(.br, node, 0, [below, ssa.ValueID(left), ssa.ValueID(right)])
	return node
}

// live_instrs lists a block's instructions that have uses or effects.
fn live_instrs(m &ssa.Module, blk int) []ssa.ValueID {
	mut out := []ssa.ValueID{cap: m.blocks[blk].instrs.len}
	for id in m.blocks[blk].instrs {
		v := m.values[id]
		if v.kind == .instruction && v.uses.len == 0
			&& !instruction_has_side_effects(m.instrs[v.index].op) {
			continue
		}
		out << id
	}
	return out
}
