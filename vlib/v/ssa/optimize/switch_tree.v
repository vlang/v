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

// balance_equality_chains rewrites the chains of every ARM64 function.
fn balance_equality_chains(mut m ssa.Module) {
	if m.target.arch != 'arm64' {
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
			if cases.len < switch_tree_min_cases || !switch_targets_take_new_edges(m, cases, default) {
				continue
			}
			for b in chain {
				in_chain[b] = true
			}
			mut sorted := cases.clone()
			sorted.sort(a.value < b.value)
			root := build_switch_tree(mut m, fi, x, sorted, default)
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

// switch_targets_take_new_edges reports whether the case targets and the
// default can be reached from new blocks: without phis, no incoming value
// is keyed by the old chain blocks.
fn switch_targets_take_new_edges(m &ssa.Module, cases []SwitchCase, default ssa.BlockID) bool {
	for c in cases {
		if block_has_phi(m, int(c.target)) {
			return false
		}
	}
	return !block_has_phi(m, int(default))
}

fn block_has_phi(m &ssa.Module, blk int) bool {
	for id in m.blocks[blk].instrs {
		v := m.values[id]
		if v.kind == .instruction && m.instrs[v.index].op == .phi {
			return true
		}
	}
	return false
}

// build_switch_tree returns the root of a search over the sorted cases.
fn build_switch_tree(mut m ssa.Module, fi int, x ssa.ValueID, cases []SwitchCase, default ssa.BlockID) ssa.BlockID {
	bit := m.type_store.get_int(1)
	if cases.len <= switch_tree_leaf_cases {
		// Test the remaining cases in order; the last miss is the default.
		mut next := default
		for i := cases.len - 1; i >= 0; i-- {
			leaf := m.add_block(fi, 'switch_leaf')
			hit := m.add_instr(.eq, leaf, bit, [x, cases[i].konst])
			m.add_instr(.br, leaf, 0, [hit, ssa.ValueID(cases[i].target), ssa.ValueID(next)])
			next = leaf
		}
		return next
	}
	mid := cases.len / 2
	node := m.add_block(fi, 'switch_split')
	left := build_switch_tree(mut m, fi, x, cases[..mid], default)
	right := build_switch_tree(mut m, fi, x, cases[mid..], default)
	below := m.add_instr(.lt, node, bit, [x, cases[mid].konst])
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
