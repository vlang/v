module optimize

import v.ssa

// order_blocks_rpo lays out each native function's blocks in reverse
// postorder, the order linear-scan allocators number positions in (LLVM and
// GCC place blocks the same way before allocation). Blocks then follow their
// predecessors, so a value's interval spans the code that uses it instead of
// whatever blocks the builder happened to create in between. Unreachable
// blocks keep their relative order at the end.
fn order_blocks_rpo(mut m ssa.Module) {
	if !m.target.uses_ssa_backend() {
		return
	}
	mut state := map[int]u8{}
	mut post := []int{}
	mut stack := []int{}
	mut next_succ := []int{}
	for fi in 0 .. m.funcs.len {
		blocks := m.funcs[fi].blocks
		if blocks.len < 3 {
			continue
		}
		state.clear()
		post.clear()
		stack.clear()
		next_succ.clear()
		stack << int(blocks[0])
		next_succ << 0
		state[int(blocks[0])] = 1
		for stack.len > 0 {
			top := stack.len - 1
			b := stack[top]
			succs := m.blocks[b].succs
			if next_succ[top] < succs.len {
				s := int(succs[next_succ[top]])
				next_succ[top]++
				if state[s] == 0 {
					state[s] = 1
					stack << s
					next_succ << 0
				}
				continue
			}
			post << b
			stack.delete_last()
			next_succ.delete_last()
		}
		mut order := []ssa.BlockID{cap: blocks.len}
		for i := post.len - 1; i >= 0; i-- {
			order << ssa.BlockID(post[i])
		}
		sink_loop_exits(m, mut order)
		for b in blocks {
			if state[int(b)] == 0 {
				order << b
			}
		}
		m.funcs[fi].blocks = order
	}
}

// sink_loop_exits makes every natural loop contiguous in a reverse postorder:
// blocks that leave a loop for good (an early return, an error path) move
// after the loop's last block. Values carried around the loop then no longer
// overlap the temporaries of those blocks, and the allocator does not spill a
// hot loop value to make room for cold code. LLVM's block placement keeps
// loops contiguous the same way.
fn sink_loop_exits(m &ssa.Module, mut order []ssa.BlockID) {
	if order.len < 4 {
		return
	}
	mut pos := map[int]int{}
	for i, b in order {
		pos[int(b)] = i
	}
	// In a reverse postorder, an edge to a block at or before its source is a
	// retreating edge; its target heads a loop.
	mut latches := map[int][]int{}
	for i, b in order {
		for s in m.blocks[int(b)].succs {
			if j := pos[int(s)] {
				if j <= i {
					latches[int(s)] << int(b)
				}
			}
		}
	}
	if latches.len == 0 {
		return
	}
	mut loops := [][]int{}
	for header, sources in latches {
		mut body := map[int]bool{}
		body[header] = true
		mut work := sources.clone()
		mut reducible := true
		for work.len > 0 {
			b := work.pop()
			if b in body {
				continue
			}
			p := pos[b] or { continue }
			if p < pos[header] {
				reducible = false
				break
			}
			body[b] = true
			for pred in m.blocks[b].preds {
				if int(pred) !in body {
					work << int(pred)
				}
			}
		}
		if !reducible {
			continue
		}
		mut members := []int{cap: body.len}
		for b, _ in body {
			members << b
		}
		loops << members
	}
	// Inner loops first: an outer loop then keeps each inner one contiguous.
	loops.sort(a.len < b.len)
	for members in loops {
		mut in_loop := map[int]bool{}
		mut first := order.len
		mut last := -1
		for b in members {
			in_loop[b] = true
			p := pos[b]
			if p < first {
				first = p
			}
			if p > last {
				last = p
			}
		}
		mut inside := []ssa.BlockID{}
		mut outside := []ssa.BlockID{}
		for i in first .. last + 1 {
			if int(order[i]) in in_loop {
				inside << order[i]
			} else {
				outside << order[i]
			}
		}
		if outside.len == 0 {
			continue
		}
		mut i := first
		for b in inside {
			order[i] = b
			pos[int(b)] = i
			i++
		}
		for b in outside {
			order[i] = b
			pos[int(b)] = i
			i++
		}
	}
}
