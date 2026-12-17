module optimize

import v.ssa

// order_blocks_rpo lays out each ARM64 function's blocks in reverse
// postorder, the order linear-scan allocators number positions in (LLVM and
// GCC place blocks the same way before allocation). Blocks then follow their
// predecessors, so a value's interval spans the code that uses it instead of
// whatever blocks the builder happened to create in between. Unreachable
// blocks keep their relative order at the end.
fn order_blocks_rpo(mut m ssa.Module) {
	if m.target.arch != 'arm64' {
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
		for b in blocks {
			if state[int(b)] == 0 {
				order << b
			}
		}
		m.funcs[fi].blocks = order
	}
}
