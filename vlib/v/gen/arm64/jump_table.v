module arm64

import v.ssa

// Collect the comparison-only subtrees built by ssa.optimize.build_switch_tree.
// Register allocation has already seen all their edges. Skipping the tests
// must leave every live value in the same place at each destination.
struct JumpTable {
	input ssa.ValueID
mut:
	blocks  []int
	keys    []int
	targets []int
	miss    int = -1
}

fn (g &Gen) collect_switch(block int, low int, high int, depth int, mut table JumpTable) bool {
	// Only bypass unplaced blocks reached exclusively through this tree.
	if depth > 9 || g.ra_block_index[block - g.block_offset_base] != 1 {
		return false
	}
	ids := g.m.blocks[block].instrs
	if ids.len != 2 {
		return false
	}
	home := g.value_home_reg(ids[0])
	if home !in [flags_home_base + int(cond_lt), flags_home_base + int(cond_eq)] {
		return false
	}
	cmp := g.m.instrs[g.m.values[ids[0]].index]
	br := g.m.instrs[g.m.values[ids[1]].index]
	if br.op != .br || br.operands[0] != ids[0] || cmp.op !in [.lt, .eq]
		|| cmp.operands[0] != table.input {
		return false
	}
	rhs := g.m.values[cmp.operands[1]]
	if rhs.kind != .constant { return false }
	key := parse_arm64_int(rhs.name)
	if key < low || key >= high { return false }
	left := int(br.operands[1])
	right := int(br.operands[2])
	table.blocks << block
	if cmp.op == .lt {
		return g.collect_switch(left, low, int(key), depth + 1, mut table)
			&& g.collect_switch(right, int(key), high, depth + 1, mut table)
	}
	table.keys << int(key)
	table.targets << left
	if g.m.blocks[right].name == 'switch_leaf' {
		return g.collect_switch(right, int(key) + 1, high, depth + 1, mut table)
	}
	if table.miss < 0 { table.miss = right }
	return table.miss == right
}

// Replace a dense signed comparison tree with a checked, PC-relative
// dispatch. The entries are ordinary B instructions, so they need no data
// reads from text, new relocations or special handling for backward targets.
fn (mut g Gen) emit_jump_table(block int, start int) bool {
	ids := g.m.blocks[block].instrs
	cmp := g.m.instrs[g.m.values[ids[ids.len - 2]].index]
	br := g.m.instrs[g.m.values[ids.last()].index]
	if cmp.op != .lt || br.op != .br || br.operands[0] != ids[ids.len - 2]
		|| g.m.blocks[br.operands[1]].name != 'switch_split'
		|| g.m.blocks[br.operands[2]].name != 'switch_split' {
		return false
	}
	// A duplicated loop header must still emit its original test.
	if (g.block_offset(block) or { return false }) != start * 4 { return false }
	input := cmp.operands[0]
	rhs := g.m.values[cmp.operands[1]]
	if rhs.kind != .constant || g.m.type_store.types[g.m.values[input].typ].kind != .int_t {
		return false
	}
	pivot := parse_arm64_int(rhs.name)
	if pivot < -4095 || pivot > 4095 { return false }
	// constant_phi_target can bypass a sign test at a join and jump
	// directly to either child, even though SSA shows only one edge.
	if pivot == 0 && ids.len == 2 && g.m.values[input].kind == .phi_result {
		return false
	}
	mut table := JumpTable{ input: input }
	if !g.collect_switch(br.operands[1], -4095, int(pivot), 0, mut table)
		|| !g.collect_switch(br.operands[2], int(pivot), 4096, 0, mut table)
		|| table.keys.len < 8 {
		return false
	}
	// Keys are strictly increasing within the checked split intervals.
	first := table.keys[0]
	span := table.keys.last() - first + 1
	if span > 256 || span > table.keys.len * 2 { return false }
	for id in table.blocks {
		g.ra_block_index[id - g.block_offset_base] = -1
	}
	// Unsigned range check rejects inputs on both sides, including wraparound.
	mut index := Reg(g.load_val(input, 8))
	if first != 0 {
		g.emit32(if first > 0 {
			asm_sub_imm(8, index, u32(first))
		} else {
			asm_add_imm(8, index, u32(-first))
		})
		index = Reg(8)
	}
	g.emit32(asm_cmp_imm(index, u32(span - 1)))
	g.pending_jmps << PendingJmp{
		conditional: true
		text_pos:    g.text_offset()
		block_id:    table.miss
	}
	g.emit32(asm_b_cond(cond_hi, 0))
	g.emit32(0x10000069) // ADR X9, .+12
	g.emit32(asm_add_reg_lsl(9, 9, index, 2))
	g.emit32(0xd61f0120) // BR X9
	mut i := 0
	for key in first .. first + span {
		if key == table.keys[i] {
			g.emit_branch_to_block(table.targets[i])
			i++
		} else {
			g.emit_branch_to_block(table.miss)
		}
	}
	return true
}
