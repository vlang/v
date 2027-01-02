module arm64

import v.ssa

fn test_conditional_branches_use_direct_forward_and_backward_offsets() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	bit := m.type_store.get_int(1)
	f := m.new_function('branches', word)
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	zero := m.get_or_add_const(word, '0')
	one := m.get_or_add_const(word, '1')
	equal := m.add_instr(.eq, entry, bit, [zero, one])
	m.add_instr(.br, entry, ssa.TypeID(0), [equal, ssa.ValueID(done), ssa.ValueID(body)])
	m.add_instr(.br, body, ssa.TypeID(0), [one, ssa.ValueID(entry), ssa.ValueID(done)])
	m.add_instr(.ret, done, ssa.TypeID(0), [zero])
	mut g := Gen.new(m)
	g.gen_func(f)
	start := g.block_offset(entry)? / 4
	middle := g.block_offset(body)? / 4
	end := g.block_offset(done)? / 4
	assert g.text_words[middle - 1] == asm_b_cond(cond_eq, i32(end - middle + 1))
	assert g.text_words[end - 1] == asm_cbnz(Reg(8), i32(start - end + 1))
}

fn test_long_conditional_branch_rebuilds_call_relocation() {
	mut m := ssa.Module.new()
	word := m.type_store.get_int(64)
	f := m.new_function('far', word)
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	one := m.get_or_add_const(word, '1')
	// The false successor falls through, so the true edge must span the padded body.
	m.add_instr(.br, entry, ssa.TypeID(0), [one, ssa.ValueID(done), ssa.ValueID(body)])
	ptr := m.type_store.get_ptr(word)
	callee := m.new_function('external', ptr)
	ref := m.add_value(.func_ref, ptr, 'external', callee)
	dest := m.add_instr(.call, body, ptr, [ref])
	// Pad the body past the forward limit without building a huge SSA module.
	pad := m.add_instr(.store, body, ssa.TypeID(0), [one, dest])
	m.blocks[body].instrs << []ssa.ValueID{len: 1 << 18, init: pad}
	m.add_instr(.jmp, body, ssa.TypeID(0), [ssa.ValueID(done)])
	m.add_instr(.ret, done, ssa.TypeID(0), [one])
	mut g := Gen.new(m)
	g.gen_func(f)
	middle := g.block_offset(body)? / 4
	end := g.block_offset(done)? / 4
	assert end - middle >= 1 << 18
	assert g.text_words[middle - 2] == asm_cbz(Reg(8), 2)
	assert g.text_words[middle - 1] == asm_b(i32(end - middle + 1))
	assert g.macho.relocs.len == 1
	assert g.macho.relocs[0].addr == middle * 4
}

fn test_integer_zero_comparison_fuses_into_conditional_branch() {
	for op in [ssa.OpCode.eq, .ne] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		f := m.new_function('test_zero', word)
		entry := m.add_block(f, 'entry')
		body := m.add_block(f, 'body')
		done := m.add_block(f, 'done')
		arg := m.add_value(.argument, word, 'arg', 0)
		m.func_add_param(f, arg)
		zero := m.get_or_add_const(word, '0')
		check := m.add_instr(op, entry, bit, [arg, zero])
		m.add_instr(.br, entry, ssa.TypeID(0), [check, ssa.ValueID(done), ssa.ValueID(body)])
		one := m.get_or_add_const(word, '1')
		m.add_instr(.ret, body, ssa.TypeID(0), [one])
		m.add_instr(.ret, done, ssa.TypeID(0), [zero])
		mut g := Gen.new(m)
		g.gen_func(f)
		start := g.block_offset(entry)? / 4
		end := g.block_offset(done)? / 4
		assert g.block_offset(body)? / 4 == start + 1
		offset := i32(end - start)
		assert g.text_words[start] == if op == .eq {
			asm_cbz(Reg(0), offset)
		} else {
			asm_cbnz(Reg(0), offset)
		}
	}
}

fn test_immediate_bool_call_branch_tests_w0() {
	mut m := ssa.Module.new()
	bit := m.type_store.get_int(1)
	callee := m.new_function('predicate', bit)
	m.funcs[callee].is_c_extern = true
	target := m.add_value(.func_ref, bit, 'predicate', callee)
	f := m.new_function('check', ssa.TypeID(0))
	entry := m.add_block(f, 'entry')
	body := m.add_block(f, 'body')
	done := m.add_block(f, 'done')
	check := m.add_instr(.call, entry, bit, [target])
	m.add_instr(.br, entry, ssa.TypeID(0), [check, ssa.ValueID(done), ssa.ValueID(body)])
	m.add_instr(.ret, body, ssa.TypeID(0), [])
	m.add_instr(.ret, done, ssa.TypeID(0), [])
	mut g := Gen.new(m)
	g.gen_func(f)
	start := g.block_offset(entry)? / 4
	end := g.block_offset(done)? / 4
	assert g.block_offset(body)? / 4 == start + 2
	assert g.text_words[start + 1] == u32(0x35000000) | (u32(end - start - 1) << 5)
}

fn test_shifted_mask_branch_tests_original_bit() {
	for op in [ssa.OpCode.eq, .ne] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		f := m.new_function('test_shifted_mask', word)
		entry := m.add_block(f, 'entry')
		body := m.add_block(f, 'body')
		done := m.add_block(f, 'done')
		arg := m.add_value(.argument, word, 'arg', 0)
		m.func_add_param(f, arg)
		zero := m.get_or_add_const(word, '0')
		one := m.get_or_add_const(word, '1')
		five := m.get_or_add_const(word, '5')
		shift := m.add_instr(.lshr, entry, word, [arg, five])
		masked := m.add_instr(.and_, entry, word, [shift, one])
		check := m.add_instr(op, entry, bit, [masked, zero])
		m.add_instr(.br, entry, ssa.TypeID(0), [check, ssa.ValueID(body), ssa.ValueID(done)])
		m.add_instr(.ret, body, ssa.TypeID(0), [one])
		m.add_instr(.ret, done, ssa.TypeID(0), [zero])
		mut g := Gen.new(m)
		g.gen_func(f)
		start := g.block_offset(entry)? / 4
		end := g.block_offset(body)? / 4
		assert g.block_offset(done)? / 4 == start + 1
		assert g.text_words[start] == asm_test_bit(Reg(0), 5, op == .ne, i32(end - start))
	}
}

fn test_far_bit_test_keeps_ordinary_branches_direct() {
	for sign in [false, true] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		f := m.new_function('far_bit', word)
		entry := m.add_block(f, 'entry')
		body := m.add_block(f, 'body')
		tail := m.add_block(f, 'tail')
		done := m.add_block(f, 'done')
		arg := m.add_value(.argument, word, 'arg', 0)
		dst := m.add_value(.argument, m.type_store.get_ptr(word), 'dst', 1)
		m.func_add_param(f, arg)
		m.func_add_param(f, dst)
		zero := m.get_or_add_const(word, '0')
		one := m.get_or_add_const(word, '1')
		check := if sign {
			m.add_instr(.lt, entry, bit, [arg, zero])
		} else {
			masked := m.add_instr(.and_, entry, word, [arg, one])
			m.add_instr(.ne, entry, bit, [masked, zero])
		}
		m.add_instr(.br, entry, ssa.TypeID(0), [check, ssa.ValueID(done), ssa.ValueID(body)])
		// The first edge exceeds imm14 but both edges fit imm19.
		pad := m.add_instr(.store, body, ssa.TypeID(0), [zero, dst])
		m.blocks[body].instrs << []ssa.ValueID{len: 8192, init: pad}
		m.add_instr(.br, body, ssa.TypeID(0), [one, ssa.ValueID(done), ssa.ValueID(tail)])
		m.add_instr(.ret, tail, ssa.TypeID(0), [zero])
		m.add_instr(.ret, done, ssa.TypeID(0), [one])
		mut g := Gen.new(m)
		g.gen_func(f)
		middle := g.block_offset(body)? / 4
		near := g.block_offset(tail)? / 4
		end := g.block_offset(done)? / 4
		assert end - middle >= 8192
		cond := if sign { cond_lt } else { cond_ne }
		assert g.text_words[middle - 1] == asm_b_cond(cond, i32(end - middle + 1))
		assert g.text_words[near - 1] == asm_cbnz(Reg(8), i32(end - near + 1))
	}
}

fn test_constant_phi_copy_can_skip_a_join_test() {
	for op in [ssa.OpCode.eq, .ne, .lt, .ge, .br] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		f := m.new_function('test_constant_phi', word)
		entry := m.add_block(f, 'entry')
		dynamic := m.add_block(f, 'dynamic')
		known := m.add_block(f, 'known')
		join := m.add_block(f, 'join')
		yes := m.add_block(f, 'yes')
		no := m.add_block(f, 'no')
		arg := m.add_value(.argument, word, 'arg', 0)
		m.func_add_param(f, arg)
		zero := m.get_or_add_const(word, '0')
		fallback := m.get_or_add_const(word, if op in [.lt, .ge] { '-1' } else { '0' })
		phi := m.add_value(.phi_result, word, 'value', -1)
		m.add_instr(.br, entry, ssa.TypeID(0), [arg, ssa.ValueID(known), ssa.ValueID(dynamic)])
		m.add_instr(.assign, dynamic, word, [phi, arg])
		m.add_instr(.jmp, dynamic, ssa.TypeID(0), [ssa.ValueID(join)])
		m.add_instr(.assign, known, word, [phi, fallback])
		m.add_instr(.jmp, known, ssa.TypeID(0), [ssa.ValueID(join)])
		test := if op == .br { phi } else { m.add_instr(op, join, bit, [phi, zero]) }
		m.add_instr(.br, join, ssa.TypeID(0), [test, ssa.ValueID(yes), ssa.ValueID(no)])
		m.add_instr(.ret, yes, ssa.TypeID(0), [phi])
		m.add_instr(.ret, no, ssa.TypeID(0), [zero])
		mut g := Gen.new(m)
		g.gen_func(f)
		assert g.constant_phi_target(dynamic, join) == none
		target := if op in [.eq, .lt] { yes } else { no }
		assert g.constant_phi_target(known, join)? == target
		// Verify the emitted edge as well as the decision. Force a non-fallthrough jump.
		g.fallthrough_block = -1
		g.gen_block_body(known)
		assert g.pending_jmps.last().block_id == target
		if op == .br { continue }
		// A comparison with a materialized result must still execute.
		g.regalloc_assign_home(test, 14, 0)
		assert g.constant_phi_target(known, join) == none
	}
}

fn test_pivot_comparison_flags_only_reach_a_matching_fallthrough() {
	for kind in ['signed', 'unsigned', 'different_pivot', 'different_input', 'shared', 'join',
		'zero'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		f := m.new_function('dispatch', word)
		x := m.add_value(.argument, word, 'x', 0)
		m.func_add_param(f, x)
		y := m.add_value(.argument, word, 'y', 1)
		m.func_add_param(f, y)
		entry := m.add_block(f, 'split')
		left := m.add_block(f, 'left')
		leaf := m.add_block(f, 'leaf')
		hit := m.add_block(f, 'hit')
		miss := m.add_block(f, 'miss')
		zero := m.get_or_add_const(word, '0')
		one := m.get_or_add_const(word, '1')
		pivot := if kind == 'zero' { zero } else { m.get_or_add_const(word, '17') }
		op := if kind == 'unsigned' { ssa.OpCode.ult } else { ssa.OpCode.lt }
		below := m.add_instr(op, entry, bit, [x, pivot])
		m.add_instr(.br, entry, 0, [below, ssa.ValueID(left), ssa.ValueID(leaf)])
		if kind == 'join' {
			m.add_instr(.jmp, left, 0, [ssa.ValueID(leaf)])
		} else {
			m.add_instr(.ret, left, 0, [zero])
		}
		input := if kind == 'different_input' { y } else { x }
		key := if kind == 'different_pivot' { one } else { pivot }
		equal := m.add_instr(.eq, leaf, bit, [input, key])
		m.add_instr(.br, leaf, 0, [equal, ssa.ValueID(hit), ssa.ValueID(miss)])
		result := if kind == 'shared' { m.add_instr(.zext, hit, word, [equal]) } else { one }
		m.add_instr(.ret, hit, 0, [result])
		m.add_instr(.ret, miss, 0, [zero])
		mut g := Gen.new(m)
		g.gen_func(f)
		at := g.block_offset(leaf)? / 4
		target := g.block_offset(hit)? / 4
		if kind in ['signed', 'unsigned'] {
			assert g.text_words[at - 2] == asm_cmp_imm(Reg(0), 17)
			assert g.text_words[at] == asm_b_cond(cond_eq, i32(target - at))
		} else if kind == 'zero' {
			assert g.text_words[at] == asm_cbz(Reg(0), i32(target - at))
		} else {
			reg := if kind == 'different_input' { Reg(1) } else { Reg(0) }
			imm := if kind == 'different_pivot' { u32(1) } else { u32(17) }
			assert g.text_words[at] == asm_cmp_imm(reg, imm)
		}
	}
}

fn test_dense_match_dispatch_only_skips_private_comparisons() {
	for kind in ['dense', 'sparse', 'shared', 'different_miss', 'different_input', 'out_of_order',
		'phi_zero'] {
		mut m := ssa.Module.new()
		word := m.type_store.get_int(64)
		bit := m.type_store.get_int(1)
		f := m.new_function('dense', word)
		x := m.add_value(.argument, word, 'x', 0)
		y := m.add_value(.argument, word, 'y', 1)
		m.func_add_param(f, x)
		m.func_add_param(f, y)
		entry := m.add_block(f, 'entry')
		mut root := entry
		mut input := x
		if kind == 'phi_zero' {
			// A known -1 can branch straight to the lower half of the tree.
			dynamic := m.add_block(f, 'dynamic')
			known := m.add_block(f, 'known')
			root = m.add_block(f, 'join')
			input = m.add_value(.phi_result, word, 'value', -1)
			m.add_instr(.br, entry, 0, [y, ssa.ValueID(known), ssa.ValueID(dynamic)])
			m.add_instr(.assign, dynamic, word, [input, x])
			m.add_instr(.jmp, dynamic, 0, [ssa.ValueID(root)])
			m.add_instr(.assign, known, word, [input, m.get_or_add_const(word, '-1')])
			m.add_instr(.jmp, known, 0, [ssa.ValueID(root)])
		}
		left := m.add_block(f, 'switch_split')
		right := m.add_block(f, 'switch_split')
		miss := m.add_block(f, 'miss')
		mut tests := []ssa.BlockID{}
		mut hits := []ssa.BlockID{}
		mut keys := []ssa.ValueID{}
		for i, n in [-4, -3, -2, -1, 1, 2, 3, 4] {
			tests << m.add_block(f, 'switch_leaf')
			hits << m.add_block(f, 'hit')
			k := if kind == 'phi_zero' {
				i - 4
			} else if i == 7 && kind == 'sparse' {
				100
			} else if i == 7 && kind == 'out_of_order' {
				0
			} else {
				n
			}
			keys << m.get_or_add_const(word, k.str())
		}
		for i, split in [root, left, right] {
			pivot := keys[[4, 2, 6][i]]
			lo := [left, tests[0], tests[4]][i]
			hi := [right, tests[2], tests[6]][i]
			lt := m.add_instr(.lt, split, bit, [input, pivot])
			m.add_instr(.br, split, 0, [lt, ssa.ValueID(lo), ssa.ValueID(hi)])
		}
		for i, test in tests {
			value := if i == 7 && kind == 'different_input' { y } else { input }
			eq := m.add_instr(.eq, test, bit, [value, keys[i]])
			next := if i % 2 == 0 {
				tests[i + 1]
			} else if i == 7 && kind == 'different_miss' {
				hits[1]
			} else {
				miss
			}
			m.add_instr(.br, test, 0, [eq, ssa.ValueID(hits[i]), ssa.ValueID(next)])
			if i == 0 && kind == 'shared' {
				m.add_instr(.jmp, hits[i], 0, [ssa.ValueID(tests[7])])
			} else {
				m.add_instr(.ret, hits[i], 0, [keys[i]])
			}
		}
		m.add_instr(.ret, miss, 0, [m.get_or_add_const(word, '0')])
		mut g := Gen.new(m)
		g.gen_func(f)
		if kind != 'dense' {
			assert u32(0xd61f0120) !in g.text_words
			continue
		}
		start := g.block_offset(root)? / 4
		fallback := g.block_offset(miss)? / 4
		assert g.text_words[start] == asm_add_imm(8, 0, 4)
		assert g.text_words[start + 1] == asm_cmp_imm(8, 8)
		assert g.text_words[start + 2] == asm_b_cond(cond_hi, i32(fallback - start - 2))
		assert g.text_words[start + 3] == 0x10000069
		assert g.text_words[start + 4] == asm_add_reg_lsl(9, 9, 8, 2)
		assert g.text_words[start + 5] == 0xd61f0120
		for i in 0 .. 9 {
			target := if i == 4 {
				fallback
			} else {
				g.block_offset(hits[if i < 4 { i } else { i - 1 }])? / 4
			}
			at := start + 6 + i
			assert g.text_words[at] == asm_b(i32(target - at))
		}
	}
}
