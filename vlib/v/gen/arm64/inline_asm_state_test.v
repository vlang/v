module arm64

import v.ssa

fn test_inline_asm_input_values_follow_io_order() {
	instr := ssa.Instruction{
		operands: [ssa.ValueID(11), ssa.ValueID(22)]
	}
	spec := ssa.InlineAsmSpec{
		arch: 'arm64'
		ios:  [
			ssa.InlineAsmIO{
				alias:      'out'
				constraint: '=r'
			},
			ssa.InlineAsmIO{
				alias:      'a'
				constraint: 'r'
			},
			ssa.InlineAsmIO{
				alias:      'b'
				constraint: 'r'
			},
		]
	}
	// Outputs are skipped: only inputs have operand values, in io order.
	assert arm64_asm_input_values(&instr, &spec) == [11, 22]
}

fn test_inline_asm_state_resolves_operands() {
	spec := ssa.InlineAsmSpec{
		arch: 'arm64'
		ios:  [
			ssa.InlineAsmIO{
				alias:      'out'
				constraint: '=r'
			},
			ssa.InlineAsmIO{
				alias:      'in'
				constraint: 'r'
			},
		]
	}
	mut st := ArmAsmState{
		val_regs: map[int]int{}
		homes:    map[int]int{}
		taken:    []bool{len: 32}
	}
	phys := st.resolve('x5', spec, [42])
	assert phys.kind == .phys
	assert phys.reg == 5
	imm := st.resolve('#7', spec, [42])
	assert imm.kind == .imm
	assert imm.imm == 7
	input := st.resolve('in', spec, [42])
	assert input.kind == .input
	assert input.val == 42
	output := st.resolve('out', spec, [42])
	assert output.kind == .output
	assert output.io == 0
}

fn test_inline_asm_state_hands_out_and_drops_registers() {
	mut g := Gen.new(ssa.Module.new())
	mut st := ArmAsmState{
		val_regs: map[int]int{}
		homes:    map[int]int{}
		taken:    []bool{len: 32}
	}
	// pick hands out the pool in order, never the same register twice.
	first := st.pick()
	second := st.pick()
	assert first == asm_arm64_pool[0]
	assert second == asm_arm64_pool[1]
	assert st.taken[first] && st.taken[second]
	// A value already cached in a register is read from there.
	st.val_regs[42] = asm_arm64_pool[2]
	cached := st.read_register(mut g, ArmAsmOperand{
		kind: .input
		val:  42
	})
	assert cached == asm_arm64_pool[2]
	// Writing an output reserves a register for it; a second write reuses it.
	output := ArmAsmOperand{
		kind: .output
		io:   0
	}
	home := st.write_register(mut g, output)
	assert home == asm_arm64_pool[2]
	assert st.write_register(mut g, output) == home
	// Writing a physical register forgets the copies it held.
	st.val_regs[7] = asm_arm64_pool[1]
	st.wrote(ArmAsmOperand{
		kind: .phys
		reg:  asm_arm64_pool[1]
	}, asm_arm64_pool[1])
	assert st.val_regs.keys().len == 1
	assert st.val_regs[42] == asm_arm64_pool[2]
}

fn test_inline_asm_lowering_handles_register_templates() {
	mut g := Gen.new(ssa.Module.new())
	spec := ssa.InlineAsmSpec{
		arch: 'arm64'
	}
	mut st := ArmAsmState{
		val_regs: map[int]int{}
		homes:    map[int]int{}
		taken:    []bool{len: 32}
	}
	g.lower_arm64_asm_line(mut st, 'add x1, x2, x3', spec, [])
	assert g.text_words == [u32(0x8B030041)] // add x1, x2, x3
	g.text_words.clear()
	g.lower_arm64_asm_line(mut st, 'mov x4, x5', spec, [])
	assert g.text_words == [asm_mov_reg(Reg(4), Reg(5))]
	g.text_words.clear()
	g.lower_arm64_asm_line(mut st, 'nop', spec, [])
	assert g.text_words == [asm_nop()]
	g.text_words.clear()
	g.lower_arm64_asm_line(mut st, 'svc #7', spec, [])
	assert g.text_words == [asm_svc(7)]
}
