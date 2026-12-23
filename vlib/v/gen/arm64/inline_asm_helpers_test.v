module arm64

fn test_inline_asm_template_parsing() {
	mnemonic, operands := arm64_asm_split_instruction('add x1, x2, x3')
	assert mnemonic == 'add'
	assert operands == 'x1, x2, x3'
	only_mnemonic, no_operands := arm64_asm_split_instruction('  nop  ')
	assert only_mnemonic == 'nop'
	assert no_operands == ''
	svc, imm := arm64_asm_split_instruction('svc #7')
	assert svc == 'svc'
	assert imm == '#7'
	assert arm64_asm_split_operands('x1, x2,x3') == ['x1', 'x2', 'x3']
	assert arm64_asm_split_operands('') == []
	assert arm64_asm_imm('#42') == 42
	assert arm64_asm_imm('-7') == -7
}

fn test_inline_asm_register_marking_marks_only_x_registers() {
	mut taken := []bool{len: 32}
	arm64_asm_mark_registers('add x1, x2, x3', mut taken)
	assert taken[1] && taken[2] && taken[3]
	assert !taken[0] && !taken[4]
	// xzr is not an x register, and x31 is not allocatable.
	mut special := []bool{len: 32}
	arm64_asm_mark_registers('mov xzr, x31', mut special)
	assert special.filter(it).len == 0
}

fn test_inline_asm_alu_word_dispatch() {
	// Each supported mnemonic maps to its encoder, checked with the
	// disassembler-verified x1, x2, x3 form.
	assert arm64_asm_alu_word('add', 1, 2, 3) == 0x8B030041
	assert arm64_asm_alu_word('adds', 1, 2, 3) == 0xAB030041
	assert arm64_asm_alu_word('adc', 1, 2, 3) == 0x9A030041
	assert arm64_asm_alu_word('sub', 1, 2, 3) == 0xCB030041
	assert arm64_asm_alu_word('subs', 1, 2, 3) == 0xEB030041
	assert arm64_asm_alu_word('sbc', 1, 2, 3) == 0xDA030041
	assert arm64_asm_alu_word('and', 1, 2, 3) == 0x8A030041
	assert arm64_asm_alu_word('orr', 1, 2, 3) == 0xAA030041
	assert arm64_asm_alu_word('eor', 1, 2, 3) == 0xCA030041
	assert arm64_asm_alu_word('mul', 1, 2, 3) == 0x9B037C41
	assert arm64_asm_alu_word('umulh', 1, 2, 3) == 0x9BC37C41
	assert arm64_asm_alu_word('udiv', 1, 2, 3) == 0x9AC30841
}
