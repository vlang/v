import os

// disassembled_functions returns the instructions of each function in the output of
// `objdump -d --no-show-raw-insn`, by function name. An instruction is the text after the
// address: the mnemonic and its operands.
fn disassembled_functions(listing string) map[string][]string {
	mut functions := map[string][]string{}
	mut name := ''
	for line in listing.split_into_lines() {
		if line.ends_with('>:') && line.contains(' <') {
			name = line.all_after(' <').all_before('>:')
			functions[name] = []string{}
		} else if name != '' && listed_instruction(line) != '' {
			functions[name] << listed_instruction(line)
		}
	}
	return functions
}

// listed_instruction returns the instruction on one line of the listing: the text after the
// address and its colon, or an empty string when the line holds no instruction.
fn listed_instruction(line string) string {
	address := line.all_before(':').trim_space()
	if !line.contains(':') || address == '' || !address.bytes().all(it.is_hex_digit()) {
		return ''
	}
	return line.all_after_first(':').trim_space()
}

// mnemonic_of returns the first word of an instruction: the text before its first space or tab.
fn mnemonic_of(instruction string) string {
	return instruction.all_before(' ').all_before('\t')
}

// is_conditional_jump reports whether the mnemonic of the instruction starts with `j` and is
// neither `jmp` nor `jmpq`.
fn is_conditional_jump(instruction string) bool {
	mnemonic := mnemonic_of(instruction)
	return mnemonic.starts_with('j') && mnemonic !in ['jmp', 'jmpq']
}

// run_compiler starts the compiler under test with `args`, after removing VFLAGS, CFLAGS and
// LDFLAGS from the environment.
fn run_compiler(args []string) os.Result {
	os.unsetenv('VFLAGS')
	os.unsetenv('CFLAGS')
	os.unsetenv('LDFLAGS')
	mut cmd := [@VEXE]
	cmd << args
	return os.exec(cmd)
}

// test_run_compiler_hides_the_callers_flags sets the three variables, runs a program through
// run_compiler, and checks that the program prints all three as empty.
fn test_run_compiler_hides_the_callers_flags() ! {
	src := os.join_path(os.vtmp_dir(), 'run_compiler_flags_${os.getpid()}.v')
	os.write_file(src, "import os\n\nprintln('[' + os.getenv('VFLAGS') + '|' + os.getenv('CFLAGS') + '|' + os.getenv('LDFLAGS') + ']')\n")!
	defer {
		os.rm(src) or {}
	}
	os.setenv('VFLAGS', '-d set_by_the_test', true)
	os.setenv('CFLAGS', '-DSET_BY_THE_TEST', true)
	os.setenv('LDFLAGS', '-L/set_by_the_test', true)
	res := run_compiler(['run', src])
	assert res.exit_code == 0, res.output
	assert res.output.trim_space() == '[||]'
}

// test_the_listing_reader_finds_conditional_jumps runs disassembled_functions,
// is_conditional_jump, listed_instruction and mnemonic_of on listings written here and compares
// what each returns.
fn test_the_listing_reader_finds_conditional_jumps() {
	listing := [
		'0000000000001130 <secret_pick>:',
		'    1130:\tpush   %rbx',
		'    1131:\tcall   1100 <subtle__value_barrier>',
		'    1136:\ttest   %eax,%eax',
		'    1138:\tjne    1140 <secret_pick+0x10>',
		'    113a:\tjmp    1150 <secret_pick+0x20>',
		'',
		'0000000000001160 <other>:',
		'    1160:\tret',
	].join('\n')
	functions := disassembled_functions(listing)
	assert functions.keys() == ['secret_pick', 'other']
	assert functions['secret_pick'] == ['push   %rbx', 'call   1100 <subtle__value_barrier>',
		'test   %eax,%eax', 'jne    1140 <secret_pick+0x10>', 'jmp    1150 <secret_pick+0x20>']
	assert functions['other'] == ['ret']
	assert functions['secret_pick'].filter(is_conditional_jump(it)) == [
		'jne    1140 <secret_pick+0x10>',
	]
	for jump in ['je 10', 'jb 10', 'js 10', 'jrcxz 10'] {
		assert is_conditional_jump(jump), jump
	}
	for other in ['jmp 10', 'jmpq *%rax', 'ret', 'cmovne %eax,%ebx', 'call 10 <jump_table>'] {
		assert !is_conditional_jump(other), other
	}
	// listed_instruction and mnemonic_of, on lines that are and are not instructions, with a
	// space or a tab after the mnemonic.
	assert listed_instruction('    1130:\tmov    %fs:0x28,%rax') == 'mov    %fs:0x28,%rax'
	assert listed_instruction('       5:      \ttestl\t%eax, %eax') == 'testl\t%eax, %eax'
	for line in ['', 'abc', ':\tpush', 'note: push', '\t...', '0000000000001130 <f>:'] {
		assert listed_instruction(line) == '', line
	}
	assert mnemonic_of('jne    1140 <f+0x10>') == 'jne'
	assert mnemonic_of('jne\t0x10 <f+0x10>') == 'jne'
	assert mnemonic_of('ret') == 'ret'
	llvm := [
		'0000000000000000 <secret_pick>:',
		'       0:      \tcallq\t0x5 <subtle__value_barrier>',
		'       5:      \ttestl\t%eax, %eax',
		'       7:      \tjne\t0x10 <secret_pick+0x10>',
		'       9:      \tjmp\t0x20 <secret_pick+0x20>',
	].join('\n')
	llvm_functions := disassembled_functions(llvm)
	assert llvm_functions['secret_pick'] == ['callq\t0x5 <subtle__value_barrier>', 'testl\t%eax, %eax',
		'jne\t0x10 <secret_pick+0x10>', 'jmp\t0x20 <secret_pick+0x20>']
	assert llvm_functions['secret_pick'].filter(is_conditional_jump(it)) == [
		'jne\t0x10 <secret_pick+0x10>',
	]
}

// test_selections_hold_no_conditional_jump builds the fixture with `-prod` and reads its machine
// code: each of its four wrappers holds an instruction that names the barrier, and none for
// which is_conditional_jump is true. The test does its work on Linux for amd64 when objdump is
// installed, for each of GCC and Clang that is installed; elsewhere it checks nothing.
fn test_selections_hold_no_conditional_jump() {
	$if !linux || !amd64 {
		println('skipped: the machine code is read on Linux for amd64 only')
		return
	}
	if !os.exists_in_system_path('objdump') {
		println('skipped: no objdump')
		return
	}
	src := os.join_path(@DIR, 'testdata', 'machine_code.vv')
	for cc in ['gcc', 'clang'] {
		if !os.exists_in_system_path(cc) {
			println('skipped: no ${cc}')
			continue
		}
		exe := os.join_path(os.vtmp_dir(), 'subtle_machine_code_${cc}_${os.getpid()}')
		built := run_compiler(['-prod', '-cc', cc, '-o', exe, src])
		assert built.exit_code == 0, built.output
		listing := os.exec(['objdump', '-d', '--no-show-raw-insn', exe])
		os.rm(exe) or {}
		assert listing.exit_code == 0, listing.output
		functions := disassembled_functions(listing.output)
		for wrapper in ['secret_pick', 'secret_pick_eq', 'secret_pick_leq', 'secret_pick_byte_eq'] {
			instructions := functions[wrapper] or {
				assert false, '${cc}: no function ${wrapper} in the program'
				return
			}
			assert instructions.any(it.contains('subtle__value_barrier')), '${cc}: ${wrapper} does not reach the barrier:\n${instructions.join('\n')}'
			jumps := instructions.filter(is_conditional_jump(it))
			assert jumps.len == 0, '${cc}: ${wrapper} jumps on a condition:\n${instructions.join('\n')}'
		}
	}
}
