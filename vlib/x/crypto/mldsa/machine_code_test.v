module mldsa

import os

// instructions_of returns the instructions of every function whose name is `name`, or `name`
// followed by `.` and a suffix (`.isra.0`), in the output of
// `objdump -d --no-show-raw-insn`. An instruction is the text after the address.
fn instructions_of(listing string, name string) []string {
	mut instructions := []string{}
	mut inside := false
	for line in listing.split_into_lines() {
		if line.ends_with('>:') && line.contains(' <') {
			found := line.all_after(' <').all_before('>:')
			inside = found == name || found.starts_with('${name}.')
		} else if inside && listed_instruction(line) != '' {
			instructions << listed_instruction(line)
		}
	}
	return instructions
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

// jumps_on_barrier_result returns each run of three instructions in a row that is: one that
// names the value barrier; one that starts with `cmp` or `test` and names `%rax`, `%eax` or
// `%al`; and one whose mnemonic starts with `j` and is neither `jmp` nor `jmpq`.
fn jumps_on_barrier_result(instructions []string) []string {
	mut found := []string{}
	for i in 0 .. instructions.len - 2 {
		call, compare, jump := instructions[i], instructions[i + 1], instructions[i + 2]
		if !call.contains('subtle__value_barrier') {
			continue
		}
		compares := compare.starts_with('cmp') || compare.starts_with('test')
		result := compare.contains('%rax') || compare.contains('%eax') || compare.contains('%al')
		mnemonic := mnemonic_of(jump)
		if compares && result && mnemonic.starts_with('j') && mnemonic !in ['jmp', 'jmpq'] {
			found << '${call} ; ${compare} ; ${jump}'
		}
	}
	return found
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

// test_the_listing_reader_finds_a_jump_on_a_barrier_result runs instructions_of,
// jumps_on_barrier_result, listed_instruction and mnemonic_of on listings written here and
// compares what each returns.
fn test_the_listing_reader_finds_a_jump_on_a_barrier_result() {
	barrier := 'call   1100 <subtle__value_barrier>'
	listing := [
		'0000000000002000 <mldsa__sign_internal.isra.0>:',
		'    2000:\t${barrier}',
		'    2005:\ttest   %eax,%eax',
		'    2007:\tjne    2010 <x>',
		'    2009:\t${barrier}',
		'    200e:\tand    %eax,%ebx',
		'    2010:\t${barrier}',
		'    2015:\tcmp    %cl,%al',
		'    2017:\tjmp    2020 <x>',
		'',
		'0000000000002100 <mldsa__sign_internal_other>:',
		'    2100:\t${barrier}',
		'    2105:\ttest   %rax,%rax',
		'    2108:\tje     2110 <x>',
		'',
		'0000000000002200 <mldsa__sign_internal.cold>:',
		'    2200:\t${barrier}',
		'    2205:\tcmp    %rdx,%rax',
		'    2208:\tjb     2210 <x>',
	].join('\n')
	// The `.isra.0` and `.cold` parts are read, and not the function whose name only starts
	// the same.
	instructions := instructions_of(listing, 'mldsa__sign_internal')
	assert instructions.len == 11, instructions.join('\n')
	assert instructions_of(listing, 'mldsa__sign').len == 0
	assert jumps_on_barrier_result(instructions) == [
		'${barrier} ; test   %eax,%eax ; jne    2010 <x>',
		'${barrier} ; cmp    %rdx,%rax ; jb     2210 <x>',
	]
	// A compare of another register, and a compare after another call, are not counted.
	assert jumps_on_barrier_result([barrier, 'test   %ebx,%ebx', 'jne    2010 <x>']).len == 0
	assert jumps_on_barrier_result(['call   1100 <other>', 'test   %eax,%eax', 'jne    2010 <x>']).len == 0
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
		'0000000000000000 <mldsa__sign_internal>:',
		'       0:      \tcallq\t0x5 <subtle__value_barrier>',
		'       5:      \tcmpq\t$0x1, %rax',
		'       9:      \tjne\t0x10 <mldsa__sign_internal+0x10>',
		'       b:      \tcallq\t0x5 <subtle__value_barrier>',
		'      10:      \ttestl\t%eax, %eax',
		'      12:      \tjmp\t0x20 <mldsa__sign_internal+0x20>',
	].join('\n')
	llvm_instructions := instructions_of(llvm, 'mldsa__sign_internal')
	assert llvm_instructions.len == 6, llvm_instructions.join('\n')
	assert jumps_on_barrier_result(llvm_instructions).len == 1, llvm_instructions.join('\n')
}

// test_signing_does_not_jump_on_a_barrier_result builds a signing program with `-prod` and
// reads the machine code of `sign_internal`. It fails when no instruction there names the value
// barrier, or when jumps_on_barrier_result finds a run there. The test does its work on Linux
// for amd64 when objdump is installed, for each of GCC and Clang that is installed; elsewhere
// it checks nothing.
fn test_signing_does_not_jump_on_a_barrier_result() {
	$if !linux || !amd64 {
		println('skipped: the machine code is read on Linux for amd64 only')
		return
	}
	if !os.exists_in_system_path('objdump') {
		println('skipped: no objdump')
		return
	}
	src := os.join_path(@DIR, 'testdata', 'field_reduce_cgen.vv')
	for cc in ['gcc', 'clang'] {
		if !os.exists_in_system_path(cc) {
			println('skipped: no ${cc}')
			continue
		}
		exe := os.join_path(os.vtmp_dir(), 'mldsa_machine_code_${cc}_${os.getpid()}')
		built := run_compiler(['-prod', '-cc', cc, '-o', exe, src])
		assert built.exit_code == 0, built.output
		listing := os.exec(['objdump', '-d', '--no-show-raw-insn', exe])
		os.rm(exe) or {}
		assert listing.exit_code == 0, listing.output
		instructions := instructions_of(listing.output, 'mldsa__sign_internal')
		assert instructions.len > 0, '${cc}: no function mldsa__sign_internal in the program'
		assert instructions.any(it.contains('subtle__value_barrier')), '${cc}: sign_internal does not reach the barrier'
		jumps := jumps_on_barrier_result(instructions)
		assert jumps.len == 0, '${cc}: sign_internal jumps on a barrier result:\n${jumps.join('\n')}'
	}
}
