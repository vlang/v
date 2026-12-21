import os

const asm_program = 'fn main() {
	mut value := int(0)
	asm amd64 {
		mov value, [rip + word_sequence]
		; =r (value)
	}
	println(value)
}
asm amd64 {
	.global word_sequence
	word_sequence:
	.long 0x480f3527
}
'

// compile_checked_asm writes asm_program and compiles it to C with the given
// flags, so the test does not need an assembler for the inline asm.
fn compile_checked_asm(flags []string, tag string) !os.Result {
	root := os.join_path(os.vtmp_dir(), 'checked_asm_${tag}_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, asm_program)!
	output := os.join_path(root, 'main.c')
	mut args := [@VEXE, '-checked-unsafe', '-gc', 'none', '-o', output]
	args << flags
	args << source
	return os.exec(args)
}

fn test_inline_asm_is_rejected_under_checked_unsafe() {
	res := compile_checked_asm([], 'reject')!
	assert res.exit_code != 0, res.output
	assert res.output.contains('inline assembly is not allowed with -checked-unsafe'), res.output
}

fn test_inline_asm_can_be_allowed_explicitly() {
	res := compile_checked_asm(['-d', 'checked_unsafe_allow_asm'], 'allow')!
	assert res.exit_code == 0, res.output
}
