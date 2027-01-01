import os

const checked_unsafe_c_warning_source = 'fn main() {\n\tprintln(1)\n}\n'

const checked_unsafe_c_asm_source = 'fn main() {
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

// checked_unsafe_c_generate compiles source to C only, so neither the C compiler
// nor an assembler is needed to exercise the driver's -checked-unsafe warning.
fn checked_unsafe_c_generate(flags []string, source string, tag string) !os.Result {
	root := os.join_path(os.vtmp_dir(), 'checked_unsafe_c_${tag}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	os.write_file(src, source)!
	out := os.join_path(root, 'main.c')
	mut args := [@VEXE, '-nocache', '-checked-unsafe', '-o', out]
	args << flags
	args << src
	return os.exec(args)
}

fn test_c_checked_unsafe_warns_when_allocator_is_disabled() {
	for flags in [[]string{}, ['-gc', 'boehm'], ['-prealloc']] {
		res := checked_unsafe_c_generate(flags, checked_unsafe_c_warning_source, 'warn')!
		assert res.exit_code == 0, res.output
		assert res.output.contains('warning: -checked-unsafe on the C backend keeps index bounds checks only'), res.output
	}
}

fn test_c_checked_unsafe_is_silent_with_gc_none() {
	res := checked_unsafe_c_generate(['-gc', 'none'], checked_unsafe_c_warning_source, 'silent')!
	assert res.exit_code == 0, res.output
	assert !res.output.contains('index bounds checks only'), res.output
}

fn test_c_checked_unsafe_allows_inline_asm() {
	res := checked_unsafe_c_generate(['-gc', 'none', '-os', 'linux', '-arch', 'amd64'],
		checked_unsafe_c_asm_source, 'asm')!
	assert res.exit_code == 0, res.output
	assert !res.output.contains('index bounds checks only'), res.output
}
