import os

// i386 freestanding startup runs the full bare runtime, as amd64 and arm64 do,
// so a program that only prints a literal must not take the minimal
// literal-output path: that path drops runtime helpers that reached library
// bodies still call. Before the driver kept the full runtime for x86, the
// generated C called Array_u8__bytestr, array__slice and IError__str without
// defining them, and the C compiler rejected the program.
fn test_i386_freestanding_literal_program_keeps_runtime_helpers() {
	root := os.join_path(os.vtmp_dir(), 'v_freestanding_i386_helpers_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	src := os.join_path(root, 'main.v')
	os.write_file(src, "fn main() {\n\tprintln('hi')\n}\n") or { panic(err) }
	c_file := os.join_path(root, 'main.c')
	// The assertion inspects generated Linux C, even on a Windows MSVC runner.
	// Do not inherit `-cc msvc` from VFLAGS: MSVC rejects a Linux target before Cgen.
	res := os.exec([@VEXE, '-cc', 'gcc', '-gc', 'none', '-arch', 'i386', '-freestanding', '-os',
		'linux', '-o', c_file, src])
	assert res.exit_code == 0, res.output
	c_source := os.read_file(c_file) or { panic(err) }
	for definition in ['string Array_u8__bytestr(Array b) {', 'array array__slice(',
		'string IError__str(IError err) {'] {
		assert c_source.contains(definition), 'missing `${definition}` in the generated i386 freestanding C'
	}
}
