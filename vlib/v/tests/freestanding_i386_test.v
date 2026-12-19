import os

const vexe = @VEXE

// i386 freestanding brings its own process entry, ELF32 TLS image and
// single-threaded sync shim. Generate C only, so the check runs on every host.
fn test_i386_freestanding_generates_its_own_runtime() {
	dir := os.join_path(os.vtmp_dir(), 'i386_freestanding_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(1)\n}\n')!
	out := os.join_path(dir, 'main.c')
	res := os.exec([vexe, '-nocache', '-os', 'linux', '-arch', 'i386', '-freestanding', '-o',
		out, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	assert code.contains('globl _start'), code
	assert code.contains('call v_bare_tls_init'), code
}

// A custom bare implementation owns its entry point: the C backend must not
// emit a second `_start` beside it.
fn test_i386_custom_bare_startup_is_not_duplicated() {
	dir := os.join_path(os.vtmp_dir(), 'i386_custom_startup_${os.getpid()}')
	os.mkdir_all(dir)!
	defer {
		os.rmdir_all(dir) or {}
	}
	source := os.join_path(dir, 'main.v')
	os.write_file(source, 'fn main() {}\n')!
	out := os.join_path(dir, 'main.c')
	res := os.exec([vexe, '-nocache', '-os', 'linux', '-arch', 'i386', '-freestanding', '-d',
		'v_bare_no_startup', '-o', out, source])
	assert res.exit_code == 0, res.output
	code := os.read_file(out)!
	assert !code.contains('globl _start'), code
}
