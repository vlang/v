// vlib/os/os.wasm.v holds the WASI stdin readers of the wasm backend. The C
// backend compiles `.wasm.v` files too, and `wasm32` is true for
// `-os wasm32_emscripten`, so those readers must stay out of the C output:
// a C build for Emscripten keeps the os.c.v readers.
import os

const vexe = @VEXE

const work_dir = os.join_path(os.vtmp_dir(), 'wasm32_emscripten_os_readers_${os.getpid()}')

const probe_source = 'import os

fn main() {
	println(os.get_raw_line())
	println(os.input("x: "))
	println(os.get_raw_stdin().len)
	os.flush()
}
'

fn test_emscripten_c_output_keeps_the_c_stdin_readers() {
	os.mkdir_all(work_dir) or { panic(err) }
	defer {
		os.rmdir_all(work_dir) or {}
	}
	source := os.join_path(work_dir, 'probe.v')
	c_file := os.join_path(work_dir, 'probe.c')
	os.write_file(source, probe_source) or { panic(err) }
	res := os.exec([vexe, '-os', 'wasm32_emscripten', '-o', c_file, source])
	assert res.exit_code == 0, res.output
	c_code := os.read_file(c_file) or { panic(err) }
	assert c_code.contains('os__get_raw_line(')
	assert !c_code.contains('os__wasm_read')
	assert !c_code.contains('unknown__')
	assert !c_code.contains('WASM')
	// On Windows only Emscripten provides the target's POSIX headers.
	compiler := if os.user_os() == 'windows' { 'emcc' } else { 'clang' }
	clang := os.find_abs_path_of_executable(compiler) or { return }
	check := os.exec([clang, '-fsyntax-only', '-w', c_file])
	assert check.exit_code == 0, check.output
}
