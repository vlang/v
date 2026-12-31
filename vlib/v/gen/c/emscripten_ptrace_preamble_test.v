import os
import v.cmdexec

// Emscripten's sysroot has no sys/ptrace.h, so the POSIX preamble must not
// include it when the generated C is compiled for wasm32_emscripten.
fn test_emscripten_preamble_guards_ptrace_include() {
	root := os.join_path(os.vtmp_dir(), 'cgen_emscripten_ptrace_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'probe.v')
	os.write_file(source, 'import math

fn main() {
	println(int(math.sqrt(16.0)))
}
') or {
		panic(err)
	}
	c_file := os.join_path(root, 'probe.c')
	res := cmdexec.run(@VEXE, ['-os', 'wasm32_emscripten', '-o', c_file, source])
	assert res.exit_code == 0, res.output
	c_code := os.read_file(c_file) or { panic(err) }
	assert c_code.contains('#if !defined(__sun) && !defined(__EMSCRIPTEN__) && !defined(__wasi__)\n#include <sys/ptrace.h>\n')
}
