module wasm

import os
import v.cmdexec

const sqrt_source = 'import math

pub fn sum_roots(n int) f64 {
	mut s := 0.0
	for i in 0 .. n {
		s += math.sqrt(f64(i))
	}
	return s
}
'

const sqrt_runner = "import { readFileSync } from 'node:fs';\nconst { instance } = await WebAssembly.instantiate(readFileSync(process.argv[2]), {});\nconst t0 = performance.now();\nconst r = instance.exports.sum_roots(1e7);\nconst ms = performance.now() - t0;\nif (Math.abs(r - 21081849486.439312) > 100) process.exit(2);\nif (ms > 500) process.exit(3);\nconsole.log('ok');\n"

fn test_wasm_math_sqrt_uses_native_instruction() {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> skipping: node is required to run a wasm module')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'wasm_sqrt_intrinsic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'roots.v')
	os.write_file(source, sqrt_source)!
	wasm_file := os.join_path(root, 'roots.wasm')
	build := cmdexec.run(@VEXE, ['-b', 'wasm', '-prod', '-o', wasm_file, source])
	assert build.exit_code == 0, build.output
	runner := os.join_path(root, 'check.mjs')
	os.write_file(runner, sqrt_runner)!
	res := os.exec([node, runner, wasm_file])
	assert res.exit_code == 0, res.output
	assert res.output.contains('ok')
}
