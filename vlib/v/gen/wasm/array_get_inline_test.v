module wasm

import os
import v.cmdexec

const array_get_source = 'pub fn sum_i32(n int) i32 {
	mut a := []i32{len: n}
	for i in 0 .. n {
		a[i] = i
	}
	mut s := i32(0)
	for i in 0 .. n {
		s += a[i]
	}
	return s
}

pub fn sum_i64(n int) i64 {
	mut a := []i64{len: n}
	for i in 0 .. n {
		a[i] = i64(i) * 1000000000
	}
	mut s := i64(0)
	for i in 0 .. n {
		s += a[i]
	}
	return s
}
'

const array_get_runner = "import { readFileSync } from 'node:fs';\nconst { instance } = await WebAssembly.instantiate(readFileSync(process.argv[2]), {});\nconst n = 1000;\nconst want = (n * (n - 1)) / 2;\nif (instance.exports.sum_i32(n) !== want) process.exit(2);\nif (instance.exports.sum_i64(n) !== BigInt(want) * 1000000000n) process.exit(3);\nconsole.log('ok');\n"

fn test_wasm_array_get_inlining_keeps_element_types() {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> skipping: node is required to run a wasm module')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'wasm_array_get_inline_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'arr.v')
	os.write_file(source, array_get_source)!
	wasm_file := os.join_path(root, 'arr.wasm')
	build := cmdexec.run(@VEXE, ['-b', 'wasm', '-prod', '-o', wasm_file, source])
	assert build.exit_code == 0, build.output
	runner := os.join_path(root, 'check.mjs')
	os.write_file(runner, array_get_runner)!
	res := os.exec([node, runner, wasm_file])
	assert res.exit_code == 0, res.output
	assert res.output.contains('ok')
}
