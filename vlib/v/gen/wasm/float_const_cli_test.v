module main

import os

fn test_float_constants_keep_their_type_with_and_without_main() ! {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping WebAssembly float constant execution')
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'wasm_float_const_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	source := 'const step32 = f32(0.05)
const whole32 = f32(2.5)
const step64 = f64(0.05)
const implicit = 0.05
const negative = -f32(0.05)
const chained = step32
const composed = step32 * f32(2.0)

pub fn mul_step32(x f32) f32 { return x * step32 }
pub fn mul_whole32(x f32) f32 { return x * whole32 }
pub fn mul_step64(x f64) f64 { return x * step64 }
pub fn mul_implicit(x f64) f64 { return x * implicit }
pub fn mul_negative(x f32) f32 { return x * negative }
pub fn mul_chained(x f32) f32 { return x * chained }
pub fn mul_composed(x f32) f32 { return x * composed }
'
	runner := os.join_path(dir, 'check.mjs')
	os.write_file(runner, "import assert from 'node:assert/strict';
import { readFileSync } from 'node:fs';
for (const path of process.argv.slice(2)) {
  let instance;
  const output = [];
  const wasi = { wasi_snapshot_preview1: {
    fd_write(fd, iovs, count, written) {
      const memory = instance.exports.memory.buffer;
      const view = new DataView(memory);
      let total = 0;
      for (let i = 0; i < count; i++) {
        const ptr = view.getUint32(iovs + i * 8, true);
        const len = view.getUint32(iovs + i * 8 + 4, true);
        output.push(Buffer.from(new Uint8Array(memory, ptr, len)));
        total += len;
      }
      view.setUint32(written, total, true);
      return 0;
    },
    proc_exit(code) { assert.equal(code, 0); }
  }};
  ({ instance } = await WebAssembly.instantiate(readFileSync(path), wasi));
  const e = instance.exports;
  assert.equal(e.mul_step32(10), 0.5, path);
  assert.equal(e.mul_whole32(1000), 2500, path);
  assert.equal(e.mul_step64(10), 0.5, path);
  assert.equal(e.mul_implicit(10), 0.5, path);
  assert.equal(e.mul_negative(10), -0.5, path);
  assert.equal(e.mul_chained(10), 0.5, path);
  assert.equal(e.mul_composed(10), 1, path);
  if (e._start) {
    e._start();
  }
  const expected = path.includes('constant_true_') ? '500\\n' : '';
  assert.equal(Buffer.concat(output).toString(), expected, path);
}
")!
	mut paths := []string{}
	for has_main in [false, true] {
		path := os.join_path(dir, 'constant_${has_main}.v')
		main_source := if has_main {
			'\nfn main() { println(i64(mul_step32(10.0) * f32(1000.0))) }\n'
		} else {
			''
		}
		os.write_file(path, source + main_source)!
		for production in [false, true] {
			wasm := os.join_path(dir, 'constant_${has_main}_${production}.wasm')
			mut args := [@VEXE, '-nocache', '-b', 'wasm']
			if production {
				args << '-prod'
			}
			args << ['-o', wasm, path]
			result := os.exec(args)
			assert result.exit_code == 0, result.output
			paths << wasm
		}
	}
	result := os.exec([node, runner, ...paths])
	assert result.exit_code == 0, result.output
}
