module wasm

// gen_legacy_test.v exercises the module's other public entry point, Gen.gen():
// the direct flat-AST lowering that predates the SSA path. It is not what the
// driver calls today, but it is exported API, and nothing else in this
// directory runs it. Each case compiles a small program through Gen.gen(),
// writes the module, and executes it under node with a WASI host, asserting the
// exact bytes the program prints. A case is included only when the legacy path
// supports the construct, so the expected output also pins its semantics.
//
// The programs are lowered from the untransformed AST: transform.transform() is
// not run first. Constructs that rely on it, such as printing a bool as
// `true`/`false`, are not covered here; the cases print `int(flag)` instead.

import os
import v.parser
import v.pref
import v.types

fn legacy_compile(source string, name string, enable_globals bool) ![]u8 {
	dir := os.join_path(os.vtmp_dir(), 'wasm_legacy_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { return err }
	defer {
		os.rmdir_all(dir) or {}
	}
	path := os.join_path(dir, '${name}.v')
	os.write_file(path, source)!
	mut prefs := pref.new_preferences()
	prefs.enable_globals = enable_globals
	mut p := parser.Parser.new(prefs)
	mut a := p.parse_file(path)
	defer {
		a.free_parents()
	}
	if p.diagnostics.len > 0 {
		return error(p.diagnostics.str())
	}
	mut tc := types.TypeChecker.new(a)
	tc.enable_globals = enable_globals
	tc.collect(a)
	_ = tc.check_semantics_opt(false)
	if tc.errors.len > 0 {
		return error(tc.errors.str())
	}
	tc.annotate_types()
	mut metadata := Gen.new(a, &tc, map[string]bool{})
	metadata.gen()
	return metadata.mod.compile()
}

// legacy_run executes a module with `node` and returns what it wrote to fd 1.
fn legacy_run(node string, name string, bytes []u8) string {
	dir := os.join_path(os.vtmp_dir(), 'wasm_legacy_run_${name}_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer {
		os.rmdir_all(dir) or {}
	}
	wasm_path := os.join_path(dir, '${name}.wasm')
	os.write_file_array(wasm_path, bytes) or { panic(err) }
	runner := os.join_path(dir, 'check.mjs')
	os.write_file(runner, "import { readFileSync } from 'node:fs';
const bytes = readFileSync(process.argv[2]);
let instance;
const captured = [];
const wasi = { wasi_snapshot_preview1: {
  fd_write: (fd, iovs, count, written) => {
    const memory = instance.exports.memory.buffer;
    const view = new DataView(memory);
    let total = 0;
    for (let i = 0; i < count; i++) {
      const ptr = view.getUint32(iovs + i * 8, true);
      const len = view.getUint32(iovs + i * 8 + 4, true);
      captured.push(Buffer.from(new Uint8Array(memory, ptr, len)));
      total += len;
    }
    view.setUint32(written, total, true);
    return 0;
  },
  proc_exit: (code) => { throw new Error('exit ' + code); }
}};
({ instance } = await WebAssembly.instantiate(bytes, wasi));
try { instance.exports._start(); } catch (err) { if (!String(err).includes('exit 0')) throw err; }
process.stdout.write(Buffer.concat(captured).toString());
") or { panic(err) }
	res := os.exec([node, runner, wasm_path])
	assert res.exit_code == 0, res.output
	return res.output
}

struct LegacyCase {
	name           string
	src            string
	want           string
	enable_globals bool
}

fn test_gen_legacy_path_executes_small_programs() {
	node := os.find_abs_path_of_executable('node') or {
		eprintln('> node unavailable; skipping legacy execution')
		return
	}
	cases := [
		LegacyCase{
			name: 'no_output'
			src:  'fn main() {}\n'
			want: ''
		},
		LegacyCase{
			name: 'arith'
			src:  'fn main() {\n\tprintln(40 + 2)\n}\n'
			want: '42\n'
		},
		LegacyCase{
			name: 'call'
			src:  'fn add(a int, b int) int {\n\treturn a + b\n}\n\nfn main() {\n\tprintln(add(2, 3))\n}\n'
			want: '5\n'
		},
		LegacyCase{
			name: 'if_chain'
			src:  'fn sign(n int) int {\n\tif n < 0 {\n\t\treturn -1\n\t} else if n > 0 {\n' +
				'\t\treturn 1\n\t}\n\treturn 0\n}\n\nfn main() {\n\tprintln(sign(-5))\n' +
				'\tprintln(sign(0))\n\tprintln(sign(7))\n}\n'
			want: '-1\n0\n1\n'
		},
		LegacyCase{
			name: 'loop_branch'
			src:  'fn main() {\n\tmut total := 0\n\tfor i := 0; i < 10; i++ {\n' +
				'\t\tif i % 2 == 0 {\n\t\t\tcontinue\n\t\t}\n\t\tif i > 7 {\n\t\t\tbreak\n\t\t}\n' +
				'\t\ttotal += i\n\t}\n\tprintln(total)\n}\n'
			want: '16\n'
		},
		LegacyCase{
			name: 'multi_assign'
			src:  'fn main() {\n\tmut a := 3\n\tmut b := 4\n\ta, b = b, a\n\tprintln(a * 10 + b)\n}\n'
			want: '43\n'
		},
		LegacyCase{
			name: 'if_value'
			src:  'fn main() {\n\tx := if true { 5 } else { 7 }\n\tprintln(x)\n}\n'
			want: '5\n'
		},
		LegacyCase{
			name: 'string_and_const'
			src:  'const answer = 42\n\nfn main() {\n\tprintln("hi")\n\tprintln(answer)\n}\n'
			want: 'hi\n42\n'
		},
		LegacyCase{
			name: 'logical'
			src:  'fn main() {\n\tprintln(int(true && false))\n\tprintln(int(true || false))\n}\n'
			want: '0\n1\n'
		},
		LegacyCase{
			name: 'char_literal'
			src:  'fn main() {\n\tc := `A`\n\td := `\\n`\n\tprintln(int(c))\n\tprintln(int(d))\n}\n'
			want: '65\n10\n'
		},
		LegacyCase{
			name: 'assert_and_postfix'
			src:  'fn main() {\n\tmut n := 1\n\tn++\n\tn++\n\tassert n == 3\n\tprintln(n)\n}\n'
			want: '3\n'
		},
		LegacyCase{
			name: 'while_style'
			src:  'fn main() {\n\tmut i := 0\n\tfor i < 3 {\n\t\ti++\n\t}\n\tprintln(i)\n}\n'
			want: '3\n'
		},
		LegacyCase{
			name:           'globals'
			src:            '__global counter int\n\nfn bump() {\n\tcounter++\n}\n\n' +
				'fn main() {\n\tbump()\n\tbump()\n\tprintln(counter)\n}\n'
			want:           '2\n'
			enable_globals: true
		},
		LegacyCase{
			name:           'global_init'
			src:            '__global seed int = 40 + 2\n__global shifted int = 1 << 4\n' +
				'__global small i8 = i8(-100)\n__global mask u8 = u8(200)\n' +
				'__global ratio f64 = 2.5 * 2\n__global flag bool = 1 < 2\n\n' +
				'fn main() {\n\tprintln(seed)\n\tprintln(shifted)\n\tprintln(small)\n' +
				'\tprintln(mask)\n\tprintln(int(ratio))\n\tprintln(int(flag))\n}\n'
			want:           '42\n16\n-100\n200\n5\n1\n'
			enable_globals: true
		},
		LegacyCase{
			name: 'labeled_break'
			src:  'fn main() {\n\tmut n := 0\n\touter: for i := 0; i < 3; i++ {\n' +
				'\t\tfor j := 0; j < 3; j++ {\n\t\t\tn++\n\t\t\tbreak outer\n\t\t}\n\t}\n' +
				'\tprintln(n)\n}\n'
			want: '1\n'
		},
		LegacyCase{
			name: 'shift_ops'
			src:  'fn main() {\n\tx := 3\n\tprintln(x << 4)\n\tprintln(x >> 1)\n' +
				'\tw := i64(x)\n\tprintln(int(w > 1))\n}\n'
			want: '48\n1\n1\n'
		},
	]
	for c in cases {
		bytes := legacy_compile(c.src, c.name, c.enable_globals) or {
			panic('${c.name}: ${err}')
		}
		out := legacy_run(node, c.name, bytes)
		assert out == c.want, '${c.name}: want ${c.want.bytes()}, got ${out.bytes()}'
	}
}
