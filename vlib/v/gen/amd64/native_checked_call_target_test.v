// vtest build: linux && amd64
module main

import os
import v.util.vtest.native_fixture

const checked_call_target_compiler = os.join_path(os.vtmp_dir(), 'amd64_checked_call_target_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(checked_call_target_compiler) or {}
}

struct CallTargetCase {
	name      string
	body      string
	expected  string
	exit_code int
}

fn test_amd64_checked_unsafe_call_targets() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_checked_call_target_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'checked_call_target.v')
		binary := os.join_path(root, 'checked_call_target')
		cases := [
			CallTargetCase{
				name:      'function_value'
				body:      'fn add(a int, b int) int {\n\treturn a + b\n}\nfn main() {\n\tf := add\n\tprintln(f(2, 3))\n}'
				expected:  '5'
				exit_code: 0
			},
			CallTargetCase{
				name:      'concurrent_closures'
				body:      'fn invoke(start int) int {\n\tmut total := 0\n\tfor i in 0 .. 512 {\n\t\tn := start + i\n\t\tf := fn [n] () int {\n\t\t\treturn n\n\t\t}\n\t\ttotal += f()\n\t}\n\treturn total\n}\n\nfn main() {\n\ta := spawn invoke(1)\n\tb := spawn invoke(2)\n\tprintln(a.wait() + b.wait())\n}'
				expected:  '263168'
				exit_code: 0
			},
			CallTargetCase{
				name:      'closure'
				body:      'fn main() {\n\tx := 3\n\tf := fn [x] (y int) int {\n\t\treturn x + y\n\t}\n\tprintln(f(4))\n}'
				expected:  '7'
				exit_code: 0
			},
			CallTargetCase{
				name:      'corrupted_target'
				body:      'type Fn = fn (int) int\nfn main() {\n\tf := unsafe { Fn(1234) }\n\tprintln(f(1))\n}'
				expected:  'invalid indirect call target'
				exit_code: 1
			},
			CallTargetCase{
				name:      'function_body_target'
				body:      'type Fn = fn (int) int\nfn first(x int) int {\n\treturn x + 1\n}\nfn main() {\n\tf := unsafe { Fn(voidptr(u64(voidptr(first)) + 4)) }\n\tprintln(f(1))\n}'
				expected:  'invalid indirect call target'
				exit_code: 1
			},
			CallTargetCase{
				name:      'global_target'
				body:      '@[has_globals]\nmodule main\n\ntype Fn = fn (int) int\n__global counter = 5\nfn main() {\n\tf := unsafe { Fn(voidptr(&counter)) }\n\tprintln(f(counter))\n}'
				expected:  'invalid indirect call target'
				exit_code: 1
			},
			CallTargetCase{
				name:      'heap_target'
				body:      'type Fn = fn (int) int\nfn main() {\n\tf := unsafe { Fn(voidptr(malloc(64))) }\n\tprintln(f(1))\n}'
				expected:  'invalid indirect call target'
				exit_code: 1
			},
			CallTargetCase{
				name:      'unmapped_target'
				body:      'type Cb = fn (int) int\nfn main() {\n\taddr := u64(arguments().len) * 0x1234560\n\tcb := unsafe { Cb(voidptr(addr)) }\n\tprintln(cb(1))\n}'
				expected:  'invalid indirect call target'
				exit_code: 1
			},
			CallTargetCase{
				name:      'libc_data_target'
				body:      "import dl\n\ntype Cb = fn (int) int\nfn main() {\n\taddr := dl.sym(nil, 'stdout')\n\tcb := unsafe { Cb(addr) }\n\tprintln(cb(1))\n}"
				expected:  'invalid indirect call target'
				exit_code: 1
			},
			CallTargetCase{
				// The address of a C function found at run time is a valid target.
				name:      'dlsym_target'
				body:      "import dl\n\ntype FnAbs = fn (i32) i32\nfn main() {\n\t// A null handle is RTLD_DEFAULT, which also works with musl.\n\tf := unsafe { FnAbs(dl.sym(nil, 'abs')) }\n\tprintln(f(-5))\n}"
				expected:  '5'
				exit_code: 0
			},
		]
		for c in cases {
			os.write_file(source, c.body)!
			args := [@VEXE, '-gc', 'none', '-checked-unsafe', '-b', 'amd64', '-o', binary, source]
			compiled := native_fixture.run('amd64', @VEXE, checked_call_target_compiler, args)
			assert compiled.exit_code == 0, '${c.name}: ${compiled.output}'
			result := os.exec([binary])
			assert result.exit_code == c.exit_code, '${c.name}: ${result.output}'
			if c.expected.len > 0 {
				assert result.output.contains(c.expected), '${c.name}: ${result.output}'
			}
		}
	}
}
