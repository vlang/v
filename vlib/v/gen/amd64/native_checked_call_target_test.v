// vtest build: linux && amd64
module amd64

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
