// vtest build: linux && amd64
module amd64

import os
import v.util.vtest.native_fixture

const checked_test_compiler = os.join_path(os.vtmp_dir(), 'amd64_checked_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(checked_test_compiler) or {}
}

struct CheckedAllocCase {
	name      string
	body      string
	expected  string
	exit_code int
}

fn test_amd64_checked_unsafe_allocator() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_checked_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'checked.v')
		binary := os.join_path(root, 'checked')
		cases := [
			CheckedAllocCase{
				name:      'roundtrip'
				body:      'p := unsafe { malloc(16) }\nq := unsafe { &u8(p) }\nunsafe { q[0] = 7 }\nprintln(unsafe { q[0] })\nunsafe { free(p) }'
				expected:  '7'
				exit_code: 0
			},
			CheckedAllocCase{
				name:      'double_free'
				body:      'p := unsafe { malloc(16) }\nunsafe { free(p) }\nunsafe { free(p) }'
				expected:  'double free or use after free'
				exit_code: 1
			},
			CheckedAllocCase{
				name:      'realloc_freed'
				body:      'p := unsafe { malloc(16) }\nunsafe { free(p) }\nunsafe { v_realloc(p, 32) }'
				expected:  'realloc of a freed pointer'
				exit_code: 1
			},
			CheckedAllocCase{
				name:      'stack_free'
				body:      'x := 42\nunsafe { free(&x) }'
				expected:  'free of a pointer that was not allocated by V'
				exit_code: 1
			},
		]
		for c in cases {
			os.write_file(source, 'fn main() {\n${c.body}\n}\n')!
			args := [@VEXE, '-gc', 'none', '-nocache', '-checked-unsafe', '-b', 'amd64', '-o',
				binary, source]
			compiled := native_fixture.run('amd64', @VEXE, checked_test_compiler, args)
			assert compiled.exit_code == 0, '${c.name}: ${compiled.output}'
			result := os.exec([binary])
			assert result.exit_code == c.exit_code, '${c.name}: ${result.output}'
			if c.expected.len > 0 {
				assert result.output.contains(c.expected), '${c.name}: ${result.output}'
			}
		}
	}
}
