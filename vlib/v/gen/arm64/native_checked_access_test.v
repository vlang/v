// vtest build: macos && arm64
module arm64

import os
import v.util.vtest.native_fixture

const checked_access_compiler = os.join_path(os.vtmp_dir(), 'arm64_checked_access_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(checked_access_compiler) or {}
}

struct CheckedAccessCase {
	name      string
	body      string
	expected  string
	exit_code int
}

fn test_arm64_checked_unsafe_pointer_access() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_checked_access_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'checked_access.v')
		binary := os.join_path(root, 'checked_access')
		cases := [
			CheckedAccessCase{
				name:      'pointer_index_oob'
				body:      'p := unsafe { malloc(8) }\nprintln(unsafe { p[9] })'
				expected:  'out of bounds pointer access'
				exit_code: 1
			},
			CheckedAccessCase{
				name:      'c_memcpy_oob'
				body:      'p := unsafe { malloc(8) }\nsrc := unsafe { malloc(8) }\nunsafe { C.memcpy(p, src, 16) }'
				expected:  'out of bounds memory write'
				exit_code: 1
			},
			CheckedAccessCase{
				name:      'c_memcpy_ok'
				body:      'p := unsafe { malloc(16) }\nsrc := unsafe { malloc(16) }\nunsafe { C.memcpy(p, src, 16) }'
				expected:  ''
				exit_code: 0
			},
		]
		for c in cases {
			os.write_file(source, 'fn main() {\n${c.body}\n}\n')!
			args := [@VEXE, '-gc', 'none', '-checked-unsafe', '-b', 'arm64', '-o', binary, source]
			compiled := native_fixture.run('arm64', @VEXE, checked_access_compiler, args)
			assert compiled.exit_code == 0, '${c.name}: ${compiled.output}'
			result := os.exec([binary])
			assert result.exit_code == c.exit_code, '${c.name}: ${result.output}'
			if c.expected.len > 0 {
				assert result.output.contains(c.expected), '${c.name}: ${result.output}'
			}
		}
	}
}
