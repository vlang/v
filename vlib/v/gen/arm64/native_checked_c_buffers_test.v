// vtest build: macos && arm64
module arm64

import os
import v.util.vtest.native_fixture

const checked_c_buffers_compiler = os.join_path(os.vtmp_dir(), 'arm64_checked_c_buffers_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(checked_c_buffers_compiler) or {}
}

struct CheckedCBufferCase {
	name      string
	body      string
	expected  string
	exit_code int
}

fn test_arm64_checked_unsafe_c_buffers() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_checked_c_buffers_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'checked_c_buffers.v')
		binary := os.join_path(root, 'checked_c_buffers')
		cases := [
			CheckedCBufferCase{
				name:      'snprintf_ok'
				body:      'buf := unsafe { malloc(32) }\nunsafe { C.snprintf(buf, 32, c"%d", 7) }\nprintln(unsafe { cstring_to_vstring(buf) })\nunsafe { free(buf) }'
				expected:  '7'
				exit_code: 0
			},
			CheckedCBufferCase{
				name:      'snprintf_oob'
				body:      'buf := unsafe { malloc(8) }\nunsafe { C.snprintf(buf, 16, c"%d", 7) }'
				expected:  'out of bounds memory write'
				exit_code: 1
			},
			CheckedCBufferCase{
				name:      'getcwd_oob'
				body:      'buf := unsafe { malloc(8) }\nunsafe { C.getcwd(buf, 16) }'
				expected:  'out of bounds memory write'
				exit_code: 1
			},
			CheckedCBufferCase{
				// libc allocates the buffer of `getcwd(NULL, size)`.
				name:      'getcwd_null'
				body:      'buf := unsafe { C.getcwd(nil, 4096) }\nprintln(buf != unsafe { nil })\nunsafe { C.free(buf) }'
				expected:  'true'
				exit_code: 0
			},
			CheckedCBufferCase{
				name:      'os_getwd'
				body:      'println(os.getwd().len > 0)'
				expected:  'true'
				exit_code: 0
			},
		]
		for c in cases {
			import_line := if c.body.contains('os.') { 'import os\n\n' } else { '' }
			os.write_file(source, import_line + 'fn main() {\n${c.body}\n}\n')!
			args := [@VEXE, '-gc', 'none', '-checked-unsafe', '-b', 'arm64', '-o', binary, source]
			compiled := native_fixture.run('arm64', @VEXE, checked_c_buffers_compiler, args)
			assert compiled.exit_code == 0, '${c.name}: ${compiled.output}'
			result := os.exec([binary])
			assert result.exit_code == c.exit_code, '${c.name}: ${result.output}'
			if c.expected.len > 0 {
				assert result.output.contains(c.expected), '${c.name}: ${result.output}'
			}
		}
	}
}
