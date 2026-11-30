module builtin

import os
import v.cmdexec

const android_memdup_probe = "fn C.rand() i32

fn main() {
	assert C.rand() >= 0
	println('ok')
}
"

fn memdup_align_body(c_code string) string {
	start := c_code.index('void* memdup_align(void* src, i64 sz, i64 align) {') or { return '' }
	tail := c_code[start..]
	end := tail.index('\n}') or { return tail }
	return tail[..end]
}

fn test_android_memdup_align_does_not_need_api28() {
	root := os.join_path(os.vtmp_dir(), 'android_memdup_align_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'probe.v')
	os.write_file(source, android_memdup_probe)!

	android_c := os.join_path(root, 'android.c')
	res := cmdexec.run(@VEXE, ['-gc', 'none', '-os', 'android', '-o', android_c, source])
	assert res.exit_code == 0, res.output
	body := memdup_align_body(os.read_file(android_c) or { panic(err) })
	assert body.contains('posix_memalign'), body
	assert !body.contains('aligned_alloc'), body

	// Other POSIX targets keep the original aligned_alloc path.
	linux_c := os.join_path(root, 'linux.c')
	res2 := cmdexec.run(@VEXE, ['-gc', 'none', '-os', 'linux', '-o', linux_c, source])
	assert res2.exit_code == 0, res2.output
	linux_body := memdup_align_body(os.read_file(linux_c) or { panic(err) })
	assert linux_body.contains('aligned_alloc'), linux_body
}
