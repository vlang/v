module builtin

import os
import v.cmdexec

const android_memdup_probe = "fn C.rand() i32

fn main() {
	assert C.rand() >= 0
	println('ok')
}
"

const android_alignment_probe = "fn main() {
	src := [u8(7), 8, 9, 10]
	for a in [1, 2, 4, 64] {
		ptr := unsafe { &u8(memdup_align(&src[0], 4, a)) }
		mut bad := false
		unsafe {
			for i := 0; i < 4; i++ {
				if ptr[i] != src[i] {
					bad = true
				}
			}
		}
		if bad {
			println('align ' + a.str() + ': bad')
		} else {
			println('align ' + a.str() + ': ok')
		}
	}
}
"

// Android bionic rejects alignments that are not a multiple of sizeof(void*).
// Providing the same check on the host makes the generated Android allocator
// fail on small alignments exactly as it would on a device.
const android_host_runtime_shim = '#include <stdarg.h>
#include <stdio.h>
#include <stdlib.h>

int posix_memalign(void** memptr, size_t alignment, size_t size) {
	if ((alignment & (alignment - 1)) != 0 || alignment == 0) return 22;
	if (alignment % sizeof(void*) != 0) return 22;
	void* p = malloc(size);
	if (p == NULL) return 12;
	*memptr = p;
	return 0;
}
void v_install_segfault_handler(void* fallback, void* main_argv) {}
int android_print(void* fstream, const char* format, ...) {
	va_list args;
	va_start(args, format);
	int res = vfprintf((FILE*)fstream, format, args);
	va_end(args);
	return res;
}
'

const small_align_output = 'align 1: ok\nalign 2: ok\nalign 4: ok\nalign 64: ok\n'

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

// test_android_memdup_align_small_alignments executes the generated Android
// allocator against bionic's posix_memalign rule: alignments 1, 2 and 4 must
// be copied successfully without a memory panic, as must a normal alignment.
fn test_android_memdup_align_small_alignments() {
	$if !linux || !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'android_memdup_align_small_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'probe.v')
	os.write_file(source, android_alignment_probe)!
	android_c := os.join_path(root, 'android.c')
	res := cmdexec.run(@VEXE, ['-gc', 'none', '-os', 'android', '-o', android_c, source])
	assert res.exit_code == 0, res.output
	generated := os.read_file(android_c) or { panic(err) }
	// The builtin binding adds a second, host-incompatible posix_memalign
	// declaration; drop only that line so a host gcc can link the same body.
	host_c := generated.replace('int posix_memalign(void* memptr, u64 alignment, u64 size);\n', '')
	host_c_path := os.join_path(root, 'android_host.c')
	os.write_file(host_c_path, host_c)!
	shim := os.join_path(root, 'shim.c')
	os.write_file(shim, android_host_runtime_shim)!
	exe := os.join_path(root, 'probe')
	build := cmdexec.run('gcc', ['-w', '-O0', '-o', exe, host_c_path, shim, '-lm'])
	assert build.exit_code == 0, build.output
	run := cmdexec.run(exe, [])
	assert run.exit_code == 0, run.output
	assert !run.output.contains('memory allocation failure'), run.output
	assert run.output == small_align_output, run.output
}
