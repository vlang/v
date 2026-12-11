module main

import os
import v.cmdexec

const panic_jump_source = "fn safe_div(a int, b int) int {
	defer {
		recover()
	}
	if b == 0 {
		panic('division by zero')
	}
	return a / b
}

fn main() {
	println(safe_div(1, 0))
}
"

// On x64, MinGW's setjmp() makes longjmp() unwind with RtlUnwindEx(), which raised
// STATUS_BAD_STACK for GCC builds of vlib/v/tests/recover/recover_test.v. The panic
// frames of `recover()` jump there with the nonlocal goto builtins instead.
fn test_mingw_panic_frames_jump_without_an_seh_unwind() {
	root := os.join_path(os.vtmp_dir(), 'windows_panic_jump_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, panic_jump_source) or { panic(err) }
	c_file := os.join_path(root, 'main.c')
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-os', 'windows', '-arch', 'amd64', '-cc', 'gcc',
		'-o', c_file, source], '', {
		'VFLAGS': ''
	})
	assert res.exit_code == 0, res.output
	code := os.read_file(c_file) or { panic(err) }
	assert code.contains('#if defined(__MINGW32__) && defined(__x86_64__) && defined(__GNUC__) && !defined(__TINYC__)
#define v_unwind_setjmp(buf) __builtin_setjmp((void**)(buf))
#define v_unwind_longjmp(buf) __builtin_longjmp((void**)(buf), 1)
#elif defined(_WIN32)
#define v_unwind_setjmp(buf) setjmp(buf)
')
	assert code.contains('if (v_unwind_setjmp(')
}
