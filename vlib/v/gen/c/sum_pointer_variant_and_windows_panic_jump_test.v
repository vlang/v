module main

import os
import v.cmdexec

fn test_pointer_sum_variant_as_from_struct_field() {
	dir := os.join_path(os.vtmp_dir(), 'sum_pointer_variant_field_as_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	os.write_file(path, 'struct AsLeaf {
    value int
}

struct AsOther {
    other int
}

type AsSum = &AsLeaf | &AsOther

struct AsHolder {
    start AsSum
}

fn read_holder(h AsHolder) int {
    match h.start {
        &AsLeaf {
            leaf := h.start as &AsLeaf
            return leaf.value
        }
        else {}
    }
    return -1
}

fn main() {
    leaf := AsLeaf{value: 7}
    h := AsHolder{start: AsSum(&leaf)}
    println(read_holder(h))
}
')!
	result := os.exec([@VEXE, '-nocache', 'run', path])
	assert result.exit_code == 0, result.output
	assert result.output.contains('7'), result.output
}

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
