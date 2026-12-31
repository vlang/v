import os
import v.compiler_tests.testdir

const signal_abi_program = 'import os

fn on_usr2(_sig int) {}

fn main() {
	mut sa := C.sigaction{}
	sa.sa_handler = on_usr2
	if C.sigaction(i32(os.Signal.usr2), &sa, unsafe { nil }) != 0 {
		panic("install failed")
	}
}
'

struct SignalAbiCode {
mut:
	amd64 string
	i386  string
}

const signal_abi_code = &SignalAbiCode{}

fn compile_freestanding_signal_c(root string, arch string) os.Result {
	source := os.join_path(root, 'main.v')
	c_path := os.join_path(root, 'main_${arch}.c')
	return os.exec([@VEXE, '-os', 'linux', '-arch', arch, '-d', 'freestanding', '-o', c_path, source])
}

// Build on first use so either test can run alone.
fn freestanding_signal_c() !(string, string) {
	mut code := signal_abi_code
	if code.amd64 == '' || code.i386 == '' {
		root := testdir.create('freestanding_signal_abi')!
		defer { os.rmdir_all(root) or {} }
		os.write_file(os.join_path(root, 'main.v'), signal_abi_program)!
		amd64_job := spawn compile_freestanding_signal_c(root, 'amd64')
		i386 := compile_freestanding_signal_c(root, 'i386')
		amd64 := amd64_job.wait()
		assert amd64.exit_code == 0, 'amd64: ${amd64.output}'
		assert i386.exit_code == 0, 'i386: ${i386.output}'
		code.amd64 = os.read_file(os.join_path(root, 'main_amd64.c'))!
		code.i386 = os.read_file(os.join_path(root, 'main_i386.c'))!
	}
	return code.amd64, code.i386
}

fn c_function_body(c_source string, signature string) string {
	assert c_source.contains(signature + ' {\n'), signature
	return c_source.all_after(signature + ' {\n').all_before('\n}\n')
}

// The exported C sigaction() goes through bare_native_sigaction. On x86_64 the
// kernel has no sigreturn stub, so the runtime must install its restorer for
// every caller; i386 uses the legacy ABI and its kernel stub instead.
fn test_freestanding_sigaction_installs_the_amd64_restorer() {
	amd64, i386 := freestanding_signal_c()!
	amd64_body := c_function_body(amd64, 'i32 bare_native_sigaction(i32 number, size_t input, size_t output)')
	assert amd64_body.contains('action.restorer = v_signal_restorer();'), amd64_body
	assert amd64_body.contains('SYS_rt_sigaction'), amd64_body
	i386_body := c_function_body(i386, 'i32 bare_native_sigaction(i32 number, size_t input, size_t output)')
	assert i386_body.contains('SYS_sigaction'), i386_body
	assert !i386_body.contains('v_signal_restorer()'), i386_body
}

// On i386 the C errno is bf_last_errno_cell, which the bf_* wrappers write.
// Signal-layer errors must reach that same cell, so C.errno stays correct for
// both kinds of failures.
fn test_freestanding_i386_signal_errors_reach_the_c_errno_cell() {
	abi := os.read_file(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'linux_bare', 'pthread_i386_abi.c')) or {
		panic(err)
	}
	assert abi.contains('return &bf_last_errno_cell;')
	amd64, i386 := freestanding_signal_c()!
	setter := c_function_body(i386, 'void bare_signal_errno_set(i32 code)')
	assert setter.contains('bf_native_errno_cell = code;'), setter
	assert setter.contains('bf_last_errno_cell = code;'), setter
	result := c_function_body(i386, 'i64 bare_native_result(u64 result)')
	assert result.contains('bare_signal_errno_set('), result
	amd64_setter := c_function_body(amd64, 'void bare_signal_errno_set(i32 code)')
	// amd64/arm64 keep the native errno independent of the normalized BF cell.
	assert !amd64_setter.contains('bf_last_errno_cell'), amd64_setter
}
