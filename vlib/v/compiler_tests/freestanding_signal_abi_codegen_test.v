import os
import time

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

fn generate_freestanding_signal_c(root string, arch string) string {
	source := os.join_path(root, 'main.v')
	os.write_file(source, signal_abi_program) or { panic(err) }
	c_path := os.join_path(root, 'main_${arch}.c')
	result := os.exec([@VEXE, '-os', 'linux', '-arch', arch, '-d', 'freestanding', '-o', c_path,
		source])
	assert result.exit_code == 0, '${arch}: ${result.output}'
	return os.read_file(c_path) or { panic(err) }
}

fn c_function_body(c_source string, signature string) string {
	assert c_source.contains(signature + ' {\n'), signature
	return c_source.all_after(signature + ' {\n').all_before('\n}\n')
}

// The exported C sigaction() goes through bare_native_sigaction. On x86_64 the
// kernel has no sigreturn stub, so the runtime must install its restorer for
// every caller; i386 uses the legacy ABI and its kernel stub instead.
fn test_freestanding_sigaction_installs_the_amd64_restorer() {
	root := os.join_path(os.vtmp_dir(), 'freestanding_signal_abi_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	amd64 := generate_freestanding_signal_c(root, 'amd64')
	amd64_body := c_function_body(amd64, 'i32 bare_native_sigaction(i32 number, size_t input, size_t output)')
	assert amd64_body.contains('action.restorer = v_signal_restorer();'), amd64_body
	assert amd64_body.contains('SYS_rt_sigaction'), amd64_body
	i386 := generate_freestanding_signal_c(root, 'i386')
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
	root := os.join_path(os.vtmp_dir(), 'freestanding_signal_errno_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	i386 := generate_freestanding_signal_c(root, 'i386')
	setter := c_function_body(i386, 'void bare_signal_errno_set(i32 code)')
	assert setter.contains('bf_native_errno_cell = code;'), setter
	assert setter.contains('bf_last_errno_cell = code;'), setter
	result := c_function_body(i386, 'i64 bare_native_result(u64 result)')
	assert result.contains('bare_signal_errno_set('), result
	amd64 := generate_freestanding_signal_c(root, 'amd64')
	amd64_setter := c_function_body(amd64, 'void bare_signal_errno_set(i32 code)')
	// amd64/arm64 keep the native errno independent of the normalized BF cell.
	assert !amd64_setter.contains('bf_last_errno_cell'), amd64_setter
}
