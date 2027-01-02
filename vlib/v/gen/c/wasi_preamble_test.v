import os
import v.cmdexec

// The sysroot of WASI preview 1 has none of these. Preview 2 has netdb.h.
const wasi_missing_headers = ['netdb.h', 'sys/ptrace.h', 'sys/wait.h', 'termios.h']

fn angle_include(line string) string {
	directive := line.trim_space()
	if !directive.starts_with('#include <') {
		return ''
	}
	return directive.all_after('<').all_before('>')
}

fn write_header(sysroot string, header string, content string) {
	path := os.join_path(sysroot, header)
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, content) or { panic(err) }
}

// undef_keeps_has_include reports whether `cc -undef` still has `__has_include`. Before
// version 10, it was a predefined macro of GCC, and `-undef` removes those.
fn undef_keeps_has_include(sysroot string) bool {
	source := os.join_path(sysroot, 'has_include.c')
	os.write_file(source, '#ifdef __has_include\nint kept;\n#endif\n') or { panic(err) }
	return cmdexec.run('cc', ['-E', '-P', '-undef', source]).output.contains('int kept;')
}

fn preprocess(c_file string, sysroot string, defines []string) os.Result {
	mut args := ['-E', '-P', '-undef', '-nostdinc', '-I', sysroot]
	if !undef_keeps_has_include(sysroot) {
		args << '-D__has_include(header)=__has_include__(header)'
	}
	args << defines.map('-D${it}')
	args << c_file
	return cmdexec.run('cc', args)
}

fn error_lines(output string) string {
	return output.split_into_lines().filter(it.contains('error')).join('\n')
}

// A WASI build compiles the C that V generates for `-arch wasm32` with the clang
// of wasi-sdk. The sysroot here copies what matters of wasi-libc: the headers it
// does not have, and a setjmp.h that is an error without wasm exceptions.
fn test_the_preamble_only_includes_headers_that_a_wasi_sysroot_has() {
	$if !linux {
		return
	}
	os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'cgen_wasi_preamble_${os.getpid()}')
	sysroot := os.join_path(root, 'sysroot')
	os.mkdir_all(sysroot)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'probe.v')
	os.write_file(source, 'module main

#include <stdlib.h>

fn C.abs(n i32) i32

fn main() {
	println(C.abs(-3))
	println(v_gettid() > 0)
}
')!
	c_file := os.join_path(root, 'probe.c')
	res := cmdexec.run(@VEXE, ['-arch', 'wasm32', '-cc', 'clang', '-gc', 'none', '-o', c_file,
		source])
	assert res.exit_code == 0, res.output
	c_code := os.read_file(c_file)!
	for line in c_code.split_into_lines() {
		header := angle_include(line)
		if header != '' && header !in wasi_missing_headers {
			write_header(sysroot, header, 'int has_${header.replace_each(['/', '_', '.', '_', '-',
				'_'])};\n')
		}
	}
	write_header(sysroot, 'setjmp.h', '#if !defined(__wasm_exception_handling__)
#error no setjmp without exceptions
#endif
int has_setjmp_h;
')

	preview1 := preprocess(c_file, sysroot, ['__wasi__'])
	assert preview1.exit_code == 0, error_lines(preview1.output)
	assert preview1.output.contains('int has_unistd_h;')
	assert !preview1.output.contains('int has_setjmp_h;')
	assert preview1.output.contains('v_runtime_gettid(void) {')

	// The rest of the headers stay: with exceptions, setjmp.h works.
	with_exceptions := preprocess(c_file, sysroot, ['__wasi__', '__wasm_exception_handling__'])
	assert with_exceptions.exit_code == 0, error_lines(with_exceptions.output)
	assert with_exceptions.output.contains('int has_setjmp_h;')

	write_header(sysroot, 'netdb.h', 'int has_netdb_h;\n')
	preview2 := preprocess(c_file, sysroot, ['__wasi__'])
	assert preview2.exit_code == 0, error_lines(preview2.output)
	assert preview2.output.contains('int has_netdb_h;')

	// Other systems still require every header.
	for header in wasi_missing_headers {
		write_header(sysroot, header, 'int has_${header.replace_each(['/', '_', '.', '_'])};\n')
	}
	posix := preprocess(c_file, sysroot, ['__wasm_exception_handling__'])
	assert posix.exit_code == 0, error_lines(posix.output)
	for name in ['has_setjmp_h', 'has_netdb_h', 'has_sys_ptrace_h', 'has_sys_wait_h', 'has_termios_h'] {
		assert posix.output.contains('int ${name};'), name
	}
}
