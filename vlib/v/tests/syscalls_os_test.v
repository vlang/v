// A `-syscalls` program selects the bare V runtime with libc available for C
// interoperability. The hosted environment is checked on Linux and FreeBSD.
import os
import v.cmdexec
import v.tests.testdata.c_compiler_choices
import v.tests.testdata.file_permission_probes

const vexe = @VEXE

const linux_process_probes = $embed_file('testdata/linux_process_probes.vv')

const syscall_file_probes = "
fn check_path(path string) {
	os.chdir(path) or { panic(err) }
	_ = os.fd_is_pending(0)
	println(os.real_path('..') == os.dir(os.getwd()))
}

fn check_newline(path string) ! {
	os.write_file(path, 'ab\\ncd')!
	f := os.open(path)!
	mut buf := []u8{len: 16}
	n1 := f.read_bytes_with_newline(mut buf)!
	first := buf[..n1].bytestr()
	n2 := f.read_bytes_with_newline(mut buf)!
	println('\${n1} \${first.trim_space()} \${n2} \${buf[..n2].bytestr()}')
}
"

const syscalls_program = "import os

#include <stdlib.h>
fn C.setenv(&char, &char, int) int
fn C.getenv(&char) &char

${file_permission_probes.writer_source}${syscall_file_probes}
fn main() {
	if os.args[1] == '--probe' {
		match os.args[2] {
			'path' { check_path(os.args[3]) }
			'newline' { check_newline(os.args[3])! }
			'wait4' { \$if linux && amd64 { check_wait4_rusage() } }
			'fork_execve' { \$if linux && amd64 { check_fork_execve() } }
			else { panic('unexpected syscall probe') }
		}
		return
	}
	if os.args.len > 2 {
		write_files(os.args[1], os.args[2..])!
		return
	}
	if os.args[1] == '--stdin' {
		println(input_character())
		print(os.get_raw_line())
		print(os.get_raw_line())
		return
	}
	dir := os.args[1]
	path := os.join_path(dir, 'data.txt')
	os.write_file(path, 'abc') or { panic(err) }
	text := os.read_file(path) or { panic(err) }
	println(@CCOMPILER)
	println(text)
	println(os.file_size(path))
	println(os.exists(path))
	cwd := os.getwd()
	assert !cwd.contains('\\0')
	println(os.getenv('SYSCALLS_TEST_VALUE'))
	if C.setenv(c'V_SYSCALLS_SHARED', c'from-c', 1) != 0 { panic('C.setenv failed') }
	assert os.getenv('V_SYSCALLS_SHARED') == 'from-c'
	assert os.environ()['V_SYSCALLS_SHARED'] == 'from-c'
	if os.setenv('V_SYSCALLS_SHARED', 'from-v', true) != 0 { panic('os.setenv failed') }
	value := C.getenv(c'V_SYSCALLS_SHARED')
	assert value != unsafe { nil }
	assert unsafe { cstring_to_vstring(value) } == 'from-v'
	if os.unsetenv('V_SYSCALLS_SHARED') != 0 { panic('os.unsetenv failed') }
	assert C.getenv(c'V_SYSCALLS_SHARED') == unsafe { nil }
	os.clearenv()
	assert os.environ().len == 0
	assert C.getenv(c'SYSCALLS_TEST_VALUE') == unsafe { nil }
}
"

fn syscall_test_compiler() []string {
	mut args := [vexe]
	job := os.getenv('GITHUB_JOB')
	if job == 'sanitize-memory-clang' {
		args << ['-d', 'glibc']
	}
	$if linux && glibc ? {
		if job == 'sanitize-address-clang-without-gc' {
			// Keep the same libc define order as host detection.
			args << '-glibc'
		}
	}
	return args
}

// test_syscalls_program_runs_os_on_raw_syscalls builds the program with the
// default C compiler and each distinct installed GCC or Clang, then runs it.
// The default build also checks stdin buffering, file permissions, and the
// regression probes for path resolution, ioctl, newline reads, and process syscalls.
fn test_syscalls_program_runs_os_on_raw_syscalls() {
	$if !linux && !freebsd {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'syscalls_os_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.c.v')
	program := syscalls_program + $if linux {
		linux_process_probes.to_string()
	} $else {
		''
	}
	os.write_file(source, program)!
	mut compilers := ['']
	for cc in ['gcc', 'clang'] {
		if _ := os.find_abs_path_of_executable(cc) {
			compilers << cc
		}
	}
	environment := {
		'SYSCALLS_TEST_VALUE': 'ok'
	}
	mut compiler_args := syscall_test_compiler()
	mut platform_cc := ''
	if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
		compiler_args << ['-gc', 'none']
		$if linux && arm64 {
			if os.getenv('VFLAGS') == '' {
				// Use the compiler that handles the ARM64 svc instructions directly.
				platform_cc = os.find_abs_path_of_executable('cc') or { '' }
			}
		}
	}
	inherited_clang := c_compiler_choices.inherits_sanitizer_clang()
	mut default_cc := ''
	for cc in compilers {
		if c_compiler_choices.matches_default(default_cc, cc)
			|| (inherited_clang && default_cc == 'clang' && cc == 'clang') {
			continue
		}
		name := if cc == '' { 'default' } else { cc }
		exe := os.join_path(root, 'main_${name}')
		mut args := [...compiler_args, '-nocache', '-syscalls']
		selected_cc := if cc == '' { platform_cc } else { cc }
		if selected_cc != '' {
			args << ['-cc', selected_cc]
		}
		$if freebsd {
			if cc == 'clang' { args << '-target-libc-headers' }
		}
		args << ['-o', exe, source]
		build := os.exec(args)
		assert build.exit_code == 0, '${name}: ${build.output}'
		run := cmdexec.run_in_merged_with_env(exe, [root], '', environment)
		assert run.exit_code == 0, '${name}: ${run.output}'
		compiler, output := run.output.split_once('\n') or { panic(run.output) }
		assert output == 'abc\n3\ntrue\nok\n', '${name}: ${run.output}'
		if cc == '' {
			default_cc = compiler
			$if linux {
				stdin_run := cmdexec.run_in_merged_with_env('sh', ['-c', 'printf "abc\\nde\\nrest" | "$@"',
					'sh', exe, '--stdin'], '', environment)
				assert stdin_run.exit_code == 0, stdin_run.output
				assert stdin_run.output == '97\nbc\nde\n', stdin_run.output
				assert_syscall_probes(root, exe)!
				$if amd64 || arm64 {
					file_permission_probes.check(root, [exe], 'syscalls')!
				}
			}
		}
	}
}

const syscalls_stdin_program = 'import os

fn main() {
	println(input_character())
	print(os.get_raw_line())
	print(os.get_raw_line())
}
'

// test_syscalls_stdin_readers_share_the_bare_descriptor checks that both readers
// use the raw descriptor without leaving unread characters in a libc buffer.
fn test_syscalls_stdin_readers_share_the_bare_descriptor() {
	$if !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'syscalls_stdin_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, syscalls_stdin_program)!
	// The hosted -d vlibc case uses the file-operation executable in vlibc_os_test.v.
	exe := os.join_path(root, 'main')
	build := os.exec([vexe, '-no-retry-compilation', '-nocache', '-syscalls', '-d', 'vlibc', '-o',
		exe, source])
	assert build.exit_code == 0, build.output
	run := os.exec(['sh', '-c', 'printf "abc\\nde\\nrest" | "$@"', 'sh', exe])
	assert run.exit_code == 0, run.output
	assert run.output == '97\nbc\nde\n', run.output
}

fn assert_syscall_probes(root string, exe string) ! {
	nested := os.join_path(root, 'a', 'b')
	os.mkdir_all(nested)!
	probe_file := os.join_path(root, 'newline.txt')
	assert_syscall_probe([exe, '--probe', 'path', nested], 'true\n')
	assert_syscall_probe([exe, '--probe', 'newline', probe_file], '3 ab 2 cd\n')
	$if amd64 {
		assert_process_probes(exe)
	}
}

fn assert_process_probes(exe string) {
	assert_syscall_probe([exe, '--probe', 'wait4'], 'true 3 true\n')
	assert_syscall_probe([exe, '--probe', 'fork_execve'], 'reaped=true exit=7\nchild: 2\nexit2=3\n')
}

fn assert_syscall_probe(args []string, expected string) {
	run := os.exec(args)
	assert run.exit_code == 0, '${args}: ${run.output}'
	assert run.output == expected, '${args}: ${run.output}'
}

const hosted_process_dispatch = "
	if os.args[1] == '--probe' {
		match os.args[2] {
			'wait4' { check_wait4_rusage() }
			'fork_execve' { check_fork_execve() }
			else { panic('unexpected process case') }
		}
		return
	}
"

fn test_hosted_file_permissions_and_process_calls() {
	$if !linux {
		return
	}
	$if !amd64 && !arm64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'syscall_file_permissions_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// The MemorySanitizer lane uses no GC for both hosted fixtures.
	share_build := $if amd64 { os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' } $else { false }
	process_source := if share_build { linux_process_probes.to_string() } else { '' }
	process_dispatch := if share_build { hosted_process_dispatch } else { '' }
	source := os.join_path(root, 'main.v')
	os.write_file(source, "import os

${file_permission_probes.writer_source}${process_source}
fn main() {
${process_dispatch}	write_files(os.args[1], os.args[2..])!
}
")!

	exe := os.join_path(root, 'hosted')
	build := os.exec([...syscall_test_compiler(), '-no-retry-compilation', '-nocache', '-gc', 'none',
		'-o', exe, source])
	assert build.exit_code == 0, build.output
	file_permission_probes.check(root, [exe], 'hosted')!
	$if amd64 {
		mut process_exe := exe
		if !share_build {
			// Exercise the default collector as well in regular builds.
			process_main := os.join_path(root, 'process.v')
			os.write_file(process_main, "import os
${linux_process_probes.to_string()}
fn main() {
${hosted_process_dispatch}}
")!
			process_exe = os.join_path(root, 'hosted_process')
			process_build := os.exec([vexe, '-nocache', '-o', process_exe, process_main])
			assert process_build.exit_code == 0, process_build.output
		}
		assert_process_probes(process_exe)
	}
}

// test_syscalls_is_rejected_where_it_is_not_supported checks the combinations that
// have no runtime yet: native backends, Windows and OpenBSD. An explicit -freestanding
// instead disables the optional libc without changing the selected V runtime.
fn test_syscalls_is_rejected_where_it_is_not_supported() {
	$if !amd64 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'syscalls_reject_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {\n\tprintln(1)\n}\n')!
	exe := os.join_path(root, 'main')
	native := os.exec([vexe, '-nocache', '-b', 'x64', '-syscalls', '-o', exe, source])
	assert native.exit_code != 0
	// The amd64 backend rejects any host but linux/amd64 before it looks at -syscalls.
	$if linux {
		assert native.output.contains('only supported by the C backend'), native.output
	}
	both := os.exec([vexe, '-nocache', '-syscalls', '-freestanding', '-o', exe, source])
	$if windows {
		// Windows has no syscall runtime; the driver rejects -syscalls for it.
		assert both.exit_code != 0
		assert both.output.contains('not supported for a windows target'), both.output
	} $else {
		assert both.exit_code == 0, both.output
		ran := os.exec([exe])
		assert ran.exit_code == 0 && ran.output == '1\n', ran.output
	}
	for flag in ['-syscalls', '-freestanding'] {
		openbsd := os.exec([vexe, '-nocache', flag, '-os', 'openbsd', '-o', exe, source])
		assert openbsd.exit_code != 0
		assert openbsd.output.contains('not supported for an openbsd target'), openbsd.output
	}
}

// test_syscalls_linux_i386_uses_i386_syscall_numbers checks the C generated for
// a linux i386 -syscalls build: its bf_* wrappers must use the int 0x80 syscall
// table and sign extend the 32-bit kernel result, since the x86_64 numbers mean
// other syscalls there (79 is settimeofday, not getcwd). An explicit
// -freestanding build generates the i386 bare startup, which initializes TLS.
fn test_syscalls_linux_i386_uses_i386_syscall_numbers() {
	root := os.join_path(os.vtmp_dir(), 'syscalls_i386_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import os\n\nfn main() {\n\tprintln(os.getwd())\n\tmut f := os.open(os.args[0]) or { return }\n\tf.seek(3, .start) or {}\n\tos.rm(os.args[0]) or {}\n}\n')!
	freestanding_c_file := os.join_path(root, 'i386_freestanding.c')
	i386_freestanding := os.exec([vexe, '-nocache', '-freestanding', '-os', 'linux', '-arch', 'i386',
		'-o', freestanding_c_file, source])
	assert i386_freestanding.exit_code == 0, i386_freestanding.output
	freestanding_c := os.read_file(freestanding_c_file)!
	assert freestanding_c.count('_start:') == 1
	assert freestanding_c.contains('call v_bare_tls_init')
	assert freestanding_c.contains('bare_i386_tls_layout(')
	c_file := os.join_path(root, 'i386_syscalls.c')
	i386_syscalls := os.exec([vexe, '-nocache', '-syscalls', '-os', 'linux', '-arch', 'i386', '-o',
		c_file, source])
	assert i386_syscalls.exit_code == 0, i386_syscalls.output
	c := os.read_file(c_file)!
	for name, nr in {
		'getcwd':   183
		'thr_self': 224
		'openat':   295
		'llseek':   140
		'unlink':   10
		'close':    6
	} {
		assert c.contains('bf_nr_${name} (((u64)(${nr})))'), 'bf_nr_${name} is not ${nr}'
	}
	assert !c.contains('bf_nr_getcwd (((u64)(79)))')
	assert c.contains('(i64)((i32)((u32)(rc)))'), 'bf_signed must sign extend on i386'
}

// test_freestanding_linux_i386_tls_layout_matches_the_linker runs the generated
// i386 TLS layout arithmetic on the host. Linkers place TLS variables relative to
// a thread pointer at start + roundup(memsz, p_align) (keeping p_vaddr modulo
// p_align), so TP must not sit right after memsz bytes: with
// `__thread long long b; __thread char a;` (memsz 9, align 8) ld.lld reads b at
// %gs:-16 and a at %gs:-8.
fn test_freestanding_linux_i386_tls_layout_matches_the_linker() {
	if !os.exists_in_system_path('cc') {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'freestanding_i386_tls_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn main() {\n\tprintln('hi')\n}\n")!
	c_file := os.join_path(root, 'main.c')
	build := os.exec([vexe, '-nocache', '-freestanding', '-os', 'linux', '-arch', 'i386', '-o',
		c_file, source])
	assert build.exit_code == 0, build.output
	c := os.read_file(c_file)!
	signature := 'multi_return_size_t_size_t_bool bare_i386_tls_layout(size_t image_mod, size_t memsz, size_t alignment) {'
	start := c.index(signature) or { panic('bare_i386_tls_layout definition is missing') }
	end := c.index_after('\n}\n', start) or { panic('bare_i386_tls_layout has no end') }
	harness := '#include <stddef.h>
#include <stdbool.h>
#include <stdio.h>
typedef struct { size_t arg0; size_t arg1; bool arg2; } multi_return_size_t_size_t_bool;
#define builtin__max_int 2147483647
#define builtin__bare_i386_tcb_size ((size_t)16)
${c[start..end + 3]}
int main(void) {
	size_t cases[][3] = {{0, 9, 8}, {0, 12, 4}, {4, 9, 8}, {0, 0, 1}, {0, 33, 32}, {3, 1, 4}};
	for (size_t i = 0; i < sizeof(cases) / sizeof(cases[0]); i++) {
		multi_return_size_t_size_t_bool r = bare_i386_tls_layout(cases[i][0], cases[i][1], cases[i][2]);
		printf("%zu %zu %d\\n", r.arg0, r.arg1, (int)r.arg2);
	}
	return 0;
}
'
	harness_file := os.join_path(root, 'harness.c')
	os.write_file(harness_file, harness)!
	exe := os.join_path(root, 'harness')
	cc := os.exec(['cc', '-o', exe, harness_file])
	assert cc.exit_code == 0, cc.output
	run := os.exec([exe])
	assert run.exit_code == 0, run.output
	// offset (TP - image start), TP alignment, valid. The image start keeps its
	// address modulo p_align: image_start = TP - offset.
	assert run.output.split_into_lines() == [
		'16 16 1', // b (8-aligned, offset 0) at TP-16, a at TP-8
		'12 16 1', // already a multiple of p_align
		'12 16 1', // p_vaddr % 8 == 4: TP - 12 is 4 modulo 8
		'0 16 1', // no PT_TLS
		'64 32 1', // p_align above the TCB alignment
		'1 16 1', // p_vaddr % 4 == 3, memsz 1: TP - 1 is 3 modulo 4
	]
}
