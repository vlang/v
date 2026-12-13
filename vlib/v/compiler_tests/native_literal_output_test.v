module main

import os
import v.cmdexec
import v.pref
import v.util.vtest.native_fixture

const native_literal_compiler = os.join_path(os.vtmp_dir(), 'native_literal_v_${os.getpid()}')

fn testsuite_end() {
	os.rm(native_literal_compiler) or {}
}

fn supports_native_literal_output_tests() bool {
	return (os.user_os() == 'linux' && pref.host_arch() in ['amd64', 'arm64'])
		|| (os.user_os() == 'macos' && pref.host_arch() == 'arm64')
}

fn compile_native_literal(args []string) os.Result {
	return native_fixture.run(pref.host_arch(), @VEXE, native_literal_compiler, [
		@VEXE,
		...args,
	])
}

fn test_native_literal_output_preserves_bytes_streams_and_reduced_runtime() {
	if !supports_native_literal_output_tests() {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native literal output ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	programs := [
		"println('Hello, World!')",
		"fn main() { print(''); eprint('') }",
		"fn main() { print(''); print('100% λ\\n'); eprint('err\\x00or'); println('a\\x00b'); eprintln('done'); println('') }",
		"module main\nfn main() { println(r'raw \\n'); print('\\t\\r\\n'); eprintln('привет') }",
	]
	stdout := ['Hello, World!\n', '', '100% λ\na\x00b\n\n', 'raw \\n\n\t\r\n']
	stderr := ['', '', 'err\x00ordone\n', 'привет\n']
	mut binaries := []string{}
	for index, program in programs {
		source := os.join_path(root, 'main.v')
		os.write_file(source, program)!
		for mode in ['', '-prod'] {
			output := os.join_path(root, 'hello_${index}_${mode}')
			mut args := ['-b', 'native', '-gc', 'none', '-o', output]
			if mode != '' { args << mode }
			args << source
			compiled := compile_native_literal(args)
			assert compiled.exit_code == 0, compiled.output
			out := os.join_path(root, 'stdout')
			err := os.join_path(root, 'stderr')
			run := cmdexec.run('sh', ['-c',
				'${os.quoted_path(output)} >${os.quoted_path(out)} 2>${os.quoted_path(err)}'])
			assert run.exit_code == 0, run.output
			assert os.read_file(out)! == stdout[index], '${index}: ${mode}'
			assert os.read_file(err)! == stderr[index], '${index}: ${mode}'
			$if linux && arm64 {
				// The ELF linker may add a 64 KiB segment alignment gap. Bound the
				// runtime sections directly so the gap does not count as runtime.
				sections := cmdexec.run('size', ['-B', output])
				assert sections.exit_code == 0, sections.output
				lines := sections.output.split_into_lines()
				assert lines.len >= 2, sections.output
				columns := lines[1].fields()
				assert columns.len >= 4, sections.output
				section_size := columns[3].int()
				assert section_size > 0 && section_size < 16 * 1024, '${index}: ${mode}: runtime grew'
			} $else {
				assert os.file_size(output) < 65536, '${index}: ${mode}: runtime grew'
			}
			binaries << os.file_name(output)
		}
	}
	symbols := cmdexec.run_in('nm', ['-A', ...binaries], root)
	assert symbols.exit_code == 0, symbols.output
	for line in symbols.output.split_into_lines() {
		assert !line.contains('array_get'), line
		assert !line.contains('__autostr'), line
		assert !line.contains('print_backtrace'), line
		$if linux && arm64 {
			assert !line.ends_with(' v_memory_panic'), line
		}
	}
}

fn test_native_nonliteral_and_debug_programs_keep_ordinary_runtime() {
	if !supports_native_literal_output_tests() {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native literal fallback ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	mut artifacts := []string{}
	for index, program in [
		"fn main() { text := 'hello'; println(text) }",
		"fn init() { print('init:') }\nfn main() { println('hello') }",
		"fn main() { println('hello') }",
	] {
		os.write_file(source, program)!
		output := os.join_path(root, 'hello_${index}')
		mut args := ['-b', 'native', '-o', output]
		if index == 2 { args << '-g' }
		args << source
		compiled := compile_native_literal(args)
		assert compiled.exit_code == 0, compiled.output
		run := cmdexec.run(output, []string{})
		assert run.exit_code == 0, run.output
		assert run.output == if index == 1 { 'init:hello\n' } else { 'hello\n' }
		artifacts << os.file_name(output)
	}
	object := os.join_path(root, 'hello.o')
	compiled := compile_native_literal(['-b', 'native', '-o', object, source])
	assert compiled.exit_code == 0, compiled.output
	artifacts << os.file_name(object)
	symbols := cmdexec.run_in('nm', ['-A', ...artifacts], root)
	assert symbols.exit_code == 0, symbols.output
	lines := symbols.output.split_into_lines()
	for artifact in artifacts {
		$if linux && arm64 {
			// ARM64 executable dead stripping can remove the backtrace function.
			assert lines.any(it.starts_with('${artifact}:') && it.ends_with(' v_memory_panic')), artifact
		} $else {
			assert lines.any(it.starts_with('${artifact}:') && it.contains('print_backtrace')), artifact
		}
	}
}

fn test_native_literal_output_retries_short_writes_and_stops_on_error() {
	if !supports_native_literal_output_tests() {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native literal short writes ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	hook := os.join_path(root, 'short_write' + $if macos { '.dylib' } $else { '.so' })
	c_source := os.join_path(root, 'short_write.c')
	mut hook_source := '#include <unistd.h>
static ssize_t short_write(int fd, const void *p, size_t n) {
    static int failed;
    if (fd == 1 && !failed++) return -1;
    return write(fd, p, n > 2 ? 2 : n);
}
__attribute__((used, section("__DATA,__interpose")))
static const struct { const void *replacement; const void *original; } hook = {
    (const void *)short_write, (const void *)write
};
'
	mut link_flags := ['-dynamiclib']
	$if linux {
		hook_source = '#include <unistd.h>
#include <sys/syscall.h>
ssize_t write(int fd, const void *p, size_t n) {
    static int failed;
    if (fd == 1 && !failed++) return -1;
    return syscall(SYS_write, fd, p, n > 2 ? 2 : n);
}
'
		link_flags = ['-shared', '-fPIC']
	}
	os.write_file(c_source, hook_source)!
	linked := cmdexec.run('cc', [...link_flags, '-o', hook, c_source])
	assert linked.exit_code == 0, linked.output
	source := os.join_path(root, 'main.v')
	os.write_file(source, "fn main() { print('discard'); print('a\\x00b λ'); eprintln('stderr') }")!
	preload := $if macos { 'DYLD_INSERT_LIBRARIES' } $else { 'LD_PRELOAD' }
	// Linux splits LD_PRELOAD on spaces before expanding $ORIGIN.
	preload_path := $if macos { hook } $else { r'$ORIGIN/short_write.so' }
	for mode in ['', '-prod'] {
		output := os.join_path(root, 'hello_${mode}')
		mut args := ['-b', 'native', '-o', output]
		if mode != '' { args << mode }
		args << source
		compiled := compile_native_literal(args)
		assert compiled.exit_code == 0, compiled.output
		out := os.join_path(root, 'stdout')
		err := os.join_path(root, 'stderr')
		run := cmdexec.run_with_timeout('sh', ['-c',
			'${preload}=${os.quoted_path(preload_path)} ${os.quoted_path(output)} >${os.quoted_path(out)} 2>${os.quoted_path(err)}'], 5000)
		assert run.exit_code == 0, run.output
		assert os.read_file(out)! == 'a\x00b λ', mode
		assert os.read_file(err)! == 'stderr\n', mode
	}
}
