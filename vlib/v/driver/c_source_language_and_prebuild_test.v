module driver

import os
import time
import v.cmdexec

// source_language_test_compiles_cpp reports whether `compiler` can compile C++. A C
// compiler driver such as gcc runs a separately installed C++ front end (cc1plus),
// which an image may lack.
fn source_language_test_compiles_cpp(compiler string, root string) bool {
	probe := os.join_path(root, 'cpp_probe.cpp')
	os.write_file(probe, 'template<int N> int probe() { return N; }\nint value() { return probe<0>(); }\n') or {
		return false
	}
	return cmdexec.run(compiler, ['-fsyntax-only', '-x', 'c++', probe]).exit_code == 0
}

fn run_source_language_fixture(compiler string, source string) os.Result {
	mut args := ['-gc', 'none', '-nocache', '-no-retry-compilation', '-cc', compiler]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-d', 'glibc']
		}
	}
	return cmdexec.run(os.join_path(@VMODROOT, 'v'), [...args, 'run', source])
}

fn test_joined_cpp_hashflag_selects_language_and_links_runtime() {
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	compiler := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' }) or {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v joined cpp flag ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	if !source_language_test_compiles_cpp(compiler, root) {
		return
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'joined_cpp_flag' }\n")!
	os.write_file(os.join_path(root, 'joined.c'), '#include <string>
extern "C" int joined_cpp_probe(void) { std::string value(128, \'v\'); return int(value.size()); }
')!
	os.write_file(os.join_path(root, 'separated.c'), '#include <string>
extern "C" int separated_cpp_probe(void) { std::string value(129, \'v\'); return int(value.size()); }
')!
	os.write_file(os.join_path(root, 'probe.h'), 'int joined_cpp_probe(void);\nint separated_cpp_probe(void);\n')!
	source := os.join_path(root, 'main.c.v')
	for extension in ['c', 'o'] {
		os.write_file(source, 'module main

#flag -xc++ "@VMODROOT/joined.${extension}" -xnone
#flag -x c++ "@VMODROOT/separated.${extension}" -xnone
#include "@VMODROOT/probe.h"

fn C.joined_cpp_probe() int
fn C.separated_cpp_probe() int

fn main() {
	assert C.joined_cpp_probe() == 128
	assert C.separated_cpp_probe() == 129
}
')!
		result := run_source_language_fixture(compiler, source)
		assert result.exit_code == 0, '${extension}: ${result.output}'
	}
}

fn test_joined_explicit_cpp_language_compiles_c_named_source() {
	compiler := os.find_abs_path_of_executable('clang') or {
		os.find_abs_path_of_executable('gcc') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'v joined source language ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	if !source_language_test_compiles_cpp(compiler, root) {
		return
	}
	source := os.join_path(root, 'template.c')
	os.write_file(source, 'template<typename T> T identity(T value) { return value; }\nint main() { return identity(0); }\n')!
	joined := ['-xc++', source]
	separated := ['-x', 'c++', source]
	assert c_source_language_flags(joined) == joined
	assert c_source_language_flags(separated) == separated
	result := cmdexec.run(compiler, ['-fsyntax-only', ...joined])
	assert result.exit_code == 0, result.output
}

fn test_flag_c_sources_keep_c_language_beside_cpp_sources() {
	compiler := os.find_abs_path_of_executable('gcc') or {
		os.find_abs_path_of_executable('clang') or { return }
	}
	root := os.join_path(os.vtmp_dir(), 'v c source language ${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	if !source_language_test_compiles_cpp(compiler, root) {
		return
	}
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'c_language_probe' }\n")!
	os.write_file(os.join_path(root, 'my_test_cshim.c'), '#ifdef __cplusplus\n#error expected C language\n#endif\nint probe_is_c_mode(void) { return _Generic(0, int: 101, default: 0); }\n')!
	os.write_file(os.join_path(root, 'my_test_cppshim.C'), 'template<typename T> int cpp_probe(T) { return 202; }\nextern "C" int probe_is_cpp_mode(void) { return cpp_probe(0); }\n')!
	os.write_file(os.join_path(root, 'probe.h'), 'int probe_is_c_mode(void);\nint probe_is_cpp_mode(void);\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, 'module main\n#flag "@VMODROOT/my_test_cshim.c"\n#flag "@VMODROOT/my_test_cppshim.C"\n#include "@VMODROOT/probe.h"\nfn C.probe_is_c_mode() int\nfn C.probe_is_cpp_mode() int\nfn main() {\n\tassert C.probe_is_c_mode() == 101\n\tassert C.probe_is_cpp_mode() == 202\n}\n')!
	result := run_source_language_fixture(compiler, source)
	assert result.exit_code == 0, result.output
	// Simulate a Windows 8.3 alias changing the extension to .C after language
	// selection. C11's _Generic must still reach the compiler in C mode.
	alias := os.join_path(root, 'MY_TES~1.C')
	c_source := os.join_path(root, 'my_test_cshim.c')
	os.cp(c_source, alias)!
	mut args := ['-std=c11', '-fsyntax-only']
	args << c_source_language_flags([c_source]).map(if it == c_source { alias } else { it })
	aliased := cmdexec.run(compiler, args)
	assert aliased.exit_code == 0, aliased.output
}

// The objects that prebuild_c_link_objects builds ahead of the link loop are those that the
// loop reads, with the languages that `-x` flags give their sources.
fn test_c_link_object_jobs_follow_the_language_flags_of_the_link_loop() {
	flags := ['first.o', '-x', 'c++', 'second.o', '-D', 'third.o', '-xc', 'fourth.o', '-lm', 'fifth.o']
	jobs := c_link_object_jobs(flags, 1, 'objective-c')
	assert jobs.map(it.index) == [3, 7, 9]
	assert jobs.map(it.path) == ['second.o', 'fourth.o', 'fifth.o']
	assert jobs.map(it.language) == ['c++', 'c', 'c']
	assert c_link_object_jobs(flags, 0, '').map(it.language) == ['', 'c++', 'c', 'c']
}

// Two threads must not build one object: the lock of an object belongs to the process.
fn test_c_link_object_jobs_list_an_object_once() {
	flags := ['sub/a.o', 'b.o', '-x', 'c', 'sub/a.o', '-x', 'none', 'b.o', 'c.o']
	jobs := c_link_object_jobs(flags, 0, '')
	assert jobs.map(it.path) == ['sub/a.o', 'b.o', 'c.o']
	assert jobs.map(it.index) == [0, 1, 8]
}

// A cold build compiles the native objects of its `#flag` lines ahead of the link loop,
// several at a time, and links what it compiled.
fn test_cold_build_links_the_objects_that_it_compiles_ahead() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'c_link_object_prebuild_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	mut program := 'module main\n'
	for i in 0 .. 4 {
		os.write_file(os.join_path(root, 'part${i}.c'), 'int part${i}(void) { return ${i + 1}; }\n')!
		program += '#flag @DIR/part${i}.o\nfn C.part${i}() int\n'
	}
	program += 'fn main() {\n\tprintln(C.part0() + C.part1() + C.part2() + C.part3())\n}\n'
	source := os.join_path(root, 'main.v')
	os.write_file(source, program)!
	binary := os.join_path(root, 'main')
	mut flags := ['-cc', 'cc', '-v']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			flags << '-glibc'
		}
	}
	built := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-o', binary, source], root, {
		'VFLAGS':  ''
		'VJOBS':   '2'
		'VTMP':    os.join_path(root, 'tmp')
		'V3CACHE': os.join_path(root, 'cache')
	})
	assert built.exit_code == 0, built.output
	// The runtime's own objects (the GC helpers) are compiled too.
	misses := built.output.split_into_lines().filter(it.contains('C object cache misses'))
	assert misses.len == 1 && misses[0].all_after('misses').trim_space().int() >= 4, built.output
	assert cmdexec.run(binary, []).output.trim_space() == '10'
}
