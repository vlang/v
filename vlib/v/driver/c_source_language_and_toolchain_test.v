module driver

import os
import time
import v.cmdexec
import v.modulecache
import v.pref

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

fn native_environment_keys(compiler string) []string {
	mut stats := CObjectCacheStats{}
	_, identity := c_object_compiler_identity(compiler, mut stats)
	flags := CObjectFlagPlan{}
	target := pref.host_target()
	return [
		identity,
		c_object_manifest_path('/cache', '/probe.o', compiler, [], target, mut stats),
		c_link_plan_path('/cache', [], &flags, '', '', false, '', [], target, compiler, false, mut stats),
		c_object_cache_name('/probe.o', compiler, [], [], target, false, mut stats),
		v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '', '', '', [], false, ''),
	]
}

fn test_native_cache_keys_cover_header_and_toolchain_environment() {
	compiler := os.find_abs_path_of_executable('clang') or { return }
	for name in ['CPATH', 'C_INCLUDE_PATH', 'CPLUS_INCLUDE_PATH', 'OBJC_INCLUDE_PATH', 'INCLUDE',
		'CL', '_CL_', 'WindowsSdkDir', 'WindowsSDKVersion', 'VCToolsInstallDir', 'UCRTVersion'] {
		saved := os.getenv_opt(name)
		os.setenv(name, '/first-sdk', true)
		first := native_environment_keys(compiler)
		assert native_environment_keys(compiler) == first
		os.setenv(name, '/second-sdk', true)
		second := native_environment_keys(compiler)
		for index, key in first {
			assert second[index] != key, '${name}, cache key ${index}'
		}
		$if !windows {
			// Windows removes environment variables when their value is empty.
			os.setenv(name, '', true)
			empty := native_environment_keys(compiler)
			os.unsetenv(name)
			unset := native_environment_keys(compiler)
			assert empty != unset, name
		}
		if value := saved {
			os.setenv(name, value, true)
		} else {
			os.unsetenv(name)
		}
	}
}

fn test_flag_object_rebuilds_when_header_search_environment_changes() ! {
	$if windows {
		return
	}
	compiler := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'c_object_environment_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	app := os.join_path(root, 'app')
	probe := os.join_path(app, 'probe')
	os.mkdir_all(probe)!
	os.write_file(os.join_path(app, 'v.mod'), "Module { name: 'app' }\n")!
	os.write_file(os.join_path(app, 'main.v'), 'import probe\nfn main() { println(probe.abi()) }\n')!
	os.write_file(os.join_path(probe, 'probe.c.v'), 'module probe\n#flag @VMODROOT/probe/abi.o\nfn C.probe_abi() int\npub fn abi() int { return C.probe_abi() }\n')!
	os.write_file(os.join_path(probe, 'abi.c'), '#include <probe_config.h>\nint probe_abi(void) { return PROBE_ABI; }\n')!
	for value in [1, 2] {
		sdk := os.join_path(root, 'sdk${value}')
		os.mkdir_all(sdk)!
		os.write_file(os.join_path(sdk, 'probe_config.h'), '#define PROBE_ABI ${value}\n')!
	}
	mut args := ['-cc', compiler]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << '-glibc'
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			args << ['-d', 'no_segfault_handler']
		}
	}
	for name in ['CPATH', 'C_INCLUDE_PATH'] {
		mut environment := os.environ()
		environment['VFLAGS'] = ''
		environment['CPATH'] = ''
		environment['C_INCLUDE_PATH'] = ''
		environment['VTMP'] = os.join_path(root, 'tmp_${name}')
		environment['V3CACHE'] = os.join_path(root, 'cache_${name}')
		program := os.join_path(root, 'program')
		for value in [1, 1, 2, 2, 1] {
			environment[name] = os.join_path(root, 'sdk${value}')
			result := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', program, app], @VEXEROOT, environment)
			assert result.exit_code == 0, result.output
			run := cmdexec.run(program, [])
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == value.str(), '${name}: ${run.output}'
		}
	}
}

fn test_compile_input_args_are_the_compile_args_without_output_inputs_and_link_options() {
	args := ['-std=gnu11', '-fPIC', '-B/tcc/lib', '-I/tcc/lib/include', '-L/tcc/lib', '-w',
		'-Werror=implicit-function-declaration', '-bt25', '-o', 'out', 'src.c', '/cache/builtin.o',
		'-DGC_THREADS=1', '-I', '/gc/include', '/tcc/lib/libgc.dylib', '-Wl,-rpath,/tcc/lib', '-ldl',
		'-lpthread', '-L', '/usr/local/lib', '-framework', 'Cocoa']
	assert v3_tcc_compile_input_args(args, 'src.c') == ['-std=gnu11', '-fPIC', '-B/tcc/lib',
		'-I/tcc/lib/include', '-w', '-Werror=implicit-function-declaration', '-DGC_THREADS=1',
		'-I', '/gc/include']
	// The own headers of TinyCC are joined to its `-B` with the separator of the host.
	tcc_include := os.join_path_single('/tcc/lib', 'include')
	first, system, own := v3_tcc_include_dirs(v3_tcc_compile_input_args(args, 'src.c'))
	assert first == ['/tcc/lib/include', '/gc/include']
	assert system == []
	assert own == [tcc_include]
	first_only, system_only, own_only := v3_tcc_include_dirs(['-B/tcc/lib', '-I/a', '-isystem',
		'/sys', '-isystem/other', '-I', '/b'])
	assert first_only == ['/a', '/b']
	assert system_only == ['/sys', '/other']
	assert own_only == [tcc_include]
}

fn test_has_include_names_are_found() {
	source := '#if __has_include(<wchar.h>)
#include <wchar.h>
#endif
#if defined(__has_include) && __has_include( "local/config.h" )
#endif
#if __has_include_next(<stdint.h>)
#endif
int __has_include_is_not_asked_here;
'
	assert v3_has_include_names(source) == ['wchar.h', 'local/config.h', 'stdint.h']
}

fn test_include_directories_of_the_environment_come_after_those_of_the_command() {
	saved := ['CPATH', 'C_INCLUDE_PATH'].map(os.getenv_opt(it))
	defer {
		for i, name in ['CPATH', 'C_INCLUDE_PATH'] {
			if value := saved[i] {
				os.setenv(name, value, true)
			} else {
				os.unsetenv(name)
			}
		}
	}
	os.setenv('CPATH', ['/env/first', '', '/env/second', '/env/first'].join(os.path_delimiter),
		true)
	assert v3_environment_dirs('CPATH') == ['/env/first', '/env/second']
	os.unsetenv('CPATH')
	assert v3_environment_dirs('CPATH') == []
	// A relative directory is joined to the build directory with the separator of the host.
	assert v3_tcc_absolute_include_dirs(['/a', 'inc', '../shared', '/a'], '/build/dir') == [
		'/a',
		os.norm_path('/build/dir/inc'),
		os.norm_path('/build/shared'),
	]
	// TinyCC searches the directories of `-I`, of CPATH, of `-isystem`, of
	// C_INCLUDE_PATH and its own, in that order, and then those of the system.
	os.setenv('CPATH', '/env/cpath', true)
	os.setenv('C_INCLUDE_PATH', '/env/c_include', true)
	manager := modulecache.new_manager(os.join_path(os.vtmp_dir(), 'v3_driver_tcc_search_${os.getpid()}'),
		'salt', false, '', '')
	search := v3_tcc_include_search(&manager, '/nonexistent/tcc', ['-B/tcc/lib', '-isystem', '/sys',
		'-I/option'], '/build/dir')
	assert search.dirs == ['/option', '/env/cpath', '/sys', '/env/c_include',
		os.join_path_single('/tcc/lib', 'include')]
	assert search.frameworks == []
	assert search.absent == []
}
