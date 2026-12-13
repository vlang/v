module driver

import crypto.sha256
import os
import time
import v.cmdexec
import v.flat
import v.gen.c as cgen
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

fn test_missing_native_library_checks_only_positional_library_files() {
	root := os.join_path(os.vtmp_dir(), 'v native library flags ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	for suffix in ['.a', '.so', '.so.1', '.dylib', '.dll', '.lib', '.tbd'] {
		path := os.join_path(root, 'native' + suffix)
		assert v3_missing_c_link_library([path], false) or { '' } == path
		for option in ['-I', '-L', '-F', '-D', '-U', '-include', '-isystem', '-isysroot', '-o',
			'-x', '-l', '-Xlinker'] {
			assert v3_missing_c_link_library([option, path], false) == none
		}
		for prefix in ['-I', '-L', '-DNAME=', '-Wl,'] {
			assert v3_missing_c_link_library([prefix + path], false) == none
		}
		os.write_file(path, 'existing library')!
		assert v3_missing_c_link_library([path], false) == none
	}
	assert v3_missing_c_link_library(['-lmissing', '-Lmissing', 'missing.c', 'missing.o'], false) == none
}

fn test_native_library_checks_preserve_msvc_names_and_options() {
	assert v3_missing_c_link_library(['kernel32.lib'], true) == none
	assert v3_missing_c_link_library(['kernel32.lib'], false) == none
	assert v3_missing_c_link_library(['/OUT:program.dll', '/Iinclude.lib'], true) == none
	assert v3_missing_c_link_library(['C:/v/missing.lib'], true) or { '' } == 'C:/v/missing.lib'
}

fn test_missing_native_library_reports_the_required_file() {
	root := os.join_path(os.vtmp_dir(), 'v missing native library ${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or { panic(err) }
	}
	source := os.join_path(root, 'main.c.v')
	output := os.join_path(root, 'main' + $if windows { '.exe' } $else { '' })
	os.write_file(source, 'module main\n#flag "@DIR/libmissing.a"\nfn main() {}\n')!
	compiler := $if windows { 'gcc' } $else { 'cc' }
	result := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-cc', compiler,
		'-o', output, source], root, {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
	assert result.exit_code == 1, result.output
	assert result.output.contains('C library file `'), result.output
	assert result.output.contains('libmissing.a` was not found.'), result.output
	assert result.output.contains('Build or restore this native library'), result.output
	assert !os.exists(output)
	generated_c := os.join_path(root, 'main.c')
	generated := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-o', generated_c, source])
	assert generated.exit_code == 0, generated.output
	assert os.is_file(generated_c)
	generated_object := os.join_path(root, 'main.o')
	object := cmdexec.run(@VEXE, ['-nocache', '-gc', 'none', '-cc', compiler, '-o', generated_object,
		source])
	assert object.exit_code == 0, object.output
	assert os.is_file(generated_object)
	os.write_file(source, 'module main\nfn main() {}\n')!
	missing := os.join_path(root, 'another missing.a')
	for option in ['-cflags', '-ldflags', 'CFLAGS'] {
		mut args := ['-nocache', '-gc', 'none', '-cc', compiler, '-o', output]
		mut environment := {
			'VFLAGS':  ''
			'VOSARGS': ''
		}
		if option == 'CFLAGS' {
			environment['CFLAGS'] = '"${missing}"'
		} else {
			args << [option, '"${missing}"']
		}
		args << source
		failed := cmdexec.run_in_merged_with_env(@VEXE, args, root, environment)
		assert failed.exit_code == 1, failed.output
		assert failed.output.contains('C library file `${missing}` was not found.'), failed.output
	}
}

// The steps the driver takes after the link are shown with `-showcc` and `-v`, with the same
// `  > ` prefix as the compiler command line.

fn test_step_lines_use_the_prefix_of_the_compiler_command() {
	assert post_link_step_line('mv a b') == '  > mv a b'
}

fn test_the_move_step_names_both_files() {
	assert post_link_move_step('/t/.p.tmp', '/t/p') == 'mv /t/.p.tmp /t/p'
}

fn test_macos_steps_are_the_commands_that_are_run() {
	assert macos_codesign_step('/t/p') == 'codesign -f -s - /t/p'
	assert macos_in_process_codesign_step('/t/p').contains('codesign -f -s - /t/p')
	assert macos_dsym_step('/usr/bin/dsymutil', '/t/p', '/t/p.dSYM') == '/usr/bin/dsymutil /t/p -o /t/p.dSYM'
	assert macos_dsym_move_step('/t/.p.dSYM', '/t/p.dSYM') == 'mv /t/.p.dSYM /t/p.dSYM'
}

fn test_windows_manifest_step_names_the_sidecar_and_the_action() {
	assert windows_manifest_step('C:/t/p.exe', .write).starts_with('write C:/t/p.exe.manifest')
	assert windows_manifest_step('C:/t/p.exe', .remove_for_msvc).starts_with('rm C:/t/p.exe.manifest')
	assert windows_manifest_step('C:/t/p.exe', .remove_for_msvc).contains('MSVC')
	embedded := windows_manifest_step('C:/t/p.exe', .remove_for_embedded)
	assert embedded.starts_with('rm C:/t/p.exe.manifest')
	assert embedded.contains('embeds a manifest')
}

// shown_path is `path` the way a step line shows it: every argument of a step goes through
// cmdexec.display, which quotes one that has a space or another character a shell reads.
fn shown_path(path string) string {
	return cmdexec.display('mv', [path]).all_after('mv ')
}

// move_lines_to returns the lines of a build's output that show a move to `target`.
fn move_lines_to(output string, target string) []string {
	return output.split_into_lines().filter(it.starts_with('  > mv ')
		&& it.ends_with(' ' + shown_path(target)))
}

fn test_a_path_is_matched_the_way_it_is_shown() {
	assert shown_path('/t/p') == '/t/p'
	spaced := shown_path('/t dir/p')
	assert spaced != '/t dir/p' && spaced.contains('/t dir/p'), spaced
	output := '  > cc -o out src.c\n  > mv ${shown_path('/t dir/.p.tmp')} ${spaced}\n'
	assert move_lines_to(output, '/t dir/p').len == 1
	assert move_lines_to(output, '/t dir/other').len == 0
}

// fastc_unavailable says why this compiler or this host cannot build with FastC, or '' when the
// failure is something else. A compiler built with `-d skip_fastc` has no FastC, and the TinyCC
// path needs the bundled TinyCC.
fn fastc_unavailable(output string) string {
	if output.contains('fastc support is not compiled into this v3 executable') {
		return 'FastC is not compiled into this compiler'
	}
	if output.contains('fastc requires the bundled TinyCC executable') {
		return 'the bundled TinyCC is not here'
	}
	return ''
}

// Every path that puts the output in place reports its move: the C backend, FastC with TinyCC and
// FastC with Clang each return their own result, and the Clang one used to leave the step out.
fn test_showcc_prints_the_move_that_puts_the_output_in_place() {
	// The directory has a space in its name, so the move is shown with quoted paths; a plain
	// path is checked at the end. The temporary directory itself may have a space as well.
	root := os.join_path(os.vtmp_dir(), 'post link steps ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() { println("linked") }')!
	mut executable := os.join_path(root, 'program')
	$if windows {
		executable += '.exe'
	}
	assert shown_path(executable) != executable, 'the path has nothing to quote: ${executable}'
	mut toolchains := [[]string{}]
	$if !windows {
		toolchains << ['-b', 'fastc']
		if os.exists_in_system_path('clang') {
			toolchains << ['-b', 'fastc', '-cc', 'clang']
		} else {
			println('not run: -b fastc -cc clang (no clang on PATH)')
		}
	}
	mut ran := []string{}
	for toolchain in toolchains {
		name := if toolchain.len == 0 { 'the C backend' } else { toolchain.join(' ') }
		for flag in ['-showcc', '-v'] {
			os.rm(executable) or {}
			result := os.exec([@VEXE, ...toolchain, flag, '-gc', 'none', '-nocache', '-o', executable,
				source])
			if result.exit_code != 0 && toolchain.len > 0 {
				why := fastc_unavailable(result.output)
				if why != '' {
					println('not run: ${name} (${why})')
					break
				}
			}
			assert result.exit_code == 0, '${name} ${flag}:\n${result.output}'
			lines := result.output.split_into_lines()
			mv_lines := move_lines_to(result.output, executable)
			assert mv_lines.len == 1, '${name} ${flag}: expected one move line, got ${mv_lines}\n${result.output}'
			// It comes after the line of the compiler that made the file.
			compile_at := lines.index(lines.filter(it.starts_with('  > ') && !it.starts_with('  > mv '))[0])
			assert lines.index(mv_lines[0]) > compile_at, '${name} ${flag}'
			ran << '${name} ${flag}'
		}
	}
	// The C backend is never passed over, so a run in which nothing was checked cannot pass.
	assert ran.contains('the C backend -showcc')
	assert ran.contains('the C backend -v')
	checked := ran.join(', ')
	println('checked: ${checked}')
	// A path with nothing to quote is shown as it is.
	plain_root := os.join_path(root, 'plain')
	os.mkdir_all(plain_root)!
	plain_source := os.join_path(plain_root, 'main.v')
	os.write_file(plain_source, 'fn main() { println("linked") }')!
	working_dir := os.getwd()
	os.chdir(plain_root)!
	plain_name := $if windows { 'plain_program.exe' } $else { 'plain_program' }
	plain := os.exec([@VEXE, '-showcc', '-gc', 'none', '-nocache', '-o', plain_name, 'main.v'])
	os.chdir(working_dir)!
	assert plain.exit_code == 0, plain.output
	plain_moves := plain.output.split_into_lines().filter(it.starts_with('  > mv ')
		&& it.ends_with(' ${plain_name}'))
	assert plain_moves.len == 1, plain.output
	// Without the flags the build says nothing of it.
	os.rm(executable) or {}
	quiet := os.exec([@VEXE, '-gc', 'none', '-nocache', '-o', executable, source])
	assert quiet.exit_code == 0, quiet.output
	assert !quiet.output.contains('  > '), quiet.output
}

fn test_tcc_dependency_scan_tracks_native_helper_headers() {
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(tcc) {
		return
	}
	if cmdexec.run(tcc, ['-v']).exit_code != 0 {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'tcc_native_dependencies_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	header := os.join_path(root, 'helper.h')
	source := os.join_path(root, 'helper.c')
	os.write_file(header, '#define HELPER_VALUE 42\n')!
	os.write_file(source, '#include "helper.h"\nint helper(void) { return HELPER_VALUE; }\n')!
	deps := c_object_dependencies(tcc, [], source)
	assert !deps.used_fallback
	// TinyCC on Windows names a quoted include by the directory of its includer
	// with `/` separators (`D:/dir/helper.h`), so compare real paths.
	files := deps.files.map(os.real_path(it))
	assert os.real_path(source) in files, deps.files.str()
	assert os.real_path(header) in files, deps.files.str()
}

fn test_macos_tcc_accepts_generated_c_objects_but_rejects_foreign_objects() {
	root := os.join_path(os.vtmp_dir(), 'tcc_object_provenance_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'helper.c')
	request := os.join_path(root, 'helper.o')
	resolved := [os.join_path(root, 'cache', 'helper_content_hash.o')]
	os.write_file(source, 'int helper(void) { return 42; }\n')!
	assert !v3_tcc_link_has_incompatible_objects(resolved, [request], '/tools/tcc.exe')
	assert v3_tcc_link_has_incompatible_objects(resolved, [request], 'clang')
	assert v3_tcc_link_has_incompatible_objects(resolved, [], '/tools/tcc.exe')
	os.write_file(request, 'prebuilt object')!
	assert v3_tcc_link_has_incompatible_objects(resolved, [request], '/tools/tcc.exe')
}

fn native_inputs_of(a &flat.FlatAst, user_c_flags []string) cgen.CacheNativeInputs {
	return cgen.cache_native_inputs(a, @VEXEROOT, pref.host_target(), user_c_flags, map[string]string{},
		map[string]bool{})
}

fn test_user_native_inputs_require_a_compiler_dependency_manifest() {
	mut a := flat.FlatAst.new()
	assert native_inputs_of(&a, []string{}).user_supplied == ''
	assert native_inputs_of(&a, ['-include', 'native.h']).user_supplied == 'native.h'
	for directive in ['include', 'insert', 'preinclude', 'postinclude'] {
		mut included := flat.FlatAst.new()
		included.add_val(.file, '/project/main.v')
		included.add_node(flat.Node{ kind: .directive, value: directive, typ: flat.source_type_id('"native.h"') })
		assert native_inputs_of(&included, []string{}).user_supplied == '"native.h"'
	}
	for flags in [['-I', '/project/include'], ['-I/project/include'], ['-isystem/project/include'],
		['-include=/project/forced.h'], ['/project/native.o'], ['@/project/c_flags.rsp']] {
		assert native_inputs_of(&a, flags).user_supplied != '', flags.str()
	}
	mut flagged := flat.FlatAst.new()
	flagged.add_val(.file, '/project/main.v')
	flagged.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I /project/include') })
	assert native_inputs_of(&flagged, []string{}).user_supplied == '/project/include'
	mut packaged := flat.FlatAst.new()
	packaged.add_val(.file, '/project/main.v')
	packaged.add_node(flat.Node{ kind: .directive, value: 'pkgconfig', typ: flat.source_type_id('sdl2') })
	assert native_inputs_of(&packaged, []string{}).user_supplied == '#pkgconfig sdl2'
}

fn test_shipped_and_system_native_inputs_keep_the_caches() {
	helper := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'flat', 'flat_payload_helpers.h'))
	mut a := flat.FlatAst.new()
	a.add_val(.file, '/project/main.v')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<stddef.h>') })
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"@VEXEROOT/vlib/v/flat/flat_payload_helpers.h"') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I @VEXEROOT/thirdparty/stdatomic/nix -lm -DV_NATIVE_TEST=1') })
	// A module shipped with V may leave a header to the C compiler's search path.
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'os', 'os.c.v'))
	a.add_val(.module_decl, 'os')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"not_shipped_system_header.h"') })
	a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('-I/opt/native/include') })
	inputs := native_inputs_of(&a, ['-g', '-O2', '-D GC_THREADS=1', '-lm'])
	assert inputs.user_supplied == ''
	assert inputs.module_inputs['main'] == [helper]
	assert 'os' !in inputs.module_inputs
}

fn test_parallel_c_generation_leaves_native_header_ownership_to_c_compiler() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "not_present/native.h"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "not_present/native.h" may contain shared state'
	assert header.contains('#include "not_present/native.h"')
	root := os.join_path(os.vtmp_dir(), 'parallel_user_header_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	user_header := os.join_path(root, 'native.h')
	os.write_file(user_header, 'static inline int native_value(void) { return 1; }\n')!
	user_prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${user_header}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	_, user_reason := v3_parallel_c_declaration_header(user_prefix, @VEXEROOT)
	assert user_reason == 'native include "${user_header}" may contain shared state'
}

fn test_parallel_c_generation_keeps_stateless_interfaces() {
	for path in ['os/fd_poll.h', 'builtin/track_heap_checks.h'] {
		helper := os.join_path(@VEXEROOT, 'vlib', path)
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == ''
		assert header.contains('#include "${helper}"')
		assert !header.contains('v_os_fd_poll_revents')
		// A Windows path can separate its parts with `\`, as `D:\v\vlib\os/fd_poll.h`.
		windows_spelling := prefix.replace(helper, helper.replace('/', '\\'))
		_, windows_reason := v3_parallel_c_declaration_header(windows_spelling, @VEXEROOT)
		assert windows_reason == ''
	}
}

fn test_parallel_c_generation_reports_first_opaque_include() {
	prefix := '#include "outside_native_directives.h"\n/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include <stdio.h>\n# include "first.h"\n#include "second.h"\nstatic int native_state;\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "first.h" may contain shared state'
	assert header.contains('# include "first.h"')
	assert header.contains('#include "second.h"')
}

fn test_parallel_c_generation_names_spaced_and_macro_includes() {
	for argument in ['"native.h"', 'NATIVE_HEADER'] {
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n  # \tinclude\t${argument}\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		_, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == 'native include ${argument} may contain shared state'
	}
}

fn test_parallel_c_generation_allows_angle_includes() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include <stdio.h>\n# include <stdint.h>\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == ''
	assert header.contains('#include <stdio.h>')
	assert header.contains('# include <stdint.h>')
}

fn test_parallel_c_generation_explains_native_static_state() {
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\nstatic int native_state;\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	_, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native C declarations may contain shared state'
}

fn test_parallel_c_generation_keeps_shipped_headers_opaque() {
	helper := os.join_path(@VEXEROOT, 'vlib', 'v', 'flat', 'flat_payload_helpers.h')
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n#include <stdio.h>\n/* V3CACHE_NATIVE_DIRECTIVES_END */\nvoid main__main(void);\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "${helper}" may contain shared state'
	assert header.contains('#include "${helper}"')
	assert !header.contains('v_flat_payload_ptr_get')
	assert header.contains('#include <stdio.h>')
}

fn preprocess_native_signal_probes(root string, cases []string) ![]string {
	mut inputs := []string{cap: cases.len}
	for index, code in cases {
		path := os.join_path(root, 'signal_probe_${index}.c')
		os.write_file(path, 'signal_probe_begin_${index}\n${code}\nsignal_probe_end_${index}\n')!
		inputs << path
	}
	result := cmdexec.run('cc', ['-E', '-P', '-x', 'c', ...inputs])
	assert result.exit_code == 0, result.output
	mut outputs := []string{cap: cases.len}
	for index in 0 .. cases.len {
		begin := 'signal_probe_begin_${index}\n'
		end := '\nsignal_probe_end_${index}'
		assert result.output.contains(begin), result.output
		output := result.output.all_after(begin)
		assert output.contains(end), result.output
		outputs << output.all_before(end)
	}
	return outputs
}

fn test_parallel_c_generation_keeps_segfault_handler_state_in_owner() ! {
	$if bsd || linux {
		helper := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
		assert reason == 'native include "${helper}" may contain shared state'
		assert header.contains('#include "${helper}"')
		root := os.join_path(os.vtmp_dir(), 'parallel_segfault_header_${os.getpid()}_${time.now().unix_nano()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		linkage_cleanup := '\n#if defined(V_SEGFAULT_HANDLER_INSTALL_LINKAGE) || defined(V_SEGFAULT_HANDLER_SCOPE)\n#error leaked installer linkage macro\n#endif\n'
		runtime_header := '#include "${helper}"\n' + linkage_cleanup
		// Body units get a declaration, the owner keeps the handler state,
		// and the standalone translation unit retains internal linkage.
		outputs := preprocess_native_signal_probes(root, [
			'#define V_PARALLEL_CC 1\n' + header + linkage_cleanup,
			'#define V_PARALLEL_CC 1\n#define V_PARALLEL_CC_OUT_0 1\n' + runtime_header,
			runtime_header,
		])!
		non_owner := outputs[0]
		assert non_owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv);'), non_owner
		assert !non_owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), non_owner
		for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed',
			'v_segfault_signal_handler'] {
			assert !non_owner.contains(name), non_owner
		}
		owner := outputs[1]
		assert owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), owner
		assert !owner.contains('static void v_install_segfault_handler('), owner
		for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed'] {
			assert owner.contains(name), owner
		}
		monolithic := outputs[2]
		assert monolithic.contains('static void v_install_segfault_handler('), monolithic
	}
}

fn test_parallel_c_generation_splits_with_the_segfault_handler() {
	helper := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
	prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${helper}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
	header, reason := v3_parallel_c_declaration_header(prefix, @VEXEROOT)
	assert reason == 'native include "${helper}" may contain shared state'
	assert header.contains('#include "${helper}"')
	assert !header.contains('void v_install_segfault_handler(void* fallback, void* main_argv);')
}

fn test_native_dependency_list_uses_compiler_manifest_without_reading_headers() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native_manifest_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	header := os.join_path(root, 'native.h')
	nested := os.join_path(root, 'nested.h')
	os.write_file(header, '#include "nested.h"\n')!
	os.write_file(nested, '#define VALUE 3\n')!
	os.chmod(header, 0o000)!
	os.chmod(nested, 0o000)!
	defer {
		os.chmod(header, 0o644) or {}
		os.chmod(nested, 0o644) or {}
		os.rmdir_all(root) or { panic(err) }
	}
	compiler := os.join_path(root, 'cc')
	manifest := 'v3cache: ${os.quoted_path(header)} ${os.quoted_path(nested)}'
	os.write_file(compiler, '#!/bin/sh\nfor input do dependency_source="$input"; done\nprintf "%s \'%s\'\\n" ${os.quoted_path(manifest)} "$dependency_source"\n')!
	os.chmod(compiler, 0o755)!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'main.c.v'))
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"@DIR/native.h"') })
	prefs := pref.new_preferences()
	mut expected := [header, nested].map(os.real_path(it))
	expected.sort()
	assert native_build_input_paths(&a, prefs, []string{}, compiler) == expected
	empty := flat.FlatAst.new()
	assert native_build_input_paths(&empty, prefs, ['-include', header], compiler) == expected
}

fn test_cached_signal_header_has_one_owner_with_shared_program_declarations() ! {
	$if bsd || linux {
		header := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'segfault_handler_nix.h')
		prefix := '/* V3CACHE_NATIVE_DIRECTIVES_BEGIN */\n#include "${header}"\n/* V3CACHE_NATIVE_DIRECTIVES_END */\n'
		owner_source := v3_cached_c_unit_source(prefix, true)
		declarations := v3_cached_c_unit_source(modulecache.declaration_header(prefix), false)
		body := 'void (*cached_installer(void))(void*, void*);\nint main(void) { return cached_installer() != v_install_segfault_handler; }\n'
		tcc_declarations := tcc_cached_main_source(declarations, body)
		root := os.join_path(os.vtmp_dir(), 'cached_signal_header_${os.getpid()}_${time.now().unix_nano()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		owner_path := os.join_path(root, 'owner.c')
		cached_path := os.join_path(root, 'cached.c')
		declarations_path := os.join_path(root, 'tcc_declarations.h')
		body_path := os.join_path(root, 'body.c')
		incremental_path := os.join_path(root, 'incremental.c')
		os.write_file(owner_path, owner_source)!
		cached_source := v3_cached_c_unit_source(prefix + 'void (*cached_installer(void))(void*, void*) { return v_install_segfault_handler; }\n',
			false)
		os.write_file(cached_path, cached_source)!
		os.write_file(declarations_path, tcc_declarations)!
		os.write_file(body_path, body)!
		incremental_source := v3_incremental_main_source(declarations_path, tcc_declarations, body)
		os.write_file(incremental_path, incremental_source)!
		// A cached combined source may later be split for parallel compilation.
		// The owner prelude copied into its declaration header cannot promote a body unit.
		parallel_header, reason := v3_parallel_c_declaration_header(owner_source,
			@VEXEROOT)
		assert reason == 'native include "${header}" may contain shared state'
		parallel_header_path := os.join_path(root, 'parallel.h')
		os.write_file(parallel_header_path, parallel_header)!
		parallel_source := v3_parallel_c_unit_source(parallel_header_path, body, false, false)
		// An inherited owner flag must leave cached headers as declarations.
		inherited_owner := '#define V_PARALLEL_CC_OUT_0 1\n'
		outputs := preprocess_native_signal_probes(root, [
			inherited_owner + cached_source,
			inherited_owner + tcc_declarations,
			inherited_owner + incremental_source,
			parallel_source,
			owner_source,
		])!
		for index, label in ['cached', 'declarations', 'incremental', 'parallel'] {
			preprocessed := outputs[index]
			assert preprocessed.contains('void v_install_segfault_handler('), preprocessed
			for name in ['v_segfault_fallback', 'v_segfault_previous', 'v_segfault_previous_consumed',
				'v_segfault_signal_handler'] {
				assert !preprocessed.contains(name), '${label}: ${preprocessed}'
			}
			assert !preprocessed.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), preprocessed
		}
		owner := outputs[4]
		assert owner.contains('void v_install_segfault_handler(void* fallback, void* main_argv) {'), owner
		assert !owner.contains('static void v_install_segfault_handler('), owner
		// Cached modules and incremental/TCC-style bodies resolve the same installer
		// from the physical program-prefix owner, without a second definition.
		binary := os.join_path(root, 'linked')
		linked := cmdexec.run('cc', ['-o', binary, owner_path, cached_path, incremental_path,
			...v3_default_linker_flags(pref.host_target().os, false)])
		assert linked.exit_code == 0, linked.output
		assert cmdexec.run(binary, []string{}).exit_code == 0
	}
}

fn test_only_declaration_headers_are_replicated_into_cached_objects() {
	assert modulecache.c_source_is_replicable('#include <stdio.h>\ntypedef struct { int x; } Foo;\nint foo_get(Foo *f);\nextern int foo_count;\nstatic inline int foo_one(void) { return 1; }\n')
	// A macro such as `GC_API` supplies the `extern` of a plain declaration, and
	// the linker merges weak definitions.
	assert modulecache.c_source_is_replicable('GC_API int GC_count;\n__attribute__ ((weak)) GC_API void GC_noop(void *p) { (void)p; }\n')
	assert !modulecache.c_source_is_replicable('int foo_get(void) { return 1; }\n')
	assert !modulecache.c_source_is_replicable('int foo_count = 0;\n')
	assert !modulecache.c_source_is_replicable('static int foo_count;\n')
	assert !modulecache.c_source_is_replicable('static inline int foo_next(void) {\n\tstatic int n;\n\treturn ++n;\n}\n')
	// Each cached object would get its own copy of a file-scope static object,
	// whatever its initializer or declarator looks like.
	assert !modulecache.c_source_is_replicable('static uint64_t foo_count = UINT64_C(0);\n')
	assert !modulecache.c_source_is_replicable('static int foo_count = FOO(1);\n')
	assert !modulecache.c_source_is_replicable('static int foo_size = sizeof(int);\n')
	assert !modulecache.c_source_is_replicable('static void (*foo_callback)(void);\n')
	assert !modulecache.c_source_is_replicable('static void (*foo_callback)(void) = 0;\n')
	assert !modulecache.c_source_is_replicable('static char foo_buf[sizeof(int)];\n')
	assert !modulecache.c_source_is_replicable('static int foo_counters[FOO(1)];\n')
	assert modulecache.c_source_is_replicable('static int foo_helper(int x);\n')
	assert modulecache.c_source_is_replicable('static int foo_helper(int a[sizeof(int)]);\n')
}

fn test_incremental_program_keeps_one_owner_for_cached_and_new_literals() ! {
	root := os.join_path(os.vtmp_dir(), 'incremental_literal_owner_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	declarations := 'typedef struct { const char* str; int len; int literal; } string;\nstatic const string _v3_lit_cached = {"cached", 6, 1};\nstatic inline int cached_length(void) { return _v3_lit_cached.len; }\n'
	declarations_path := os.join_path(root, 'declarations.h')
	os.write_file(declarations_path, declarations)!
	for length in [3, 7] {
		// Inline prefix code must keep its storage before the body, while each
		// edited body owns its new literal. The cached source remains reusable.
		body := 'static const string _v3_lit_cached = {"cached", 6, 1};\nstatic const string _v3_lit_new = {"new", ${length}, 1};\nint main(void) { return cached_length() != 6 || _v3_lit_cached.len != 6 || _v3_lit_new.len != ${length}; }\n'
		combined := v3_incremental_main_source(declarations_path, declarations, body)
		assert !combined.contains('static const string _v3_lit_cached =')
		assert combined.contains('static const string _v3_lit_new =')
		assert os.read_file(declarations_path)! == declarations
		source := os.join_path(root, 'main.c')
		binary := os.join_path(root, 'main')
		os.write_file(source, combined)!
		// A Windows host has no `cc`; its C compiler is the MinGW gcc.
		compiled := cmdexec.run($if windows { 'gcc' } $else { 'cc' }, ['-std=c11', '-Werror', '-o',
			binary, source])
		assert compiled.exit_code == 0, compiled.output
		assert cmdexec.run(binary, []string{}).exit_code == 0
	}
}

fn test_heap_guard_keeps_ordinary_module_caching_without_header_inspection() {
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'builtin', 'builtin.c.v'))
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .directive, value: 'insert', typ: flat.source_type_id('"@VEXEROOT/vlib/builtin/track_heap_checks.h"') })
	inputs := native_inputs_of(&a, []string{})
	guard := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'builtin', 'track_heap_checks.h'))
	assert guard in inputs.module_inputs['builtin']
	assert !inputs.native_paths[guard]
	closure := v3_native_input_closure(&inputs)
	assert closure.unassignable == ''
	assert guard in closure.inputs['builtin']
}

// native_interface_test_compiler returns the C compiler the manifest tests probe
// with. A Windows `clang` usually targets the MSVC ABI, which V cannot build
// Windows programs with, so a Windows build never probes with it; use the MinGW
// gcc there.
fn native_interface_test_compiler() !string {
	return os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'clang' })
}

// native_interface_manifest_input returns the entry of the dependency manifest of
// `closure` that names `path`, or '' without one. A compiler lists a header the
// way its include spells it, which on Windows can separate the parts with `/`
// (MinGW gcc), so the entries are compared by real path.
fn native_interface_manifest_input(closure &V3NativeInputClosure, path string) string {
	real := os.real_path(path)
	for input in closure.inputs['__v3_c_flags__'] {
		if os.real_path(input) == real {
			return input
		}
	}
	return ''
}

// A build asks its C compiler for the version once, and once for the native interfaces: the
// preprocessor that validates them also lists what they include.
fn assert_native_interface_closure_starts_the_compiler_once(a &flat.FlatAst, prefs &pref.Preferences, compiler string, inputs &cgen.CacheNativeInputs, root string) ! {
	$if windows {
		return
	}
	calls := os.join_path(root, 'calls')
	wrapper := os.join_path(root, 'logged_cc')
	os.write_file(wrapper, '#!/bin/sh\necho "$*" >> "${calls}"\nexec "${compiler}" "$@"\n')!
	os.chmod(wrapper, 0o700)!
	mut stats := CObjectCacheStats{}
	identity := v3_c_compiler_identity(wrapper, mut stats)
	assert identity.starts_with(wrapper + '\t')
	assert v3_shared_c_compiler_identity_memo(wrapper, mut stats).starts_with(wrapper + '\t')
	expected := v3_native_interface_closure(a, prefs, [], compiler, inputs)
	closure := v3_native_interface_closure_cached(a, prefs, [], wrapper, inputs, '', mut stats)
	assert closure.unassignable == ''
	assert closure.inputs == expected.inputs
	path, version := c_object_compiler_identity(wrapper, mut stats)
	assert path == wrapper
	assert version.starts_with(stats.compiler_answers[wrapper].output)
	started := os.read_lines(calls)!
	assert started.len == 2, started.str()
	assert started[0] == '--version'
	assert started[1].contains(' -E '), started[1]
	// The answers belong to one build: the next one asks again.
	mut next := CObjectCacheStats{}
	assert v3_c_compiler_identity(wrapper, mut next) == identity
	assert os.read_lines(calls)!.len == 3
}

fn test_native_interface_manifest_excludes_probe_by_real_path() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_probe_path_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	probe := os.join_path(root, 'probe.c')
	header := os.join_path(root, 'probe.h')
	os.write_file(probe, '')!
	os.write_file(header, '')!
	alias := root + os.path_separator + '.' + os.path_separator + 'probe.c'
	spelling := $if windows { alias.replace('\\', '/') } $else { alias }
	header_alias := root + os.path_separator + '.' + os.path_separator + 'probe.h'
	assert spelling != probe
	assert os.real_path(spelling) == os.real_path(probe)
	assert v3_native_interface_manifest_files([spelling, header, probe, header_alias], probe) == [
		header,
		header_alias,
	]
}

// A compiler manifest can list a header under a spelling that is not its real
// path (a macOS SDK symlink, a MinGW `..` path): its digest is found under that
// spelling.
fn test_external_input_digests_are_keyed_by_manifest_spelling() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_digest_path_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'probe.h')
	os.write_file(header, 'typedef int probe_value;\n')!
	alias := root + os.path_separator + '.' + os.path_separator + 'probe.h'
	spelling := $if windows { alias.replace('\\', '/') } $else { alias }
	assert os.real_path(spelling) != spelling
	closure := V3NativeInputClosure{
		inputs: {
			'__v3_c_flags__': [spelling]
		}
	}
	mut state := V3ModuleCacheState{}
	assert prepare_v3_cache_external_inputs(mut state, &cgen.CacheNativeInputs{}, &closure)
	assert v3_external_input_digests_complete(&state)
	assert state.external_input_digests[spelling] == v3_file_sha256_hex(header)?
}

fn test_native_interface_contract_requires_known_paths_and_complete_manifest() ! {
	compiler := native_interface_test_compiler() or { return }
	root := os.join_path(os.real_path(os.vtmp_dir()), 'native_interface_contract_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'thirdparty', 'mbedtls', 'include', 'mbedtls')
	os.mkdir_all(headers)!
	header := os.real_path(os.join_path(headers, 'probe.h'))
	nested := os.real_path(os.join_path(headers, 'nested.h'))
	os.write_file(header, '#include "nested.h"\n')!
	os.write_file(nested, 'typedef int probe_value;\n')!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'net', 'mbedtls', 'mbedtls.c.v'))
	a.add_val(.module_decl, 'mbedtls')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${header}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'mbedtls': [header]
		}
		native_paths:  {
			header: true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	closure := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	assert closure.unassignable == ''
	assert native_interface_manifest_input(&closure, header) != ''
	assert native_interface_manifest_input(&closure, nested) != ''
	for input in closure.inputs['__v3_c_flags__'] {
		assert os.is_file(input), input
	}
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).inputs == closure.inputs
	assert_native_interface_closure_starts_the_compiler_once(&a, &prefs, compiler, &inputs, root)!
	configuration_names := ['MBEDTLS_CONFIG_FILE', 'MBEDTLS_USER_CONFIG_FILE',
		'MBEDTLS_PSA_CRYPTO_CONFIG', 'MBEDTLS_PSA_CRYPTO_CONFIG_FILE',
		'MBEDTLS_PSA_CRYPTO_USER_CONFIG_FILE']
	for name in configuration_names {
		assert v3_native_interface_closure(&a, &prefs, ['-D${name}="custom.h"'], compiler, &inputs).unassignable != '', name
		for directive in ['define', 'undef'] {
			mut configured := flat.FlatAst.new()
			configured.add_node(flat.Node{ kind: .directive, value: directive, typ: flat.source_type_id('${name} "custom.h"') })
			assert v3_native_interface_closure(&configured, &prefs, [], compiler, &inputs).unassignable != '', '${directive} ${name}'
		}
		assert_native_interface_environment_override(name, &a, &prefs, compiler, &inputs)
	}
	for override in ['-Wp,-include,custom.h', '@custom.rsp'] {
		assert v3_native_interface_closure(&a, &prefs, [override], compiler, &inputs).unassignable != ''
	}
	mut first := V3ModuleCacheState{}
	assert prepare_v3_cache_external_inputs(mut first, &inputs, &closure)
	assert v3_external_input_digests_complete(&first)
	os.write_file(nested, 'typedef int other_value;\n')!
	changed := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	mut second := V3ModuleCacheState{}
	assert prepare_v3_cache_external_inputs(mut second, &inputs, &changed)
	assert v3_external_input_digests_complete(&second)
	first_nested := native_interface_manifest_input(&closure, nested)
	second_nested := native_interface_manifest_input(&changed, nested)
	assert first.external_input_digests[first_nested] != second.external_input_digests[second_nested]
	assert v3_native_interface_closure(&a, &prefs, [], 'tcc', &inputs).unassignable != ''
	for macro_name in ['__DATE__', '__TIME__', '__TIMESTAMP__'] {
		os.write_file(nested, 'static const char *probe_build = ${macro_name};\n')!
		assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != '', macro_name
		os.write_file(nested, '#define PROBE_DELAYED ${macro_name}\n')!
		assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != '', 'delayed ${macro_name}'
		// Forced headers precede the probe's poison pragma. A guard keeps the
		// later ordinary include from independently diagnosing the macro.
		os.write_file(nested, '#ifndef PROBE_FORCED_HEADER\n#define PROBE_FORCED_HEADER\nstatic const char *probe_build = ${macro_name};\n#endif\n')!
		for flags in [['-include', nested], ['-w', '-include', nested],
			['-Xclang', '-w', '-include', nested], ['-Xclang=-w', '-include', nested],
			['-Xclang', '-Wno-date-time', '-include', nested], ['--no-warnings', '-include', nested],
			['-Xclang', '--no-warnings', '-include', nested]] {
			assert v3_native_interface_closure(&a, &prefs, flags, compiler, &inputs).unassignable != '', '${macro_name}: ${flags}'
		}
	}
	os.write_file(nested, 'typedef int other_value;\n')!
	assert v3_native_interface_closure(&a, &prefs, ['-w', '-include', nested], compiler, &inputs).unassignable == ''
	os.rm(nested)!
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != ''
	assert !v3_web_native_interface(os.join_path(root, 'thirdparty', 'zstd', 'zstd.c'), root)
	assert !v3_web_native_interface(os.join_path(root, 'thirdparty', 'mbedtls', 'include_other', 'x.h'), root)
	assert !v3_web_native_interface(os.join_path(root, 'thirdparty', 'mbedtls', 'include', 'x.c'), root)
	assert v3_web_native_interface(os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v',
		'cmdexec', 'cmdexec_poll.h')), @VEXEROOT)
	assert !v3_web_native_interface(os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'),
		@VEXEROOT)
	forced := cgen.CacheNativeInputs{
		module_inputs: inputs.module_inputs
		macro_paths:   {
			header: true
		}
	}
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &forced).unassignable != ''
}

// This audited Windows header is declaration-only, so Clang/GCC can check
// its exact dependency closure with their compiler-produced -M manifest.
// A modified header and TinyCC must still fail closed; no test is skipped.
fn test_windows_core_header_manifest_is_audited_and_invalidateable() ! {
	compiler := native_interface_test_compiler() or { return }
	root := os.join_path(os.real_path(os.vtmp_dir()), 'core_windows_interface_${os.getpid()}')
	header := os.join_path(root, 'vlib', 'builtin', 'core_windows.h')
	os.mkdir_all(os.dir(header))!
	defer { os.rmdir_all(root) or {} }
	original := os.join_path(@VEXEROOT, 'vlib', 'builtin', 'core_windows.h')
	os.cp(original, header)!
	canonical := os.real_path(header)
	assert v3_windows_native_interface(canonical, root)
	assert !v3_windows_native_interface(os.join_path(root, 'elsewhere', 'core_windows.h'),
		root)
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'builtin', 'main.c.v'))
	a.add_val(.module_decl, 'builtin')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${canonical}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'builtin': [canonical]
		}
		native_paths:  {
			canonical: true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	closure := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
	assert closure.unassignable == '', closure.unassignable
	assert native_interface_manifest_input(&closure, canonical) != ''
	for input in closure.inputs['__v3_c_flags__'] {
		assert os.is_file(input), input
	}
	assert v3_native_interface_closure(&a, &prefs, [], 'tcc', &inputs).unassignable != ''
	os.write_file(header, '#define UNREVIEWED_NATIVE_STORAGE 1\n')!
	assert !v3_windows_native_interface(canonical, root)
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable != ''
	os.cp(original, header)!
	assert v3_windows_native_interface(canonical, root)
	assert v3_native_interface_closure(&a, &prefs, [], compiler, &inputs).unassignable == ''
}

fn test_windows_runtime_interface_digests_match_repository() {
	for relative, _ in windows_native_interface_digests {
		path := os.real_path(os.join_path(@VEXEROOT, relative))
		assert v3_windows_native_interface(path, @VEXEROOT), relative
	}
}

fn assert_native_interface_environment_override(name string, a &flat.FlatAst, prefs &pref.Preferences, compiler string, inputs &cgen.CacheNativeInputs) {
	original := os.getenv_opt(name)
	defer {
		if value := original { os.setenv(name, value, true) } else { os.unsetenv(name) }
	}
	os.setenv(name, 'custom.h', true)
	assert v3_native_interface_closure(a, prefs, [], compiler, inputs).unassignable != '', name
}

fn test_native_interface_diagnostics_preserve_operands_when_removing_warning_suppression() {
	assert v3_native_interface_diagnostic_flags(['-w', '-include', '-w', '-I', '-w', '-D', '-w',
		'-Xclang', '-w', '-Xpreprocessor', '-w', '-Wno-date-time', '-Xclang=-w', '-Xclang',
		'-Wno-everything', '--no-warnings', '-Xclang', '--no-warnings', '-Xclang=--no-warnings']) == [
		'-include',
		'-w',
		'-I',
		'-w',
		'-D',
		'-w',
	]
}

fn test_tinycc_interface_contract_pin_rejects_bundle_edits() ! {
	assert v3_pinned_web_native_interfaces(@VEXEROOT)
	root := os.join_path(os.vtmp_dir(), 'pinned_interfaces_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'thirdparty', 'mbedtls', 'include')
	os.mkdir_all(os.dir(headers))!
	os.cp_all(os.join_path(@VEXEROOT, 'thirdparty', 'mbedtls', 'include'), headers, false)!
	helper_dir := os.join_path(root, 'vlib', 'net', 'mbedtls')
	os.mkdir_all(helper_dir)!
	for name in ['mbedtls_helpers.h', 'mbedtls_threading.h'] {
		os.cp(os.join_path(@VEXEROOT, 'vlib', 'net', 'mbedtls', name), os.join_path(helper_dir, name))!
	}
	poll_header := os.join_path(root, 'vlib', 'os', 'fd_poll.h')
	os.mkdir_all(os.dir(poll_header))!
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'), poll_header)!
	cmdexec_header := os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')
	os.mkdir_all(os.dir(cmdexec_header))!
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'), cmdexec_header)!
	assert v3_pinned_web_native_interfaces(root)
	os.write_file(poll_header, 'modified')!
	assert !v3_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'), poll_header)!
	assert v3_pinned_web_native_interfaces(root)
	os.write_file(cmdexec_header, 'modified')!
	assert !v3_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h'), cmdexec_header)!
	assert v3_pinned_web_native_interfaces(root)
	added := os.join_path(headers, '.added.inc')
	os.write_file(added, '#define LATER __DATE__\n')!
	assert !v3_pinned_web_native_interfaces(root)
	os.rm(added)!
	assert v3_pinned_web_native_interfaces(root)
	os.write_file(os.join_path(helper_dir, 'mbedtls_helpers.h'), 'modified')!
	assert !v3_pinned_web_native_interfaces(root)
	os.rm(os.join_path(helper_dir, 'mbedtls_helpers.h'))!
	assert !v3_pinned_web_native_interfaces(root)
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'net', 'mbedtls', 'mbedtls_helpers.h'), os.join_path(helper_dir,
		'mbedtls_helpers.h'))!
	// The digests that a record in a cache directory keeps follow the edits too.
	cache_dir := os.join_path(root, 'digest_cache')
	mut digests := map[string]string{}
	assert v3_pinned_web_native_interfaces_digests_cached(root, mut digests, cache_dir)
	mut recorded := map[string]string{}
	assert v3_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
	assert recorded == digests
	header := os.join_path(headers, 'mbedtls', 'aes.h')
	original := os.read_file(header)!
	os.write_file(header, original + '\n#define LATER __DATE__\n')!
	assert !v3_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
	os.write_file(header, original)!
	assert v3_pinned_web_native_interfaces_digests_cached(root, mut recorded, cache_dir)
}

// A module cache manifest must reuse the compiler's native bundled TinyCC
// resource headers, including stddef.h reachable through sys/mman.h.
fn test_bundled_tinycc_native_manifest_uses_resource_headers() ! {
	$if windows {
		return
	}
	bundled := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	if !os.is_file(bundled) { return }
	assert v3_pinned_web_native_interfaces(@VEXEROOT)
	poll := os.real_path(os.join_path(@VEXEROOT, 'vlib', 'os', 'fd_poll.h'))
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(@VEXEROOT, 'vlib', 'os', 'fd.c.v'))
	a.add_val(.module_decl, 'os')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('<sys/mman.h>') })
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${poll}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'os': [poll]
		}
		native_paths:  {
			poll: true
		}
	}
	prefs := pref.Preferences{ vroot: @VEXEROOT, target: pref.host_target() }
	closure := v3_native_interface_closure(&a, &prefs, [], bundled, &inputs)
	assert closure.unassignable == '', closure.unassignable
	assert poll in closure.inputs['__v3_c_flags__']
	assert closure.inputs['__v3_c_flags__'].any(it.ends_with('/sys/mman.h'))
	$if macos {
		// macOS has no /usr/include: -M must use the same SDK as object builds.
		sdk := macos_sdk_root()
		if sdk != '' {
			sdk_mman := os.real_path(os.join_path(sdk, 'usr', 'include', 'sys', 'mman.h'))
			assert closure.inputs['__v3_c_flags__'].any(os.real_path(it) == sdk_mman), closure.inputs['__v3_c_flags__'].str()
		}
	}
}

fn test_compiler_native_interface_contract_covers_only_audited_headers() ! {
	assert v3_pinned_compiler_native_interfaces(@VEXEROOT)
	for relative, _ in v3_compiler_native_interfaces {
		assert v3_compiler_native_interface(os.real_path(os.join_path(@VEXEROOT, ...relative.split('/'))),
			@VEXEROOT), relative
	}
	assert !v3_compiler_native_interface(os.real_path(os.join_path(@VEXEROOT, 'vlib', 'v', 'gen',
		'c', 'int128_helpers.h')), @VEXEROOT)
	root := os.join_path(os.real_path(os.vtmp_dir()), 'compiler_interfaces_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for relative, _ in v3_compiler_native_interfaces {
		target := os.join_path(root, ...relative.split('/'))
		os.mkdir_all(os.dir(target))!
		os.cp(os.join_path(@VEXEROOT, ...relative.split('/')), target)!
	}
	assert v3_pinned_compiler_native_interfaces(root)
	// A header from another tree is not part of the contract of this one.
	assert !v3_compiler_native_interface(os.real_path(os.join_path(root, 'vlib', 'v', 'pthread_helper.h')),
		@VEXEROOT)
	poll := os.join_path(root, 'vlib', 'v', 'cmdexec', 'cmdexec_poll.h')
	os.write_file(poll, os.read_file(poll)! + '\n#define LATER __TIME__\n')!
	assert !v3_pinned_compiler_native_interfaces(root)
	os.rm(poll)!
	assert !v3_pinned_compiler_native_interfaces(root)
}

fn test_compiler_native_interfaces_keep_the_module_cache() ! {
	root := os.join_path(os.real_path(os.vtmp_dir()), 'compiler_interface_closure_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib', 'v', 'workers'))!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'vlib', 'v', 'pthread_helper.h')
	os.cp(os.join_path(@VEXEROOT, 'vlib', 'v', 'pthread_helper.h'), header)!
	mut a := flat.FlatAst.new()
	a.add_val(.file, os.join_path(root, 'vlib', 'v', 'workers', 'thread_nix.c.v'))
	a.add_val(.module_decl, 'workers')
	a.add_node(flat.Node{ kind: .directive, value: 'include', typ: flat.source_type_id('"${header}"') })
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'workers': [os.real_path(header)]
		}
		native_paths:  {
			os.real_path(header): true
		}
	}
	prefs := pref.Preferences{ vroot: root, target: pref.host_target() }
	if compiler := native_interface_test_compiler() {
		closure := v3_native_interface_closure(&a, &prefs, [], compiler, &inputs)
		assert closure.unassignable == '', closure.unassignable
		assert native_interface_manifest_input(&closure, header) != ''
	}
	// TinyCC cannot diagnose date/time macros: an edited header keeps the fallback
	// before any native tool runs.
	os.write_file(header, os.read_file(header)! + '\n#define LATER __DATE__\n')!
	tcc := os.join_path(@VEXEROOT, 'thirdparty', 'tcc', 'tcc.exe')
	assert v3_native_interface_closure(&a, &prefs, [], tcc, &inputs).unassignable != ''
}

fn test_cached_embedded_inputs_require_current_payload_and_metadata() ! {
	root := os.real_path(os.join_path(os.vtmp_dir(), 'cached_embed_inputs_${os.getpid()}'))
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	entry := os.join_path(root, 'main.v')
	resource := os.join_path(root, 'payload.txt')
	os.write_file(entry, 'fn main() {}\n')!
	os.write_file(resource, 'first')!
	mut state := V3ModuleCacheState{
		manager:        modulecache.new_manager(root, 'embedded-test', true, '', '')
		objects:        {
			'sample': os.join_path(root, 'sample.o')
		}
		module_sources: {
			'sample': [os.join_path(root, 'sample.v')]
		}
	}
	input := 'sample:${resource}'
	mut recorded := {
		'module:sample': 'stable module'
	}
	recorded['external:${input}'] = modulecache.file_signature(resource)
	recorded['external-meta:${input}'] = modulecache.file_metadata_signature(resource)
	recorded['external-sha256:${input}'] = sha256.sum(os.read_bytes(resource)!).hex()
	state.manager.write_cgen([entry], '', recorded, 'unused C', '')!
	mut current := {
		'module:sample': 'stable module'
	}
	v3_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current == recorded
	// Even a same-length edit must not restore historical signatures.
	os.write_file(resource, 'other')!
	current = {
		'module:sample': 'stable module'
	}
	v3_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current.len == 1
	os.rm(resource)!
	v3_restore_cached_embedded_inputs(&state, [entry], '', mut current)
	assert current.len == 1
}

fn test_bundled_native_inputs_require_c_compiler_processing() {
	source := os.real_path(os.join_path(@VEXEROOT, 'thirdparty', 'zstd', 'zstd.c'))
	inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'zstd': [source]
		}
		native_paths:  {
			source: true
		}
	}
	closure := v3_native_input_closure(&inputs)
	assert closure.unassignable == source
	assert closure.inputs['zstd'] == [source]
	mut state := V3ModuleCacheState{}
	assert !prepare_v3_cache_external_inputs(mut state, &inputs, &closure)
}

fn test_forced_headers_remain_opaque_to_v() ! {
	root := os.join_path(os.vtmp_dir(), 'v3_forced_headers_${os.getpid()}_${time.now().unix_nano()}')
	directory := os.join_path(root, 'vlib', 'forced')
	os.mkdir_all(directory)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(directory, 'forced.v')
	header := os.join_path(directory, 'forced.h')
	os.write_file(source, 'module forced\n')!
	os.write_file(header, '#define CHILD "nested.h"\n#include CHILD\n')!
	for option in ['-include', '-imacros', '--include', '--imacros'] {
		mut a := flat.FlatAst.new()
		a.add_val(.file, source)
		a.add_val(.module_decl, 'forced')
		a.add_node(flat.Node{ kind: .directive, value: 'flag', typ: flat.source_type_id('${option} @DIR/forced.h') })
		inputs := cgen.cache_native_inputs(&a, root, pref.host_target(), []string{}, map[string]string{}, map[string]bool{})
		assert inputs.user_supplied == ''
		closure := v3_native_input_closure(&inputs)
		assert closure.inputs['__v3_c_flags__'] == [os.real_path(header)]
		assert closure.unassignable == os.real_path(header)
		mut state := V3ModuleCacheState{}
		assert !prepare_v3_cache_external_inputs(mut state, &inputs, &closure)
	}
}

fn prescan_prefs(root string) &pref.Preferences {
	return &pref.Preferences{
		vroot:               @VEXEROOT
		backend:             'c'
		target:              pref.host_target()
		module_search_paths: [root]
	}
}

fn prescan_project(name string) string {
	root := os.join_path(os.vtmp_dir(), 'native_inputs_prescan_${name}_${os.getpid()}_${time.now().unix_nano()}')
	os.mkdir_all(os.join_path(root, 'native'), mode: 0o755) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'prescan' }\n") or { panic(err) }
	os.write_file(os.join_path(root, 'main.v'), 'import os\nimport native\n\nfn main() {\n\tprintln(native.value() + os.args.len)\n}\n') or {
		panic(err)
	}
	return root
}

fn test_prescan_finds_a_native_header_of_an_imported_project_module() {
	root := prescan_project('header')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'native.h'), '#define NATIVE_VALUE 1\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native', 'native.v'), 'module native\n\n#include "@VMODROOT/native/native.h"\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
	// The native bridge of a TinyCC dynamic library tracks the header itself.
	assert !v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, true)
}

fn test_prescan_keeps_the_cache_for_programs_without_native_inputs() {
	root := prescan_project('plain')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'native.v'), 'module native\n\n#include <stdio.h>\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert !v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
	// A user search path in the C flags of the build is a native input too.
	assert v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), ['-I', root], false)
}

fn test_source_user_native_input_classifies_directives_like_the_cache() {
	target := pref.host_target()
	file := '/project/main.v'
	no_values := map[string]string{}
	assert cgen.source_user_native_input(file, '#include <stdio.h>\n', @VEXEROOT, target,
		[]string{}, no_values) == none
	assert cgen.source_user_native_input(file, '#include "@VEXEROOT/thirdparty/stdatomic/nix/atomic.h"\n',
		@VEXEROOT, target, []string{}, no_values) == none
	assert cgen.source_user_native_input(file, '\t#include "native.h"\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '"native.h"'
	assert cgen.source_user_native_input(file, '#pkgconfig sdl2\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '#pkgconfig sdl2'
	assert cgen.source_user_native_input(file, '#flag -I /project/include\n', @VEXEROOT, target,
		[]string{}, no_values) or { '' } == '/project/include'
	assert cgen.source_user_native_input(file, '#flag -lm\n', @VEXEROOT, target, []string{},
		no_values) == none
	assert cgen.source_user_native_input(file, 'fn main() {\n\ts := "#include \\"x.h\\""\n}\n',
		@VEXEROOT, target, []string{}, no_values) == none
}

fn test_native_input_build_marker_ignores_cache_and_restart_flags() {
	plain := v3_native_input_build_marker_for('/project', ['-o', 'app', 'ide'])
	// The build that restarts without the cache and the next build with the
	// same arguments share the marker.
	assert v3_native_input_build_marker_for('/project', ['-nocache', '-o', 'app', 'ide']) == plain
	assert v3_native_input_build_marker_for('/project', ['-v3-internal-tcc-no-retry', '-o', 'app',
		'ide']) == plain
	assert v3_native_input_build_marker_for('/project', ['-o', 'other', 'ide']) != plain
	assert v3_native_input_build_marker_for('/elsewhere', ['-o', 'app', 'ide']) != plain
}

fn test_prescan_lists_the_subdirectories_a_module_v_mod_names() {
	root := prescan_project('subdirs')
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'native', 'v.mod'), "Module { name: 'native' subdirs: ['impl'] }\n") or {
		panic(err)
	}
	os.mkdir_all(os.join_path(root, 'native', 'impl')) or { panic(err) }
	os.write_file(os.join_path(root, 'native', 'impl', 'native.h'), '#define NATIVE_VALUE 1\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'native', 'impl', 'native.v'), 'module native\n\n#include "@VMODROOT/impl/native.h"\n\npub fn value() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	assert v3_program_supplies_native_inputs(os.join_path(root, 'main.v'), []string{},
		prescan_prefs(root), []string{}, false)
}

fn test_marker_stays_while_native_inputs_keep_the_build_uncached() {
	assert !v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{})
	assert v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		user_supplied: '/project/native.h'
	})
	assert v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		module_inputs: {
			'net': ['/v/vlib/net/afunix.h']
		}
		native_paths:  {
			'/v/vlib/net/afunix.h': true
		}
	})
	// Paths that are only recorded, such as embedded files, do not block the cache.
	assert !v3_native_inputs_keep_build_uncached(&cgen.CacheNativeInputs{
		module_inputs: {
			'main': ['/project/data.bin']
		}
	})
}
