module driver

import os
import v.cmdexec
import v.modulecache
import v.pref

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
