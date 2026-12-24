module driver

import os
import v.pref

fn test_only_the_driver_of_a_gcc_installation_is_trusted() ! {
	root := os.join_path(os.vtmp_dir(), 'windows_gcc_layout_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	for library in ['libexec', 'lib'] {
		installation := os.join_path(root, library, 'mingw64')
		bin := os.join_path(installation, 'bin')
		tools := os.join_path(installation, library, 'gcc', 'x86_64-w64-mingw32', '15.2.0')
		os.mkdir_all(bin)!
		os.mkdir_all(tools)!
		gcc := os.join_path(bin, 'gcc.exe')
		// The compiler proper is missing: this can be a launcher.
		assert !v_is_gcc_installation_driver(gcc)
		os.write_file(os.join_path(tools, 'cc1.exe'), '')!
		assert v_is_gcc_installation_driver(gcc)
		assert v_is_gcc_installation_driver(os.join_path(bin, 'x86_64-w64-mingw32-gcc.exe'))
		// Other programs there do not have to use that compiler proper.
		assert !v_is_gcc_installation_driver(os.join_path(bin, 'ccache.exe'))
		assert !v_is_gcc_installation_driver(os.join_path(installation, 'shims', 'gcc.exe'))
	}
}

fn test_windows_gcc_reuses_native_objects() ! {
	$if !windows {
		return
	}
	compiler := os.find_abs_path_of_executable('gcc') or { return }
	if !v_native_object_compiler_cacheable_in_root(compiler, '') {
		eprintln('skipping: ${compiler} is not the driver of a GCC installation')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'windows gcc objects ${os.getpid()}')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(cache)!
	defer { os.rmdir_all(root) or {} }
	header := os.join_path(root, 'value.h')
	source := os.join_path(root, 'value.c')
	os.write_file(header, '#define VALUE 1\n')!
	os.write_file(source, '#include <windows.h>\n#include "value.h"\nint value(void) { return VALUE; }\n')!
	flags := CObjectFlagPlan{
		cache_dir: cache
	}
	mut objects := []string{}
	for value in [1, 1, 2] {
		if value == 2 {
			os.write_file(header, '#define VALUE 22\n')!
		}
		mut stats := CObjectCacheStats{}
		object := compile_cached_c_source_object(os.join_path(root, 'value.o'), source, 'c', &flags,
			'', '', false, '', [], pref.host_target(), compiler, false, root, mut stats)!
		assert stats.temporary_objects.len == 0, object
		assert stats.dependency_scan_fallbacks == 0
		assert os.is_file(object)
		objects << object
	}
	assert objects[0] == objects[1]
	assert objects[0] != objects[2]
}
