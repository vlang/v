module driver

import os
import time
import v.cmdexec
import v.pref

const gcc_dependency_test_banner = 'gcc (GCC) 13.3.0
Copyright (C) 2023 Free Software Foundation, Inc.
This is free software.
'

fn test_gcc_dependency_flag_keeps_the_language_suffix_and_overrides_canonicalization() {
	for args in [[]string{}, ['-O2'], ['-x', 'c'], ['-fcanonical-system-headers', '-x', 'c++']] {
		got := c_object_dependency_path_args(args, gcc_dependency_test_banner)
		assert got.len == args.len + 1
		if args.len >= 2 && args[args.len - 2] == '-x' {
			assert got[got.len - 2..] == args[args.len - 2..]
			assert got[got.len - 3] == '-fno-canonical-system-headers'
		} else {
			assert got.last() == '-fno-canonical-system-headers'
		}
	}
	for banner in ['', 'some compiler 1.0', 'clang version 18.1.0',
		'Apple clang version 18.1.0', 'tcc version 0.9.28',
		'clang version 18.1.0\n' + gcc_dependency_test_banner] {
		assert !c_object_version_is_gcc(banner)
		assert c_object_dependency_path_args(['-x', 'c'], banner) == ['-x', 'c']
	}
	assert c_object_version_is_gcc(gcc_dependency_test_banner)
	for name in ['cc', 'c++', 'gcc-13', 'x86_64-linux-gnu-gcc-13', 'arm-none-eabi-g++',
		'gcc.exe', 'g++.exe', 'gcc-13.exe', 'x86_64-w64-mingw32-gcc.exe'] {
		assert c_object_version_is_gcc(gcc_dependency_test_banner.replace('gcc (GCC)', name + ' (Vendor)'))
	}
	assert !c_object_version_is_gcc(gcc_dependency_test_banner.replace('gcc (GCC)', 'other (Vendor)'))
	assert !c_object_version_is_gcc('gcc (GCC) 13.3.0')
}

fn test_gcc_system_header_link_changes_invalidate_native_object_manifests() ! {
	$if !linux {
		return
	}
	compiler := os.find_abs_path_of_executable('gcc') or { return }
	if !c_object_version_is_gcc(cmdexec.run(compiler, ['--version']).output) {
		return
	}
	root := os.join_path(os.real_path(os.vtmp_dir()), 'gcc_system_header_links_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// The real paths must be shorter than the paths through the symlinks:
	// GCC otherwise preserves them even without the option.
	for folder in ['one', 'two', 'a_long_system_header_search_path'] {
		os.mkdir_all(os.join_path(root, folder))!
	}
	first := os.join_path(root, 'one', 'value.h')
	second := os.join_path(root, 'two', 'value.h')
	os.write_file(first, '#define VALUE 1\n')!
	os.write_file(second, '#define VALUE 2\n')!
	source := os.join_path(root, 'unit.c')
	main := os.join_path(root, 'main.c')
	os.write_file(source, '#include <value.h>\nint value(void) { return VALUE; }\n')!
	os.write_file(main, 'int value(void); int main(void) { return value() != EXPECTED; }\n')!
	// Exercise the preprocessed sharing path as well as the separate -M path.
	time.sleep(4 * time.second)
	for option in ['-isystem', '-idirafter'] {
		for kind in ['directory', 'file'] {
			for unshared in [false, true] {
				tag := option[1..] + '_' + kind + '_' + unshared.str()
				cache := os.join_path(root, 'cache_' + tag)
				os.mkdir_all(cache)!
				include := os.join_path(root, 'a_long_system_header_search_path', tag)
				mut link := include
				if kind == 'file' {
					os.mkdir_all(include)!
					link = os.join_path(include, 'value.h')
					os.symlink(first, link)!
				} else {
					os.symlink(os.dir(first), link)!
				}
				mut args := [option, include]
				if unshared {
					args << '-g3'
				}
				args << ['-x', 'c']
				mut objects := []string{}
				for expected in [1, 2] {
					if expected == 2 {
						os.rm(link)!
						os.symlink(if kind == 'file' { second } else { os.dir(second) }, link)!
					}
					mut stats := CObjectCacheStats{}
					object := compile_c_object_with_manifest(source + '.o', source, compiler,
						args, pref.host_target(), root, cache, false, mut stats)!
					objects << object
					assert stats.dependency_scan_fallbacks == 0
					binary := os.join_path(root, 'program_' + tag)
					built := cmdexec.run(compiler, ['-DEXPECTED=${expected}', main, object,
						'-o', binary])
					assert built.exit_code == 0, built.output
					ran := cmdexec.run(binary, [])
					assert ran.exit_code == 0, '${tag}: expected header ${expected}\n${ran.output}'
					manifests := os.walk_ext(cache, '.manifest')
					assert manifests.len == 1, manifests.str()
					manifest := os.read_file(manifests[0])!
					assert manifest.contains(os.join_path(include, 'value.h')), manifest
				}
				assert objects[0] != objects[1]
			}
		}
	}
}
