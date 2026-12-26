module main

import arrays
import os
import runtime
import time
import v.cmdexec

fn test_cached_dependencies_preserve_dispatch_and_module_test_functions() ! {
	$if !macos && !linux {
		return
	}
	// The Ubuntu musl image links SQLite with musl-gcc. Nested cached V builds
	// must use the same C runtime; other hosts retain Clang.
	is_ubuntu_musl := os.getenv('V_CI_UBUNTU_MUSL') != ''
	asan := $if linux {
		!is_ubuntu_musl && os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc'
	} $else {
		false
	}
	msan := os.getenv('SANITIZER_GITHUB_JOB') == 'sanitize-memory-clang'
	share_cache := asan || msan
	cc := if is_ubuntu_musl { 'musl-gcc' } else { 'clang' }
	root := os.join_path(os.vtmp_dir(), 'v_cached_dispatch_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	mut flags := ['-cc', cc, '-show-timings']
	// vtest-self removes VFLAGS before running each test. Nested musl builds
	// must keep the matching GC-free toolchain flags explicitly, even in full VLIB.
	if is_ubuntu_musl {
		flags << ['-gc', 'none', '-d', 'use_bundled_libgc']
	} else if share_cache {
		flags << ['-gc', 'none']
		$if linux && glibc ? {
			flags << '-glibc'
		}
	}
	if asan {
		flags << ['-d', 'no_segfault_handler']
	}
	// Instrumented SQLite needs the MemorySanitizer runtime at the final link.
	if msan {
		flags << ['-cflags', '-fsanitize=memory']
	}
	// These cover local io.Writer implementations, indirect json2.Any receivers,
	// and sqlite's calls back into the orm module under test.
	files := ['io/reader_and_writer_test.v', 'json2/tests/any_and_attributes_test.v',
		'orm/row_mapping_conversion_test.v']
	// Only overlap builds with independent caches. Sanitizer jobs reuse
	// dependency objects and must finish each cold/warm pair in order.
	batch_size := if share_cache { 1 } else { runtime.nr_jobs() }
	for batch in arrays.chunk(files, batch_size) {
		for phase in ['cold', 'warm'] {
			binaries := []string{len: batch.len, init: os.join_path(root, '${phase}_${index}')}
			mut builds := []thread os.Result{}
			for i, test_file in batch {
				cache := os.join_path(root, if share_cache { 'shared' } else { os.base(test_file) })
				builds << spawn build_dispatch_fixture(test_file, flags, binaries[i], cache)
			}
			for i, compiled in builds.wait() {
				test_file := batch[i]
				assert compiled.exit_code == 0, '${test_file} ${phase}: ${compiled.output}'
				if phase == 'warm' {
					assert compiled.output.contains('parsed .vh files'), compiled.output
				}
				result := os.exec([binaries[i]])
				assert result.exit_code == 0, '${test_file} ${phase}: ${result.output}'
			}
		}
	}
}

fn build_dispatch_fixture(test_file string, flags []string, binary string, cache string) os.Result {
	// Keep warm declaration headers available even when the outer runner forces source mode.
	environment := {
		'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3CACHE':                             cache
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
	}
	args := [...flags, '-o', binary, os.join_path(@VMODROOT, 'vlib', test_file)]
	return cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
}

const startup_shared_cache = os.join_path(os.vtmp_dir(),
	'v_startup_shared_cache_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(startup_shared_cache) or {}
}

fn use_startup_shared_cache() bool {
	return $if linux {
		os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang']
	} $else {
		false
	}
}

fn startup_cache_directory(root string) string {
	if use_startup_shared_cache() {
		// Projects use their own module identities while sharing V library objects.
		return startup_shared_cache
	}
	return os.join_path(root, 'cache')
}

fn startup_cache_source(imports []string, message string) string {
	return 'module main\n' + imports.map('import ' + it).join('\n') + '\nfn main() {\n\tinitfirst.marker()\n\tinitsecond.marker()\n\tprintln("${message}")\n}\n'
}

fn startup_cache_build(root string, cache string, name string, flags []string) string {
	mut args := ['env', 'V3CACHE=' + cache, @VEXE, '-cc', 'cc', '-show-timings']
	if use_startup_shared_cache() {
		// Share one cache configuration, including the globals used by the cleanup fixture.
		args << ['-gc', 'none']
		if '-enable-globals' !in flags {
			args << '-enable-globals'
		}
		$if linux && glibc ? {
			args << '-glibc'
		}
	}
	$if linux {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' && '-nocache' !in flags {
			// The cached builds check startup and cleanup, so omit the crash handler.
			args << ['-d', 'no_segfault_handler']
		}
	}
	args << flags
	args << ['-o', os.join_path(root, name), os.join_path(root, 'main.v')]
	compiled := os.exec(args)
	assert compiled.exit_code == 0, compiled.output
	return compiled.output
}

fn startup_cache_output(root string, name string) string {
	result := os.exec([os.join_path(root, name)])
	assert result.exit_code == 0, result.output
	return result.output.trim_space()
}

fn test_cached_module_initializers_follow_reordered_imports_and_uncached_cleanup() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_startup_import_order_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for name in ['initfirst', 'initsecond'] {
		os.mkdir_all(os.join_path(root, name))!
		word := name.all_after('init')
		os.write_file(os.join_path(root, name, name + '.v'), 'module ${name}\nfn init() { println("${word}") }\nfn cleanup() { println("cleanup ${word}") }\npub fn marker() {}\n')!
	}
	main_source := os.join_path(root, 'main.v')
	cache := startup_cache_directory(root)
	os.write_file(main_source, startup_cache_source(['initfirst', 'initsecond'], 'cold'))!
	startup_cache_build(root, cache, 'cold', [])
	assert startup_cache_output(root, 'cold') == 'first\nsecond\ncold\ncleanup second\ncleanup first'
	os.write_file(main_source, startup_cache_source(['initfirst', 'initsecond'], 'done'))!
	incremental := startup_cache_build(root, cache, 'warm', [])
	// The driver enables incremental program caching only on macOS.
	$if macos {
		assert incremental.contains('cgen (incremental)'), incremental
	}
	assert startup_cache_output(root, 'warm') == 'first\nsecond\ndone\ncleanup second\ncleanup first'
	os.write_file(main_source, startup_cache_source(['initsecond', 'initfirst'], 'done'))!
	startup_cache_build(root, cache, 'uncached', ['-nocache'])
	expected := startup_cache_output(root, 'uncached')
	assert expected == 'second\nfirst\ndone\ncleanup first\ncleanup second'
	startup_cache_build(root, cache, 'reordered', [])
	assert startup_cache_output(root, 'reordered') == expected
	startup_cache_build(root, os.join_path(root, 'fresh-cache'), 'fresh', [])
	assert startup_cache_output(root, 'fresh') == expected
	// A wrapper can visit the second module before the root's direct imports.
	// Cleanup must reverse that same traversal, rather than the hook list order.
	for name in ['wrapper', 'library'] {
		os.mkdir_all(os.join_path(root, name))!
	}
	os.write_file(os.join_path(root, 'wrapper', 'wrapper.v'), 'module wrapper\nimport initsecond\npub fn marker() { initsecond.marker() }\n')!
	os.write_file(os.join_path(root, 'library', 'library.v'), 'module library\nimport wrapper\nimport initfirst\nimport initsecond\npub fn marker() { wrapper.marker() initfirst.marker() initsecond.marker() }\n')!
	os.write_file(main_source, 'module main\nimport library\nfn main() { library.marker() println("done") }\n')!
	for flags in [[]string{}, ['-nocache'], ['-b', 'c']] {
		startup_cache_build(root, cache, 'wrapped', flags)
		assert startup_cache_output(root, 'wrapped') == expected
	}
}

fn test_wrapper_dependencies_outlive_cleanup_in_cached_and_uncached_builds() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v_startup_wrapper_cleanup_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	for name in ['initfirst', 'initsecond', 'wrapper', 'library', 'lifecycle'] {
		os.mkdir_all(os.join_path(root, name))!
	}
	os.write_file(os.join_path(root, 'lifecycle', 'lifecycle.v'), 'module lifecycle\n__global dependency_alive bool\npub fn open() { dependency_alive = true }\npub fn close() { dependency_alive = false }\npub fn alive() bool { return dependency_alive }\n')!
	os.write_file(os.join_path(root, 'initfirst', 'initfirst.v'), 'module initfirst\nimport lifecycle\nfn init() { println("first") }\nfn cleanup() { assert lifecycle.alive(); println("cleanup first") }\npub fn marker() {}\n')!
	os.write_file(os.join_path(root, 'initsecond', 'initsecond.v'), 'module initsecond\nimport lifecycle\nfn init() { lifecycle.open(); println("second") }\nfn cleanup() { lifecycle.close(); println("cleanup second") }\npub fn marker() {}\n')!
	os.write_file(os.join_path(root, 'wrapper', 'wrapper.v'), 'module wrapper\nimport initsecond\npub fn marker() { initsecond.marker() }\n')!
	library := os.join_path(root, 'library', 'library.v')
	main_source := os.join_path(root, 'main.v')
	cache := startup_cache_directory(root)
	os.write_file(library, 'module library\nimport wrapper\nimport initfirst\nimport initsecond\npub fn marker() { wrapper.marker(); initfirst.marker(); initsecond.marker() }\n')!
	os.write_file(main_source, 'import library\nfn main() { library.marker(); println("cold") }\n')!
	startup_cache_build(root, cache, 'cold', ['-enable-globals'])
	assert startup_cache_output(root, 'cold') == 'second\nfirst\ncold\ncleanup first\ncleanup second'
	os.write_file(main_source, 'import library\nfn main() { library.marker(); println("done") }\n')!
	incremental := startup_cache_build(root, cache, 'warm', ['-enable-globals'])
	$if macos {
		assert incremental.contains('cgen (incremental)'), incremental
	}
	expected := 'second\nfirst\ndone\ncleanup first\ncleanup second'
	assert startup_cache_output(root, 'warm') == expected
	// The wrapper still visits initsecond first when independent imports are reordered.
	os.write_file(library, 'module library\nimport wrapper\nimport initsecond\nimport initfirst\npub fn marker() { wrapper.marker(); initfirst.marker(); initsecond.marker() }\n')!
	startup_cache_build(root, cache, 'uncached', ['-enable-globals', '-nocache'])
	assert startup_cache_output(root, 'uncached') == expected
	startup_cache_build(root, cache, 'reordered', ['-enable-globals'])
	assert startup_cache_output(root, 'reordered') == expected
	startup_cache_build(root, os.join_path(root, 'fresh-cache'), 'fresh', ['-enable-globals'])
	assert startup_cache_output(root, 'fresh') == expected
}
