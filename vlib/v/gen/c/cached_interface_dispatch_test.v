module main

import os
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
	// These cover local io.Writer implementations, indirect json2.Any receivers,
	// and sqlite's calls back into the orm module under test.
	for test_file in ['io/buffered_writer_test.v', 'json2/tests/decode_any_alias_test.v',
		'orm/row_mapping_conversion_test.v'] {
		// Each input builds twice. The no-GC sanitizer jobs share dependency objects.
		cache_name := if share_cache { 'shared' } else { os.base(test_file) }
		cache := os.join_path(root, cache_name)
		// Keep warm declaration headers available even when the outer runner forces source mode.
		environment := {
			'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
			'V3_CACHE_FORCE_SOURCE':               ''
			'V3CACHE':                             cache
			'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
		}
		for phase in ['cold', 'warm'] {
			binary := os.join_path(root, phase)
			mut args := ['-cc', cc, '-show-timings']
			// vtest-self removes VFLAGS before running each test. Nested musl builds
			// must keep the matching GC-free toolchain flags explicitly, even in full VLIB.
			if is_ubuntu_musl {
				args << ['-gc', 'none', '-d', 'use_bundled_libgc']
			} else if share_cache {
				args << ['-gc', 'none']
				$if linux && glibc ? {
					args << '-glibc'
				}
			}
			if asan {
				args << ['-d', 'no_segfault_handler']
			}
			// Instrumented SQLite needs the MemorySanitizer runtime at the final link.
			if msan {
				args << ['-cflags', '-fsanitize=memory']
			}
			args << ['-o', binary, os.join_path(@VMODROOT, 'vlib', test_file)]
			compiled := cmdexec.run_in_merged_with_env(@VEXE, args, '', environment)
			assert compiled.exit_code == 0, '${test_file} ${phase}: ${compiled.output}'
			if phase == 'warm' {
				assert compiled.output.contains('parsed .vh files'), compiled.output
			}
			result := os.exec([binary])
			assert result.exit_code == 0, '${test_file} ${phase}: ${result.output}'
		}
	}
}
