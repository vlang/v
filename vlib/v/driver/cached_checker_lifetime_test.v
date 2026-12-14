import os
import v.cmdexec

fn test_cached_build_discovers_generics_and_retains_checker_metadata_in_parallel() {
	// Embedded text and bytes exercise generic calls in cached builtin bodies.
	// Cold/warm builds with default and four workers also cover metadata ownership
	// through cache planning, after scoped transformation and C generation finish.
	$if windows {
		// No Windows build writes module objects: the bundled TinyCC caches them only on
		// Linux and macOS, and a MinGW gcc outside /usr/bin is outside the native cache
		// contract (see `v3_native_compiler_cacheable_in_root`).
		eprintln('skipping cached checker lifetime test: Windows builds do not cache module objects')
		return
	}
	cc := 'cc'
	if _ := os.find_abs_path_of_executable(cc) {
	} else {
		eprintln('skipping cached checker lifetime test: ${cc} is unavailable')
		return
	}
	probe := os.exec([cc, '-v'])
	if probe.exit_code != 0 {
		eprintln('skipping cached checker lifetime test: ${cc} cannot run')
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_checker_lifetime_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	payload := 'compiler bytes\n'.repeat(200)
	os.write_file(os.join_path(root, 'data.txt'), payload)!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'fn main() {
	file := \$embed_file("data.txt")
	text := file.to_string()
	bytes := file.to_bytes()
	println("\${text.len}:\${bytes.len}")
}')!
	mut compiler_flags := ['-cc', cc, '-building-v']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		$if glibc ? {
			if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				// The compiler build already disables GC.
				compiler_flags << '-glibc'
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			compiler_flags << ['-d', 'no_segfault_handler']
		}
	}
	for jobs in ['', '4'] {
		cache := os.join_path(root, 'cache_' + if jobs.len == 0 { 'default' } else { jobs })
		environment := {
			'VFLAGS':                ''
			'VOSARGS':               ''
			'VJOBS':                 jobs
			'V3CACHE':               cache
			'V3_CACHE_FORCE_SOURCE': ''
		}
		for index in 0 .. 2 {
			output := os.join_path(root, 'probe' + $if windows { '.exe' } $else { '' })
			build := cmdexec.run_in_merged_with_env(@VEXE, [...compiler_flags, '-o', output, source], '', environment)
			assert build.exit_code == 0, 'VJOBS=${jobs}, build ${index}: ${build.output}'
			run := cmdexec.run_in_merged_with_env(output, [], '', environment)
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == '${payload.len}:${payload.len}'
			objects := os.walk_ext(cache, '.o')
			assert objects.any(os.file_name(it).starts_with('builtin_')), objects.str()
		}
	}
}
