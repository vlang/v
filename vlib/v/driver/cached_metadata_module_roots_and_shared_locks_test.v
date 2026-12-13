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

// A diagnostic about a declaration of a module that the build read from its cache header
// names the source that declares it, as a build of that module from source does, never the
// header in the cache.
fn test_details_name_the_source_of_a_cached_declaration() {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_declaration_diagnostic_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	cache := os.join_path(root, 'cache')
	environment := {
		'VFLAGS':  ''
		'V3CACHE': cache
	}
	mut args := []string{}
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	warm := os.join_path(root, 'warm.v')
	os.write_file(warm, 'fn main() {\n\tprintln(os_args_len())\n}\n\nfn os_args_len() int {\n\treturn 1\n}\n') or {
		panic(err)
	}
	warm_build := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', os.join_path(root, 'warm'),
		warm],
		@VEXEROOT, environment)
	assert warm_build.exit_code == 0, warm_build.output
	if !os.walk_ext(cache, '.vh').any(os.file_name(it).starts_with('builtin_')) {
		// This environment builds without the module cache: nothing to map.
		return
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'struct Option {}\n\nfn main() {\n\tprintln(1)\n}\n') or { panic(err) }
	result := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', os.join_path(root, 'main'),
		source],
		@VEXEROOT, environment)
	assert result.exit_code != 0, result.output
	assert result.output.contains('cannot register struct `Option`'), result.output
	assert result.output.contains('vlib/builtin/chan_option_result.v:'), result.output
	assert result.output.contains('struct Option {'), result.output
	assert !result.output.contains('.vh:'), result.output
}

fn test_cached_dependencies_keep_source_module_functions() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_source_module_roots_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cache := os.join_path(root, 'cache')
	vtmp := os.join_path(root, 'tmp')
	os.mkdir_all(vtmp)!
	vroot := os.dir(@VEXE)
	source := os.join_path(vroot, 'vlib', 'sync', 'waitgroup_test.v')
	environment := {
		'VFLAGS':                              ''
		'V3CACHE':                             cache
		'VTMP':                                vtmp
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
		'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
	}
	mut args := ['-no-retry-compilation', '-cc', 'cc', '-show-timings', '-skip-running', '-run-only',
		'test_waitgroup_reuse']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-gc', 'none']
			$if glibc ? {
				args << ['-d', 'glibc']
			}
		}
	}
	mut time_header := ''
	for phase in ['cold', 'warm'] {
		program := os.join_path(root, phase)
		// sync stays in the program unit while the cached time object calls its
		// mutex helpers. Those calls are absent from time's declaration header.
		compiled := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', program, source], vroot,
			environment)
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		if phase == 'cold' {
			headers := os.walk_ext(cache, '.vh').filter(os.file_name(it).starts_with('time_'))
			assert headers.len > 0, compiled.output
			time_header = os.file_name(headers[0])
		} else {
			assert compiled.output.contains(time_header), compiled.output
			assert !compiled.output.contains('starting again with all of them'), compiled.output
		}
		result := cmdexec.run_with_timeout(program, [], 10_000)
		assert result.exit_code == 0, '${phase}: ${result.output}'
	}
}

// `lock` on a `shared` parameter inside a spawned function.
const shared_lock_program = 'struct Acc {
mut:
	n int
}

fn add(shared a Acc) {
	lock a {
		a.n++
	}
}

fn main() {
	shared a := Acc{}
	t := spawn add(shared a)
	t.wait()
	rlock a {
		println(a.n)
	}
}
'

// This program hung forever when its module objects came from the object cache.
// The cached `sync` object had been built with V's fallback declaration of
// `pthread_rwlock_t` (256 bytes), while the program itself used the system header
// (56 bytes). The two disagreed about where `sync.RwMutex.inited` is, so
// `RwMutex.lazy_init` read past the end of the shared struct and spun on garbage.
// Building the same source twice, with the cache of the first build in place, is
// what selects the cached objects; the second program must still print `1`.
fn test_lock_on_a_shared_parameter_in_a_spawned_fn_with_cached_module_objects() {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'shared_lock_cached_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	cache := os.join_path(root, 'cache')
	env := {
		'VTMP':   cache
		'VCACHE': cache
	}
	mut args := []string{}
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			args << ['-d', 'glibc']
		}
	}
	for name in ['first', 'second'] {
		source := os.join_path(root, '${name}.v')
		program := os.join_path(root, name)
		os.write_file(source, shared_lock_program)!
		build := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', program, source],
			root, env)
		assert build.exit_code == 0, build.output
		outcome := cmdexec.run_with_timeout(program, [], 10_000)
		assert outcome.exit_code == 0, '${name}: the program did not finish or failed (exit code ${outcome.exit_code}): ${outcome.output}'
		assert outcome.output.trim_space() == '1', '${name}: expected 1, got: ${outcome.output}'
	}
}
