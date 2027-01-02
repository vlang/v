import os
import v.cmdexec

fn test_cached_float_interpolation_preserves_its_allocation_budget() ! {
	$if !macos && !linux {
		return
	}
	if _ := os.find_abs_path_of_executable('clang') {
	} else {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_float_interpolation_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cache := os.join_path(root, 'cache')
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'probe')
	program := 'fn format_values(a f64, b f64, c f64, d f64) string {
	return "rect|\${a:.1f}|\${b:.1f}|\${c:.1f}|\${d:.1f}|\${a:.4f}|\${b:.4f}|\${c:.4f}|\${d:.4f}|\${a:.1f}|\${b:.1f}"
}
fn main() {
	before := gc_heap_usage().total_bytes
	mut length := 0
	for _ in 0 .. 1000 {
		text := format_values(10.3, 0.123456, 200.25, 7.0)
		length += text.len
	}
	after := gc_heap_usage().total_bytes
	println("\${length}:\${after - before}")
	println(format_values(10.3, 0.123456, 200.25, 7.0))
}'
	// `-prod` bypasses the module cache, so build for development to reuse the
	// cached module interfaces.
	mut flags := ['-cc', 'clang', '-gc', 'boehm', '-d', 'use_bundled_libgc', '-show-timings']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			flags << ['-d', 'glibc']
		}
	}
	environment := {
		'VFLAGS':                              ''
		'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3_CACHE_ALL_DECLARATIONS':           ''
		'V3CACHE':                             cache
		'V3_CACHE_TRACE':                      '1'
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
		'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
	}
	for phase in ['cold', 'warm'] {
		// Change a program symbol so the warm build generates C again while reusing
		// the same cached module interfaces and their pruned declarations.
		os.write_file(source, program.replace('format_values', 'format_values_${phase}'))!
		compiled := cmdexec.run_in_merged_with_env(@VEXE, [...flags, '-o', binary, source], '', environment)
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		if phase == 'warm' {
			assert compiled.output.contains('parsed .vh files'), compiled.output
			assert !compiled.output.contains('starting again with all of them'), compiled.output
			// A macOS development build keeps every declaration for the plans of its
			// program cache (see use_macos_dev_program_cache in the driver); elsewhere
			// the warm build leaves out the functions that the program does not name.
			$if !macos {
				pruned := compiled.output.all_after('V3 cached declarations: left out ').all_before(' functions').int()
				assert pruned > 0, compiled.output
			}
		}
		run := os.exec([binary])
		assert run.exit_code == 0, '${phase}: ${run.output}'
		lines := run.output.trim_space().split_into_lines()
		assert lines.len == 2, run.output
		assert lines[1] == 'rect|10.3|0.1|200.3|7.0|10.3000|0.1235|200.2500|7.0000|10.3|0.1', run.output
		counts := lines[0].split(':')
		assert counts.len == 2, run.output
		assert counts[0] == '63000', run.output
		// The result may allocate; ten per-hole temporary strings must not.
		assert counts[1].u64() <= 256000, '${phase}: ${run.output}'
	}
}

// A loop over `s.split(',')` builds no array of the parts. Its lowering must not depend on
// a function that only string.split_next calls, as a cached interface leaves that out.
fn test_cached_build_keeps_the_lowering_of_split_loops() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'cached_split_loop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	binary := os.join_path(root, 'probe')
	environment := {
		'VFLAGS':                              ''
		'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3_CACHE_ALL_DECLARATIONS':           ''
		'V3CACHE':                             os.join_path(root, 'cache')
		'V3_CACHE_TRACE':                      '1'
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
		'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
	}
	for phase in ['cold', 'warm'] {
		// Splitting a million commas before the loop takes more than 50 MB.
		os.write_file(source, "import runtime

fn first_${phase}(s string) string {
	for part in s.split(',') {
		return part
	}
	return 'none'
}

fn main() {
	text := 'a' + ','.repeat(1_000_000)
	before := runtime.used_memory()!
	println(first_${phase}(text))
	after := runtime.used_memory()!
	println(after < before + 16 * 1024 * 1024)
}
")!
		compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-gc', 'none', '-show-timings', '-o',
			binary, source],
			'', environment)
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		if phase == 'warm' {
			assert compiled.output.all_after('parsed .vh files').trim_space().int() > 0, compiled.output
		}
		run := os.exec([binary])
		assert run.exit_code == 0, '${phase}: ${run.output}'
		assert run.output.split_into_lines() == ['a', 'true'], '${phase}: ${run.output}'
	}
}

// Stringifying a value of `Value` calls the auto-str helper of the type for the
// values of its map variant.
const cached_auto_str_module = 'module cachedstr

pub type Value = []Value | int | map[string]Value | string

pub fn (v Value) describe() string {
	return v.str()
}

pub fn touch() int {
	return 7
}
'

const stringifies_in_program = 'import cachedstr

fn main() {
	println(cachedstr.Value(1))
	println(cachedstr.Value(2).describe())
}
'

const stringifies_in_module = 'import cachedstr

fn main() {
	println(cachedstr.touch())
}
'

// `toml.Any.string` stringifies a `toml.Any`, like the program does here.
const toml_stringifies_in_program = 'import toml

fn main() {
	doc := toml.parse_text("a = 1") or { panic(err) }
	println(doc.value("a"))
}
'

const toml_stringifies_in_module = 'import toml

fn main() {
	doc := toml.parse_text("a = 1") or { panic(err) }
	println(doc.value("a").string())
}
'

struct CachedAutoStrProbe {
	root       string
	app        string
	cache      string
	executable string
	env        map[string]string
}

fn new_cached_auto_str_probe(name string) !CachedAutoStrProbe {
	root := os.join_path(os.vtmp_dir(), 'cached_module_auto_str_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	app := os.join_path(root, 'app')
	modules := os.join_path(root, 'modules')
	os.mkdir_all(app)!
	os.mkdir_all(os.join_path(modules, 'cachedstr'))!
	os.write_file(os.join_path(app, 'v.mod'), "Module { name: 'cached_module_auto_str' }")!
	os.write_file(os.join_path(modules, 'cachedstr', 'cachedstr.v'), cached_auto_str_module)!
	cache := os.join_path(root, 'cache')
	mut env := os.environ()
	for variable in ['VFLAGS', 'VEXE', 'V3_CACHE_FORCE_SOURCE', 'V3_INTERNAL_CACHE_FORCE_SOURCE'] {
		env.delete(variable)
	}
	env['V3CACHE'] = cache
	env['VMODULES'] = modules
	return CachedAutoStrProbe{
		root:       root
		app:        app
		cache:      cache
		executable: os.join_path(root, 'probe' + $if windows { '.exe' } $else { '' })
		env:        env
	}
}

// build builds `source`, as the program `name`, with the module cache of the probe,
// and returns what the program printed.
fn (probe CachedAutoStrProbe) build(cc string, name string, source string) string {
	return probe.run_build(probe.compile(cc, name, source))
}

fn (probe CachedAutoStrProbe) compile(cc string, name string, source string) os.Result {
	main_file := os.join_path(probe.app, '${name}.v')
	os.write_file(main_file, source) or { panic(err) }
	mut process := os.new_process(@VEXE)
	process.set_environment(probe.env)
	process.set_args(['-cc', cc, '-gc', 'none', '-path',
		'${os.join_path(probe.root, 'modules')}|@vlib', '-o', probe.executable, main_file])
	process.set_redirect_stdio()
	process.wait()
	output := process.stdout_slurp() + process.stderr_slurp()
	code := process.code
	process.close()
	return os.Result{ exit_code: code, output: output }
}

fn (probe CachedAutoStrProbe) run_build(build os.Result) string {
	assert build.exit_code == 0, build.output
	// A program that defines a helper that a cached object defines too fails to
	// link, and the build then starts over without the object.
	assert !build.output.contains('rejected cached V build artifacts'), build.output
	run := os.exec([probe.executable])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn (probe CachedAutoStrProbe) has_object(module_name string) bool {
	return os.walk_ext(probe.cache, '.o').any(os.file_name(it).starts_with('${module_name}_'))
}

fn cached_auto_str_cc() ?string {
	$if windows {
		// No Windows build writes module objects: the bundled TinyCC caches them only on
		// Linux and macOS, and a MinGW gcc outside /usr/bin is outside the native cache
		// contract (see `v_native_compiler_cacheable_in_root`).
		return none
	}
	return os.find_abs_path_of_executable('clang') or { return none }
}

// The object of a module calls the auto-str helpers that its code asks for, also
// when the program asked for them first. A later program that reads the module
// from its header, and stringifies nothing, has to define them too.
fn test_cached_object_finds_the_auto_str_helper_that_its_code_calls() ! {
	cc := cached_auto_str_cc() or { return }
	probe := new_cached_auto_str_probe('module_call')!
	defer { os.rmdir_all(probe.root) or {} }
	toml := new_cached_auto_str_probe('toml_call')!
	defer { os.rmdir_all(toml.root) or {} }
	// Warm the two independent caches together before testing their module headers.
	toml_program := spawn toml.compile(cc, 'toml_program', toml_stringifies_in_program)
	program := probe.compile(cc, 'program', stringifies_in_program)
	toml_program_output := toml.run_build(toml_program.wait())
	assert toml_program_output == 'Any(1)'
	assert toml.has_object('toml')
	assert probe.run_build(program) == 'Value(1)\nValue(2)'
	assert probe.has_object('cachedstr')

	toml_module := spawn toml.compile(cc, 'toml_module', toml_stringifies_in_module)
	module_build := probe.compile(cc, 'module', stringifies_in_module)
	toml_module_output := toml.run_build(toml_module.wait())
	assert toml_module_output == 'Any(1)'
	assert probe.run_build(module_build) == '7'
}

// A program that asks for the auto-str helper that a cached object calls does not
// define it a second time.
fn test_program_does_not_define_an_auto_str_helper_twice() ! {
	cc := cached_auto_str_cc() or { return }
	probe := new_cached_auto_str_probe('program_call')!
	defer { os.rmdir_all(probe.root) or {} }
	assert probe.build(cc, 'module', stringifies_in_module) == '7'
	assert probe.has_object('cachedstr')
	assert probe.build(cc, 'program', stringifies_in_program) == 'Value(1)\nValue(2)'
	assert probe.build(cc, 'module', stringifies_in_module) == '7'
}

fn test_cached_body_keeps_builtin_enum_stringifier_after_source_refresh() ! {
	$if windows {
		// No Windows build writes module objects: the bundled TinyCC caches them only on
		// Linux and macOS, and a MinGW gcc outside /usr/bin is outside the native cache
		// contract (see `v_native_compiler_cacheable_in_root`).
		return
	}
	cc := os.find_abs_path_of_executable('clang') or { return }
	root := os.join_path(os.vtmp_dir(), 'cached_source_enum_str_${os.getpid()}')
	app := os.join_path(root, 'app')
	modules := os.join_path(root, 'modules')
	os.mkdir_all(app)!
	os.mkdir_all(os.join_path(modules, 'cached'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(app, 'v.mod'), "Module { name: 'cached_source_enum_str' }")!
	os.write_file(os.join_path(modules, 'cached', 'cached.v'), 'module cached

pub fn describe(kind AttributeKind) string {
	return "\${kind}"
}

pub fn touch() {}
')!
	source := os.join_path(app, 'main.v')
	executable := os.join_path(root, 'probe' + $if windows { '.exe' } $else { '' })
	cache := os.join_path(root, 'cache')
	mut environment := os.environ()
	for name in ['VFLAGS', 'VEXE', 'V3_CACHE_FORCE_SOURCE', 'V3_INTERNAL_CACHE_FORCE_SOURCE'] {
		environment.delete(name)
	}
	environment['V3CACHE'] = cache
	environment['VMODULES'] = modules
	for warm in [false, true] {
		body := if warm { 'cached.touch()' } else { 'println(cached.describe(.string))' }
		os.write_file(source, 'import cached\nfn main() { ${body} }\n')!
		if warm {
			// A refreshed dependency is parsed from .v while the cached caller's
			// .vh omits the body that names its generated enum stringifier.
			environment['V3_INTERNAL_CACHE_FORCE_SOURCE'] = 'builtin'
		}
		mut process := os.new_process(@VEXE)
		process.set_environment(environment)
		process.set_args(['-cc', cc, '-gc', 'none', '-path', '${modules}|@vlib', '-o', executable,
			source])
		process.set_redirect_stdio()
		process.wait()
		output := process.stdout_slurp() + process.stderr_slurp()
		code := process.code
		process.close()
		assert code == 0, 'warm=${warm}: ${output}'
		run := os.exec([executable])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == if warm { '' } else { 'string' }
		assert os.walk_ext(cache, '.o').any(os.file_name(it).starts_with('cached_'))
	}
}

struct CachedCheckerCase {
	output      string
	environment map[string]string
}

fn test_cached_build_discovers_generics_and_retains_checker_metadata_in_parallel() {
	// Embedded text and bytes exercise generic calls in cached builtin bodies.
	// Cold/warm builds with default and four workers also cover metadata ownership
	// through cache planning, after scoped transformation and C generation finish.
	$if windows {
		// No Windows build writes module objects: the bundled TinyCC caches them only on
		// Linux and macOS, and a MinGW gcc outside /usr/bin is outside the native cache
		// contract (see `v_native_compiler_cacheable_in_root`).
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
	mut cases := []CachedCheckerCase{}
	for jobs in ['', '4'] {
		name := if jobs.len == 0 { 'default' } else { jobs }
		cases << CachedCheckerCase{
			output:      os.join_path(root, 'probe_${name}' + $if windows { '.exe' } $else { '' })
			environment: {
				'VFLAGS':                ''
				'VOSARGS':               ''
				'VJOBS':                 jobs
				'V3CACHE':               os.join_path(root, 'cache_${name}')
				'V3_CACHE_FORCE_SOURCE': ''
			}
		}
	}
	// Each worker count has its own cache and executable. Finish both cold builds before reuse.
	for index in 0 .. 2 {
		mut builds := []thread os.Result{}
		for tc in cases {
			builds << spawn cmdexec.run_in_merged_with_env(@VEXE, [...compiler_flags, '-o', tc.output,
				source], '', tc.environment)
		}
		for i, build in builds.wait() {
			tc := cases[i]
			jobs := tc.environment['VJOBS']
			assert build.exit_code == 0, 'VJOBS=${jobs}, build ${index}: ${build.output}'
			run := cmdexec.run_in_merged_with_env(tc.output, [], '', tc.environment)
			assert run.exit_code == 0, run.output
			assert run.output.trim_space() == '${payload.len}:${payload.len}'
			objects := os.walk_ext(tc.environment['V3CACHE'], '.o')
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
