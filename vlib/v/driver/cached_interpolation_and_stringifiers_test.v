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
	assert code == 0, output
	// A program that defines a helper that a cached object defines too fails to
	// link, and the build then starts over without the object.
	assert !output.contains('rejected cached V build artifacts'), output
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
		// contract (see `v3_native_compiler_cacheable_in_root`).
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
	assert probe.build(cc, 'toml_program', toml_stringifies_in_program) == 'Any(1)'
	assert probe.has_object('toml')
	assert probe.build(cc, 'toml_module', toml_stringifies_in_module) == 'Any(1)'
	assert probe.build(cc, 'program', stringifies_in_program) == 'Value(1)\nValue(2)'
	assert probe.has_object('cachedstr')
	assert probe.build(cc, 'module', stringifies_in_module) == '7'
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
		// contract (see `v3_native_compiler_cacheable_in_root`).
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
