import os
import v.tests.testdata.module_cache_helpers { assert_no_module_cache_misses, assert_reused_modules, module_cache_asan_runtime_flags, module_cache_no_gc_flags, module_objects, new_project, parsed_source_files, pin_module_cache, save_env }

// These tests build one program, change it, and build it again. Ordinary warm
// builds read modules from cached interfaces and link cached objects without
// parsing builtin again or treating objects as belonging to another program.

// build compiles `main_file` and returns what the compiler printed, with the
// stage table of `-show-timings`.
fn build(root string, flags []string, main_file string, name string) string {
	mut args := [@VEXE]
	args << flags
	args << ['-show-timings', '-o', os.join_path(root, name), main_file]
	res := os.exec(args)
	assert res.exit_code == 0, res.output
	return res.output
}

fn run_built(root string, name string) string {
	res := os.exec([os.join_path(root, name)])
	assert res.exit_code == 0, res.output
	return res.output.trim_space()
}

fn test_tcc_caches_sha3_and_only_announces_new_module_objects() {
	$if !linux && !macos {
		return
	}
	root := new_project('module_cache_tcc_sha3')
	saved := pin_module_cache(os.join_path(root, 'cache'))
	defer {
		for env in saved { env.restore() }
		os.rmdir_all(root) or {}
	}
	main_file := os.join_path(root, 'main.v')
	program := 'import crypto.sha3
fn main() { println(sha3.sum512([]u8{len: 100}).hex()) }
'
	expected := '4c6fa0ffb3e69a54ad16e0efd3d2f40991a38bcc13ade00ca0de3e3055baaf6e' +
		'fa47cb1735476db83d180cf145e097b6dcf68dcdd131a9aa94b2a3b876921e69'
	os.write_file(main_file, program)!
	tcc_flags := ['-cc', 'tcc', ...module_cache_asan_runtime_flags()]
	// The timed run also populates the module cache for the warm builds.
	cold := os.exec([@VEXE, '-show-timings', ...tcc_flags, 'run', main_file])
	assert cold.exit_code == 0, cold.output
	assert cold.output.contains('  tcc '), cold.output
	assert cold.output.contains('Caching module crypto.sha3...'), cold.output
	assert expected in cold.output.split_into_lines(), cold.output
	sha_objects := module_objects(root).filter(os.file_name(it).starts_with('sha3_'))
	assert sha_objects.len == 1, sha_objects.str()
	object_bytes := os.read_bytes(sha_objects[0])!
	wide_decimal := '1267650600228229401496703205376'
	wide_checks := 'wide := u128(1) << 100
	assert wide / u128(3) * u128(3) + wide % u128(3) == wide
	assert wide.str() == "${wide_decimal}"
	'
	// The edited program also exercises wide arithmetic against the cached runtime.
	os.write_file(main_file, program.replace('println(', wide_checks + 'println(') + '\nfn added_1() {}\n')!
	warm := build(root, tcc_flags, main_file, 'warm')
	assert_reused_modules(warm)
	assert module_objects(root).filter(os.file_name(it).starts_with('sha3_')) == sha_objects
	assert os.read_bytes(sha_objects[0])! == object_bytes
	assert run_built(root, 'warm') == expected

	// A local value keeps the quiet probe on the module cache path.
	silent_cache := os.join_path(root, 'silent_cache')
	os.setenv('V3CACHE', silent_cache, true)
	os.write_file(main_file, 'fn main() {\n\tvalue := "${wide_decimal}"\n\tprintln(value)\n}\n')!
	quiet := os.exec([@VEXE, '-show-timings', '-silent', ...tcc_flags, 'run', main_file])
	assert quiet.exit_code == 0, quiet.output
	assert !quiet.output.contains('Caching module '), quiet.output
	assert wide_decimal in quiet.output.split_into_lines(), quiet.output
	assert os.walk_ext(silent_cache, '.o').any(os.file_name(it).starts_with('builtin_'))

	os.setenv('V3CACHE', os.join_path(root, 'default_run_cache'), true)
	os.unsetenv('V3_CACHE_TRACE')
	// The default build also exercises os's implicit closure runtime dependency.
	ordinary_program := 'import os\n' + program.replace_once('fn main() {',
		'fn main() {\n\tassert os.file_name("test/example.v") == "example.v"\n\t')
	os.write_file(main_file, ordinary_program)!
	ordinary := os.exec([@VEXE, 'run', main_file])
	assert ordinary.exit_code == 0, ordinary.output
	assert ordinary.output.trim_space() == expected, ordinary.output

	// Change the program so it must link against os's cached module.
	os.setenv('V3_CACHE_TRACE', '1', true)
	os.write_file(main_file, ordinary_program + '\nfn added() {}\n')!
	warm_default := build(root, [], main_file, 'default_warm')
	assert_reused_modules(warm_default)
	assert !warm_default.contains('implicit tcc could not be used'), warm_default
	assert run_built(root, 'default_warm') == expected
}

const program_with_imports = 'import time
import strconv

fn main() {
	started := time.now()
	n := strconv.atoi("41") or { 0 }
	println(n + 1)
	assert time.since(started) >= 0
}
'

// The same program with one more function: its declarations changed, so no plan
// of the program itself can be reused, only its modules.
const program_with_another_function = 'import time
import strconv

fn doubled(n int) int {
	return n * 2
}

fn main() {
	started := time.now()
	n := strconv.atoi("41") or { 0 }
	println(doubled(n + 1))
	assert time.since(started) >= 0
}
'

fn test_default_cache_reuses_modules_and_honors_opt_outs() {
	$if windows {
		return
	}
	tcc_flags := ['-cc', 'tcc']
	mut flag_sets := [([]string{})]
	$if linux || macos {
		flag_sets << [['-cc', 'cc'], tcc_flags]
	} $else {
		if _ := os.find_abs_path_of_executable('cc') {
			flag_sets << ['-cc', 'cc']
		}
	}
	mut shared_tcc_cache := false
	for i, flags in flag_sets {
		if shared_tcc_cache && flags == tcc_flags {
			continue
		}
		root := new_project('module_cache_default_opt_out_${i}')
		mut saved := pin_module_cache(os.join_path(root, 'cache'))
		saved << save_env('CFLAGS')
		os.unsetenv('CFLAGS')
		defer {
			for env in saved { env.restore() }
			os.rmdir_all(root) or {}
		}
		main_file := os.join_path(root, 'main.v')
		write_stable_cache_fixture(main_file, program_with_imports)!
		uses_system_cc := flags == ['-cc', 'cc']
		mut build_flags := flags.clone()
		if uses_system_cc {
			build_flags << module_cache_asan_runtime_flags()
		}
		cold := build(root, build_flags, main_file, 'cold')
		assert run_built(root, 'cold') == '42'
		uses_bundled_tcc := i == 0 && cold.contains('  tcc ') && cold.contains('C module plan')
		if uses_bundled_tcc {
			shared_tcc_cache = true
			assert parsed_source_files(cold) > 1, cold
			assert_ambient_c_flags_bypass_module_cache(root, main_file)
		}
		$if linux || macos {
			assert cold.contains('C module plan'), cold
			// Native headers can force an unchanged program to link again.
			native_header_bypass := 'V3 program executable not cached: native headers require C compiler processing'
			if !cold.contains(native_header_bypass) {
				warm := build(root, build_flags, main_file, 'warm')
				assert warm.contains('cc (cached)') || warm.contains(native_header_bypass), warm
				assert run_built(root, 'warm') == '42'
			}
			// Check the alias with TinyCC and the canonical spelling with the system compiler.
			option := if uses_bundled_tcc || flags == tcc_flags { '--no-cache' } else { '-nocache' }
			assert_cli_cache_opt_out(root, build_flags, main_file, option)
		}
		if uses_bundled_tcc {
			os.write_file(main_file, program_with_another_function)!
			warm := build(root, flags, main_file, 'changed')
			assert_reused_modules(warm)
			assert warm.contains('  tcc '), warm
			assert run_built(root, 'changed') == '84'
		}
		if uses_system_cc {
			assert_cached_modules_survive_program_edits(root, build_flags, main_file, cold)
		}
	}
}

fn assert_cli_cache_opt_out(root string, flags []string, main_file string, option string) {
	disabled := build(root, [...flags, option], main_file, 'disabled')
	assert parsed_source_files(disabled) > 1, disabled
	assert !disabled.contains('C module plan'), disabled
	assert !disabled.contains('cc (cached)'), disabled
	assert !disabled.contains('Caching module '), disabled
	assert run_built(root, 'disabled') == '42'
}

// Ambient C toolchain flags are outside the cached module object key.
fn assert_ambient_c_flags_bypass_module_cache(root string, main_file string) {
	published := module_objects(root)
	assert published.len > 0
	os.setenv('CFLAGS', '-DV_MODULE_CACHE_REUSE_TEST=1', true)
	defer { os.unsetenv('CFLAGS') }
	flagged := build(root, []string{}, main_file, 'flagged')
	assert !flagged.contains('C module plan'), flagged
	assert parsed_source_files(flagged) > 1, flagged
	assert run_built(root, 'flagged') == '42'
	assert module_objects(root) == published
}

// Give cache fixtures an mtime older than the next build's start marker.
fn write_stable_cache_fixture(path string, content string) ! {
	os.write_file(path, content)!
	mtime := os.file_last_mod_unix(path) - 5
	os.utime(path, mtime, mtime)!
}

fn test_warm_generic_function_literals_belong_to_program_specializations() {
	$if !linux && !macos {
		return
	}
	for compiler in ['cc', 'tcc'] {
		root := new_project('module_cache_generic_literals_${compiler}')
		mut saved := pin_module_cache(os.join_path(root, 'cache'))
		saved << save_env('VMODULES')
		os.setenv('VMODULES', os.join_path(root, 'modules'), true)
		defer {
			for env in saved { env.restore() }
			os.rmdir_all(root) or {}
		}
		os.mkdir_all(os.join_path(root, 'modules', 'callbacks'))!
		write_stable_cache_fixture(os.join_path(root, 'modules', 'callbacks', 'callbacks.v'), 'module callbacks
pub fn first[T]() fn (T) int { return fn [T](c T) int { return c.value } }
pub fn second[T]() fn (T) int { return fn [T](c T) int { return c.value * 2 } }
pub fn third[T]() fn (T) int { return fn [T](c T) int { return c.value * 3 } }
')!
		main_file := os.join_path(root, 'main.v')
		prefix := 'import callbacks\npub struct Context { value int }\n'
		os.write_file(main_file, prefix + 'fn main() {
	x := callbacks.first[Context]()
	println(x(Context{value: 1}))
}
')!
		flags := ['-cc', compiler, ...module_cache_no_gc_flags(), '-no-retry-compilation']
		build(root, flags, main_file, 'cold')
		assert run_built(root, 'cold') == '1'
		published := module_objects(root)
		program := prefix + 'fn main() {
	x := callbacks.first[Context]()
	y := callbacks.second[Context]()
	z := callbacks.third[Context]()
	println(x(Context{value: 1}) + y(Context{value: 2}) + z(Context{value: 3}))
}
'
		for i in 0 .. 2 {
			os.write_file(main_file, program + '\nfn added_${i}() {}\n')!
			mut warm_flags := flags.clone()
			if i == 1 { warm_flags << '-no-parallel' }
			warm := build(root, warm_flags, main_file, 'warm')
			assert_reused_modules(warm)
			assert module_objects(root) == published
			assert run_built(root, 'warm') == '14'
		}
	}
}

fn test_tcc_uses_cached_declarations_for_anonymous_and_fixed_arrays() {
	$if !linux && !macos {
		return
	}
	root := new_project('module_cache_program_retry')
	mut saved := pin_module_cache(os.join_path(root, 'cache'))
	// The generated test runs every case. Assertion timing disables module caching.
	saved << ['VTEST_ONLY_FN', 'VTEST_SHOW_ASSERTS'].map(save_env(it))
	os.unsetenv('VTEST_ONLY_FN')
	os.unsetenv('VTEST_SHOW_ASSERTS')
	defer {
		for env in saved {
			env.restore()
		}
		os.rmdir_all(root) or {}
	}
	fixtures := ['inferred_anonymous_array_storage_test.v',
		'options/option_struct_init_fixed_array_alias_test.v']
	// Run both sets of assertions against the same cold and warm module caches.
	mut sources := []string{cap: fixtures.len}
	for fixture in fixtures {
		sources << os.read_file(os.join_path(@VEXEROOT, 'vlib/v/tests', fixture))!
	}
	runtime_flags := module_cache_asan_runtime_flags()
	mut default_uses_tcc := false
	for i, compiler_flags in [['-skip-running'], ['-cc', 'tcc', '-skip-running']] {
		flags := [...compiler_flags, ...runtime_flags]
		explicit_tcc := i == 1
		shared_cache := explicit_tcc && default_uses_tcc
		if !shared_cache {
			os.setenv('V3CACHE', os.join_path(root, 'cache${i}'), true)
		}
		// A separate source path keeps the explicit build's program cache independent.
		main_file := os.join_path(root, if explicit_tcc { 'explicit_test.v' } else { 'main_test.v' })
		os.write_file(main_file, sources.join('\n'))!
		for iteration in 0 .. (if shared_cache { 1 } else { 2 }) {
			output := build(root, flags, main_file, 'program')
			assert !output.contains('the bundled TinyCC could not compile or link the cached program'), output
			assert !output.contains('implicit tcc could not be used'), output
			if !explicit_tcc && iteration == 0 {
				default_uses_tcc = output.contains('  tcc ') && output.contains('C module plan')
			}
			if shared_cache || iteration == 1 {
				assert_reused_modules(output)
			}
			_ := run_built(root, 'program')
		}
	}
}

// A program that only prints literals needs a fraction of `builtin`, and a build
// that publishes `builtin` from it must still check and compile all of it: the
// interface and the object serve the next program, which uses much more.
fn test_literal_only_program_publishes_whole_modules_for_other_programs() {
	$if windows {
		return
	}
	root := new_project('module_cache_reuse_literal')
	saved := pin_module_cache(os.join_path(root, 'cache'))
	defer {
		for env in saved {
			env.restore()
		}
		os.rmdir_all(root) or {}
	}
	hello := os.join_path(root, 'hello.v')
	os.write_file(hello, "fn main() {\n\tprintln('hello world')\n}\n") or { panic(err) }
	cold := build(root, []string{}, hello, 'hello')
	// Keep the hello-world run from the regression test for issue #27330.
	assert run_built(root, 'hello') == 'hello world'
	if !cold.contains('  tcc ') || !cold.contains('C module plan') {
		return
	}

	other := os.join_path(root, 'other.v')
	os.write_file(other, "fn main() {\n\tmut counts := map[string]int{}\n\tfor word in 'a b a c a'.split(' ') {\n\t\tcounts[word]++\n\t}\n\tmut keys := counts.keys()\n\tkeys.sort()\n\tprintln('\${keys} \${counts['a']} \${f64(counts.len) / 2:.2f}')\n}\n") or {
		panic(err)
	}
	warm := build(root, []string{}, other, 'other')
	assert_reused_modules(warm)
	assert run_built(root, 'other') == "['a', 'b', 'c'] 3 1.50"
}

fn compiled_a_module(output string) bool {
	return output.contains('Hint: cached ')
}

// The program above with an error type of its own. `builtin` has code that tells
// the implementers of `IError` apart, and this program has one more of them.
const program_with_an_error_type = 'import time
import strconv

struct TooBig {
	Error
	limit int
}

fn (e TooBig) msg() string {
	return "more than " + e.limit.str()
}

fn checked(n int) !int {
	if n > 40 {
		return TooBig{
			limit: 40
		}
	}
	return n
}

fn main() {
	started := time.now()
	n := strconv.atoi("41") or { 0 }
	checked(n) or { println(err.msg()) }
	println(checked(n - 1) or { 0 })
	assert time.since(started) >= 0
}
'

// The object of a module is the C generated for it, compiled. A program with other
// implementers of an interface that the modules see generates that C once more, to
// find that it is the C of the object that is there.
fn assert_cached_modules_survive_program_edits(root string, flags []string, plain string, cold string) {
	assert compiled_a_module(cold), cold
	assert parsed_source_files(cold) > 1, cold
	objects := module_objects(root)
	assert objects.len > 0

	with_error := os.join_path(root, 'with_error.v')
	os.write_file(with_error, program_with_an_error_type) or { panic(err) }
	first := build(root, flags, with_error, 'with_error')
	assert !compiled_a_module(first), first
	assert module_objects(root) == objects
	assert run_built(root, 'with_error') == 'more than 40\n40'

	// From here on the modules are read from their interfaces again.
	os.write_file(with_error, program_with_an_error_type.replace('n - 1', 'n - 2')) or {
		panic(err)
	}
	second := build(root, flags, with_error, 'with_error')
	assert_reused_modules(second)
	assert run_built(root, 'with_error') == 'more than 40\n39'

	// The first program still finds its module objects after adding an interface
	// whose implementers belong to the program.
	shapes := 'interface Shape {
	area() int
}

struct Square {
	side int
}

fn (s Square) area() int {
	return s.side * s.side
}

struct Rect {
	w int
	h int
}

fn (r Rect) area() int {
	return r.w * r.h
}

fn total(shapes []Shape) int {
	mut sum := 0
	for shape in shapes {
		sum += shape.area()
	}
	return sum
}
'
	os.write_file(plain, program_with_another_function.replace('println(doubled(n + 1))',
		'println(doubled(n + 1))\n\tprintln(n + 1 + total([Shape(Square{2}), Rect{3, 4}]))') +
		shapes) or { panic(err) }
	warm := build(root, flags, plain, 'with_shapes')
	assert_reused_modules(warm)
	assert module_objects(root) == objects
	assert run_built(root, 'with_shapes') == '84\n58'
}

// Interface implementer changes can require a new object. An installed module
// with a previously unreachable recover handler must still work from its cold object.
fn test_cached_fixed_array_maps_and_interface_implementers() {
	$if windows {
		return
	}
	os.find_abs_path_of_executable('cc') or { return }
	root := new_project('module_cache_reuse_maps_and_implementers')
	mut saved := pin_module_cache(os.join_path(root, 'cache'))
	saved << save_env('VMODULES')
	os.setenv('VMODULES', os.join_path(root, 'modules'), true)
	defer {
		for env in saved {
			env.restore()
		}
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'shapes')) or { panic(err) }
	write_stable_cache_fixture(os.join_path(root, 'shapes', 'shapes.v'), 'module shapes

pub interface Shape {
	area() int
}

pub fn describe(s Shape) string {
	return s.type_name() + " " + s.area().str()
}
') or {
		panic(err)
	}
	os.mkdir_all(os.join_path(root, 'modules', 'guarded'))!
	write_stable_cache_fixture(os.join_path(root, 'modules', 'guarded', 'guarded.v'), 'module guarded

pub fn checked(n int) int {
	defer {
		if msg := recover() {
			println("recovered: " + msg)
		}
	}
	if n > 2 {
		panic("too big")
	}
	return n
}

pub fn plain(n int) int {
	return n + 1
}
')!
	// stdatomic declares C.memory_order_* constants supplied by its headers.
	mut imports := 'import sync.stdatomic\n'
	mut setup := 'fn main() {
	mut value := u64(40)
	assert stdatomic.add_u64(&value, 2) == 42
	println(stdatomic.load_u64(&value))
'
	$if linux || macos {
		// Exercise os's implicit closure runtime with the system C compiler as well.
		imports += 'import os\n'
		setup += '\tassert os.file_name("test/example.v") == "example.v"\n'
	}
	scalar_map := setup + '	mut counts := map[string]int{}
	counts["key"] = 1
	println(counts["key"])'
	one := imports + 'import shapes
import guarded

struct Square {
	side int
}

fn (s Square) area() int {
	return s.side * s.side
}

fn main() {
	println(shapes.describe(Square{3}))
	println(guarded.plain(1))
}
'
	two := one.replace('fn main() {', 'struct Rect {
	w int
	h int
}

fn (r Rect) area() int {
	return r.w * r.h
}

fn main() {
	println(shapes.describe(Rect{2, 5}))')
	main_file := os.join_path(root, 'main.v')
	flags := ['-cc', 'cc', ...module_cache_asan_runtime_flags()]
	os.write_file(main_file, one.replace_once('fn main() {', scalar_map))!
	cold := build(root, flags, main_file, 'one')
	assert compiled_a_module(cold), cold
	assert parsed_source_files(cold) > 1, cold
	assert cold.contains('Caching module sync.stdatomic...'), cold
	assert run_built(root, 'one') == '42\n1\nSquare 9\n2'
	guarded_objects := module_objects(root).filter(os.file_name(it).starts_with('guarded_'))
	assert guarded_objects.len > 0

	os.write_file(main_file, two.replace_once('fn main() {', scalar_map))!
	middle := build(root, flags, main_file, 'two')
	assert !middle.contains('Caching module guarded'), middle
	assert module_objects(root).filter(os.file_name(it).starts_with('guarded_')) == guarded_objects
	assert run_built(root, 'two') == '42\n1\nRect 10\nSquare 9\n2'

	// Restore the shape set and reach guarded.checked for the first time.
	back := one.replace('Square{3}', 'Square{4}').replace('fn main() {', 'fn limited(n int) int {
	return guarded.checked(n)
}

fn main() {').replace('println(guarded.plain(1))', 'println(guarded.plain(1))
	println(limited(5))
	println("after")')
	fixed_array_map := setup + '	mut counts := map[[2]string]int{}
	first := ["first", "second"]!
	another := ["another", "key"]!
	counts[first] = 2
	counts[another] = 3
	assert counts[["first", "second"]!] == 2
	assert counts[["another", "key"]!] == 3
	println(counts[first])
	println(counts[another])'
	os.write_file(main_file, back.replace_once('fn main() {', fixed_array_map))!
	warm := build(root, flags, main_file, 'restored')
	assert !compiled_a_module(warm), warm
	assert_no_module_cache_misses(warm)
	assert !warm.contains('implicit tcc could not be used'), warm
	// Only the program and the local shapes module may be parsed from source.
	parsed := parsed_source_files(warm)
	assert parsed in [1, 2], warm
	if parsed == 2 {
		assert warm.split_into_lines().any(it.contains('.v files:') && it.contains('/shapes/shapes.v')), warm
	}
	assert warm.split_into_lines().any(it.contains('.vh files:') && it.contains('guarded_')), warm
	assert !warm.contains('/guarded/guarded.v'), warm
	assert run_built(root, 'restored') == '42\n2\n3\nSquare 16\n2\nrecovered: too big\n0\nafter'
}

fn write_cached_lifecycle_modules(root string) ! {
	os.mkdir_all(os.join_path(root, 'modules', 'cachelate'))!
	write_stable_cache_fixture(os.join_path(root, 'modules', 'cachelate', 'cachelate.v'), 'module cachelate
pub enum Mode { ready }
pub enum Wide as u64 { ready = 1 }
@[flag]
pub enum Permission { read write }
fn init() { println("module init") }
fn cleanup() { println("module cleanup") }
pub fn marker() {}
')!
	os.mkdir_all(os.join_path(root, 'modules', 'cacheinit'))!
	write_stable_cache_fixture(os.join_path(root, 'modules', 'cacheinit', 'cacheinit.v'), 'module cacheinit
pub const answer = make_answer()
fn make_answer() int {
	println("const initialized")
	return 42
}
pub fn v3_init_consts() int { return answer - 1 }
pub fn v3_init_consts_defaults() int { return answer }
')!
	os.mkdir_all(os.join_path(root, 'modules', 'cachevoid'))!
	write_stable_cache_fixture(os.join_path(root, 'modules', 'cachevoid', 'cachevoid.v'), 'module cachevoid
pub fn v3_init_consts() { println("user const function") }
pub fn v3_init_consts_defaults() { println("user defaults function") }
')!
}

fn assert_cached_lifecycle_output(output string, payload string) {
	lines := output.split_into_lines()
	assert lines.len == 10, output
	// Both modules initialize before main, regardless of their order.
	assert lines[..2].sorted() == ['const initialized', 'module init'], output
	assert lines[2..] == ['ready', 'ready', 'Permission{.read | .write}', 'user const function',
		'user defaults function', payload, 'body', 'module cleanup'], output
}

fn test_cached_lifecycle_and_payload_layouts_survive_warm_rebuilds() {
	$if windows {
		return
	}
	runtime_flags := module_cache_asan_runtime_flags()
	for compiler in ['cc', 'tcc'] {
		flags := ['-cc', compiler, ...runtime_flags]
		root := new_project('module_cache_lifecycle_payload_${compiler}')
		mut saved := pin_module_cache(os.join_path(root, 'cache'))
		saved << save_env('VMODULES')
		os.setenv('VMODULES', os.join_path(root, 'modules'), true)
		defer {
			for env in saved { env.restore() }
			os.rmdir_all(root) or {}
		}
		write_cached_lifecycle_modules(root)!
		os.mkdir_all(os.join_path(root, 'modules', 'cachetuple'))!
		write_stable_cache_fixture(os.join_path(root, 'modules', 'cachetuple', 'cachetuple.v'), 'module cachetuple
pub struct Child {
pub:
	value int
}
pub struct Box {
pub:
	child Child
}
pub struct Unused { value int }
pub fn marker() int { return 1 }
pub fn optional_pair() ?(Box, string) { return Box{ child: Child{ value: 41 } }, "option" }
pub fn result_pair() !(Box, string) { return Box{ child: Child{ value: 42 } }, "result" }
')!
		os.mkdir_all(os.join_path(root, 'modules', 'cachepayloads'))!
		write_stable_cache_fixture(os.join_path(root, 'modules', 'cachepayloads', 'cachepayloads.v'), 'module cachepayloads
struct UnusedLeaf { value int }
struct UnusedMiddle { leaf UnusedLeaf }
pub struct OptionLarge { child UnusedMiddle }
pub struct ResultLarge { child UnusedMiddle }
pub struct Used {
pub:
	value int
}
pub const unused_option = ?OptionLarge(none)
pub const unused_result = make_unused_result()
pub const kept_option = ?Used(none)
pub const kept_result = make_used_result()
fn make_unused_result() !ResultLarge { return ResultLarge{} }
fn make_used_result() !Used { return Used{ value: 7 } }
pub fn value() int { return 42 }
')!
		main_file := os.join_path(root, 'main.v')
		prefix := 'import cachetuple
import cachepayloads
import cachelate
import cacheinit
import cachevoid

fn assert_kept_constants() {
	assert cachepayloads.kept_option == none
	kept_result := cachepayloads.kept_result or { panic(err) }
	assert kept_result.value == 7
	assert cachepayloads.value() == 42
}

fn main() {
	cachelate.marker()
	println(cachelate.Mode.ready)
	println(cachelate.Wide.ready)
	println(cachelate.Permission.read | cachelate.Permission.write)
	assert cacheinit.answer == 42
	assert cacheinit.v3_init_consts() == 41
	assert cacheinit.v3_init_consts_defaults() == 42
	cachevoid.v3_init_consts()
	cachevoid.v3_init_consts_defaults()
	assert_kept_constants()
'
		suffix := '
	println("body")
}
'
		os.write_file(main_file, prefix + '	println(cachetuple.marker())' + suffix)!
		cold := build(root, flags, main_file, 'cold')
		assert_cached_lifecycle_output(run_built(root, 'cold'), '1')
		published := module_objects(root)
		for module_name in ['cachetuple', 'cachepayloads', 'cachelate', 'cacheinit', 'cachevoid'] {
			assert published.filter(os.file_name(it).starts_with(module_name + '_')).len == 1, cold
		}
		program := prefix + '	option_box, option_label := cachetuple.optional_pair() or { panic("none") }
	result_box, result_label := cachetuple.result_pair() or { panic(err) }
	println("\${option_box.child.value} \${option_label} \${result_box.child.value} \${result_label}")' + suffix
		for i in 0 .. 2 {
			os.write_file(main_file, program + '\nfn added_${i}() {}\n')!
			mut warm_flags := flags.clone()
			if i == 1 { warm_flags << '-no-parallel' }
			warm := build(root, warm_flags, main_file, 'warm')
			assert_reused_modules(warm)
			assert module_objects(root) == published
			assert_cached_lifecycle_output(run_built(root, 'warm'), '41 option 42 result')
			if compiler == 'cc' {
				// This source is the cached plan's main translation unit for the host compiler.
				prepared_sources := os.walk_ext(os.join_path(root, 'cache'), '.c').filter(os.file_name(it).starts_with('program_') && it.ends_with('.main.c'))
				assert prepared_sources.len == 1, prepared_sources.str()
				output := os.read_file(prepared_sources[0])!
				child_position := output.index('struct cachetuple__Child {') or { -1 }
				box_position := output.index('struct cachetuple__Box {') or { -1 }
				tuple_position := output.index('struct multi_return_cachetuple__Box_string {') or { -1 }
				assert child_position >= 0, output
				assert box_position > child_position, output
				assert tuple_position > box_position, output
				assert !output.contains('struct cachetuple__Unused {'), output
				assert output.contains('cachepayloads__Used'), output
				for name in ['OptionLarge', 'ResultLarge', 'UnusedMiddle', 'UnusedLeaf'] {
					assert !output.contains('cachepayloads__${name}'), name
				}
			}
		}
	}
}

fn test_cached_constants_keep_storage_and_dependency_initialization_in_their_modules() {
	$if windows {
		return
	}
	runtime_flags := module_cache_asan_runtime_flags()
	for compiler in ['cc', 'tcc'] {
		flags := ['-cc', compiler, '-enable-globals', ...runtime_flags]
		root := new_project('module_cache_owned_consts_${compiler}')
		cache := os.join_path(root, 'cache')
		mut saved := pin_module_cache(cache)
		saved << save_env('VMODULES')
		os.setenv('VMODULES', os.join_path(root, 'modules'), true)
		defer {
			for env in saved { env.restore() }
			os.rmdir_all(root) or {}
		}
		project_local := compiler == 'cc'
		app := if project_local { cache } else { root }
		if project_local {
			// Warm the installed dependency as part of the cold build beside its cache.
			os.mkdir_all(app)!
			os.write_file(os.join_path(app, 'v.mod'), "Module {\n\tname: 'app'\n}\n")!
			dependency := os.join_path(root, 'modules', 'mydep')
			os.mkdir_all(dependency)!
			write_stable_cache_fixture(os.join_path(dependency, 'mydep.v'), 'module mydep

pub fn pick[T](items []T) T {
	x := items[0]
	return x
}
')!
		}
		os.mkdir_all(os.join_path(root, 'modules', 'zbase'))!
		write_stable_cache_fixture(os.join_path(root, 'modules', 'zbase', 'zbase.v'), 'module zbase
struct BaseHolder { value int = make_default() }
__global base_holder BaseHolder
pub const snapshot = base_holder.value
fn make_default() int {
	println("base default initialized")
	return 41
}
pub fn value() int { return base_holder.value }
')!
		os.mkdir_all(os.join_path(root, 'modules', 'auser'))!
		write_stable_cache_fixture(os.join_path(root, 'modules', 'auser', 'auser.v'), 'module auser
import zbase
struct UserHolder { value int = make_default() }
__global user_holder UserHolder
pub const snapshot = user_holder.value
fn make_default() int {
	println("user default initialized")
	return zbase.value() + 1
}
pub fn value() int { return user_holder.value }
')!
		os.mkdir_all(os.join_path(root, 'modules', 'cachebase'))!
		write_stable_cache_fixture(os.join_path(root, 'modules', 'cachebase', 'cachebase.v'), 'module cachebase
pub const values = make_values()
pub const hidden = [1, 2, 3]
pub const fixed = [u8(7), 8, 9]!
pub const width = i64(3)
pub type Number = int
pub const aliased = Number(5)
struct Holder { value int = make_default() }
__global holder Holder
pub const snapshot = holder.value
fn make_default() int {
	println("default initialized")
	return 41
}
fn make_values() []int {
	println("base initialized")
	return [20, 21]
}
pub fn address() voidptr { return values.data }
pub fn fresh() []int { return values.clone() }
')!
		os.mkdir_all(os.join_path(root, 'modules', 'cacheowned'))!
		write_stable_cache_fixture(os.join_path(root, 'modules', 'cacheowned', 'cacheowned.v'), 'module cacheowned
import cachebase
pub const total = make_total()
fn make_total() int {
	println("consumer initialized")
	return cachebase.values[0] + cachebase.values[1] + 1
}
pub fn result() int { return total }
pub struct Unused { data [128]int }
pub fn unused(value Unused) int { return value.data[0] }
')!
		main_file := os.join_path(app, 'main.v')
		mut program := 'import auser
import zbase
import cachebase
import cacheowned
const fresh = cachebase.fresh()
const indirect = cachebase.hidden.clone()
fn main() {
	assert zbase.snapshot == 41
	assert zbase.value() == 41
	assert auser.snapshot == 42
	assert auser.value() == 42
	assert fresh[0] == 20
	assert indirect[2] == 3
	assert cachebase.values.data == cachebase.address()
	assert cachebase.fixed[2] == 9
	assert cachebase.snapshot == 41
	println(cacheowned.result())
}
'
		if project_local {
			program = 'import mydep\n' + program.replace_once('fn main() {',
				'fn main() {\n\tassert mydep.pick(["a"]) == "a"')
		}
		os.write_file(main_file, program)!
		build(root, flags, main_file, 'cold')
		assert_cached_initializer_output(run_built(root, 'cold'), ['42'])
		published := module_objects(root)
		assert published.filter(os.file_name(it).starts_with('zbase_')).len == 1
		assert published.filter(os.file_name(it).starts_with('auser_')).len == 1
		os.write_file(main_file, program.replace('println(cacheowned.result())',
			'width := &cachebase.width
	assert *width == 3
	assert cachebase.aliased == cachebase.Number(5)
	println(cacheowned.result() + 1)
	println(cacheowned.result() + 2)') + '\nfn added() {}\n')!
		warm := build(root, flags, main_file, 'warm')
		assert_reused_modules(warm)
		assert !warm.contains('regenerating it with'), warm
		assert module_objects(root) == published
		assert_cached_initializer_output(run_built(root, 'warm'), ['43', '44'])
		if project_local {
			assert_script_uses_project_local_cache(app, flags)!
		}
	}
}

fn assert_script_uses_project_local_cache(app string, flags []string) ! {
	// A variable keeps the script on the module cache path.
	script := "message := 'after warm cache'\nprintln(message)\n"
	source := os.join_path(app, 'script.v')
	has_cached_dep := os.walk_ext(app, '.vh').any(os.file_name(it).starts_with('mydep_'))
	if has_cached_dep {
		// The cached generic's local x belongs to the dependency.
		os.write_file(source, 'import mydep\n\n__global x = 7\n\n' + script +
			'println(mydep.pick([3, 4]) + x)\n')!
	} else {
		os.write_file(source, script)!
		eprintln('> skipping: this platform did not cache the `mydep` header')
	}
	build(app, flags, source, 'script.exe')
	expected := 'after warm cache' + if has_cached_dep { '\n10' } else { '' }
	assert run_built(app, 'script.exe') == expected
}

// Each initializer chain follows its own dependencies, regardless of how the
// two chains interleave during program startup.
fn assert_cached_initializer_output(output string, results []string) {
	lines := output.split_into_lines()
	defaults := ['base default initialized', 'user default initialized']
	assert lines.filter(it in defaults) == defaults, output
	assert lines.filter(it !in defaults) == ['default initialized', 'base initialized',
		'consumer initialized', ...results], output
	assert lines.last() == results.last(), output
}
