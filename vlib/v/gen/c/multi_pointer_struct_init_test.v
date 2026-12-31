module main

import os
import time
import v.cmdexec

// A generic `T{}` with `T = &&S` (and `&T{}` with `T = &S`) is a pointer value, so its
// heap slot has the pointer's C type. A `S*` slot stored in a `S**` is rejected by
// gcc 14 and later; `-Werror` makes older compilers and clang reject it too.
fn test_multi_pointer_struct_init_has_the_pointer_c_type() ! {
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'multi_pointer_struct_init_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(@VEXEROOT, 'vlib', 'v', 'tests',
		'generic_multi_pointer_struct_init_test.v')
	generated := os.join_path(root, 'probe.c')
	compiled := cmdexec.run(@VEXE, ['-gc', 'none', '-nocache', '-o', generated, source])
	assert compiled.exit_code == 0, compiled.output
	mut cc_args := ['-std=gnu11', '-fsyntax-only']
	if os.exec([cc, '--version']).output.contains('clang') {
		// clang counts dropped `const` qualifiers in this group; only the pointee
		// types matter here.
		cc_args << ['-Wno-everything', '-Werror=incompatible-pointer-types',
			'-Wno-error=incompatible-pointer-types-discards-qualifiers']
	} else {
		cc_args << '-Werror=incompatible-pointer-types'
	}
	checked := os.exec([cc, ...cc_args, generated])
	assert checked.exit_code == 0, checked.output
}

const embedded_defaults_root = os.join_path(os.vtmp_dir(),
	'embedded_defaults_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(comptime_string_batch_root) or {}
	os.rmdir_all(embedded_defaults_root) or {}
}

const embedded_struct_defaults_source = 'interface Value {
	value() int
}
struct Number {
	number int = 7
}
fn (n Number) value() int { return n.number }
struct Inner {
	payload Value = Number{}
	answer int = 42
}
struct Middle {
	Inner
}
struct Outer {
	Middle
}
fn check_embedded_struct_defaults() {
	x := Outer{}
	assert x.answer == 42
	assert x.payload.value() == 7
	y := Outer{answer: 13}
	assert y.answer == 13
	assert y.payload.value() == 7
}
'

// use_stdout builds its logger from log_default_level (info by default), so the
// level it leaves is info. The embedded Log default (debug) applies only to direct use.
const embedded_logger_defaults_source = 'import log
fn check_embedded_logger_defaults() {
	mut direct := log.ThreadSafeLog{}
	assert direct.get_level() == .debug
	log.use_stdout()
	slevel := \$d("log_default_level", "info")
	expected := log.level_from_tag(slevel.to_upper()) or { panic("invalid log level") }
	assert log.get_level() == expected
	log.info("logger-defaults-ok")
}
'

fn test_embedded_struct_preserves_interface_and_scalar_defaults() {
	run_embedded_interface_defaults_source('nested')
}

fn test_log_use_stdout_preserves_embedded_defaults() {
	output := run_embedded_interface_defaults_source('logger')
	assert output.contains('logger-defaults-ok'), output
}

fn run_embedded_interface_defaults_source(name string) string {
	program := os.join_path(embedded_defaults_root, 'program' + $if windows { '.exe' } $else { '' })
	if !os.is_executable(program) {
		os.mkdir_all(embedded_defaults_root) or { panic(err) }
		os.write_file(os.join_path(embedded_defaults_root, 'nested.v'),
			embedded_struct_defaults_source) or { panic(err) }
		os.write_file(os.join_path(embedded_defaults_root, 'logger.v'),
			embedded_logger_defaults_source) or { panic(err) }
		os.write_file(os.join_path(embedded_defaults_root, 'main.v'), 'import os

fn main() {
	match os.args[1] {
		"nested" { check_embedded_struct_defaults() }
		"logger" { check_embedded_logger_defaults() }
		else { panic("unknown embedded defaults probe") }
	}
}
') or { panic(err) }
		mut flags := ['-nocache']
		$if linux {
			if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				flags << ['-gc', 'none']
				$if glibc ? {
					flags << '-glibc'
				}
			}
		}
		built := cmdexec.run(@VEXE, [...flags, '-o', program, embedded_defaults_root])
		assert built.exit_code == 0, built.output
	}
	// Each probe gets a fresh process so the logger's globals stay isolated.
	result := cmdexec.run(program, [name])
	assert result.exit_code == 0, '${name}: ${result.output}'
	return result.output
}

// exe_suffix is needed because os.exec spawns an absolute path as written, without adding .exe.
const exe_suffix = $if windows { '.exe' } $else { '' }

// Give each mode its own output and join both builds before checking either
// result, so a failed assertion cannot remove a running compiler's inputs.
fn compile_parallel_and_serial(compiler []string, source string, outputs [2]string) [2]os.Result {
	mut serial := [...compiler, '-no-parallel']
	if '-nocache' !in compiler {
		serial << '-nocache'
	}
	job := spawn os.exec([...serial, '-o', outputs[1], source])
	parallel := os.exec([...compiler, '-o', outputs[0], source])
	return [parallel, job.wait()]!
}

fn test_main_locals_can_use_argument_names() {
	root := os.join_path(os.vtmp_dir(), 'main_argument_names_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	body := 'mut argc := 7
mut argv := "local"
argc += 1
argv += "-value"
assert argc == 8
assert argv == "local-value"
assert os.args.len == 3
assert os.args[1..] == ["first", "second"]
assert argument_names(argc, argv) == "8:local-value"
'
	helper := 'fn argument_names(argc int, argv string) string {
return "\${argc}:\${argv}"
}
'
	mut compiler := [@VEXE]
	$if linux {
		job := os.getenv('GITHUB_JOB')
		$if glibc ? {
			if job in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
				// Keep the inferred define order to share the module cache.
				compiler << '-glibc'
			}
		}
		if job == 'sanitize-address-clang-without-gc' {
			compiler << ['-d', 'no_segfault_handler']
		}
	}
	for index, source in [
		'module main\nimport os\nfn main() {\n${body}}\n${helper}',
		'import os\n${helper}\n${body}',
		'@[translated]\nmodule main\nimport os\nfn main() {\n${body}}\n${helper}',
	] {
		path := os.join_path(root, 'main_${index}.v')
		os.write_file(path, source)!
		programs := [os.join_path(root, 'program_${index}${exe_suffix}'),
			os.join_path(root, 'serial_${index}${exe_suffix}')]!
		for i, build in compile_parallel_and_serial([...compiler, '-gc', 'none'], path, programs) {
			assert build.exit_code == 0, build.output
			run := os.exec([programs[i], 'first', 'second'])
			assert run.exit_code == 0, run.output
		}
	}
}

fn test_no_main_object_keeps_void_returns() {
	root := os.join_path(os.vtmp_dir(), 'no_main_returns_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'module main
import os
fn main() {
 if os.args.len > 0 { return }
 println("unreachable")
}
')!
	objects := [os.join_path(root, 'main.o'), os.join_path(root, 'serial.o')]!
	for i, result in compile_parallel_and_serial([@VEXE, '-gc', 'none', '-d', 'no_main'], source, objects) {
		assert result.exit_code == 0, result.output
		assert os.exists(objects[i])
	}
	mut compiler := [@VEXE]
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			// Keep the inferred define order to share the module cache.
			compiler << '-glibc'
		}
	}
	executable := os.join_path(root, 'program${exe_suffix}')
	result := os.exec([...compiler, '-gc', 'none', '-o', executable, source])
	assert result.exit_code == 0, result.output
	run := os.exec([executable])
	assert run.exit_code == 0, run.output
	assert run.output == ''
}

fn test_reflected_bound_method_with_scalar_return_remains_a_callback() {
	root := os.join_path(os.vtmp_dir(), 'reflected_method_value_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(root, 'main.v')
	os.write_file(source_path, 'struct App { mut: value int }
fn (mut app App) add(x int) int {
 app.value += x
 return app.value
}
fn reflected[T](mut app T) {
 \$for method in T.methods {
  \$if method.name == "add" {
   callback := app.\$method
   assert callback(1) == 1
   assert callback(2) == 3
  }
 }
}
fn main() {
 mut app := App{}
 reflected[App](mut app)
 assert app.value == 3
 println("passed")
}
')!
	mut compiler := [@VEXE, '-no-retry-compilation', '-nocache']
	$if linux {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			compiler << ['-gc', 'none']
			$if glibc ? {
				compiler << '-glibc'
			}
		}
	}
	for flags in [[]string{}, ['-prealloc']] {
		result := os.exec([...compiler, ...flags, 'run', source_path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == 'passed', result.output
	}
}

fn test_parallel_computed_constant_guards_select_the_same_runtime_branch() {
	root := os.join_path(os.vtmp_dir(), 'comptime_parallel_guards_codegen_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Keep the constants, guards and callers in separate padded files so the
	// same project exercises cross-file evaluation with both worker settings.
	sources := [
		"const direct_has_get = 'GET /users'.starts_with('GET')
const chained_has_get = 'GET /users'.starts_with('GET')
const else_if_has_get = 'GET /users'.starts_with('POST')
const match_has_get = 'GET /users'.starts_with('GET')
",
		"\$if chained_has_get { const chained_chosen = 'yes' } \$else { const chained_chosen = 'no' }
\$if else_if_has_get { const else_if_chosen = 'wrong' } \$else \$if false { const inactive = 'unused' } \$else \$if true { const else_if_chosen = 'yes' } \$else { const dead = 'unused' }
const following = 'yes'
\$match match_has_get { true { const match_chosen = 'yes' } \$else { const match_chosen = 'no' } }
\$if match_chosen == 'yes' { fn match_selected() string { return 'yes' } } \$else { fn match_selected() string { return 'no' } }
",
		"\$if direct_has_get { fn direct_selected() string { return 'yes' } } \$else { fn direct_selected() string { return 'no' } }
\$if chained_chosen == 'yes' { fn chained_selected() string { return 'yes' } } \$else { fn chained_selected() string { return 'no' } }
\$if else_if_chosen == 'yes' && following == 'yes' { fn else_if_selected() string { return 'yes' } } \$else { fn else_if_selected() string { return 'no' } }
",
		"fn main() {
	println('direct: ' + direct_selected())
	println('chained: ' + chained_selected())
	println('else_if: ' + else_if_selected())
	println('match: ' + match_selected())
}
",
	]
	for i, source in sources {
		os.write_file(os.join_path(root, '${i}.v'), source + '\n'.repeat(40000 - source.len))!
	}
	expected := ['direct: yes', 'chained: yes', 'else_if: yes', 'match: yes']
	// A Windows `clang` usually targets the MSVC ABI, which V cannot build Windows
	// programs with, so use the MinGW gcc there.
	cc := $if windows { 'gcc' } $else { 'clang' }
	mut probe := ComptimeGuardRuntime{ binary_base: os.join_path(root, 'selected') }
	for serial in [false, true] {
		mut flags := ['-cc', cc]
		if serial { flags << '-no-parallel' }
		output := probe.run(root, flags, {
			'VJOBS': '4'
		}, 'serial=${serial}')!
		assert output.split_into_lines() == expected, 'serial=${serial}: ${output}'
	}
}

struct ComptimeGuardRuntime {
	binary_base string
mut:
	checked_c string
	output    string
}

fn (mut probe ComptimeGuardRuntime) run(input string, flags []string, environment map[string]string, mode string) !string {
	// Compare the complete C input with matching libc and diagnostic settings.
	mut args := ['-no-retry-compilation', '-nocache', '-gc', 'none', '-b', 'c', '-d', 'no_backtrace',
		'-d', 'no_segfault_handler']
	$if linux && glibc ? {
		args << '-glibc'
	} $else $if linux && musl ? {
		args << '-musl'
	}
	args << flags
	c_file := probe.binary_base + '.c'
	if probe.checked_c != '' {
		generated := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', c_file, input], '', environment)
		assert generated.exit_code == 0, '${mode}: ${generated.output}'
		if os.read_file(c_file)! == probe.checked_c {
			return probe.output
		}
	}
	built := cmdexec.run_in_merged_with_env(@VEXE, [...args, '-o', probe.binary_base, input], '', environment)
	assert built.exit_code == 0, '${mode}: ${built.output}'
	result := os.exec([probe.binary_base + exe_suffix])
	assert result.exit_code == 0, '${mode}: ${result.output}'
	probe.checked_c = os.read_file(c_file)!
	probe.output = result.output
	return probe.output
}

fn comptime_router_body_with_literal_values(code string, body string) string {
	mut literals := map[string]string{}
	for line in code.split_into_lines() {
		is_macro := line.starts_with('_SL(_s')
		if !is_macro && !line.starts_with('static const string _s') { continue }
		name := if is_macro {
			line.all_after('_SL(').all_before(', ')
		} else {
			line.all_after('static const string ').all_before(' = ')
		}
		assert name !in literals, name
		literals[name] = if is_macro {
			'{' + line.all_after(', ').all_before_last(');') + ', 1}'
		} else {
			line.all_after(' = ').trim_string_right(';')
		}
	}
	mut resolved := ''
	mut i := 0
	for i < body.len {
		if body[i..].starts_with('_s')
			&& (i == 0 || !(body[i - 1].is_letter() || body[i - 1].is_digit() || body[i - 1] == `_`)) {
			mut end := i + 2
			for end < body.len && body[end].is_digit() { end++ }
			if end > i + 2 {
				name := body[i..end]
				assert name in literals, name
				resolved += literals[name]
				i = end
				continue
			}
		}
		resolved += body[i].ascii_str()
		i++
	}
	return resolved
}

fn test_comptime_router_comparison_preserves_literal_contents() {
	for macro in [false, true] {
		users := if macro { '"users", 5' } else { '{"users", 5, 1}' }
		posts := if macro { '"posts", 5' } else { '{"posts", 5, 1}' }
		prefix := if macro { '_SL(' } else { 'static const string ' }
		separator := if macro { ', ' } else { ' = ' }
		suffix := if macro { ');' } else { ';' }
		first := comptime_router_body_with_literal_values('${prefix}_s1${separator}${users}${suffix}',
			'string path = _s1;')
		renumbered := comptime_router_body_with_literal_values('${prefix}_s10${separator}${users}${suffix}',
			'string path = _s10;')
		changed := comptime_router_body_with_literal_values('${prefix}_s10${separator}${posts}${suffix}',
			'string path = _s10;')
		assert first == renumbered
		assert first != changed
	}
}

fn test_comptime_string_sources_emit_no_runtime_parsing_or_array() {
	root := os.join_path(os.vtmp_dir(), 'comptime_string_sources_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source_path := os.join_path(@VEXEROOT, 'vlib/v/tests/comptime/comptime_string_sources_test.v')
	mut first_body := ''
	outputs := [os.join_path(root, 'parallel.c'), os.join_path(root, 'serial.c')]!
	compiler := [@VEXE, '-no-retry-compilation', '-nocache', '-gc', 'none']
	for i, result in compile_parallel_and_serial(compiler, source_path, outputs) {
		assert result.exit_code == 0, result.output
		code := os.read_file(outputs[i])!
		signatures := code.split_into_lines().filter(it.contains(' static_string_dispatch(') && it.ends_with(' {'))
		assert signatures.len == 1, signatures.str()
		body := code.all_after(signatures[0] + '\n').all_before('\n}')
		assert body.len > 0
		// Global pool IDs depend on unrelated folded literals in other function workers.
		// Compare the complete literal initializers and control flow instead.
		resolved_body := comptime_router_body_with_literal_values(code, body)
		if first_body.len > 0 {
			assert resolved_body == first_body
		} else {
			first_body = resolved_body
		}
		for call in ['string__all_before(', 'string__all_after(', 'string__trim_left(', 'string__count(',
			'string__split(', 'string__starts_with(', 'new_array', 'malloc(', 'v_malloc('] {
			assert !body.contains(call), '${call}: ${body}'
		}
		assert body.contains('StringSourceApp__user_posts('), body
		assert body.contains('StringSourceApp__create_user('), body
		assert code.contains('void _vinit() {')
		init := code.all_after('void _vinit() {').all_before('\n}')
		assert !init.contains('string__all_after('), init
		assert !init.contains('string__trim_left('), init
		assert !init.contains('string__to_lower('), init
		assert !init.contains('string__substr('), init
	}
}

fn check_comptime_string_diagnostics(root string, name string, source string, expected []string) ! {
	path := os.join_path(root, '${name}.v')
	os.write_file(path, source)!
	outputs := [os.join_path(root, '${name}.c'), os.join_path(root, '${name}_serial.c')]!
	compiler := [@VEXE, '-no-retry-compilation', '-nocache', '-nocolor']
	for result in compile_parallel_and_serial(compiler, path, outputs) {
		check_comptime_string_diagnostic_output(result, path, expected)
	}
}

fn check_comptime_string_diagnostic_output(result os.Result, path string, expected []string) {
	assert result.exit_code != 0, result.output
	assert !result.output.contains('C compilation error'), result.output
	path_prefix := os.real_path(path).replace('\\', '/')
	errors := result.output.replace('\\', '/').split_into_lines().filter(it.starts_with(path_prefix + ':')
		&& it.contains(': error: '))
	assert errors.len == expected.len, result.output
	// Each invalid function is on a separate line so its own error must be present.
	for index, message in expected {
		location := '${path_prefix}:${index + 1}:'
		assert errors.any(it.starts_with(location) && it.contains(message)), result.output
	}
}

fn test_comptime_string_sources_reject_runtime_or_unsupported_operands() {
	root := os.join_path(os.vtmp_dir(), 'comptime_string_sources_invalid_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	loop_error := 'on a compile-time-known string'
	condition_error := 'cannot evaluate `\$if` condition'
	// Checker errors stop the build before the transformer can report its errors.
	check_comptime_string_diagnostics(root, 'checker', r"fn mutable_source() { mut path := 'a/b'; path = 'c/d'; $for part in path.split('/') { println(part) } }
fn runtime_source(path string) { $for part in path.split('/') { println(part) } }
fn unsupported_source() { $for part in 'abc'.bytes() { println(part) } }
fn mutable_condition() { mut path := 'a'; path = 'b'; $if path.starts_with('a') { println('bad') } }
fn overflow_high_slice() { $for part in 'abc'[..4294967296].fields() { println(part) } }
fn mutable_shadow() { mut route := 'first'; route = 'second'; $if route.starts_with('con') { panic('wrong') } }
const route = 'constant'
fn main() { mutable_source(); runtime_source('a/b'); unsupported_source(); mutable_condition(); overflow_high_slice(); mutable_shadow() }
", [loop_error, loop_error, loop_error, '`path` is mut and may have changed since its definition',
		loop_error, '`route` is mut and may have changed since its definition'])!
	check_comptime_string_diagnostics(root, 'transform', r"fn overflow_slice() { $for part in 'abc'[4294967296..].fields() { println(part) } }
fn overflow_condition() { $if 'abc'[4294967296..].starts_with('a') { println('bad') } }
fn unsupported_condition() { $if 'abc'.repeat(1) == 'abc' { println('bad') } }
fn parameter_shadow(route string) { $if route.starts_with('con') { panic('wrong') } }
fn closure_shadow() { route := 'constant'; check := fn(route string) { $if route.starts_with('con') { panic('wrong') } }; check('runtime') }
fn counted_overflow_slice() int { mut n := 0; $for part in 'abc'[4294967296..].fields() { n++ } return n }
const route = 'constant'
fn main() { overflow_slice(); overflow_condition(); unsupported_condition(); parameter_shadow('runtime'); closure_shadow(); assert counted_overflow_slice() == 0 }
", [loop_error, condition_error, condition_error, condition_error, condition_error, loop_error])!
}

const comptime_route_data_source = "module route_data
const private_prefix = 'GET /module'
pub const route = private_prefix.all_after(' ').trim_left('/')
pub const yes = route.starts_with('mod')
"

const comptime_scope_source = "import route_data
const prefix = 'POST /main'
const enabled = route_data.yes
\$if route_data.yes { const direct = true } \$else { const direct = false }
\$if enabled { const selected = 'yes' } \$else { const selected = 'no' }
fn main() {
 prefix := 'DELETE /local'
 assert prefix.all_after(' ') == '/local'
 assert route_data.route == 'module'
 assert selected == 'yes'
 assert direct
 \$if selected == 'yes' { assert true } \$else { assert false }
 \$if route_data.route == 'module' { assert true } \$else { assert false }
 \$for word in route_data.route.fields() { assert word == 'module' }
}"

const comptime_top_level_source = "const route = 'GET /users'.all_after(' ').trim_left('/')
\$if route.starts_with('users') {
 fn selected() int { return 1 }
} \$else {
 fn selected() Unavailable { return unavailable() }
}
\$if 'ABC'.to_lower().starts_with('z') {
 fn fallback() Unavailable { return unavailable() }
} \$else {
 fn fallback() int { return 2 }
}
fn main() { assert selected() == 1; assert fallback() == 2 }
"

const comptime_guard_order_source = "import guard_data as rd
\$if rd.selected == 'yes' {
 const chosen = 'yes'
 fn selected() int { return 1 }
} \$else {
 const chosen = 'no'
 fn selected() Unavailable { return unavailable() }
}
fn main() { assert chosen == 'yes'; assert selected() == 1 }
"

const comptime_immutable_local_source = "fn main() {
 path := 'GET /users/:id/posts'.all_after(' ').trim_left('/')
 \$for segment in path.split('/') {
 \$if !segment.starts_with(':') { println(segment) }
 }
}
"

const comptime_restored_shadow_source = "fn main() {
 route := 'constant'
 check := fn(route string) { assert route == 'runtime' }
 check('runtime')
 \$if route.starts_with('con') { assert true } \$else { assert false }
}
"

const comptime_loop_shadow_source = "fn main() {
 route := 'constant'
 \$for route in 'runtime'.fields() {
  \$if route.starts_with('con') { panic('wrong') } \$else { assert route == 'runtime' }
 }
 \$if route.starts_with('con') { assert true } \$else { assert false }
}
"

const comptime_string_batch_root = os.join_path(os.vtmp_dir(),
	'comptime_string_batch_${os.getpid()}_${time.now().unix_nano()}')

fn comptime_string_batch_program() !string {
	root := comptime_string_batch_root
	program := os.join_path(root, 'shared${exe_suffix}')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "comptime_string_probes" }')!
	os.mkdir_all(os.join_path(root, 'route_data'))!
	os.write_file(os.join_path(root, 'route_data', 'route_data.v'), comptime_route_data_source)!
	os.mkdir_all(os.join_path(root, 'guard_data'))!
	os.mkdir_all(os.join_path(root, 'config'))!
	os.write_file(os.join_path(root, 'config', 'config.v'), 'module config\npub const enabled = true\n')!
	os.write_file(os.join_path(root, 'guard_data', 'guard_data.v'),
		"module guard_data\nimport config as cfg\n\$if cfg.enabled { pub const selected = 'yes' } \$else { pub const selected = 'no' }\n")!
	cases := {
		'scope':           comptime_scope_source
		'alias_scope':     comptime_scope_source.replace('import route_data', 'import route_data as rd').replace('route_data.', 'rd.')
		'top_level':       comptime_top_level_source
		'guard_order':     comptime_guard_order_source
		'immutable_local': comptime_immutable_local_source
		'restored_shadow': comptime_restored_shadow_source
		'loop_shadow':     comptime_loop_shadow_source
	}
	mut imports := []string{cap: cases.len}
	mut branches := []string{cap: cases.len}
	for name, fixture in cases {
		// Keep each probe's constants and imports in their own scope.
		module_name := 'probe_${name}'
		dir := os.join_path(root, module_name)
		os.mkdir_all(dir)!
		assert fixture.contains('fn main() {'), name
		os.write_file(os.join_path(dir, 'case.v'), 'module ${module_name}\n' +
			fixture.replace_once('fn main() {', 'pub fn exercise() {'))!
		imports << 'import ${module_name}'
		branches << '"${name}" { ${module_name}.exercise() }'
	}
	entry := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"V_COMPTIME_STRING_CASE") }
	if selected == unsafe { nil } { panic("missing compile-time string case") }
	case_names := unsafe { cstring_to_vstring(selected) }
	for name in case_names.split(",") {
		match name {
			${branches.join('\n\t\t\t')}
			else { panic("unknown compile-time string case") }
		}
	}
}
'
	os.write_file(os.join_path(root, 'main.v'), entry)!
	built := cmdexec.run(@VEXE, ['-no-retry-compilation', '-nocache', '-gc', 'none', '-o', program,
		root])
	assert built.exit_code == 0, built.output
	return program
}

fn run_comptime_string_cases(names ...string) !os.Result {
	program := comptime_string_batch_program()!
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'V_COMPTIME_STRING_CASE': names.join(',')
	})
	assert run.exit_code == 0, '${names}: ${run.output}'
	return run
}

fn test_comptime_string_conditions_resolve_constants_in_their_scope() {
	run_comptime_string_cases('scope', 'alias_scope', 'top_level', 'guard_order', 'restored_shadow',
		'loop_shadow')!
}

fn test_immutable_local_string_sources_in_normal_function_blocks() {
	run := run_comptime_string_cases('immutable_local')!
	assert run.output.trim_space() == 'users\nposts', run.output
}

fn test_scalar_import_guards_resolve_between_import_waves() {
	root := os.join_path(os.vtmp_dir(), 'comptime_string_import_waves_${os.getpid()}')
	accepted := os.join_path(root, 'accepted')
	os.mkdir_all(accepted)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "import_waves" }')!
	invalid_function := 'fn unused() { missing() }\n'
	invalid_syntax := 'fn unused( { }\n'
	// Independent modules make the disabled and enabled guards share a build
	// without giving either guard access to the other's constant.
	for name, body in {
		'config':               'pub const enabled = true\n'
		'disabled_config':      'pub const enabled = false\n'
		'broken_syntax':        invalid_syntax
		'nested_broken':        invalid_function
		'nested_broken_syntax': invalid_syntax
		'route_data':           'pub const yes = true\npub const value = 3\n'
		'nested_data':          'pub const yes = true\npub const value = 2\n'
		'guarded_data':         r'import disabled_config as cfg
$if cfg.enabled {
 import broken
}
pub const yes = true
pub const value = 3
'
	} {
		module_dir := os.join_path(root, name)
		os.mkdir_all(module_dir)!
		os.write_file(os.join_path(module_dir, '${name}.v'), 'module ${name}\n${body}')!
	}
	os.mkdir_all(os.join_path(root, 'broken'))!
	broken_path := os.join_path(root, 'broken', 'broken.v')
	os.write_file(os.join_path(accepted, 'disabled.v'), r"import disabled_config as off
$if off.enabled {
 import broken
 import broken_syntax
}
$if string is string {
 $if off.enabled {
  import nested_broken
  import nested_broken_syntax
 }
}
fn check_disabled() { println('ok') }
")!
	os.write_file(os.join_path(accepted, 'enabled.v'), r'import config as cfg
$if cfg.enabled {
 import route_data as rd
}
$if string is string {
 $if cfg.enabled {
  import nested_data as nd
 }
 $if nd.yes {
  fn chosen_nested() int { return nd.value }
 } $else {
  fn chosen_nested() Unavailable { return missing() }
 }
}
$if rd.yes {
 fn chosen() int { return 1 }
} $else {
 fn chosen() Unavailable { return missing() }
}
fn check_enabled() {
 assert chosen() == 1
 assert chosen_nested() == 2
}
')!
	os.write_file(os.join_path(accepted, 'later_guard.v'), r"$if selected.starts_with('y') {
 import guarded_data
}
$if int is int { const selected = 'yes' }
fn check_later_guard() { assert guarded_data.value == 3 }
")!
	os.write_file(os.join_path(accepted, 'main.v'), 'fn main() {
 check_disabled()
 check_enabled()
 check_later_guard()
}
')!
	rejected := os.join_path(root, 'rejected.v')
	os.write_file(rejected, r'import config as cfg
$if string is string {
 $if cfg.enabled {
  import broken
 }
}
fn main() {}
')!
	executable := os.join_path(root, 'selected${exe_suffix}')
	mut probe := ComptimeGuardRuntime{ binary_base: os.join_path(root, 'selected') }
	mut rejection_args := ['-no-retry-compilation', '-nocache', '-gc', 'none']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') in ['sanitize-address-clang-without-gc', 'sanitize-memory-clang'] {
			rejection_args << ['-d', 'glibc']
		}
	}
	for mode in ['parallel', 'serial', 'full_scan'] {
		environment := {
			'V3_NO_FILE_IDX': if mode == 'full_scan' { '1' } else { '' }
		}
		flags := if mode == 'serial' { ['-no-parallel'] } else { []string{} }
		os.write_file(broken_path, 'module broken\n' + invalid_function)!
		output := probe.run(accepted, flags, environment, mode)!
		assert output.trim_space() == 'ok', output

		// A syntax error stops the build before the checker can reject a call.
		for body in [invalid_function, invalid_syntax] {
			os.write_file(broken_path, 'module broken\n' + body)!
			result := cmdexec.run_in_merged_with_env(@VEXE, [...rejection_args, ...flags, '-o',
				executable, rejected], '', environment)
			assert result.exit_code != 0, '${mode}: ${result.output}'
			assert result.output.contains('broken.v'), result.output
		}
	}
}
