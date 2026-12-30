import os

// A js_run records what one V program compiled with the JS backend did:
// the exit status, and the combined stdout of the backend and of node.
struct JsRun {
	exit_code int
	output    string
}

// js_write_fixture writes `source` as `name` inside `root` and returns its path.
fn js_write_fixture(root string, name string, source string) !string {
	path := os.join_path(root, name)
	os.write_file(path, source)!
	return path
}

// js_new_fixture_root makes a private scratch directory for one test.
fn js_new_fixture_root(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'js_backend_${name}_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	return root
}

fn js_child_environment() map[string]string {
	mut environment := os.environ()
	environment.delete('VFLAGS')
	environment.delete('VOSARGS')
	return environment
}

// js_compile runs the backend over `program` and returns the generated JS path
// together with what the backend printed. The compile step is kept separate
// from the run step so a failure names whether the backend or node is at fault.
fn js_compile(program string, output_js string) (int, string, string) {
	return js_compile_extra(program, output_js, [])
}

// js_compile_extra is js_compile with additional compiler options.
fn js_compile_extra(program string, output_js string, extra []string) (int, string, string) {
	mut compiler := os.new_process(@VEXE)
	mut args := ['-b', 'js', '-silent']
	args << extra
	args << ['-o', output_js, program]
	compiler.set_args(args)
	compiler.set_environment(js_child_environment())
	compiler.set_redirect_stdio_merged()
	compiler.run()
	compile_output := compiler.stdout_slurp()
	compiler.wait()
	compile_code := compiler.code
	compiler.close()
	return compile_code, compile_output, output_js
}

// js_run_java_script executes an already generated JS file under node.
fn js_run_java_script(output_js string, program_args []string) JsRun {
	mut node := os.new_process('node')
	mut args := [output_js]
	args << program_args
	node.set_args(args)
	node.set_redirect_stdio_merged()
	node.run()
	node_output := node.stdout_slurp()
	node.wait()
	node_code := node.code
	node.close()
	return JsRun{
		exit_code: node_code
		output:    node_output
	}
}

fn js_run_program(root string, name string, source string, program_args []string) !JsRun {
	program := js_write_fixture(root, name, source)!
	output_js := os.join_path(root, '${name}_out.js')
	compile_code, compile_output, generated := js_compile(program, output_js)
	if compile_code != 0 || !os.exists(generated) {
		return JsRun{
			exit_code: 1
			output:    compile_output
		}
	}
	return js_run_java_script(generated, program_args)
}

fn test_js_backend_compiles_and_runs_a_program_under_node() {
	os.find_abs_path_of_executable('node') or {
		eprintln('Skipping Node.js execution: node is unavailable')
		return
	}
	root := js_new_fixture_root('hello')!
	defer {
		os.rmdir_all(root) or {}
	}
	run := js_run_program(root, 'hello.v', "fn main() {\n\tprintln('hello')\n}\n", [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'hello'
}

fn test_js_backend_rejects_a_program_without_a_main_function() {
	root := js_new_fixture_root('nomains')!
	defer {
		os.rmdir_all(root) or {}
	}
	program := js_write_fixture(root, 'nomains.v', 'fn add(a int, b int) int { return a + b }\n')!
	out := os.join_path(root, 'nomains.js')
	code, diagnostic, _ := js_compile(program, out)
	assert code != 0, diagnostic
	assert diagnostic.contains('main function'), diagnostic
	assert !os.exists(out)
	assert !os.exists(out + '.map')
}

fn test_js_backend_print_and_literal_replace() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('print_and_replace')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := "fn main() {
		print('value=')
		println('a,b,c'.replace(',', ' / '))
		println('abc'.replace('', 'x'))
		eprint('err')
		eprintln('or')
	}
	"
	run := js_run_program(root, 'print_replace.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n') == 'value=a / b / c\nabc\nerror\n', run.output
}

fn test_js_backend_compiles_a_literal_println() {
	root := js_new_fixture_root('lit')!
	defer {
		os.rmdir_all(root) or {}
	}
	program := js_write_fixture(root, 'lit.v', "fn main() {\n\tprintln('literal')\n}\n")!
	compile_code, compile_output, generated := js_compile(program, os.join_path(root, 'lit_out.js'))
	assert compile_code == 0, compile_output
	assert os.exists(generated), 'compile reported: ${compile_output}'
}

fn test_js_backend_preserves_literal_and_eval_statement_order() {
	os.find_abs_path_of_executable('node') or {
		eprintln('Skipping Node.js execution: node is unavailable')
		return
	}
	root := js_new_fixture_root('order')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := 'fn main() {
	println(\'first\')
	JS.eval("console.log(\'second\');".str)
	println(\'third\') println(\'fourth\')
}'
	run := js_run_program(root, 'order.js.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'first\nsecond\nthird\nfourth'
}

fn test_js_backend_ignores_calls_in_comments() {
	os.find_abs_path_of_executable('node') or {
		eprintln('Skipping Node.js execution: node is unavailable')
		return
	}
	root := js_new_fixture_root('comments')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := 'fn main() {
	println(\'live\') /* println(\'ghost\') */
	println(\'https://example.test\') /* /* println(\'nested\') */ println(\'outer\') */ println(\'after\')
	/* JS.eval("console.log(\'hidden\');".str)
	   println(\'also hidden\')
	*/ JS.eval("console.log(\'from JS\');".str)
	println(\'last\') // println(\'line comment\')
}'
	run := js_run_program(root, 'comments.js.v', source.replace('\n', '\r\n'), [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'live\nhttps://example.test\nafter\nfrom JS\nlast'
}

fn test_js_backend_ignores_calls_in_string_literals() {
	os.find_abs_path_of_executable('node') or {
		eprintln('Skipping Node.js execution: node is unavailable')
		return
	}
	root := js_new_fixture_root('string_literals')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := 'fn main() {
	println(\'live\') _ = "println(\'ghost\')"
	_ = "https://example.test/println(\'url\')" println(\'after URL\')
	_ = "/* println(\'comment-like\') */"
	_ = r\'JS.eval("console.log(123);".str)\'
	_ = "\${\'}\'} println(\'interpolated\')"
	JS.eval("console.log(\'from JS\');".str) println(\'last\')
}'
	run := js_run_program(root, 'string_literals.js.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'live\nafter URL\nfrom JS\nlast'
}

fn test_js_backend_rejects_unsupported_startup_initializers() {
	root := js_new_fixture_root('startup')!
	defer {
		os.rmdir_all(root) or {}
	}
	declarations := {
		'constant':       'const value = announce()'
		'constant_group': 'const (\n\tliteral = 1\n\tvalue = (announce())\n)'
		'global':         '__global value = announce()'
		'global_group':   '__global (\n\tliteral = 1\n\tvalue int = announce()\n)'
		'global_default': '__global value Startup\nstruct Startup { number int = announce() }'
	}
	for name, declaration in declarations {
		source := "@[has_globals]
module main

${declaration}

fn announce() int {
	println('init')
	return 1
}

fn main() { println('main') }"
		program := js_write_fixture(root, '${name}.v', source)!
		output := os.join_path(root, '${name}.js')
		code, message, _ := js_compile(program, output)
		kind := name.all_before('_')
		assert code != 0, message
		assert message.contains('${name}.v:'), message
		assert message.contains('does not support this ${kind} initializer for `value`'), message
		assert !os.exists(output)
		assert !os.exists(output + '.map')
	}
	// Top-level declarations can run before main even when written after it.
	program := js_write_fixture(root, 'conditional.v', "fn announce() int {
	println('init')
	return 1
}

fn main() {
	println('main')
	return
}

\$if enabled ? {
	const value = announce()
}")!
	output := os.join_path(root, 'conditional.js')
	code, message, _ := js_compile_extra(program, output, ['-d', 'enabled'])
	assert code != 0, message
	assert message.contains('does not support this constant initializer for `value`'), message
	assert !os.exists(output)
	assert !os.exists(output + '.map')
}

fn test_js_backend_wraps_custom_integer_widths_before_printing() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('custom_width')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := 'fn main() {
	println(u7(127) + 1)
	println(i7(63) + 1)
}'
	run := js_run_program(root, 'custom_width.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n').trim_space() == '0\n-64', run.output
}

fn test_js_backend_preserves_packed_integer_arrays() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('packed')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := 'fn main() {
	mut a := [3]u7{packed: true}
	a[1] = 87
	println(a[1])
	println(a.len)
	println(sizeof(a))
}'
	run := js_run_program(root, 'packed.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n').trim_space() == '87\n3\n3', run.output
}

fn test_js_backend_allows_inert_startup_declarations() {
	os.find_abs_path_of_executable('node') or {
		eprintln('Skipping Node.js execution: node is unavailable')
		return
	}
	root := js_new_fixture_root('inert_startup')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := '@[has_globals]
module main

const literal = (-42)
__global flag bool
__global label = \'label\'

@[export: \'TIC\']
__global tic = fn (value int) int {
	return value + 1
}

fn main() {
	JS.eval("console.log(globalThis.TIC(4));".str)
	println(\'main\')
}'
	run := js_run_program(root, 'inert_startup.js.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '5\nmain'
}

fn test_js_backend_decodes_v_string_escapes_before_emission() {
	os.find_abs_path_of_executable('node') or {
		eprintln('Skipping Node.js execution: node is unavailable')
		return
	}
	root := js_new_fixture_root('literal_escapes')!
	defer { os.rmdir_all(root) or {} }
	source := 'fn main() {
	println(\'\\a\\U0001f600\\xc3\\xa9\')
	println(\'quote: " and slash: \\\\ out\')
	JS.eval("console.log(\\"from eval\\");".str)
}'
	run := js_run_program(root, 'literal_escapes.js.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output == '\x07😀é\nquote: " and slash: \\ out\nfrom eval\n'
}

fn test_js_backend_emits_deprecated_attribute() {
	root := js_new_fixture_root('deprecated')!
	defer {
		os.rmdir_all(root) or {}
	}
	program := js_write_fixture(root, 'deprecated.v', '@[deprecated]
fn old() int {
	return 1
}

fn main() {
	println(old())
}
')!
	output := os.join_path(root, 'deprecated.js')
	code, message, _ := js_compile(program, output)
	assert code == 0, message
	source := os.read_file(output)!
	assert source.contains('@deprecated'), source
}

fn test_js_backend_keeps_leading_doc_comments() {
	root := js_new_fixture_root('doc_comments')!
	defer {
		os.rmdir_all(root) or {}
	}
	program := js_write_fixture(root, 'doc.v', '// add sums two numbers.
fn add(a int, b int) int {
	return a + b
}

fn main() {
	println(add(1, 2))
}
')!
	output := os.join_path(root, 'doc.js')
	code, message, _ := js_compile(program, output)
	assert code == 0, message
	source := os.read_file(output)!
	assert source.contains('// add sums two numbers.'), source
	assert source.contains('@function add'), source
}

fn test_js_backend_sourcemap_embeds_the_source() {
	root := js_new_fixture_root('sourcemap')!
	defer {
		os.rmdir_all(root) or {}
	}
	program := js_write_fixture(root, 'mapped.v', "fn main() {\n\tprintln('mapped')\n}\n")!
	output := os.join_path(root, 'mapped.js')
	code, message, _ := js_compile(program, output)
	assert code == 0, message
	source := os.read_file(output)!
	// The URL comment follows a real newline, never an escaped one.
	assert source.ends_with('.map\n'), source
	assert !source.contains('\\n//# sourceMappingURL'), source
	map_text := os.read_file(output + '.map')!
	assert map_text.contains('"version": 3'), map_text
	assert map_text.contains('"sources": ["mapped.v"]'), map_text
	assert map_text.contains('"sourcesContent": ["fn main()'), map_text
	// The embedded source is escaped: the map keeps its fixed line count.
	assert map_text.split_into_lines().len == 9, map_text
	// One mapping entry per emitted line.
	entries := map_text.all_after('"mappings": "').all_before('"').split(';')
	assert entries.len == source.split_into_lines().len - 1, '${entries.len} mappings'
	no_map := os.join_path(root, 'nomap.js')
	no_map_code, no_map_message, _ := js_compile_extra(program, no_map, ['-d', 'no_sourcemap'])
	assert no_map_code == 0, no_map_message
	assert !os.exists(no_map + '.map')
	assert !os.read_file(no_map)!.contains('sourceMappingURL')
}

// js_run_test_command runs `v -b js test <path>` and returns its exit code
// and merged output.
fn js_run_test_command(test_path string) (int, string) {
	mut compiler := os.new_process(@VEXE)
	compiler.set_args(['-b', 'js', '-silent', 'test', test_path])
	compiler.set_environment(js_child_environment())
	compiler.set_redirect_stdio_merged()
	compiler.run()
	output := compiler.stdout_slurp()
	compiler.wait()
	code := compiler.code
	compiler.close()
	return code, output
}

fn test_js_backend_calls_imported_receiver_method() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('imported_method')!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'test' }")!
	sub := os.join_path(root, 'helper')
	os.mkdir_all(sub)!
	os.write_file(os.join_path(sub, 'helper.v'), 'module helper
pub struct Counter {
mut:
	value int
}
pub fn (mut c Counter) answer() int {
	c.value = 42
	return c.value
}
')!
	run := js_run_program(root, 'main.v', 'import helper
fn main() {
	mut c := helper.Counter{}
	println(c.answer())
}', [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42', run.output
}

fn test_js_backend_runs_named_module_tests() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('named_tests')!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'test' }")!
	named := os.join_path(root, 'named')
	os.mkdir_all(named)!
	test_file := os.join_path(named, 'example_test.js.v')
	os.write_file(test_file, 'module named

fn test_failure() {
	assert false
}
')!
	code, output := js_run_test_command(test_file)
	assert code != 0, output
	assert output.contains('assert failed'), output
	js_out := os.join_path(root, 'named_test.js')
	compile_code, compile_output, _ := js_compile(test_file, js_out)
	assert compile_code == 0, compile_output
	js := os.read_file(js_out)!
	assert js.contains('function named__test_failure()'), js
	assert js.contains('named__test_failure();'), js
	run := js_run_java_script(js_out, [])
	assert run.exit_code != 0, run.output
	assert run.output.contains('assert failed'), run.output
}

fn test_js_backend_lowers_array_literals_into_calls() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('array_literals')!
	defer { os.rmdir_all(root) or {} }
	source := 'module main

fn consume(a []u32) int {
	return a.len
}

fn first(a []u32) int {
	return int(a[0])
}

fn main() {
	values := [u32(42), u32(7)]
	println(consume(values))
	println(first(values))
	println(first([u32(42), u32(7)]))
	println(consume([]))
}
'
	program := js_write_fixture(root, 'array_literals.v', source)!
	output := os.join_path(root, 'array_literals_out.js')
	compile_code, compile_output, _ := js_compile(program, output)
	assert compile_code == 0, compile_output
	assert !compile_output.contains('unsupported call: array_push'), compile_output
	run := js_run_java_script(output, [])
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n').trim_space() == '2\n42\n42\n0', run.output
}

fn test_js_backend_emits_raw_js_directives() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('raw_directives')!
	defer { os.rmdir_all(root) or {} }
	source := "module main

fn main() {
	#console.log('raw js');
}
"
	run := js_run_program(root, 'raw.js.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'raw js', run.output
}

fn test_js_backend_declares_module_globals() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('module_globals')!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'test' }")!
	sub := os.join_path(root, 'mymod')
	os.mkdir_all(sub)!
	os.write_file(os.join_path(sub, 'mymod.v'), '@[has_globals]
module mymod

__global counter int

fn init() {
	counter = 7
}

pub fn value() int {
	return counter
}
')!
	main := os.join_path(root, 'main.v')
	os.write_file(main, 'module main

import mymod

@[has_globals]
__global main_count int

fn init() {
	main_count = 3
}

fn main() {
	println(mymod.value() + main_count)
}
')!
	// .mjs makes Node execute the output as a strict ES module.
	output := os.join_path(root, 'out.mjs')
	compile_code, compile_output, _ := js_compile_extra(main, output, ['-enable-globals'])
	assert compile_code == 0, compile_output
	js := os.read_file(output)!
	assert js.contains('__g_mymod__counter = 7;'), js
	assert js.contains('__g_main_count = 3;'), js
	run := js_run_java_script(output, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '10', run.output
}

fn test_js_backend_runs_tests_of_named_module() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('named_module_test')!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'test' }")!
	named := os.join_path(root, 'named')
	os.mkdir_all(named)!
	passing := js_run_program(named, 'passing_test.js.v', "module named

fn test_runs() {
	println('test_runs was called')
	assert 1 + 1 == 2
}
", [])!
	assert passing.exit_code == 0, passing.output
	assert passing.output.trim_space() == 'test_runs was called', passing.output
	failing := js_run_program(named, 'failing_test.js.v', 'module named

fn test_failure() {
	assert false
}
', [])!
	assert failing.exit_code != 0, failing.output
}

fn test_js_backend_does_not_run_test_functions_of_imported_module() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('imported_test_fn')!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'test' }")!
	helper := os.join_path(root, 'helper')
	named := os.join_path(root, 'named')
	os.mkdir_all(helper)!
	os.mkdir_all(named)!
	os.write_file(os.join_path(helper, 'helper.v'), "module helper

pub fn test_value() int {
	println('test_value was called')
	return 42
}
")!
	run := js_run_program(named, 'example_test.js.v', "module named

import helper

fn test_import() {
	println('test_import was called')
	assert helper.test_value() == 42
}
", [])!
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['test_import was called', 'test_value was called'], run.output
}

fn test_js_backend_orders_module_initializers() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('module_initializers')!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'test' }")!
	sub := os.join_path(root, 'numbers')
	os.mkdir_all(sub)!
	os.write_file(os.join_path(sub, 'numbers.v'), 'module numbers

const base = 20
pub const answer = doubled + 2
const doubled = base * 2
')!
	run := js_run_program(root, 'main.v', 'import numbers

fn main() {
	println(numbers.answer)
}', [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '42', run.output
}

fn test_js_backend_evaluates_array_capacity_once() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('array_capacity')!
	defer { os.rmdir_all(root) or {} }
	run := js_run_program(root, 'main.v', "fn capacity() int {
	println('capacity')
	return 3
}

fn main() {
	values := []int{cap: capacity()}
	println(values.len)
}", [])!
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['capacity', '0'], run.output
}
