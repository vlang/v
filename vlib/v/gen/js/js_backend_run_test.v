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

fn test_js_backend_runs_top_level_statements() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('top_level')!
	defer {
		os.rmdir_all(root) or {}
	}
	run := js_run_program(root, 'top_level.v', 'fn twice(n int) int {
	return n * 2
}

mut total := 0
for i in 0 .. 3 {
	total += twice(i)
}
\$if linux || macos || windows || !linux {
	shared_scope := "branch"
}
if total == 6 {
	println("six")
}
println(total)
println(shared_scope)
', [])!
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n') == 'six\n6\nbranch\n', run.output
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

fn test_js_backend_index_compound_assignment_evaluates_operands_once() ! {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('index_compound')!
	defer { os.rmdir_all(root) or {} }
	source := "fn idx() int { println('index') return 0 }\nfn rhs() int { println('value') return 5 }\nfn main() {\n mut a := [10]\n a[idx()] += rhs()\n println(a[0])\n}\n"
	run := js_run_program(root, 'compound.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['index', 'value', '15']
}

fn test_js_backend_index_integer_division_truncates_once() ! {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('index_div')!
	defer { os.rmdir_all(root) or {} }
	source := "fn idx() int { println('index') return 0 }\nfn rhs() int { println('value') return -2 }\nfn main() {\n mut a := [7]\n a[idx()] /= rhs()\n println(a[0])\n}\n"
	run := js_run_program(root, 'divide.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['index', 'value', '-3']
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
	a[1]++
	assert int(a[1]) == 88
	println(a[1])
}'
	run := js_run_program(root, 'packed.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n').trim_space() == '87\n3\n3\n88', run.output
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

fn test_js_backend_module_globals_in_strict_scripts() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('module_globals')!
	defer { os.rmdir_all(root) or {} }
	js_write_fixture(root, 'v.mod', "Module { name: 'test' }")!
	sub := os.join_path(root, 'counter')
	os.mkdir_all(sub)!
	js_write_fixture(sub, 'counter.v', '@[has_globals]
module counter

pub __global initial = 41
pub __global assigned int
pub __global total = 41

__global (
	count int
	step = 2
)

fn init() {
	assigned = 40
	count = 40
}

pub fn next() int {
	count += step
	return count
}
')!
	program := js_write_fixture(root, 'main.v', '@[has_globals]
module main
import counter

__global count int
__global arguments = 41
__global eval = 1
__global undefined = 42

fn init() {
	counter.assigned = counter.assigned + 2
	counter.total += 2
}

fn main() {
	println(count)
	println(arguments)
	arguments += eval
	println(undefined)
	println(arguments)
	println(counter.initial)
	println(counter.assigned)
	println(counter.total)
	println(counter.next())
	println(counter.next())
	println(count)
}')!
	for target in ['latest', '5'] {
		output := os.join_path(root, 'counter.js')
		code, message, _ := js_compile_extra(program, output, ['-es', target])
		assert code == 0, message
		js := os.read_file(output)!
		strict := js_write_fixture(root, 'counter.mjs', js + '\nif (undefined !== void 0) throw Error("shadowed undefined");')!
		run := js_run_java_script(strict, [])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '0\n41\n42\n42\n41\n42\n43\n42\n44\n0', run.output
	}
}

fn test_js_backend_aliased_module_global() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('aliased_global')!
	defer { os.rmdir_all(root) or {} }
	js_write_fixture(root, 'v.mod', "Module { name: 'test' }")!
	sub := os.join_path(root, 'counter')
	os.mkdir_all(sub)!
	js_write_fixture(sub, 'counter.v', '@[has_globals]
module counter

pub __global initial = 41
pub __global negative = -41
pub __global decimal = 41.0
pub __global letter rune
')!
	program := js_write_fixture(root, 'main.v', 'import counter as c
fn init() {
	println(c.negative / 2)
	println((c.negative) / 2)
	println(((c.negative)) / (2))
	println((c.negative) / 2.5)
	println((f64(c.negative)) / 2)
	println(20.5 / (c.negative))
	println(10 / (c.decimal) > 0)
	println(c.negative / 2.0)
	println(c.decimal / 2)
	println(100 / c.negative)
	println(10 / c.decimal > 0)
	println(c.letter == rune(0))
	c.negative /= 2
	c.decimal /= 2
}
fn main() {
	println(c.initial)
	c.initial /= 2
	println(c.initial)
	println(c.negative)
	println(c.decimal)
	c.initial = 42
	println(c.initial)
}')!
	output := os.join_path(root, 'counter.js')
	code, message, _ := js_compile(program, output)
	assert code == 0, message
	strict := js_write_fixture(root, 'counter.mjs', os.read_file(output)!)!
	run := js_run_java_script(strict, [])
	assert run.exit_code == 0, run.output
	expected := ['-20', '-20', '-20', '-16.4', '-20.5', '-0.5', 'true', '-20.5', '20.5', '-2',
		'true', 'true', '41', '20', '-20', '20.5', '42']
	assert run.output.split_into_lines() == expected, run.output
}

fn test_js_backend_aliased_global_arithmetic() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('aliased_arithmetic')!
	defer { os.rmdir_all(root) or {} }
	js_write_fixture(root, 'v.mod', "Module { name: 'test' }")!
	sub := os.join_path(root, 'counter')
	os.mkdir_all(sub)!
	js_write_fixture(sub, 'counter.v', '@[has_globals]
module counter

pub __global count = -41
pub __global divisor = 2
')!
	program := js_write_fixture(root, 'main.v', 'import counter as c
fn main() {
	println(-c.count / 2)
	println((c.count + 2) / 2)
	println(c.count / 2 / 3)
	println((c.count * 3) / c.divisor)
	println(-c.count / 2.0)
	println((c.count + 2.0) / 2)
	println(c.count / 2 / 1.6)
	println((c.count * 3.0) / c.divisor)
	println(c.count / (c.divisor + 0.5))
}')!
	for target in ['latest', '5'] {
		output := os.join_path(root, 'counter.js')
		code, message, _ := js_compile_extra(program, output, ['-es', target])
		assert code == 0, message
		strict := js_write_fixture(root, 'counter.mjs', os.read_file(output)!)!
		run := js_run_java_script(strict, [])
		assert run.exit_code == 0, run.output
		assert run.output.split_into_lines() == ['20', '-19', '-6', '-61', '20.5', '-19.5', '-12.5',
			'-61.5', '-16.4'], run.output
	}
}

fn test_js_backend_warns_for_unsupported_interface_initializer() {
	root := js_new_fixture_root('interface_global')!
	defer { os.rmdir_all(root) or {} }
	js_write_fixture(root, 'v.mod', "Module { name: 'test' }")!
	sub := os.join_path(root, 'counter')
	os.mkdir_all(sub)!
	js_write_fixture(sub, 'counter.v', '@[has_globals]
module counter

interface Reader {
	read() int
}

struct Number {}

fn (n Number) read() int { return 42 }

__global reader &Reader

fn init() {
	reader = &Reader(&Number{})
}

pub fn next() int { return 1 }
')!
	program := js_write_fixture(root, 'main.v', 'import counter
fn main() { println(counter.next()) }')!
	output := os.join_path(root, 'counter.js')
	code, message, _ := js_compile(program, output)
	assert code == 0, message
	assert message.contains('unsupported interface initializer: counter.Reader'), message
	js := os.read_file(output)!
	assert js.contains('counter__reader = undefined;'), js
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

fn test_js_backend_fills_lowered_array_literals() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('lowered_array_literal')!
	defer { os.rmdir_all(root) or {} }
	run := js_run_program(root, 'main.v', "fn first(a []u32) int {
	println(a.len)
	return int(a[0])
}

fn append(mut a []string, s string) {
	a << s
}

fn main() {
	println(first([u32(42)]))
	println(first([u32(7), 8]))
	nested := [[1, 2], [3]]
	println(nested.len)
	println(nested[0].len)
	println(nested[1][0])
	mut names := []string{}
	names << 'a'
	append(mut names, 'b')
	println(names.len)
	println(names[1])
}
", [])!
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['1', '42', '2', '7', '2', '2', '3', '2', 'b'], run.output
}

fn test_js_backend_evaluates_capacity_of_empty_array() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('empty_array_capacity')!
	defer { os.rmdir_all(root) or {} }
	run := js_run_program(root, 'main.v', "fn number(label string, n int) int {
	println(label)
	return n
}

fn size(a []int) int {
	return a.len
}

fn main() {
	mut ints := []int{cap: number('cap int', 3)}
	println(ints.len)
	ints << 5
	println(ints[0])
	names := []string{len: 0, cap: number('cap string', 1) + number('cap sum', 1)}
	println(names.len)
	println(size([]int{cap: number('cap argument', 1)}))
	unfilled := []int{len: 0, cap: number('cap init', 1), init: number('init', 1)}
	println(unfilled.len)
}
", [])!
	assert run.exit_code == 0, run.output
	assert run.output.split_into_lines() == ['cap int', '0', '5', 'cap string', 'cap sum', '0',
		'cap argument', '0', 'cap init', '0'], run.output
}

// A scalar `mut` parameter is lowered to reads and writes through its address, which
// JavaScript does not have: the name stands for the value.
fn test_js_backend_reads_and_writes_scalar_mut_parameters() {
	os.find_abs_path_of_executable('node') or { return }
	root := js_new_fixture_root('scalar_mut_params')!
	defer {
		os.rmdir_all(root) or {}
	}
	source := "type Num = int
type Name = string

fn grow[T](mut a T, b T) T {
	a = a + b
	return a * b
}

fn change(mut a Num, b Num) {
	a += b
	a -= 1
	a++
	a *= 3
	a /= 2
	println(a)
	println(a == b)
	println(-a)
}

fn join(mut a Name, b Name) Name {
	a += b
	println(a)
	println(a.len)
	println(a == b)
	println(a < b)
	return (a) + (b)
}

fn same[T](mut a T, b T) bool {
	return a == b
}

fn main() {
	mut i := 3
	println(grow(mut i, 4))
	mut n := Num(3)
	change(mut n, Num(4))
	mut s := Name('a')
	println(join(mut s, Name('b')))
	mut t := 'x'
	println(same(mut t, 'x'))
	println(same(mut t, 'y'))
}
"
	run := js_run_program(root, 'scalar_mut_params.v', source, [])!
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n') == '28\n10\nfalse\n-10\nab\n2\nfalse\ntrue\nabb\ntrue\nfalse\n', run.output
}

fn test_js_backend_names_the_module_of_a_selected_type_that_hides_one_of_the_module() {
	os.find_abs_path_of_executable('node') or {
		eprintln('Skipping Node.js execution: node is unavailable')
		return
	}
	root := js_new_fixture_root('selected_type')!
	defer {
		os.rmdir_all(root) or {}
	}
	os.mkdir_all(os.join_path(root, 'colors'))!
	os.mkdir_all(os.join_path(root, 'other'))!
	js_write_fixture(root, 'v.mod', "Module {\n\tname: 'selected_type'\n}\n")!
	js_write_fixture(os.join_path(root, 'colors'), 'colors.v', 'module colors

pub enum Color {
	red
	green
}
')!
	js_write_fixture(os.join_path(root, 'other'), 'a.v', 'module other

pub enum Color {
	green
	blue
}
')!
	js_write_fixture(os.join_path(root, 'other'), 'b.v', 'module other

import colors { Color }

fn never(n int) int {
	if n > 100 {
		println(int(Color.green))
	}
	return n
}

pub fn show() int {
	mut sum := never(1)
	color := Color.green
	if color == Color.green {
		sum += 10
	}
	for colors in [100] {
		sum += int(Color.green) + colors
	}
	return sum
}
')!
	for alias in ['', ' as paint'] {
		js_write_fixture(os.join_path(root, 'other'), 'b.v', os.read_file(os.join_path(root, 'other', 'b.v'))!
			.replace_once('import colors {', 'import colors${alias} {'))!
		run := js_run_program(root, 'main.v', 'module main

import other

fn main() {
	println(other.show())
}
', [])!
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == '112'
	}
}
