import os
import strings
import v.cmdexec
import v.tempname

fn test_repeated_generic_declarations_stay_within_memory_limit() {
	dir := os.join_path(os.vtmp_dir(), 'repeated_generic_declarations_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	modes := [false, true]
	for typ in ['&ZList[string]', 'ZList[string]', 'ZList[int]'] {
		mut paths := []string{}
		for parameters in modes {
			path := os.join_path(dir, 'case_${parameters}.v')
			mut source := strings.new_builder(64 * 1024)
			source.writeln('struct ZList[T] { items []T }')
			for i in 0 .. 1000 {
				if parameters {
					source.writeln('fn consume_${i}(c ${typ}) {}')
				} else {
					source.writeln('struct S${i} { c ${typ} }')
				}
			}
			source.writeln('fn main() {}')
			os.write_file(path, source.str())!
			paths << path
		}
		mut jobs := []thread os.Result{}
		for path in paths {
			jobs << spawn os.exec([@VEXE, '-nocache', '-check', '-memory-limit', '512M', path])
		}
		for i, result in jobs.wait() {
			parameters := modes[i]
			assert result.exit_code == 0, '${typ}, parameters=${parameters}: ${result.output}'
		}
	}
}

const veb_generic_context_source = 'module main

import os
import rand
import veb

pub struct UserContext {
	veb.Context
}

pub struct App {}

pub struct SomeData {
	id string
}

fn (mut ctx UserContext) handle_ok[T](payload T) veb.Result {
	ctx.res.set_status(.ok)
	return ctx.json(payload)
}

@["/some_data"; get]
pub fn (mut app App) some_data(mut ctx UserContext) veb.Result {
	return ctx.handle_ok(SomeData{ id: rand.hex(16) })
}

// Keep App.some_data and its payload specialization reachable through the router alone.
pub struct ResponseApp {}

pub struct ResponseData {
	id string
}

@["/some_data"; get]
pub fn (mut app ResponseApp) some_data(mut ctx UserContext) veb.Result {
	return ctx.handle_ok(ResponseData{ id: rand.hex(16) })
}

fn check_generic_context() {
	// Compile the complete router while keeping the test run free of listeners.
	if os.args.contains("--serve") {
		mut app := App{}
		veb.run[App, UserContext](mut app, 8080)
		return
	}

	mut ctx := UserContext{}
	ctx.res.set_status(.bad_request)
	ctx.handle_ok(ResponseData{ id: "payload" })
	assert ctx.res.status_code == 200
	assert ctx.res.body == \'{"id":"payload"}\'
	assert (ctx.res.header.get(.content_type) or { "" }) == "application/json"

	mut explicit_ctx := UserContext{}
	explicit_ctx.handle_ok[ResponseData](ResponseData{ id: "explicit" })
	assert explicit_ctx.res.status_code == 200
	assert explicit_ctx.res.body == \'{"id":"explicit"}\'

	mut text_ctx := UserContext{}
	text_ctx.handle_ok("hello")
	assert text_ctx.res.status_code == 200
	assert text_ctx.res.body == \'"hello"\'

	mut route_ctx := UserContext{}
	mut app := ResponseApp{}
	app.some_data(mut route_ctx)
	assert route_ctx.res.status_code == 200
	assert route_ctx.res.body.starts_with(\'{"id":"\')
	assert route_ctx.res.body.ends_with(\'"}\')
	println("ok")
}
'

fn test_veb_generic_user_context_method_with_router_and_response() {
	program := veb_runtime_program()!
	result := os.exec([program, '--context'])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'ok', result.output
}

const veb_run_at_source = 'module main

import veb

struct Program {}

struct Context {
	veb.Context
}

@["/"; get]
pub fn (mut p Program) index(mut ctx Context) !veb.Result {
	return ctx.text("hello")
}

fn main() {
	mut p := Program{}
	veb.run_at(mut p, port: 8080)!
}
'

fn write_veb_run_at_project(root string, source string) ! {
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'veb_run_at_regression' }\n")!
	os.write_file(os.join_path(root, 'main.v'), source)!
}

fn test_veb_run_at_rejects_invalid_generic_arguments() {
	invalid_calls := 'veb.run_at(mut p, port: 8080)!
	veb.run_at[Program](mut p, port: 8080)!
	veb.run_at[Program, Context, int](mut p, port: 8080)!
	veb.run_at[int, Context](mut p, port: 8080)!'
	source := veb_run_at_source.replace('veb.run_at(mut p, port: 8080)!', invalid_calls)
	root := os.join_path(os.vtmp_dir(), 'veb_run_at_invalid_generic_args_${os.getpid()}')
	defer { os.rmdir_all(root) or {} }
	write_veb_run_at_project(root, source)!
	aliased_calls := invalid_calls.replace('veb.', 'web.')
	os.write_file(os.join_path(root, 'aliased.v'), 'module main

import veb as web

fn check_aliased_run_at() ! {
	mut p := Program{}
	${aliased_calls}
}
')!
	os.write_file(os.join_path(root, 'body_only.v'), 'fn use_type[A, X](value A) {
	_ = X{}
}
fn check_body_only_type() {
	use_type(1)
}
')!

	run_at_errors := [
		'could not infer generic type `X` in call to `veb.run_at`',
		'expected 2 generic parameters, got 1',
		'expected 2 generic parameters, got 3',
		'cannot use `&Program` as `&int` in argument 1 to `veb.run_at`',
	]
	mut jobs := []thread os.Result{}
	for i, flags in [[]string{}, ['-no-parallel']] {
		output := os.join_path(root, 'app_${i}.c')
		jobs << spawn os.exec([@VEXE, '-nocache', '-nocolor', ...flags, '-o', output, root])
	}
	for result in jobs.wait() {
		assert result.exit_code != 0, result.output
		assert !result.output.contains('C compilation error'), result.output
		mut diagnostics := map[string][]string{}
		for line in result.output.split_into_lines() {
			location, message := line.split_once(': error: ') or { continue }
			file := location.all_before_last(':').all_before_last(':')
			diagnostics[os.file_name(file)] << message
		}
		for file, expected in {
			'main.v':      run_at_errors
			'aliased.v':   run_at_errors
			'body_only.v': ['could not infer generic type `X` in call to `use_type`']
		} {
			for message in expected {
				assert diagnostics[file].any(it.contains(message)), 'expected ${message} in ${file}\n${result.output}'
			}
		}
	}
}

const veb_runtime_root = os.join_path(os.vtmp_dir(), 'veb_runtime_${tempname.unique_token()}')

// Share the veb build, but keep each app's context and router specializations distinct.
fn veb_runtime_program() !string {
	root := veb_runtime_root
	program := os.join_path(root, 'app' + $if windows { '.exe' } $else { '' })
	if os.is_file(program) {
		return program
	}

	source := veb_run_at_source.replace('import veb', 'import veb\nimport net.http\nimport os')
		.replace('veb.run_at(mut p, port: 8080)!', '
	if os.args.contains("--context") {
		check_generic_context()
		return
	}
	// Compile the valid-port call with result propagation without starting a listener.
	if os.args.contains("--serve") {
		veb.run_at[Program, Context](mut p, port: 8080)!
		return
	}
	check_generic_inference()
	veb.run_at[Program, Context](mut p, port: 0) or {
		assert err.msg() == "invalid port number `0`, it should be between 1 and 65535"
		mut ctx := Context{}
		p.index(mut ctx)!
		assert ctx.res.body == "hello"
		response := veb.render_request[Program, Context](mut p, http.Request{url: "/"})!
		assert response.res.status_code == 200
		assert response.res.body == "hello"
		println("response ok")
		return
	}
	panic("expected an invalid port error")')
	write_veb_run_at_project(root, source)!
	os.write_file(os.join_path(root, 'context.v'), veb_generic_context_source)!
	os.write_file(os.join_path(root, 'inference.v'), 'module main

import arrays

interface Container[T] {
	get() T
}
struct Box {}
fn (b Box) get() int {
	return 7
}
fn read[C Container[T], T](value C) int {
	return value.get()
}
fn make_default[T](_ int) T {
	return T{}
}
fn make_box[C Container[T], T](_ int) C {
	return C{}
}
fn check_generic_inference() {
	assert arrays.uniq([1, 1, 2]) == [1, 2]
	assert (arrays.min([3, 1, 2]) or { panic(err) }) == 1
	assert read(Box{}) == 7
	mut box := Box{}
	box = make_box(0)
	assert box.get() == 7
	mut value := 1
	value = make_default(0)
	assert value == 0
	println("inference ok")
}
')!
	compile := os.exec([@VEXE, '-nocache', '-o', program, root])
	assert compile.exit_code == 0, compile.output
	assert os.is_file(program), compile.output
	return program
}

fn test_veb_run_at_response_and_generic_inference() {
	program := veb_runtime_program()!
	result := os.exec([program])
	assert result.exit_code == 0, result.output
	assert result.output.split_into_lines() == ['inference ok', 'response ok'], result.output
}

// These probes isolate patterns from #28694 without installing gui or vglyph.
const issue_28694_source = 'import net.urllib
import tables

#include "@VMODROOT/callbacks.h"

fn check_urllib() {
	mut url := urllib.parse(\'https://example.com/a%20b\') or { panic(err) }
	assert url.path == \'/a b\'
	ok := url.set_path(\'/next%2Fpath\') or { panic(err) }
	assert ok
	assert url.path == \'/next/path\'
	if _ := url.set_path(\'/bad%ZZ\') {
		assert false, \'invalid escaping must return an error\'
	} else {
		assert err.msg().len > 0
	}
}

fn check_constant() {
	for i in 0 .. 256 {
		assert tables.lookup(u8(i)) == u8(255 - i)
	}
}

// C `int` is `i32` in V; V `int` is 64-bit on 64-bit targets.
@[typedef]
struct C.GuiCallbacks {
	on_marked_text fn (&char, i32, voidptr)
	on_insert_text fn (&char, voidptr)
	on_clause      fn (i32, i32, i32, voidptr)
}

fn C.gui_invoke_callbacks(callbacks &C.GuiCallbacks, user_data voidptr)

struct CallbackState {
mut:
	marked_byte   u8
	selection     int
	inserted_byte u8
	clause_start  int
	clause_end    int
	clause_style  int
}

fn marked_text(text &char, selection i32, data voidptr) {
	mut state := unsafe { &CallbackState(data) }
	state.marked_byte = unsafe { u8(text[0]) }
	state.selection = selection
}

fn insert_text(text &char, data voidptr) {
	mut state := unsafe { &CallbackState(data) }
	state.inserted_byte = unsafe { u8(text[0]) }
}

fn clause(start i32, end i32, style i32, data voidptr) {
	mut state := unsafe { &CallbackState(data) }
	state.clause_start = start
	state.clause_end = end
	state.clause_style = style
}

fn make_callbacks(on_marked_text fn (&char, i32, voidptr),
	on_insert_text fn (&char, voidptr),
	on_clause fn (i32, i32, i32, voidptr)) C.GuiCallbacks {
	return C.GuiCallbacks{
		on_marked_text: on_marked_text
		on_insert_text: on_insert_text
		on_clause: on_clause
	}
}

fn check_callbacks() {
	callbacks := make_callbacks(marked_text, insert_text, clause)
	mut state := CallbackState{}
	C.gui_invoke_callbacks(&callbacks, &state)
	assert state.marked_byte == `m`
	assert state.selection == -7
	assert state.inserted_byte == `i`
	assert state.clause_start == -5
	assert state.clause_end == 9
	assert state.clause_style == -11
}

fn main() {
	match arguments()[1] {
		\'urllib\' { check_urllib() }
		\'constant\' { check_constant() }
		\'callbacks\' { check_callbacks() }
		else { panic(\'unknown #28694 probe\') }
	}
}
'

const issue_28694_tables = 'module tables

const gamma_table = make_gamma_table()

fn make_gamma_table() [256]u8 {
	mut table := [256]u8{}
	for i in 0 .. table.len {
		table[i] = u8(255 - i)
	}
	return table
}

pub fn lookup(value u8) u8 {
	return gamma_table[value]
}
'

const issue_28694_header = '#ifndef ISSUE_28694_CALLBACKS_H
#define ISSUE_28694_CALLBACKS_H

typedef struct GuiCallbacks {
    void (*on_marked_text)(const char *, int, void *);
    void (*on_insert_text)(const char *, void *);
    void (*on_clause)(int, int, int, void *);
} GuiCallbacks;

static void gui_invoke_callbacks(const GuiCallbacks *callbacks, void *user_data) {
    callbacks->on_marked_text("marked", -7, user_data);
    callbacks->on_insert_text("inserted", user_data);
    callbacks->on_clause(-5, 9, -11, user_data);
}

#endif
'

const issue_28694_root = os.join_path(os.vtmp_dir(), 'v_issue_28694_${tempname.unique_token()}')

// Compile on first use and run each probe in a separate process.
fn run_issue_28694_probe(name string) ! {
	root := issue_28694_root
	output_path := os.join_path(root, 'probe' + $if windows { '.exe' } $else { '' })
	if !os.is_file(output_path) {
		os.mkdir_all(os.join_path(root, 'tables'))!
		os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'issue_28694' }\n")!
		os.write_file(os.join_path(root, 'tables', 'tables.v'), issue_28694_tables)!
		os.write_file(os.join_path(root, 'callbacks.h'), issue_28694_header)!
		source_path := os.join_path(root, 'main.c.v')
		os.write_file(source_path, issue_28694_source)!
		build := os.exec([@VEXE, '-nocache', '-o', output_path, source_path])
		assert build.exit_code == 0, '${name}: ${build.output}'
	}
	run := os.exec([output_path, name])
	assert run.exit_code == 0, '${name}: ${run.output}'
}

fn test_issue_28694_urllib_result_bool() {
	run_issue_28694_probe('urllib')!
}

fn test_issue_28694_imported_fixed_array_constant() {
	run_issue_28694_probe('constant')!
}

fn test_issue_28694_forwarded_c_callbacks() {
	run_issue_28694_probe('callbacks')!
}

fn pr_27962_write_source(root string, name string, source string) string {
	path := os.join_path(root, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	return path
}

fn test_pr_27962_regressions_are_fixed_in_v3() {
	root := os.join_path(os.vtmp_dir(), 'v_pr_27962_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	source := pr_27962_write_source(root, 'compiler_regressions', '
fn run_option_callback[T](callback fn () T) ?T {
	mut result := T{}
	result = callback()
	return result
}

fn plain_int_callback() int {
	return 42
}

fn option_int_callback() ?int {
	return 42
}

fn generic_option_default[T]() ?T {
	mut opt := ?T{}
	return opt
}

type GenericKeyMaps = [4]map[T]string
type GenericValueMaps = [4]map[string]T

type Palette = [4]Color

enum Color {
	red
	green
	blue
}

struct Setup {
	palette Palette
}

type UnusedPalette = [3]UnusedColor

enum UnusedColor {
	black
}

@[heap]
struct HeapItem {
mut:
	value int
}

fn (mut item HeapItem) reference() &HeapItem {
	return item
}

fn main() {
	assert (run_option_callback(plain_int_callback) or { -1 }) == 42
	assert (run_option_callback(option_int_callback) or { -1 }) == 42
	assert (generic_option_default[int]() or { -1 }) == 0
	key_maps := GenericKeyMaps{}
	value_maps := GenericValueMaps{}
	assert key_maps.len == 4
	assert value_maps.len == 4
	setup := Setup{}
	assert setup.palette[0] == .red
	mut item := HeapItem{
		value: 1
	}
	mut reference := item.reference()
	reference.value = 2
	assert item.value == 2
	assert reference.value == 2
	println("ok")
}
')

	runtime_source := pr_27962_write_source(root, 'runtime_stack', '
import sync
import time

fn work() {}

fn main() {
	mut wg := sync.new_waitgroup()
	wg.go(work)
	wg.wait()
	timer := sync.new_timer(time.nanosecond)
	_ = <-timer.c
}
')
	x86_source := pr_27962_write_source(root, 'runtime_x86_stack', 'fn main() { println(42) }\n')
	binary := os.join_path(root, 'compiler_regressions')
	custom_path := os.join_path(root, 'runtime_custom_stack.c')
	x86_path := os.join_path(root, 'runtime_x86_stack.c')
	windows_path := os.join_path(root, 'runtime_windows.c')
	commands := [
		['-o', binary, source],
		['-thread-stack-size', '4194304', '-o', custom_path, runtime_source],
		['-arch', 'i386', '-o', x86_path, x86_source],
		['-os', 'windows', '-arch', 'amd64', '-o', windows_path, runtime_source],
	]
	mut jobs := []thread os.Result{}
	for args in commands {
		jobs << spawn os.exec([@VEXE, '-silent', '-nocache', ...args])
	}
	for i, build in jobs.wait() {
		assert build.exit_code == 0, '${commands[i]}: ${build.output}'
	}
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'

	custom_stack_c := os.read_file(custom_path)!
	stack_define := '#define V_THREAD_STACK_SIZE 4194304'
	define_index := custom_stack_c.index(stack_define) or {
		assert false, custom_stack_c
		return
	}
	// The thread helpers that read the size follow its definition.
	stack_size_index :=
		custom_stack_c.index('static const size_t __v_thread_stack_size = V_THREAD_STACK_SIZE;') or {
			assert false, custom_stack_c
			return
		}
	assert define_index < stack_size_index

	x86_c := os.read_file(x86_path)!
	assert x86_c.contains('#define V_THREAD_STACK_SIZE 2097152'), x86_c

	windows_c := os.read_file(windows_path)!
	assert windows_c.contains('#define V_THREAD_STACK_SIZE 8388608'), windows_c
	assert windows_c.contains('SleepConditionVariableSRW'), windows_c
}

const pr_28064_test_dir = os.join_path(os.dir(os.dir(@FILE)), 'tests')

fn test_pr_28064_v1_regressions_pass_with_v3() {
	regressions := {
		'#27988': os.join_path(pr_28064_test_dir, 'conditions', 'ifs',
			'if_expr_match_result_propagation_issue_27988_test.v')
		'#28015': os.join_path(pr_28064_test_dir, 'interfaces',
			'result_error_return_from_option_interface_or_block_issue_28015_test.v')
		'#28017': os.join_path(pr_28064_test_dir, 'fns',
			'variadic_optional_fn_type_issue_28017_test.v')
	}
	issues := regressions.keys()
	mut jobs := []thread os.Result{}
	for issue in issues {
		jobs << spawn os.exec([@VEXE, '-silent', '-nocache', regressions[issue]])
	}
	for i, result in jobs.wait() {
		issue := issues[i]
		assert result.exit_code == 0, '${issue} failed with V3:\n${result.output}'
	}
}

fn test_math_big_mont_even_mask_bits_receiver_codegen() {
	root := os.join_path(os.vtmp_dir(), 'v_math_big_mont_even_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	source := os.join_path(root, 'main.v')
	os.write_file(source, "module main\n\nimport math.big\n\nfn main() {\n\tbase := big.integer_from_int(3)\n\texponent := big.integer_from_string('18446744073709551617') or { panic(err) }\n\tmodulus := big.integer_from_int(6)\n\t_ = base.big_mod_pow(exponent, modulus) or { panic(err) }\n}\n") or { panic(err) }

	c_path := os.join_path(root, 'main.c')
	compile := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-path', '@vlib|@vmodules', source,
		'-b', 'c', '-o', c_path], '', {
		'V3CACHE': os.join_path(root, 'cache')
	})
	assert compile.exit_code == 0, compile.output
	generated := os.read_file(c_path) or { panic(err) }
	assert generated.contains('big__Integer__mont_even'), generated
	assert !generated.contains('unknown__mask_bits'), generated
	assert generated.contains('big__Integer__mask_bits'), generated
}

const aoc_compat_source = "import arrays
import math

fn nested_map_mutations() {
	mut values := map[string]map[string]int{}
	values['group'] = map[string]int{}
	values['group']['item']++
	values['group']['item'] += 2
	println(int_str(values['group']['item']))
	values['group'].delete('item')
	println(('item' in values['group']).str())
}

const offsets = [
	[0, 1]!,
	[1, 0]!,
	[0, -1]!,
	[-1, 0]!,
]

fn array_dsl_fixed_array() ! {
	mut offset_total := 0
	for offset in offsets {
		offset_total += offset[0] + offset[1]
	}
	limit := 3
	values := [1, 2, 3, 4]
	println(values.any(fn [limit] (value int) bool {
		return value > limit
	}))
	println(values.all(fn [limit] (value int) bool {
		return value <= limit + 1
	}))
	println(int_str(values.count(fn [limit] (value int) bool {
		return value >= limit
	})))
	total := arrays.sum(['a', 'abcd'].map(fn (value string) int {
		return value.len
	}))!
	power := int(math.pow(10, 3 / 2 + 1))
	println(int_str(offset_total) + ',' + int_str(total) + ',' + int_str(power))
}

interface Counter {
	value int
	add(int) Counter
}

struct Number {
	value int
}

fn (number Number) add(delta int) Counter {
	return Counter(Number{
		value: number.value + delta
	})
}

fn fold[T, R](items []T, initial R, operation fn (R, T) R) R {
	mut value := initial
	for item in items {
		value = operation(value, item)
	}
	return value
}

fn generic_interface_fold() {
	initial := Counter(Number{
		value: 1
	})
	result := fold([2, 3], initial, fn (state Counter, delta int) Counter {
		return state.add(delta)
	})
	println(int_str(result.value))
}

struct Point {
	x int
	y int
}

fn parser_string_helpers() {
	if Point{2, 3}.x == 2 {
		rows := [['abc']]
		println(int_str(rows.first().first().len))
		println('banana'.contains('nan'))
		println(int_str('banana'.count('an')))
	}
}

fn main() {
	match arguments()[1] {
		'nested_map_mutations' { nested_map_mutations() }
		'array_dsl_fixed_array' { array_dsl_fixed_array()! }
		'generic_interface_fold' { generic_interface_fold() }
		'parser_string_helpers' { parser_string_helpers() }
		else { panic('unknown compatibility case') }
	}
}
"

const aoc_compat_root = os.join_path(os.vtmp_dir(), 'v_aoc_compat_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(veb_runtime_root) or {}
	os.rmdir_all(issue_28694_root) or {}
	os.rmdir_all(aoc_compat_root) or {}
}

// Build on first use so each test can also run on its own.
fn aoc_compat_run(name string) string {
	bin := os.join_path(aoc_compat_root, 'app' + $if windows { '.exe' } $else { '' })
	if !os.is_file(bin) {
		os.mkdir_all(aoc_compat_root) or { panic(err) }
		src := os.join_path(aoc_compat_root, 'main.v')
		os.write_file(src, aoc_compat_source) or { panic(err) }
		compile := os.exec([@VEXE, '-nocache', '-b', 'c', '-o', bin, src])
		assert compile.exit_code == 0, compile.output
		assert !compile.output.contains('C compilation failed'), compile.output
	}
	run := os.exec([bin, name])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_nested_map_mutations_write_back_to_outer_map() {
	out := aoc_compat_run('nested_map_mutations')
	assert out == '3\nfalse'
}

fn test_aoc_array_dsl_and_fixed_array_iteration() {
	out := aoc_compat_run('array_dsl_fixed_array')
	assert out == 'true\ntrue\n2\n0,5,100'
}

fn test_generic_fn_value_return_preserves_interface_dispatch() {
	out := aoc_compat_run('generic_interface_fold')
	assert out == '6'
}

fn test_attached_positional_struct_init_and_string_helpers() {
	out := aoc_compat_run('parser_string_helpers')
	assert out == '3\ntrue\n2'
}
