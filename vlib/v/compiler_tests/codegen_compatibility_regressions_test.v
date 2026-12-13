import os
import v.cmdexec
import v.tempname

// These probes isolate patterns from #28694 without installing gui or vglyph.
// Each subprocess explicitly selects the new compiler, so fallback cannot mask
// a generated-C failure.
fn run_issue_28694_probe(name string, source string, files map[string]string) {
	temp_dir := os.join_path(os.temp_dir(), 'v_issue_28694_${name}_${os.getpid()}')
	os.rmdir_all(temp_dir) or {}
	os.mkdir_all(temp_dir) or { panic(err) }
	defer {
		os.rmdir_all(temp_dir) or {}
	}
	os.write_file(os.join_path(temp_dir, 'v.mod'), "Module { name: 'issue_28694' }\n") or {
		panic(err)
	}
	for relative_path, contents in files {
		path := os.join_path(temp_dir, relative_path)
		os.mkdir_all(os.dir(path)) or { panic(err) }
		os.write_file(path, contents) or { panic(err) }
	}
	source_path := os.join_path(temp_dir, 'main.c.v')
	output_path := os.join_path(temp_dir, if os.user_os() == 'windows' {
		'probe.exe'
	} else {
		'probe'
	})
	os.write_file(source_path, source) or { panic(err) }
	build := os.exec([@VEXE, '-nocache', '-o', output_path, source_path])
	assert build.exit_code == 0, '${name}: ${build.output}'
	run := os.exec([output_path])
	assert run.exit_code == 0, '${name}: ${run.output}'
}

fn test_issue_28694_urllib_result_bool() {
	run_issue_28694_probe('urllib', "import net.urllib

fn main() {
	mut url := urllib.parse('https://example.com/a%20b') or { panic(err) }
	assert url.path == '/a b'
	ok := url.set_path('/next%2Fpath') or { panic(err) }
	assert ok
	assert url.path == '/next/path'
	if _ := url.set_path('/bad%ZZ') {
		assert false, 'invalid escaping must return an error'
	} else {
		assert err.msg().len > 0
	}
}
", map[string]string{})
}

fn test_issue_28694_imported_fixed_array_constant() {
	run_issue_28694_probe('constant', 'import tables

fn main() {
	for i in 0 .. 256 {
		assert tables.lookup(u8(i)) == u8(255 - i)
	}
}
', {
		'tables/tables.v': 'module tables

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
	})
}

fn test_issue_28694_forwarded_c_callbacks() {
	run_issue_28694_probe('callbacks', '#include "@VMODROOT/callbacks.h"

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

fn main() {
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
', {
		'callbacks.h': '#ifndef ISSUE_28694_CALLBACKS_H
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
	})
}

fn pr_27962_write_source(root string, name string, source string) string {
	path := os.join_path(root, '${name}.v')
	os.write_file(path, source) or { panic(err) }
	return path
}

fn pr_27962_compile_and_run(root string, name string, source string) string {
	source_path := pr_27962_write_source(root, name, source)
	binary_path := os.join_path(root, name)
	compile :=
		os.exec([@VEXE, '-silent', '-nocache', '-o', binary_path, source_path])
	assert compile.exit_code == 0, compile.output
	run := os.exec([binary_path])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn pr_27962_generate_c(root string, name string, source string, flags string) string {
	source_path := pr_27962_write_source(root, name, source)
	c_path := os.join_path(root, '${name}.c')
	compile :=
		os.exec([@VEXE, '-silent', '-nocache', ...(os.split_args(flags) or { panic(err) }), '-o',
			c_path, source_path])
	assert compile.exit_code == 0, compile.output
	return os.read_file(c_path) or { panic(err) }
}

fn test_pr_27962_regressions_are_fixed_in_v3() {
	root := os.join_path(os.vtmp_dir(), 'v3_pr_27962_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}

	output := pr_27962_compile_and_run(root, 'compiler_regressions', '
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
	assert output == 'ok'

	runtime_source := '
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
'
	custom_stack_c := pr_27962_generate_c(root, 'runtime_custom_stack', runtime_source,
		'-thread-stack-size 4194304')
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

	x86_c := pr_27962_generate_c(root, 'runtime_x86_stack', 'fn main() {}\n', '-arch i386')
	assert x86_c.contains('#define V_THREAD_STACK_SIZE 2097152'), x86_c

	windows_c := pr_27962_generate_c(root, 'runtime_windows', runtime_source,
		'-os windows -arch amd64')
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
	for issue, source in regressions {
		result := os.exec([@VEXE, '-silent', '-nocache', source])
		assert result.exit_code == 0, '${issue} failed with V3:\n${result.output}'
	}
}

fn test_math_big_mont_even_mask_bits_receiver_codegen() {
	root := os.join_path(os.vtmp_dir(), 'v3_math_big_mont_even_${tempname.unique_token()}')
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

fn aoc_compat_run(name string, source string) string {
	root := os.join_path(os.vtmp_dir(), 'v3_aoc_compat_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	defer {
		os.rmdir_all(root) or {}
	}
	bin := os.join_path(root, 'v3_aoc_compat_${name}')
	src := bin + '.v'
	os.write_file(src, source) or { panic(err) }
	compile := os.exec([@VEXE, '-nocache', '-b', 'c', '-o', bin, '${src}'])
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_nested_map_mutations_write_back_to_outer_map() {
	out := aoc_compat_run('nested_map_mutations', "fn main() {
	mut values := map[string]map[string]int{}
	values['group'] = map[string]int{}
	values['group']['item']++
	values['group']['item'] += 2
	println(int_str(values['group']['item']))
	values['group'].delete('item')
	println(('item' in values['group']).str())
}
")
	assert out == '3\nfalse'
}

fn test_aoc_array_dsl_and_fixed_array_iteration() {
	out := aoc_compat_run('array_dsl_fixed_array', "import arrays
import math

const offsets = [
	[0, 1]!,
	[1, 0]!,
	[0, -1]!,
	[-1, 0]!,
]

fn main() {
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
")
	assert out == 'true\ntrue\n2\n0,5,100'
}

fn test_generic_fn_value_return_preserves_interface_dispatch() {
	out := aoc_compat_run('generic_interface_fold', 'interface Counter {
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

fn main() {
	initial := Counter(Number{
		value: 1
	})
	result := fold([2, 3], initial, fn (state Counter, delta int) Counter {
		return state.add(delta)
	})
	println(int_str(result.value))
}
')
	assert out == '6'
}

fn test_attached_positional_struct_init_and_string_helpers() {
	out := aoc_compat_run('parser_string_helpers', "struct Point {
	x int
	y int
}

fn main() {
	if Point{2, 3}.x == 2 {
		rows := [['abc']]
		println(int_str(rows.first().first().len))
		println('banana'.contains('nan'))
		println(int_str('banana'.count('an')))
	}
}
")
	assert out == '3\ntrue\n2'
}
