// vtest ownership
import json2
import os
import v.tempname

const vexe = @VEXE
const tests_dir = os.dir(@FILE)
const v_dir = os.dir(tests_dir)
const vlib_dir = os.dir(v_dir)
const v_src = os.join_path(v_dir, 'v.v')
const review_transform_fixture_dir = os.join_path(os.vtmp_dir(), 'v_review_transform_${tempname.unique_token()}')
const review_transform_shared_v3 = find_review_transform_shared_compiler('V3_TEST_UNIT_SHARED_V3')
const review_transform_shared_ownership_v3 = find_review_transform_shared_compiler('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')

fn find_review_transform_shared_compiler(env_name string) string {
	shared := os.getenv(env_name)
	if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		return os.real_path(shared)
	}
	return ''
}

fn review_v_bin_path() string {
	return os.join_path(review_transform_fixture_dir, 'v_review_transform_regressions_test') + $if windows { '.exe' } $else { '' }
}

fn review_v3_ownership_bin_path() string {
	return os.join_path(review_transform_fixture_dir, 'v_review_transform_ownership_regressions_test') + $if windows { '.exe' } $else { '' }
}

fn review_v_eval_bin_path() string {
	return os.join_path(review_transform_fixture_dir, 'v_review_transform_eval_regressions_test') + $if windows { '.exe' } $else { '' }
}

fn testsuite_begin() {
	os.mkdir_all(review_transform_fixture_dir) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(review_transform_fixture_dir) or {}
}

fn build_v_review_transform() string {
	if review_transform_shared_v3 != '' {
		return review_transform_shared_v3
	}
	v_bin := review_v_bin_path()
	if os.exists(v_bin) {
		return v_bin
	}
	build :=
		os.exec([vexe, '-gc', 'none', '-path', '${vlib_dir}' + '|@vlib|@vmodules', '-o', v_bin,
			'${v_src}'])
	assert build.exit_code == 0, build.output
	return v_bin
}

fn build_v_review_transform_ownership() string {
	if review_transform_shared_ownership_v3 != '' {
		return review_transform_shared_ownership_v3
	}
	v_bin := review_v3_ownership_bin_path()
	if os.exists(v_bin) {
		return v_bin
	}
	build :=
		os.exec([vexe, '-gc', 'none', '-d', 'ownership', '-path', '${vlib_dir}' + '|@vlib|@vmodules',
			'-o', v_bin, '${v_src}'])
	assert build.exit_code == 0, build.output
	return v_bin
}

// build_v_review_transform_eval builds a compiler that includes the eval backend,
// which plain `vlib/v/v.v` builds omit. Only one test uses it, so it is built on demand.
fn build_v_review_transform_eval() string {
	v_bin := review_v_eval_bin_path()
	if os.exists(v_bin) {
		return v_bin
	}
	build :=
		os.exec([vexe, '-prealloc', '-compile-backend', 'eval', '-path', '${vlib_dir}' +
			'|@vlib|@vmodules', '-o', v_bin, '${v_src}'])
	assert build.exit_code == 0, build.output
	return v_bin
}

fn run_bad(v_bin string, name string, src string, expected string) {
	check_rejection(name, compile_rejection(v_bin, name, '', src), expected)
}

fn compile_rejection(v_bin string, name string, flags string, src string) os.Result {
	bad_src := os.join_path(review_transform_fixture_dir, 'v_${name}.v')
	os.write_file(bad_src, src) or { panic(err) }
	bad_bin := os.join_path(review_transform_fixture_dir, 'v_${name}')
	return os.exec([v_bin, ...(os.split_args(flags) or { panic(err) }), '${bad_src}', '-b', 'c',
		'-o', bad_bin])
}

fn check_rejection(name string, result os.Result, expected string) {
	assert result.exit_code != 0, '${name}: expected failure, got success\n${result.output}'
	assert result.output.contains(expected), '${name}: expected `${expected}` in\n${result.output}'
	assert !result.output.contains('C compilation failed'), '${name}: reached C compilation\n${result.output}'
}

fn run_bad_backend(v_bin string, name string, backend string, src string, expected string) {
	bad_src := os.join_path(review_transform_fixture_dir, 'v_${name}.v')
	os.write_file(bad_src, src) or { panic(err) }
	bad_bin := os.join_path(review_transform_fixture_dir, 'v_${name}')
	result := os.exec([v_bin, '-b', '${backend}', '${bad_src}', '-o', bad_bin])
	assert result.exit_code != 0, '${name}: expected failure, got success\n${result.output}'
	assert result.output.contains(expected), '${name}: expected `${expected}` in\n${result.output}'
	assert !result.output.contains('build_expr: unsupported expr kind'), '${name}: reached SSA lowering\n${result.output}'
}

struct TransformFixture {
	name     string
	source   string
	expected string
}

struct TransformDiagnostic {
	file     string
	severity string
	message  string
}

struct TransformRejections {
mut:
	output string
	errors map[string][]string
}

const transform_rejections = &TransformRejections{}

// Each fixture has its own file, so tests can share the build and check only their errors.
fn check_transform_rejections(cases []TransformFixture) {
	mut result := transform_rejections
	if result.output == '' {
		mut all := shared_lock_rejections()
		all << fixed_array_input_rejections()
		all << mutable_method_receiver_escape_rejections()
		result.compile(all)
	}
	for case in cases {
		assert result.errors['${case.name}.v'].any(it.contains(case.expected)), '${case.name}: expected `${case.expected}` in\n${result.output}'
	}
}

fn (mut result TransformRejections) compile(cases []TransformFixture) {
	v_bin := build_v_review_transform()
	name := 'transform_rejections'
	root := os.join_path(review_transform_fixture_dir, 'v_${name}_project')
	mut imports := []string{cap: cases.len}
	for i, case in cases {
		module_name := 'fixture_${i}'
		imports << 'import ${module_name} as _'
		write_project_file(root, '${module_name}/${case.name}.v', 'module ${module_name}\n\n' + case.source)
	}
	write_project_file(root, 'main.v', 'module main\n\n${imports.join('\n')}\n\nfn main() {}\n')
	compile := os.exec([v_bin, root, '-json-errors', '-b', 'c', '-o', os.join_path(root, 'program')])
	assert compile.exit_code != 0, '${name}: expected failure, got success\n${compile.output}'
	assert !compile.output.contains('C compilation failed'), '${name}: ${compile.output}'
	result.output = compile.output
	for line in compile.output.split_into_lines() {
		if !line.starts_with('{') {
			continue
		}
		diagnostic := json2.decode[TransformDiagnostic](line) or { panic(err) }
		if diagnostic.severity == 'error' {
			result.errors[os.file_name(diagnostic.file)] << diagnostic.message
		}
	}
}

fn run_good(v_bin string, name string, src string) string {
	return run_good_with_flags(v_bin, name, '', src)
}

fn run_good_with_flags(v_bin string, name string, flags string, src string) string {
	good_bin := compile_good_source(v_bin, name, flags, src)
	return run_good_binary(good_bin, name)
}

// run_good_with_c reads the translation unit retained by the same explicit C
// backend invocation that produced the executable.
fn run_good_with_c(v_bin string, name string, flags string, src string) (string, string) {
	good_bin := compile_good_source(v_bin, name, flags, src)
	c_source := os.read_file(good_bin + '.c') or { panic(err) }
	return run_good_binary(good_bin, name), c_source
}

fn compile_good_source(v_bin string, name string, flags string, src string) string {
	good_src := os.join_path(review_transform_fixture_dir, 'v_${name}.v')
	os.write_file(good_src, src) or { panic(err) }
	good_bin := os.join_path(review_transform_fixture_dir, 'v_${name}')
	compile := os.exec([v_bin, ...(os.split_args(flags) or { panic(err) }), '${good_src}', '-b',
		'c', '-o', good_bin])
	assert compile.exit_code == 0, '${name}: compile failed\n${compile.output}'
	assert !compile.output.contains('C compilation failed'), '${name}: C compilation failed\n${compile.output}'
	return good_bin
}

fn run_good_binary(good_bin string, name string, args ...string) string {
	run := os.exec([good_bin, ...args])
	assert run.exit_code == 0, '${name}: run failed\n${run.output}'
	return run.output.trim_space()
}

fn run_good_with_env(v_bin string, name string, env string, src string) string {
	return run_good_with_env_and_flags(v_bin, name, env, '', src)
}

fn run_good_with_env_and_flags(v_bin string, name string, env string, flags string, src string) string {
	good_src := os.join_path(review_transform_fixture_dir, 'v_${name}.v')
	os.write_file(good_src, src) or { panic(err) }
	good_bin := os.join_path(review_transform_fixture_dir, 'v_${name}')
	// `env` holds `NAME=value` assignments for the compiler process, not a program.
	compile := os.exec(['env', ...(os.split_args(env) or { panic(err) }), v_bin,
		...(os.split_args(flags) or { panic(err) }), '${good_src}', '-b', 'c', '-o', good_bin])
	assert compile.exit_code == 0, '${name}: compile failed\n${compile.output}'
	assert !compile.output.contains('C compilation failed'), '${name}: C compilation failed\n${compile.output}'
	run := os.exec([good_bin])
	assert run.exit_code == 0, '${name}: run failed\n${run.output}'
	return run.output.trim_space()
}

struct TransformRuntimeFixtures {
mut:
	bin string
}

const collection_and_receiver_fixtures = &TransformRuntimeFixtures{}

// Share the build while keeping each group independently runnable.
fn run_shared_transform_cases(cases []TransformFixture) {
	mut fixtures := collection_and_receiver_fixtures
	if fixtures.bin == '' {
		mut all := receiver_call_fixtures()
		all << collection_fixtures()
		mut files := module_fixture_files(all)
		fixtures.bin = compile_good_module_fixture_project(build_v_review_transform(),
			'collection_and_receiver', '', all, mut files)
	}
	run_module_cases(fixtures.bin, cases)
}

fn test_collection_initializers_equality_and_mutation() {
	run_shared_transform_cases(collection_fixtures())
}

fn collection_fixtures() []TransformFixture {
	mut cases := array_and_struct_initializers_fixtures()
	cases << collection_and_aggregate_equality_fixtures()
	cases << collection_mutation_iteration_and_stringification_fixtures()
	return cases
}

fn array_and_struct_initializers_fixtures() []TransformFixture {
	return [
		TransformFixture{'array_method_on_imported_global', 'import os

fn main() {
	println(os.args.last().len > 0)
}
', 'true'},
		TransformFixture{'const_array_line_comments', 'const xs = [\n\t1\n\t// one\n\t2\n\t// two\n\t3\n]\n\nfn main() {\n\tprintln(int_str(xs.len))\n\tprintln(int_str(xs[1]))\n}\n', '3\n2'},
		TransformFixture{'module_local_const_array_struct_types', 'import encoding.utf8
import hash.crc32

fn main() {
	_ := crc32.sum([u8(1), 2, 3])
	println(utf8.is_number(`7`))
}
', 'true'},
		TransformFixture{'const_struct_channel_default_runtime_init', 'struct Holder {
	ch chan int
}

const holder = Holder{}

fn main() {
	holder.ch.close()
	println("ok")
}
', 'ok'},
		TransformFixture{'const_nested_struct_channel_default_runtime_init', 'struct Inner {
	ch chan int
}

struct Outer {
	inner Inner
}

const outer = Outer{}

fn main() {
	outer.inner.ch.close()
	println("ok")
}
', 'ok'},
		TransformFixture{'generic_array_retype_temp_scope', "enum ChildSize {\n\tcompact\n}\n\nfn delimiters() [][]string {\n\treturn [['/*', '*/']]\n}\n\nfn child_sizes(len int) []ChildSize {\n\treturn [ChildSize.compact].repeat(len)\n}\n\nfn main() {\n\tvalues := delimiters()\n\tsizes := child_sizes(2)\n\tprintln(values[0][0])\n\tprintln(values[0][1])\n\tprintln(int_str(sizes.len))\n}\n", '/*\n*/\n2'},
		TransformFixture{'nested_inferred_fixed_array_literal', 'fn main() {\n\tvalues := [..][..]int[[1, 2], [3, 4]]\n\tprintln(int_str(values[0][0] + values[0][1] + values[1][0] + values[1][1]))\n}\n', '10'},
		TransformFixture{'nested_inferred_fixed_array_literal_rows', 'fn main() {\n\trow1 := [..]int[1, 2]\n\trow2 := [..]int[3, 4]\n\tvalues := [..][..]int[row1, row2]\n\tprintln(int_str(values[0][0] + values[0][1] + values[1][0] + values[1][1]))\n}\n', '10'},
		// Comma-, newline-, blank-line-, and whitespace-separated element lists parse correctly.
		TransformFixture{'array_literal_separators', 'const nl = [\n\t1\n\t2\n\t3\n]\nconst blank = [\n\t4\n\n\t5\n]\n\nfn main() {\n\tcommas := [6, 7, 8]\n\tcommaless := [1 2 3 4]\n\toperators := [5-2 7 2*3 -4 -7*8 2*-4 9 - 4]\n\ta := 10\n\tb := 20\n\tpointers := [&a &b]\n\tdereferenced := [*pointers[0] *pointers[1]]\n\tands := [6&3 7 7 & 3]\n\tprintln(int_str(nl.len) + ":" + int_str(blank.len) + ":" + int_str(commas.len))\n\tprintln(commaless)\n\tprintln(operators)\n\tprintln(pointers.len)\n\tprintln(dereferenced)\n\tprintln(ands)\n}\n', '3:2:3\n[1, 2, 3, 4]\n[3, 7, 6, -4, -56, -8, 5]\n2\n[10, 20]\n[2, 7, 3]'},
		TransformFixture{'array_literal_nested_expressions', 'fn identity(value int) int {\n\treturn value\n}\n\nfn main() {\n\tvalues := [10, 20, 30]\n\tnested := [(3 -2) identity(5 -3) values[2 -1]]\n\tprintln(nested)\n}\n', '[1, 2, 20]'},
		TransformFixture{
			name:     'good_exact_fixed_array_literal'
			source:   'fn take3(a [3]int) int {\n\treturn a[0] + a[1] + a[2]\n}\nfn main() {\n\tprintln(int_str(take3([1, 2, 3])))\n}\n'
			expected: '6'
		},
		TransformFixture{
			name:     'good_fixed_array_init_index'
			source:   'fn main() {\n\ta := [4]int{init: index * index}\n\tprintln(int_str(a[0]) + "," + int_str(a[1]) + "," + int_str(a[2]) + "," + int_str(a[3]))\n}\n'
			expected: '0,1,4,9'
		},
		TransformFixture{
			name:     'good_fixed_array_const_init_index'
			source:   'const n = 4\n\nfn main() {\n\ta := [n]int{init: index * index}\n\tprintln(int_str(a[0]) + "," + int_str(a[1]) + "," + int_str(a[2]) + "," + int_str(a[3]))\n}\n'
			expected: '0,1,4,9'
		},
		TransformFixture{
			name:     'good_fixed_array_arg_init_index'
			source:   'fn take(a [4]int) int {\n\treturn a[0] + a[1] + a[2] + a[3]\n}\n\nfn main() {\n\tprintln(int_str(take([4]int{init: index * index})))\n}\n'
			expected: '14'
		},
		TransformFixture{'flag_enum_struct_field_default', '@[flag]
enum Mode {
	read
	write
}

struct Config {
	mode Mode
}

fn main() {
	config := Config{}
	println(int(config.mode))
}
', '0'},
		TransformFixture{'struct_literal_ref_and_option_or_mut_receiver', 'import net

struct Reader {
mut:
	value int
}

struct Client {
	reader ?Reader
}

fn (mut reader Reader) next() int {
	reader.value++
	return reader.value
}

fn borrow(reader &Reader) int {
	return reader.value
}

fn main() {
	mut client := Client{
		reader: Reader{
			value: 4
		}
	}
	println(borrow(Reader{
		value: 7
	}))
	println(client.reader or { return }.next())
	protocols := [net.Protocol.icmp, net.Protocol.icmpv6, net.Protocol.raw]
	println(protocols.len)
	unsafe {
		null_char := &char(0)
		println(isnil(null_char))
	}
}
', '7\n5\n3\ntrue'},
		TransformFixture{'params_struct_branch_field_order', 'struct Config {
	size  int
	color int
}

fn draw(text string, config Config) {
	println(text + ":" + int_str(config.size) + ":" + int_str(config.color))
}

fn main() {
	enabled := true
	draw(if enabled { "yes" } else { "no" },
		size:  if enabled { 16 } else { 20 }
		color: if enabled { 1 } else { 2 }
	)
}
', 'yes:16:1'},
		TransformFixture{'params_struct_bound_method_values', 'type Callback = fn (voidptr)

struct Config {
	init_fn  Callback
	frame_fn Callback
}

@[heap]
struct App {
mut:
	trace string
}

fn (mut app App) init() {
	app.trace += "init"
}

fn (mut app App) frame(_ voidptr) {
	app.trace += ":frame"
}

fn run(config Config) {
	config.init_fn(unsafe { nil })
	config.frame_fn(unsafe { nil })
}

fn main() {
	mut app := &App{}
	run(
		init_fn:  app.init
		frame_fn: app.frame
	)
	println(app.trace)
}
', 'init:frame'},
	]
}

fn test_generic_results_and_sum_payloads() {
	v_bin := build_v_review_transform()
	mut cases := generic_results_specializations_and_comptime_scopes_fixtures()
	cases << sum_smartcasts_and_json_payload_storage_fixtures()
	cases << method_value_receivers_fixtures()
	run_good_module_batch(v_bin, 'generic_results_and_sum_payloads', cases)
}

fn generic_results_specializations_and_comptime_scopes_fixtures() []TransformFixture {
	return [
		TransformFixture{'explicit_generic_call_result_context', 'import time

fn identity[T](value T) T {
	return value
}

fn generic_map[M]() map[string]M {
	return map[string]M{}
}

struct Box[T] {
	value T
}

fn main() {
	values := identity[map[string]string]({
		"answer": "yes"
	})
	moment := identity[time.Time](time.Time{
		year: 2024
	})
	box := Box[int]{}
	println(values["answer"])
	println(moment.year)
	println(typeof(box.value).name)
	println(typeof(generic_map[string]()).name)
}
', 'yes\n2024\nint\nmap[string]string'},
		TransformFixture{'specialized_generic_match_expression_type', "type Value = []u8 | i64 | string

struct Reader {}

fn (Reader) load[T]() !map[string]T {
	\$if T is string {
		return {
			'answer': 'ready'
		}
	}
	return map[string]T{}
}

fn normalize[T](value Value) T {
	\$if T is string {
		result := match value {
			[]u8 { value.bytestr() }
			string { value }
			i64 { value.str() }
		}
		return result
	}
	return T{}
}

fn main() {
	println(normalize[string](Value('ready')))
	result := Reader{}.load[string]() or { panic(err) }
	println(result['answer'])
}
", 'ready\nready'},
		TransformFixture{'generic_shared_parameter_value_copy', 'struct State {
	label string
}

fn destroy(shared state State) {
	rlock state {
		drop_owned(state)
	}
}

fn main() {
	shared state := State{
		label: "ok"
	}
	destroy(shared state)
	println("done")
}
', 'done'},
		TransformFixture{'generic_pointer_struct_default', 'struct Item {
	value int = 7
}

fn make_default[T]() T {
	return T{}
}

fn main() {
	item := make_default[&Item]()
	println(item.value)
}
', '7'},
		TransformFixture{'specialized_generic_or_alias_storage', 'type Label = string

struct Box[T] {
	value T
}

fn make_box[T](value T) !Box[T] {
	return Box[T]{
		value: value
	}
}

fn main() {
	box := make_box[Label](Label("ok")) or { Box[Label]{} }
	println(box.value)
}
', 'ok'},
		TransformFixture{'or_block_match_break', 'struct NoIdle {}

fn (_ NoIdle) msg() string {
	return "no idle value"
}

fn (_ NoIdle) code() int {
	return 0
}

fn pop_idle() !int {
	return NoIdle{}
}

fn get() !int {
	for {
		value := pop_idle() or {
			match err {
				NoIdle {
					break
				}
				else {
					return err
				}
			}
		}
		return value
	}
	return 7
}

fn main() {
	println(get() or { panic(err) })
}
', '7'},
		TransformFixture{'result_interface_and_sum_payload', 'interface Number {
	number() int
}

struct Item {
	value int
}

fn (item Item) number() int {
	return item.value
}

struct ArrayValue {
	value int
}

type Value = ArrayValue | string

fn load_item() !Item {
	return Item{7}
}

fn load_number() !Number {
	return load_item()!
}

fn load_array() !ArrayValue {
	return ArrayValue{9}
}

fn load_value() !Value {
	return load_array()!
}

fn main() {
	number := load_number() or { panic(err) }
	value := load_value() or { panic(err) }
	println(number.number())
	match value {
		ArrayValue { println(value.value) }
		else {}
	}
}
', '7\n9'},
		TransformFixture{'interface_dispatch_result_pointer_payload', 'interface Connection {
	close() !
}

struct TcpConn {}

fn (_ &TcpConn) close() ! {}

interface Dialer {
	dial(string) !Connection
}

struct Proxy {}

fn (_ &Proxy) dial(_ string) !&TcpConn {
	return &TcpConn{}
}

fn main() {
	dialer := Dialer(&Proxy{})
	connection := dialer.dial("") or { panic(err) }
	connection.close() or { panic(err) }
	println("ok")
}
', 'ok'},
		TransformFixture{'normalized_option_result_fixed_array', "struct Foo {\n\tn int\n}\n\nfn opt_values(ok bool) ?[2]int {\n\tif !ok {\n\t\treturn none\n\t}\n\treturn [1, 2]!\n}\n\nfn res_values(ok bool) ![2]Foo {\n\tif !ok {\n\t\treturn error('x')\n\t}\n\treturn [Foo{\n\t\tn: 3\n\t}, Foo{\n\t\tn: 4\n\t}]!\n}\n\nfn main() {\n\ta := opt_values(true) or { [0, 0]! }\n\tb := res_values(true) or { [Foo{\n\t\tn: 0\n\t}, Foo{\n\t\tn: 0\n\t}]! }\n\tmissing_a := opt_values(false) or { [5, 6]! }\n\tmissing_b := res_values(false) or { [Foo{\n\t\tn: 7\n\t}, Foo{\n\t\tn: 8\n\t}]! }\n\tprintln(int_str(a[0] + a[1] + b[0].n + b[1].n))\n\tprintln(int_str(missing_a[0] + missing_a[1] + missing_b[0].n + missing_b[1].n))\n}\n", '10\n26'},
		TransformFixture{'lowered_generic_operator_call_records_specialization', 'struct Box[T] {\n\tv T\n}\n\nfn (a Box[T]) + (b Box[T]) Box[T] {\n\treturn Box[T]{\n\t\tv: a.v + b.v\n\t}\n}\n\nfn main() {\n\tleft := Box[int]{\n\t\tv: 2\n\t}\n\tright := Box[int]{\n\t\tv: 5\n\t}\n\tresult := left + right\n\tprintln(int_str(result.v))\n}\n', '7'},
		TransformFixture{'late_inferred_generic_call_emits_specialization', 'fn make[T]() T {\n\treturn T(41)\n}\n\nfn use[T](value T) T {\n\treturn value + T(1)\n}\n\nfn main() {\n\tx := make[int]()\n\tprintln(int_str(use(x)))\n}\n', '42'},
		TransformFixture{'late_reachable_body_generic_call_emits_specialization', 'fn identity[T](value T) T {\n\treturn value\n}\n\nfn late_helper() int {\n\treturn identity[int](42)\n}\n\nfn outer[T]() int {\n\treturn late_helper()\n}\n\nfn main() {\n\tprintln(int_str(outer[int]()))\n}\n', '42'},
		TransformFixture{'explicit_nested_array_generic_argument', 'fn make[T]() T {
	return T{}
}

fn main() {
	value := make[[][]int]()
	println(typeof(value).name)
}
', '[][]int'},
		TransformFixture{'for_in_generic_call_nested_array_element', 'import arrays

fn main() {
	for part in arrays.chunk("ABCD".bytes(), 2) {
		println(part[0])
	}
}
', '65\n67'},
		TransformFixture{'folded_string_constant_if_branch_scopes', "fn main() {\n\tif 'left' == 'left' {\n\t\tx := 20\n\t\tprintln(int_str(x))\n\t}\n\tif 'right' == 'right' {\n\t\tx := 22\n\t\tprintln(int_str(x))\n\t}\n}\n", '20\n22'},
		TransformFixture{'selected_comptime_block_value_tail', "fn main() {
	value := if true {
		\$if msvc { 'msvc' } \$else { 'other' }
	} else {
		''
	}
	println(value)
}
", 'other'},
		TransformFixture{'nested_string_interpolation', "fn main() {\n\tvalue := 'ok'\n\tprintln('outer \${if value.len > 0 { 'inner \${value}' } else { 'empty' }} done')\n}\n", 'outer inner ok done'},
		TransformFixture{'comptime_type_condition_logical_ops', "fn classify[T](x T) int {\n\t_ := x\n\t\$if T !is string && T !is \$int && T !is []u8 {\n\t\treturn 1\n\t} \$else {\n\t\treturn 2\n\t}\n\treturn 0\n}\n\nfn grouped[T](x T) int {\n\t_ := x\n\t\$if (T is int || T is string) && T is bool {\n\t\treturn 1\n\t} \$else {\n\t\treturn 2\n\t}\n\treturn 0\n}\n\nfn main() {\n\tprintln(int_str(classify('abc')))\n\tprintln(int_str(classify(3)))\n\tprintln(int_str(classify([u8(1)])))\n\tprintln(int_str(classify(1.5)))\n\tprintln(int_str(grouped(3)))\n\tprintln(int_str(grouped('abc')))\n}\n", '2\n2\n2\n1\n2\n2'},
		TransformFixture{'comptime_type_condition_prefix_types', 'struct Foo {}\n\nfn main() {\n\t\$if ?int is ?int {\n\t\tprintln("opt")\n\t} \$else {\n\t\tprintln("badopt")\n\t}\n\t\$if !Foo is !Foo {\n\t\tprintln("res")\n\t} \$else {\n\t\tprintln("badres")\n\t}\n}\n', 'opt\nres'},
		TransformFixture{'generic_marker_string_literal', "fn marker_and_type[T](value T) string {\n\tmarker := '__v_generic_type_name:T'\n\treturn marker + '|' + typeof(value).name\n}\n\nfn main() {\n\tprintln(marker_and_type(7))\n}\n", '__v_generic_type_name:T|int'},
		TransformFixture{'generic_typeof_idx_comparison', 'fn pick_idx[T]() int {
	$if typeof[T]().idx == typeof[int]().idx {
		return 42
	} $else {
		return T.missing_method()
	}
}

fn concrete_idx() int {
	$if typeof[int]().idx == typeof[int]().idx {
		return 1
	} $else {
		return 2
	}
}

fn main() {
	println(concrete_idx())
	println(pick_idx[int]())
}
', '1\n42'},
		TransformFixture{'comptime_field_generic_shadowing_local', 'struct Sample {
	values map[string]int
}

fn inferred_type[T](value T) string {
	_ = value
	return typeof[T]().name
}

fn main() {
	sample := Sample{
		values: {
			"one": 1
		}
	}
	$for field in Sample.fields {
		$if field.is_map {
			for key, value in sample.$(field.name) {
				_ = key
				_ = value
			}
			key := 1.5
			println(inferred_type(key))
		}
	}
}
', 'f64'},
		TransformFixture{'nested_comptime_field_name_prefixes', 'struct Embedded {\n\tn int\n}\n\nstruct Item {\n\tEmbedded\n\tname string\n}\n\nfn normal_fields[T]() int {\n\tmut count := 0\n\t\$for field in T.fields {\n\t\t\$if field.is_embed {\n\t\t\t\$for reserved_field in T.fields {\n\t\t\t\t\$if !reserved_field.is_embed {\n\t\t\t\t\tcount++\n\t\t\t\t}\n\t\t\t}\n\t\t}\n\t}\n\treturn count\n}\n\nfn main() {\n\tprintln(int_str(normal_fields[Item]()))\n}\n', '1'},
		TransformFixture{'comptime_generic_embedded_field_name', 'struct Embedded[T] {
	value T
}

struct Container {
	Embedded[int]
}

fn main() {
	$for field in Container.fields {
		$if field.is_embed {
			println(field.name)
		}
	}
}
', 'Embedded'},
		TransformFixture{'comptime_reflected_enum_integer_assignment', 'enum Role {
	worker
	manager
}

struct Config {
	role Role
}

fn decoded_number() int {
	return 1
}

fn decode[T]() T {
	mut value := T{}
	$for field in T.fields {
		$if field.is_enum {
			value.$(field.name) = decoded_number()
		}
	}
	return value
}

fn main() {
	println(decode[Config]().role)
}
', 'manager'},
		TransformFixture{'wrapped_plus_minus_continuation', 'fn add(total int, delta int) int {\n\treturn total\n\t\t+ delta\n}\n\nfn sub(total int, delta int) int {\n\treturn total\n\t\t- delta\n}\n\nfn main() {\n\tprintln(int_str(add(3, 4)))\n\tprintln(int_str(sub(9, 2)))\n}\n', '7\n7'},
	]
}

fn test_sum_equality_uses_canonical_struct_field_types() {
	v_bin := build_v_review_transform()
	out := run_good_with_flags(v_bin, 'sum_equality_canonical_struct_field_types', '-building-v', 'import v.token

struct Box {
	pos token.Pos
}

type Value = Box | int

fn main() {
	left := Value(Box{
		pos: token.Pos{
			offset: 1
		}
	})
	right := Value(Box{
		pos: token.Pos{
			offset: 1
		}
	})
	println(left == right)
}
')
	assert out == 'true'
}

fn collection_and_aggregate_equality_fixtures() []TransformFixture {
	return [
		TransformFixture{'map_interface_equality_typed_get', 'interface Value {
	n int
}

struct Item {
	n int
}

fn main() {
	left := {
		"item": Value(Item{
			n: 7
		})
	}
	right := {
		"item": Value(Item{
			n: 7
		})
	}
	println(left == right)
}
', 'true'},
		TransformFixture{'struct_eq_interface_field', "interface Thing {\n\tvalue() int\n}\n\nstruct Item {\n\tn int\n}\n\nfn (i Item) value() int {\n\treturn i.n\n}\n\nstruct Box {\n\tthing Thing\n\tlabel string\n}\n\nfn main() {\n\titem := Item{\n\t\tn: 7\n\t}\n\tleft := Box{\n\t\tthing: item\n\t\tlabel: 'same'\n\t}\n\tright := left\n\tprintln(left == right)\n}\n", 'true'},
		TransformFixture{'semantic_array_equality', "struct Child {\n\tlabel string\n}\n\nstruct Item {\n\tname string\n\tparts []string\n\tnested [][]string\n\tchildren []Child\n}\n\nfn join(a string, b string) string {\n\treturn a + b\n}\n\nfn main() {\n\tleft := [Item{\n\t\tname: 'hi'.clone()\n\t\tparts: ['ab'.clone()]\n\t\tnested: [[join('n', 'est')]]\n\t\tchildren: [Child{\n\t\t\tlabel: 'kid'.clone()\n\t\t}]\n\t}]\n\tright := [Item{\n\t\tname: join('h', 'i')\n\t\tparts: [join('a', 'b')]\n\t\tnested: [['nest'.clone()]]\n\t\tchildren: [Child{\n\t\t\tlabel: join('k', 'id')\n\t\t}]\n\t}]\n\tmaps_left := [{\n\t\t'k': 'value'.clone()\n\t}]\n\tmaps_right := [{\n\t\t'k': join('val', 'ue')\n\t}]\n\tnested_left := [[join('y', 'o')]]\n\tnested_right := [['yo'.clone()]]\n\tchild_map_left := {\n\t\t'items': [Child{\n\t\t\tlabel: 'mapkid'.clone()\n\t\t}]\n\t}\n\tchild_map_right := {\n\t\t'items': [Child{\n\t\t\tlabel: join('map', 'kid')\n\t\t}]\n\t}\n\tneedle := Item{\n\t\tname: join('h', 'i')\n\t\tparts: [join('a', 'b')]\n\t\tnested: [['nest'.clone()]]\n\t\tchildren: [Child{\n\t\t\tlabel: join('k', 'id')\n\t\t}]\n\t}\n\tprintln(left == right)\n\tprintln(left.equals(right))\n\tprintln(maps_left == maps_right)\n\tprintln(nested_left == nested_right)\n\tprintln(child_map_left == child_map_right)\n\tprintln(needle in left)\n\tprintln(int_str(left.index(needle)))\n}\n", 'true\ntrue\ntrue\ntrue\ntrue\ntrue\n0'},
		TransformFixture{'nested_map_semantic_equality', "struct Item {\n\tname string\n\tparts []string\n}\n\nstruct Holder {\n\titems map[string][]Item\n}\n\nfn join(a string, b string) string {\n\treturn a + b\n}\n\nfn main() {\n\tmut left_map := map[string][]Item{}\n\tleft_map['items'] = [Item{\n\t\tname: 'ab'.clone()\n\t\tparts: ['xy'.clone()]\n\t}]\n\tmut right_map := map[string][]Item{}\n\tright_map['items'] = [Item{\n\t\tname: join('a', 'b')\n\t\tparts: [join('x', 'y')]\n\t}]\n\tleft_arr := [left_map]\n\tright_arr := [right_map]\n\tleft_holder := Holder{\n\t\titems: left_map\n\t}\n\tright_holder := Holder{\n\t\titems: right_map\n\t}\n\tprintln(left_arr == right_arr)\n\tprintln(left_holder == right_holder)\n}\n", 'true\ntrue'},
		TransformFixture{'fixed_array_semantic_equality', "fn join(a string, b string) string {\n\treturn a + b\n}\n\nfn main() {\n\tleft := [[1]string{init: 'ab'.clone()}]\n\tright := [[1]string{init: join('a', 'b')}]\n\tmut map_left := map[string][1]string{}\n\tmap_left['k'] = [1]string{init: 'cd'.clone()}\n\tmut map_right := map[string][1]string{}\n\tmap_right['k'] = [1]string{init: join('c', 'd')}\n\tmut ints_left := map[string][2]i64{}\n\tints_left['k'] = [i64(1), i64(0)]!\n\tmut ints_right := map[string][2]i64{}\n\tints_right['k'] = [i64(2), i64(0)]!\n\tprintln(left == right)\n\tprintln(left.equals(right))\n\tprintln(map_left == map_right)\n\tprintln(ints_left == ints_right)\n}\n", 'true\ntrue\ntrue\nfalse'},
		TransformFixture{'optional_string_semantic_equality', "fn maybe_text(ok bool) ?string {\n\tif !ok {\n\t\treturn none\n\t}\n\tprefix := 'a'.clone()\n\treturn prefix + 'b'\n}\n\nfn main() {\n\tleft := maybe_text(true)\n\tright := maybe_text(true)\n\tmissing_left := maybe_text(false)\n\tmissing_right := maybe_text(false)\n\tprintln(left == right)\n\tprintln(left != right)\n\tprintln(left == missing_left)\n\tprintln(missing_left == missing_right)\n\tprintln(missing_left != missing_right)\n}\n", 'true\nfalse\nfalse\ntrue\nfalse'},
		TransformFixture{'optional_nested_array_guarded_equality', "fn maybe_nested(ok bool) ?[][]string {\n\tif !ok {\n\t\treturn none\n\t}\n\treturn [['a'.clone()], ['b'.clone()]]\n}\n\nfn main() {\n\tleft := maybe_nested(true)\n\tright := maybe_nested(true)\n\tmissing_left := maybe_nested(false)\n\tmissing_right := maybe_nested(false)\n\tprintln(left == right)\n\tprintln(left != right)\n\tprintln(left == missing_left)\n\tprintln(missing_left == missing_right)\n\tprintln(missing_left != missing_right)\n}\n", 'true\nfalse\nfalse\ntrue\nfalse'},
		TransformFixture{'optional_assignment_invalidates_payload_smartcast', 'fn main() {\n\tmut value := ?int(none)\n\tvalue = 1\n\tvalue = none\n\tresolved := value or { 42 }\n\tprintln(int_str(resolved))\n}\n', '42'},
		TransformFixture{'optional_variant_to_optional_sum_cast', "struct Cat {}\n\nstruct Dog {\n\tname string\n}\n\ntype Animal = Cat | Dog\n\nfn maybe_dog(ok bool) ?Dog {\n\tif !ok {\n\t\treturn none\n\t}\n\treturn Dog{\n\t\tname: 'Rex'\n\t}\n}\n\nfn maybe_animal(ok bool) ?Animal {\n\treturn maybe_dog(ok)\n}\n\nfn show(ok bool) string {\n\tanimal := maybe_animal(ok) or { return 'missing' }\n\tif animal is Dog {\n\t\treturn animal.name\n\t}\n\treturn 'cat'\n}\n\nfn main() {\n\tprintln(show(true))\n\tprintln(show(false))\n}\n", 'Rex\nmissing'},
		TransformFixture{'gated_optional_array_index_base_order', "fn get_arr(ok bool) ?[]int {\n\tprintln('get')\n\tif !ok {\n\t\treturn none\n\t}\n\treturn [3, 7, 11]\n}\n\nfn main() {\n\tprintln(int_str(get_arr(true)#[-1] or { 40 }))\n\tprintln(int_str(get_arr(true)#[9] or { 41 }))\n\tprintln(int_str(get_arr(false)#[-1] or { 42 }))\n}\n", 'get\n11\nget\n41\nget\n42'},
		TransformFixture{'pointer_array_equality', 'struct Node {\n\tvalue int\n}\n\nfn main() {\n\tleft_node := Node{\n\t\tvalue: 5\n\t}\n\tright_node := Node{\n\t\tvalue: 5\n\t}\n\tleft_ptr := &left_node\n\tright_ptr := &right_node\n\tleft := [left_ptr]\n\tright := [right_ptr]\n\tsame := [left_ptr]\n\tprintln(left == right)\n\tprintln(left != right)\n\tprintln(left == same)\n\tprintln(right_ptr in left)\n\tprintln(int_str(left.index(right_ptr)))\n}\n', 'false\ntrue\ntrue\nfalse\n-1'},
		TransformFixture{'array_pointer_equality', 'fn main() {\n\tleft := [1, 2]\n\tright := [1, 2]\n\tleft_ptr := &left\n\tright_ptr := &right\n\tsame_ptr := left_ptr\n\tprintln(left_ptr == right_ptr)\n\tprintln(left_ptr != right_ptr)\n\tprintln(left_ptr == same_ptr)\n\tprintln(*left_ptr == *right_ptr)\n}\n', 'false\ntrue\ntrue\ntrue'},
		TransformFixture{'map_pointer_equality', "fn main() {\n\tleft := {\n\t\t'x': 1\n\t}\n\tright := {\n\t\t'x': 1\n\t}\n\tleft_ptr := &left\n\tright_ptr := &right\n\tsame_ptr := left_ptr\n\tprintln(left_ptr == right_ptr)\n\tprintln(left_ptr != right_ptr)\n\tprintln(left_ptr == same_ptr)\n\tprintln(*left_ptr == *right_ptr)\n}\n", 'false\ntrue\ntrue\ntrue'},
		TransformFixture{'struct_pointer_semantic_equality', "struct Person {\n\tname string\n\ttags []string\n}\n\nfn main() {\n\tleft := &Person{\n\t\tname: 'abc'.clone()\n\t\ttags: ['x'.clone()]\n\t}\n\tright := &Person{\n\t\tname: ('a' + 'bc')\n\t\ttags: [('x' + '')]\n\t}\n\tsame := left\n\tprintln(left == right)\n\tprintln(left != right)\n\tprintln(left == same)\n}\n", 'true\nfalse\ntrue'},
		TransformFixture{'multilevel_struct_pointer_identity_equality', "struct Person {\n\tname string\n}\n\nfn main() {\n\tmut left := &Person{\n\t\tname: 'same'\n\t}\n\tmut right := &Person{\n\t\tname: 'same'\n\t}\n\tleft_slot := &left\n\tright_slot := &right\n\tsame_slot := left_slot\n\tprintln(left_slot == right_slot)\n\tprintln(left_slot != right_slot)\n\tprintln(left_slot == same_slot)\n\tprintln(*left_slot == *right_slot)\n}\n", 'false\ntrue\ntrue\ntrue'},
		TransformFixture{'struct_eq_pointer_field', 'struct Node {\n\tvalue int\n\tnext &Node\n}\n\nfn main() {\n\tleft := Node{\n\t\tvalue: 7\n\t\tnext: unsafe { nil }\n\t}\n\tright := Node{\n\t\tvalue: 7\n\t\tnext: unsafe { nil }\n\t}\n\tprintln([left] == [right])\n}\n', 'true'},
		TransformFixture{'recursive_interface_equality', 'interface Value {}

struct Box {
	values []Value
}

fn main() {
	left := Value(Box{})
	right := Value(Box{})
	println(left == right)
}
', 'true'},
	]
}

fn collection_mutation_iteration_and_stringification_fixtures() []TransformFixture {
	return [
		TransformFixture{'array_append_to_map_value_struct_field', 'struct Item {
mut:
	values []int
}

fn append_value(mut items map[string]Item, key string, value int) {
	items[key].values << value
}

fn main() {
	mut items := {
		"first": Item{}
	}
	append_value(mut items, "first", 7)
	println(items["first"].values)
}
', '[7]'},
		TransformFixture{'user_defined_scalar_map_append', 'type Bar = int

fn (b Bar) map() int {
	return b + 1
}

fn main() {
	mut values := []int{}
	values << Bar(0).map()
	println(int_str(values.len))
	println(int_str(values[0]))
}
', '1\n1'},
		TransformFixture{'builtin_map_nested_array_append', 'fn main() {
	mut values := [][]int{}
	values << [1, 2].map(it)
	println(int_str(values.len))
	println(int_str(values[0][1]))
}
', '1\n2'},
		TransformFixture{'optional_append_to_map_value_copyback', 'fn next_value() ?int {
	return 7
}

fn append_value(mut values map[string][]int) {
	values["new"] << next_value() or { return }
}

fn main() {
	mut values := map[string][]int{}
	append_value(mut values)
	println("new" in values)
	println(int_str(values["new"][0]))
}
', 'true\n7'},
		TransformFixture{'optional_map_append_evaluation_order', 'struct State {\nmut:\n\tkey   string\n\ttrace string\n}\n\nfn select_key(key string, mut state State) string {\n\tstate.trace += "key"\n\treturn key\n}\n\nfn next_value(mut state State) ?int {\n\tstate.trace += "rhs"\n\tstate.key = "changed"\n\treturn 7\n}\n\nfn main() {\n\tmut state := State{\n\t\tkey: "original"\n\t}\n\tmut values := map[string][]int{}\n\tvalues[select_key(state.key, mut state)] << next_value(mut state) or { return }\n\tprintln(state.trace)\n\tprintln(int_str(values["original"][0]))\n\tprintln("changed" in values)\n}\n', 'keyrhs\n7\nfalse'},
		TransformFixture{'optional_shift_rhs_evaluated_once', 'struct Counter {
mut:
	value int
}

fn next_value(mut calls Counter) ?int {
	calls.value++
	return 1
}

fn main() {
	mut calls := Counter{}
	flags := 2
	flags << next_value(mut calls) or { return }
	println(int_str(calls.value))
}
', '1'},
		TransformFixture{'delete_last_preserves_shared_slice_buffer', "fn main() {\n\tmut a := [1, 2, 3, 4]\n\tb := unsafe { a[..a.len] }\n\told_data := a.data\n\ta.delete_last()\n\tassert a == [1, 2, 3]\n\tassert b == [1, 2, 3, 4]\n\tassert a.data != old_data\n\tprintln('ok')\n}\n", 'ok'},
		TransformFixture{'slice_element_assignment_writes_through', "fn main() {\n\tmut a := [1, 2, 3, 4]\n\tmut s := unsafe { a[1..3] }\n\ts[0] = 42\n\ts[1] += 5\n\tassert a == [1, 42, 8, 4]\n\tassert s == [42, 8]\n\tprintln('ok')\n}\n", 'ok'},
		TransformFixture{'array_last_index_element_width', 'fn main() {\n\twide := [i64(1), i64(5000000000), i64(2), i64(5000000000)]\n\tfloats := [1.25, 2.5, 1.25]\n\tflags := [true, false, true]\n\tprintln(int_str(wide.last_index(i64(5000000000))))\n\tprintln(int_str(floats.last_index(1.25)))\n\tprintln(int_str(flags.last_index(true)))\n}\n', '3\n2\n2'},
		TransformFixture{'array_last_index_semantic_equality', "struct Item {\n\tname string\n\tparts []string\n}\n\nfn join(a string, b string) string {\n\treturn a + b\n}\n\nfn main() {\n\tnested := [['ab'.clone()], [join('x', 'y')], [join('a', 'b')]]\n\tnested_needle := ['ab'.clone()]\n\titems := [Item{\n\t\tname: 'ab'.clone()\n\t\tparts: ['xy'.clone()]\n\t}, Item{\n\t\tname: join('a', 'b')\n\t\tparts: [join('x', 'y')]\n\t}]\n\tneedle := Item{\n\t\tname: 'ab'.clone()\n\t\tparts: ['xy'.clone()]\n\t}\n\tprintln(int_str(nested.last_index(nested_needle)))\n\tprintln(int_str(items.last_index(needle)))\n}\n", '2\n1'},
		TransformFixture{'statement_array_append_rhs_expression', 'fn main() {\n\tmut value := u32(0x123)\n\tmut values := []u32{}\n\tvalues << value & 0xff\n\tprintln(int_str(int(values[0])))\n}\n', '35'},
		TransformFixture{'array_valued_sum_variant_append', 'type Value = int | []u8 | [2]u8

fn main() {
	mut values := []Value{}
	bytes := [u8(1), 2]
	values << bytes
	fixed := [u8(3), 4]!
	values << fixed
	println(int_str(values.len))
	inner := values[0] as []u8
	println(int_str(inner.len))
	println(int_str(int(inner[1])))
	inner_fixed := values[1] as [2]u8
	println(int_str(int(inner_fixed[0])))
	println(int_str(int(inner_fixed[1])))
}
', '2\n2\n2\n3\n4'},
		TransformFixture{'array_accessor_append_target', 'fn main() {
	mut nested := [][]int{}
	nested << []int{}
	nested.last() << [1, 2, 3]
	nested.first() << [4, 5, 6]
	println(nested)
}
', '[[1, 2, 3, 4, 5, 6]]'},
		TransformFixture{'map_keys_values_lowering', "fn make_lookup() map[string]int {\n\treturn {\n\t\t'one': 1\n\t\t'two': 2\n\t}\n}\n\nfn main() {\n\tlookup := make_lookup()\n\tkeys := lookup.keys()\n\tvalues := make_lookup().values()\n\tmut total := 0\n\tfor value in values {\n\t\ttotal += value\n\t}\n\tsingle := {\n\t\t'only': 9\n\t}\n\tprintln(int_str(keys.len))\n\tprintln(int_str(values.len))\n\tprintln(int_str(total))\n\tprintln(int_str(single.keys().len))\n\tprintln(single.keys()[0])\n\tprintln(int_str(single.values().len))\n\tprintln(int_str(single.values()[0]))\n}\n", '2\n2\n3\n1\nonly\n1\n9'},
		TransformFixture{'mut_map_for_in_writeback_continue_break', 'struct Box {
mut:
	n int
}

fn main() {
	mut items := map[string]Box{}
	items["a"] = Box{n: 1}
	items["b"] = Box{n: 2}
	for _, mut value in items {
		value.n += 10
		continue
	}
	println(items["a"].n)
	println(items["b"].n)
	mut once := map[string]Box{}
	once["x"] = Box{n: 3}
	for _, mut value in once {
		value.n = 9
		break
	}
	println(once["x"].n)
}
', '11\n12\n9'},
		TransformFixture{'map_str_signed_wide_entries', "fn main() {\n\tvalue_map := {\n\t\t'x': i64(5000000000)\n\t}\n\tkey_map := {\n\t\ti64(-5000000000): 'x'\n\t}\n\tprintln(value_map.str())\n\tprintln(key_map.str())\n}\n", "{'x': 5000000000}\n{-5000000000: 'x'}"},
		TransformFixture{'map_str_alias_kinds', "type ID = int\n\ntype Amount = f64\n\nfn main() {\n\tids := {\n\t\tID(23): 'id'\n\t}\n\tamounts := {\n\t\t'price': Amount(1.25)\n\t}\n\tprintln('\${ids}')\n\tprintln('\${amounts}')\n}\n", "{23: 'id'}\n{'price': 1.25}"},
		TransformFixture{'mut_map_param_interpolation', "type Scores = map[string]int\n\nfn show(mut m map[string]int) {\n\tprintln('\${m}')\n}\n\nfn show_alias(mut m Scores) {\n\tprintln('\${m}')\n}\n\nfn main() {\n\tmut m := map[string]int{}\n\tm['x'] = 3\n\tshow(mut m)\n\tmut scores := Scores(map[string]int{})\n\tscores['y'] = 4\n\tshow_alias(mut scores)\n}\n", "{'x': 3}\n{'y': 4}"},
		TransformFixture{'runes_iterator_index_scope', "fn main() {\n\tfor i, r in 'ab'.runes_iterator() {\n\t\t_ := r\n\t\tprintln(int_str(i))\n\t}\n\ti := 9\n\tprintln(int_str(i))\n}\n", '0\n1\n9'},
		TransformFixture{'none_literal_str', 'fn main() {
	println(none.str())
}
', '<none>'},
	]
}

fn test_receiver_calls_callbacks_and_shared_lifetimes() {
	run_shared_transform_cases(receiver_call_fixtures())
}

fn receiver_call_fixtures() []TransformFixture {
	mut cases := interface_receiver_calls_and_stringification_fixtures()
	cases << callback_captures_types_and_comparators_fixtures()
	cases << shared_lock_aliases_and_pointer_lifetimes_fixtures()
	return cases
}

fn interface_receiver_calls_and_stringification_fixtures() []TransformFixture {
	return [
		TransformFixture{'interface_pointer_receiver_dispatch', 'interface Reader {
	read() int
}

struct Value {
	n int
}

fn (value Value) read() int {
	return value.n
}

fn use(reader &Reader) int {
	return reader.read()
}

fn main() {
	reader := Reader(Value{
		n: 42
	})
	println(use(&reader))
}
', '42'},
		TransformFixture{'alias_pointer_receiver_str', "type Number = int\n\nfn (n &Number) str() string {\n\treturn 'number:' + int_str(int(*n))\n}\n\nstruct Point {\n\tx int\n}\n\ntype NamedPoint = Point\n\nfn (p &NamedPoint) str() string {\n\treturn 'point:' + int_str(p.x)\n}\n\nfn main() {\n\tn := Number(7)\n\tp := NamedPoint(Point{\n\t\tx: 9\n\t})\n\tprintln('\${n}')\n\tprintln('\${Number(8)}')\n\tprintln('\${p}')\n\tprintln('\${NamedPoint(Point{x: 10})}')\n}\n", 'number:7\nnumber:8\npoint:9\npoint:10'},
		TransformFixture{'interface_fn_field_argument_offset', 'interface Value {
	value() int
}

struct Item {
	n int
}

fn (item Item) value() int {
	return item.n
}

struct Handler {
	callback fn (Value)
}

fn print_value(value Value) {
	println(int_str(value.value()))
}

fn main() {
	handler := Handler{
		callback: print_value
	}
	handler.callback(Item{
		n: 7
	})
}
', '7'},
		TransformFixture{'interface_method_mut_arguments', 'interface Writer {
	write(mut counter Counter, mut bytes []u8)
}

struct IncrementWriter {}

struct Counter {
mut:
	value int
}

fn (_ IncrementWriter) write(mut counter Counter, mut bytes []u8) {
	counter.value++
	bytes << u8(counter.value)
}

fn apply(writer Writer, mut counter Counter, mut bytes []u8) {
	writer.write(mut counter, mut bytes)
}

fn main() {
	mut counter := Counter{
		value: 6
	}
	mut bytes := []u8{}
	apply(IncrementWriter{}, mut counter, mut bytes)
	println(int_str(counter.value))
	println(int_str(bytes[0]))
}
', '7\n7'},
		TransformFixture{'mut_interface_argument_concrete_source', 'interface Counter {
mut:
	inc()
}

struct State {
mut:
	n int
}

fn (mut s State) inc() {
	s.n++
}

fn bump(mut counter Counter) {
	counter.inc()
}

fn main() {
	mut state := State{}
	bump(mut state)
	println(int_str(state.n))
}
', '1'},
		TransformFixture{'interface_implicit_str_receiver_values', 'interface Printable {
	str() string
}

struct Bar {
	x int
}

struct Custom {
	x int
}

fn (c &Custom) str() string {
	return "custom:" + int_str(c.x)
}

type Name = string

fn (n &Name) str() string {
	return "alias:" + string(*n)
}

struct Foo {
	x int
	bar Bar
	nums []int
	lookup map[string]int
	p &int
	custom &Custom
	name &Name
}

fn main() {
	mut n := 11
	mut custom := Custom{
		x: 12
	}
	mut name := Name("Ada")
	value := Printable(Foo{
		x: 7
		bar: Bar{
			x: 8
		}
		nums: [1, 2]
		lookup: {
			"a": 3
		}
		p: &n
		custom: &custom
		name: &name
	})
	text := value.str()
	println(text.contains("x: 7"))
	println(text.contains("Bar"))
	println(text.contains("x: 8"))
	println(text.contains("[1, 2]"))
	println(text.contains("a"))
	println(text.contains("3"))
	println(text.contains("11"))
	println(text.contains("custom:12"))
	println(text.contains("alias:Ada"))
}
', 'true\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue\ntrue'},
		TransformFixture{'interface_implicit_str_collection_aliases', 'interface Printable {
	str() string
}

type Items = []int
type Counts = map[string]int

fn main() {
	items := Printable(Items([1, 2]))
	mut raw_counts := map[string]int{}
	raw_counts["a"] = 3
	counts := Printable(Counts(raw_counts))
	count_text := counts.str()
	println(items.str())
	println(count_text.contains("a"))
	println(count_text.contains("3"))
}
', '[1, 2]\ntrue\ntrue'},
	]
}

fn review_interface_storage_fixtures() []TransformFixture {
	return [
		TransformFixture{'interface_field_receiver_smartcast', 'interface Reader {
	read() int
}

struct Source {
	n int
}

fn (source Source) read() int {
	return source.n
}

struct Holder {
	reader Reader
}

type Value = Holder | string

fn read_value(value Value) int {
	return match value {
		Holder { value.reader.read() }
		else { -1 }
	}
}

fn main() {
	value := Value(Holder{
		reader: Reader(Source{
			n: 37
		})
	})
	println(read_value(value))
}
', '37'},
		TransformFixture{'pointer_interface_field_as_interface_storage', 'interface Layout {
	size() int
}

interface Widget {
	size() int
	draw()
}

interface Application {
	layout &Layout
}

struct Item {}

fn (_ Item) size() int {
	return 7
}

fn (_ Item) draw() {}

struct App {
	layout &Layout
}

fn application_widget(app Application) Widget {
	if app.layout is Widget {
		widget := app.layout as Widget
		return widget
	}
	return Widget(Item{})
}

fn main() {
	layout := Layout(Item{})
	app := Application(App{
		layout: &layout
	})
	println(application_widget(app).size())
}
', '7'},
		TransformFixture{'for_in_smartcast_interface_field', 'interface Widget {\n\tid int\n}\n\nstruct Stack {\n\tid       int\n\tchildren []Widget\n}\n\nstruct Leaf {\n\tid int\n}\n\nfn total(w Widget) int {\n\tif w is Stack {\n\t\tmut value := w.id\n\t\tfor child in w.children {\n\t\t\tvalue += total(child)\n\t\t}\n\t\treturn value\n\t}\n\treturn w.id\n}\n\nfn main() {\n\tw := Widget(Stack{\n\t\tid: 1\n\t\tchildren: [Widget(Leaf{\n\t\t\tid: 2\n\t\t})]\n\t})\n\tprintln(int_str(total(w)))\n}\n', '3'},
		TransformFixture{'interface_extension_match_smartcast_receiver', 'interface Named {
	number() int
}

struct Alpha {}

fn (_ &Alpha) number() int {
	return 1
}

fn (_ &Alpha) str() string {
	return "alpha"
}

fn (value &Named) str() string {
	match value {
		Alpha { return value.str() }
		else { return "unknown" }
	}
}

fn main() {
	value := Named(&Alpha{})
	println(value.str())
}
', '&alpha'},
		TransformFixture{'interface_smartcast_richer_fields', 'interface Base {\n\tx int\n}\n\ninterface Extended {\n\tBase\n\ty    int\n\tnext ?Extended\n}\n\nstruct Item {\n\tx    int\n\ty    int\n\tnext ?Extended\n}\n\nfn value(base Base) int {\n\tif base is Extended {\n\t\treturn base.x + base.y\n\t}\n\treturn 0\n}\n\nfn main() {\n\tprintln(int_str(value(Base(Item{\n\t\tx: 2\n\t\ty: 3\n\t}))))\n}\n', '5'},
		TransformFixture{'interface_smartcast_nil_pointer_richer_fields', 'interface Base {
	value() int
}

interface Rich {
	Base
	x int
}

struct Item {
	x int
}

fn (item Item) value() int {
	return item.x
}

fn read(base Base) int {
	if base is Rich {
		return base.x
	}
	return -1
}

fn main() {
	item := unsafe { &Item(nil) }
	println(int_str(read(Base(item))))
}
', '0'},
		TransformFixture{'interface_to_interface_preserves_fields', 'interface Named {
	name string
}

interface Rich {
	name string
	describe() string
}

struct User {
	name string
}

fn (u User) describe() string {
	return "user:" + u.name
}

fn read_named(n Named) string {
	return n.name
}

fn as_named(n Named) Named {
	return n
}

fn main() {
	rich := Rich(User{
		name: "Ada"
	})
	println(read_named(rich))
	named := as_named(rich)
	println(named.name)
}
', 'Ada\nAda'},
		TransformFixture{'pointer_interface_conversion_heap_copy', 'interface Named {
	name string
}

interface Rich {
	name string
	describe() string
}

struct User {
	name string
}

fn (u User) describe() string {
	return "user:" + u.name
}

fn as_named(n Named) Named {
	return n
}

fn make_named(r Rich) &Named {
	named := as_named(r)
	return &named
}

fn read_named(n &Named) string {
	return n.name
}

fn main() {
	rich := Rich(User{
		name: "Ada"
	})
	named := make_named(rich)
	println(read_named(named))
	println(named.name)
}
', 'Ada\nAda'},
	]
}

fn test_result_c_payload_does_not_use_colliding_interface() {
	v_bin := build_v_review_transform()
	out := run_good_project(v_bin, 'result_c_payload_interface_collision', {
		'v.mod':     "Module { name: 'result_c_payload_interface_collision' }\n"
		'native.h':  'typedef struct { int value; } Value;\n'
		'pkg/pkg.v': 'module pkg

pub interface Value {
	number() int
}

pub fn read(value Value) int {
	return value.number()
}
'
		'main.v':    'module main

#insert "native.h"

import pkg

@[typedef]
struct C.Value {
	value int
}

struct Box {
	n int
}

fn (box Box) number() int {
	return box.n
}

fn load() !C.Value {
	return C.Value{
		value: 41
	}
}

fn main() {
	native := load() or { panic(err) }
	println(native.value)
	println(pkg.read(Box{
		n: 43
	}))
}
'
	}, 'main.v')
	assert out == '41\n43'
}

fn test_issue_28180_module_collisions_and_embedded_generic_middleware() {
	v_bin := build_v_review_transform()
	// The reported regression is a compiler failure; keep unrelated runtime
	// deinitialization outside this coverage.
	_ = compile_good_project(v_bin, 'issue_28180_module_collisions', '-nocache', {
		'v.mod':     'Module {
	name: "issue_28180"
}
'
		'main.v':    'module main

import app

fn main() {
	_ = app.new()
	println("ok")
}
'
		'app/app.v': 'module app

import context
import veb

pub struct Context {
	veb.Context
}

@[heap]
pub struct App {
	veb.Middleware[Context]
}

struct Params {
	name ?string
}

fn (mut server App) middleware(mut ctx Context) bool {
	return true
}

pub fn new() &App {
	mut base_ctx := context.background()
	_ = base_ctx.done()
	params := Params{
		name: "item"
	}
	if name := params.name {
		assert name == "item"
	}
	mut server := &App{}
	server.use(handler: server.middleware)
	server.route_use("/admin", handler: server.middleware, after: true)
	return server
}
'
	}, '')
}

fn test_building_v_match_branch_types() {
	v_bin := build_v_review_transform()
	run_good_module_batch_with_flags(v_bin, 'building_v_match_branch_types', '-building-v', [
		TransformFixture{'return_match_map_lookup_guard', 'struct Local {
	typ string
}

struct Parser {
	locals         map[string]Local
	constant_types map[string]string
}

fn (p &Parser) infer(name string) !string {
	return match name {
		"known" {
			if local := p.locals[name] {
				local.typ
			} else if typ := p.constant_types[name] {
				typ
			} else {
				"missing"
			}
		}
		else {
			"other"
		}
	}
}

fn main() {
	local_parser := Parser{
		locals: {
			"known": Local{
				typ: "local"
			}
		}
	}
	constant_parser := Parser{
		constant_types: {
			"known": "constant"
		}
	}
	println(local_parser.infer("known") or { panic(err) })
	println(constant_parser.infer("known") or { panic(err) })
}
', 'local\nconstant'},
		TransformFixture{'nested_match_smartcast_nearest_variant', 'struct Assoc {
	exprs []Expr
}

struct Empty {}
struct Other {}

type Expr = Assoc | Empty
type Node = Expr | Other

fn child_count(node Node) int {
	if node is Expr {
		match node {
			Assoc {
				assoc := node
				return assoc.exprs.len
			}
			Empty {
				return 0
			}
		}
	}
	return 0
}

fn main() {
	println(child_count(Expr(Assoc{
		exprs: [Expr(Empty{})]
	})))
}
', '1'},
	])
}

fn test_c_pointer_zero_argument_stays_null() {
	v_bin := build_v_review_transform()
	generated := gen_c_from_source(v_bin, 'c_pointer_zero_argument', 'fn C.wait(&int) int

fn call_wait() int {
	return C.wait(0)
}

fn main() {
	_ = call_wait()
}
')
	// The literal stays a null pointer, cast to the C ABI `int*` of the `&int` parameter.
	assert generated.contains('return wait((int*)(0));'), generated
	assert !generated.contains('wait(&0)'), generated
}

fn test_system_libc_mode_preserves_ptrace_header() {
	v_bin := build_v_review_transform()
	generated := gen_c_from_source(v_bin, 'system_libc_ptrace_header', '#include <math.h>
#include <sys/ptrace.h>

fn main() {}
')
	assert generated.contains('#include <sys/ptrace.h>'), generated
}

const import_and_closure_fixtures = &TransformRuntimeFixtures{}

fn run_import_and_closure_cases(cases []TransformFixture) {
	mut fixtures := import_and_closure_fixtures
	if fixtures.bin == '' {
		mut all := imported_name_and_alias_cases()
		all << closure_import_and_receiver_cases()
		all << natural_closure_import_case
		mut files := imported_name_and_alias_files()
		add_closure_import_files(mut files)
		fixtures.bin = compile_good_main_fixture_project(build_v_review_transform(),
			'imported_names_and_module_aliases', all, mut files)
	}
	run_module_cases(fixtures.bin, cases)
}

fn imported_name_and_alias_files() map[string]string {
	return {
		'v.mod':              "Module { name: 'imported_names_and_module_aliases' }
"
		'loops/loops.v':      'module loops

pub fn values() string {
	values := [u16(15), 16]!
	mut parts := []string{}
	for v in values {
		parts << v.hex()
	}
	return parts.join(",")
}
'
		'deep/other/other.v': 'module other

pub fn twice[T](value T) T {
	return value * 2
}
'
		'deep/lib/lib.v':     'module lib

pub fn id[T](value T) T {
	return value + 1
}
'
		'items/item.v':       'module items

@[heap]
pub struct Item {
pub:
	value int
}
'
		'foo/foo.v':          "module foo

pub fn panic() string {
	return 'module panic'
}
"
		'canonical/module.v': 'module canonical

pub fn answer() int {
	return 42
}
'
		'legacy/alias.v':     "@[alias: '@VMODROOT/canonical'] module legacy
"
	}
}

fn test_imported_names_and_module_aliases() {
	run_import_and_closure_cases(imported_name_and_alias_cases())
}

fn imported_name_and_alias_cases() []TransformFixture {
	return [
		TransformFixture{'for_in_binding_shadows_module_const', "import loops

const v = 'global'

fn main() {
	println(loops.values())
}
", 'f,10'},
		// Taking a generic function value still needs specialization.
		TransformFixture{'qualified_generic_function_value_only', 'module main

import deep.lib
import deep.other as o

fn main() {
	callback := lib.id[int]
	aliased := o.twice[i64]
	println(callback(41))
	println(aliased(21))
}
', '42\n42'},
		TransformFixture{'heap_attr_imported_pointer_channel', 'module main

import items

fn main() {
	ch := chan &items.Item{cap: 1}
	ch <- &items.Item{
		value: 42
	}
	item := <-ch
	println(int_str(item.value))
}
', '42'},
		TransformFixture{'module_qualified_panic_symbol', 'module main

import foo

fn main() {
	println(foo.panic())
}
', 'module panic'},
		TransformFixture{'moved_module_alias_identity', 'module main

import legacy

fn main() {
	println(int_str(legacy.answer()))
}
', '42'},
	]
}

fn gen_c_from_source(v_bin string, name string, src string) string {
	return gen_c_from_source_with_flags(v_bin, name, '', src)
}

fn gen_c_from_source_with_flags(v_bin string, name string, flags string, src string) string {
	src_path := os.join_path(review_transform_fixture_dir, 'v_${name}.v')
	os.write_file(src_path, src) or { panic(err) }
	c_path := os.join_path(review_transform_fixture_dir, 'v_${name}.c')
	os.rm(c_path) or {}
	compile := os.exec([v_bin, ...(os.split_args(flags) or { panic(err) }), src_path, '-b', 'c',
		'-o', c_path])
	assert compile.exit_code == 0, '${name}: ${compile.output}'
	assert os.exists(c_path)
	return os.read_file(c_path) or { panic(err) }
}

fn c_fn_body(c_source string, signature string) string {
	// These fixtures target the host. Windows uses the wide console entry point.
	host_signature := if os.user_os() == 'windows' && signature.starts_with('int main(') {
		signature.replace('int main(', 'int wmain(').replace('char** argv', 'wchar_t** argv')
	} else {
		signature
	}
	start := c_source.index(host_signature) or { return '' }
	open_rel := c_source[start..].index('{') or { return '' }
	body_start := start + open_rel
	mut depth := 0
	for i in body_start .. c_source.len {
		if c_source[i] == `{` {
			depth++
		} else if c_source[i] == `}` {
			depth--
			if depth == 0 {
				return c_source[start..i + 1]
			}
		}
	}
	return c_source[start..]
}

fn write_project_file(root string, rel string, src string) {
	path := os.join_path(root, rel)
	os.mkdir_all(os.dir(path)) or { panic(err) }
	os.write_file(path, src) or { panic(err) }
}

fn run_good_project(v_bin string, name string, files map[string]string, input string) string {
	return run_good_project_with_flags(v_bin, name, '', files, input)
}

fn run_good_project_with_flags(v_bin string, name string, flags string, files map[string]string, input string) string {
	good_bin := compile_good_project(v_bin, name, flags, files, input)
	run := os.exec([good_bin])
	assert run.exit_code == 0, '${name}: run failed\n${run.output}'
	return run.output.trim_space()
}

fn compile_good_project(v_bin string, name string, flags string, files map[string]string, input string) string {
	root := os.join_path(review_transform_fixture_dir, 'v_${name}_project')
	if os.exists(root) {
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(root) or { panic(err) }
	for rel, src in files {
		write_project_file(root, rel, src)
	}
	input_path := if input.len == 0 { root } else { os.join_path(root, input) }
	good_bin := os.join_path(review_transform_fixture_dir, 'v_${name}')
	compile := os.exec([v_bin, ...(os.split_args(flags) or { panic(err) }), input_path, '-b', 'c',
		'-o', good_bin])
	assert compile.exit_code == 0, '${name}: compile failed\n${compile.output}'
	assert !compile.output.contains('C compilation failed'), '${name}: C compilation failed\n${compile.output}'
	assert !compile.output.contains('gen_node: unsupported node kind'), '${name}: unsupported node reached C generation\n${compile.output}'

	return good_bin
}

fn run_good_main_fixture_project(v_bin string, name string, cases []TransformFixture, mut files map[string]string) {
	good_bin := compile_good_main_fixture_project(v_bin, name, cases, mut files)
	run_module_cases(good_bin, cases)
}

fn compile_good_main_fixture_project(v_bin string, name string, cases []TransformFixture, mut files map[string]string) string {
	// Keep each caller in its own main-module file so its imports stay file-local.
	mut calls := []string{cap: cases.len}
	for case in cases {
		calls << "\t\t'${case.name}' { ${case.name}() }"
		files['${case.name}.v'] = case.source.replace_once('fn main() {', 'fn ${case.name}() {')
	}
	files['main.v'] = "module main\n\nfn main() {\n\tmatch arguments()[1] {\n${calls.join('\n')}\n\t\telse { panic('unknown fixture') }\n\t}\n}\n"
	return compile_good_project(v_bin, name, '', files, '')
}

fn run_good_module_batch(v_bin string, name string, cases []TransformFixture) {
	run_good_module_batch_with_flags(v_bin, name, '', cases)
}

fn run_good_module_batch_with_flags(v_bin string, name string, flags string, cases []TransformFixture) string {
	mut files := module_fixture_files(cases)
	return run_good_module_fixture_project(v_bin, name, flags, cases, mut files)
}

fn module_fixture_files(cases []TransformFixture) map[string]string {
	mut files := map[string]string{}
	for i, case in cases {
		module_name := 'fixture_${i}'
		source := 'module ${module_name}\n\n' + case.source
		files['${module_name}/${case.name}.v'] = source.replace_once('\nfn main()', '\npub fn exercise()')
	}
	return files
}

fn run_good_module_fixture_project(v_bin string, name string, flags string, cases []TransformFixture, mut files map[string]string) string {
	good_bin := compile_good_module_fixture_project(v_bin, name, flags, cases, mut files)
	run_module_cases(good_bin, cases)
	return good_bin
}

fn compile_good_module_fixture_project(v_bin string, name string, flags string, cases []TransformFixture, mut files map[string]string) string {
	mut imports := []string{cap: cases.len}
	mut calls := []string{cap: cases.len}
	for i, case in cases {
		module_name := 'fixture_${i}'
		imports << 'import ${module_name}'
		calls << "\t\t'${case.name}' { ${module_name}.exercise() }"
	}
	files['main.v'] = "module main\n\n${imports.join('\n')}\n\nfn main() {\n\tmatch arguments()[1] {\n${calls.join('\n')}\n\t\telse { panic('unknown fixture') }\n\t}\n}\n"
	return compile_good_project(v_bin, name, flags, files, '')
}

fn run_module_cases(good_bin string, cases []TransformFixture) {
	for case in cases {
		out := run_good_binary(good_bin, case.name, case.name)
		assert out == case.expected, '${case.name}: expected `${case.expected}`, got `${out}`'
	}
}

fn run_array_map_ownership_batch(name string, cases []TransformFixture) {
	v_bin := build_v_review_transform_ownership()
	good_bin := run_good_module_batch_with_flags(v_bin, name, '-ownership', cases)
	c_source := os.read_file(good_bin + '.c') or { panic(err) }
	for i, case in cases {
		body := c_fn_body(c_source, 'void fixture_${i}__exercise(void) {')
		assert body.len > 0, '${case.name}: exercise body missing from generated C'
		compact := body.replace(' ', '').replace('\t', '').replace('\n', '')
		assert !compact.contains('array__free(&(__map_source_'), '${case.name}: ${body}'
	}
}

fn assert_array_map_source_lifetimes(c_source string, offset int, drop_cases []TransformFixture, retained_cases []TransformFixture) {
	for i, case in [...drop_cases, ...retained_cases] {
		body := c_fn_body(c_source, 'void fixture_${offset + i}__exercise(void) {')
		assert body.contains('__map_source_'), '${case.name}: map source missing from generated C'
		compact := body.replace(' ', '').replace('\t', '').replace('\n', '')
		source_drop_pos := compact.index('array__free(&(__map_source_') or { -1 }
		if i < drop_cases.len {
			result_move_pos := compact.index('Arrayselected=') or { -1 }
			assert source_drop_pos >= 0 && source_drop_pos < result_move_pos, '${case.name}: ${body}'
		} else {
			assert source_drop_pos == -1, '${case.name}: ${body}'
		}
	}
}

struct ArrayMapEscapeCase {
	name         string
	files        map[string]string
	expected     string
	map_function string
}

struct ArrayMapEscapeProject {
mut:
	bin        string
	fixtures   []TransformFixture
	call_count int
	escapes    []ArrayMapEscapeCase
}

const array_map_escape_project = &ArrayMapEscapeProject{}

fn build_array_map_escape_project() &ArrayMapEscapeProject {
	mut project := array_map_escape_project
	if project.bin != '' {
		return project
	}
	project.fixtures = array_map_call_and_return_cases()
	project.call_count = project.fixtures.len
	mut files := array_map_call_and_return_files(project.fixtures)
	project.escapes = array_map_escape_cases()
	for case in project.escapes {
		module_name := 'fixture_${project.fixtures.len}'
		api_module := '${module_name}_api'
		entry := case.files['main.v']
			.replace_once('module main\n', 'module ${module_name}\n')
			.replace_once('\nimport api\n', '\nimport ${api_module} as api\n')
		files['${module_name}/${case.name}.v'] = entry.replace_once('\nfn main()', '\npub fn exercise()')
		for file, body in case.files {
			if file != 'main.v' {
				files['${api_module}/${file}'] = body.replace_once('module api\n', 'module ${api_module}\n')
			}
		}
		project.fixtures << TransformFixture{case.name, entry, case.expected}
	}
	project.bin = compile_good_module_fixture_project(build_v_review_transform_ownership(),
		'array_map_escape_sinks', '-ownership', project.fixtures, mut files)
	return project
}

fn gen_c_from_main_fixtures(v_bin string, name string, sources map[string]string, mut files map[string]string) string {
	mut calls := []string{cap: sources.len}
	for case, source in sources {
		files['${case}.v'] = source.replace_once('fn main() {', 'fn ${case}() {')
		calls << '\t${case}()'
	}
	files['main.v'] = 'module main\n\nfn main() {\n${calls.join('\n')}\n}\n'
	return gen_c_from_project(v_bin, name, files, '')
}

fn gen_c_from_project(v_bin string, name string, files map[string]string, input string) string {
	return gen_c_from_project_with_flags(v_bin, name, '', files, input)
}

fn gen_c_from_project_with_flags(v_bin string, name string, flags string, files map[string]string, input string) string {
	root := os.join_path(review_transform_fixture_dir, 'v_${name}_project')
	if os.exists(root) {
		os.rmdir_all(root) or { panic(err) }
	}
	os.mkdir_all(root) or { panic(err) }
	for rel, src in files {
		write_project_file(root, rel, src)
	}
	input_path := if input.len == 0 { root } else { os.join_path(root, input) }
	c_path := os.join_path(review_transform_fixture_dir, 'v_${name}.c')
	os.rm(c_path) or {}
	compile := os.exec([v_bin, ...(os.split_args(flags) or { panic(err) }), input_path, '-b', 'c',
		'-o', c_path])
	assert compile.exit_code == 0, '${name}: C generation failed\n${compile.output}'
	return os.read_file(c_path) or { panic(err) }
}

fn callback_captures_types_and_comparators_fixtures() []TransformFixture {
	return [
		TransformFixture{'lifted_literal_mut_param_interpolation', 'struct Counter {\n\tvalue int\n}\n\nfn main() {\n\tmut counter := Counter{\n\t\tvalue: 7\n\t}\n\tf := fn (mut value Counter) {\n\t\tprintln("\${value.value}")\n\t}\n\tf(mut counter)\n}\n', '7'},
		TransformFixture{'fn_literal_mut_param_interp', "struct Counter {\n\tvalue int\n}\n\nfn show(mut counter Counter) {\n\t_ := fn () {}\n\tprintln('\${counter.value}')\n}\n\nfn main() {\n\tmut counter := Counter{\n\t\tvalue: 42\n\t}\n\tshow(mut counter)\n}\n", '42'},
		// A `[mut p]` capture whose original type is already a pointer (`&S`) must stay a
		// genuine `&S` local: its rvalue uses must not be over-dereferenced, so a call that
		// expects the pointer still receives it (regression for gating the pointer-value
		// rvalue/lvalue flags on `capture_by_ref` instead of every `capture_mut`).
		TransformFixture{'mut_pointer_capture', 'struct S {\n\tn int\n}\n\nfn takes_ptr(p &S) int {\n\treturn p.n\n}\n\nfn call(cb fn ()) {\n\tcb()\n}\n\nfn main() {\n\tmut p := &S{\n\t\tn: 5\n\t}\n\tcall(fn [mut p] () {\n\t\tprintln(int_str(takes_ptr(p)))\n\t})\n}\n', '5'},
		// `[mut value]` gives each closure its own copy: 52 + 141 + 41.
		TransformFixture{'nested_capture_of_mut_capture', 'fn main() {
	mut value := 41
	outer := fn [mut value] () int {
		inner := fn [mut value] () int {
			value += 10
			return value + 1
		}
		first := inner()
		snapshot := fn [value] () int {
			return value + 100
		}
		return first + snapshot() + value
	}
	println(int_str(outer()))
	println(int_str(value))
}
', '234\n41'},
		// A `[mut s]` value capture used as a call argument nested inside a selector base
		// (`wrap(s).s.n`) must still be lowered to its value; the selector-base deref
		// suppression applies only to the direct receiver ident, not to nested expressions.
		TransformFixture{'mut_capture_selector_base', 'struct S {\n\tn int\n}\n\nstruct Box {\n\ts S\n}\n\nfn wrap(s S) Box {\n\treturn Box{\n\t\ts: s\n\t}\n}\n\nfn call(cb fn ()) {\n\tcb()\n}\n\nfn main() {\n\tmut s := S{\n\t\tn: 7\n\t}\n\tcall(fn [mut s] () {\n\t\tprintln(int_str(wrap(s).s.n))\n\t})\n}\n', '7'},
		// A `[mut s]` value capture is a `&S` local; a parenthesized direct receiver
		// (`(s).n`) is still the direct selector receiver and must keep the suppression so
		// the selector emits arrow access. Otherwise the inner `s` is auto-dereferenced to
		// `*s` while the selector still emits `->`, producing an invalid `(*s)->n`.
		TransformFixture{'mut_capture_paren_selector_base', 'struct S {\n\tn int\n}\n\nfn call(cb fn ()) {\n\tcb()\n}\n\nfn main() {\n\tmut s := S{\n\t\tn: 7\n\t}\n\tcall(fn [mut s] () {\n\t\tprintln(int_str((s).n))\n\t})\n}\n', '7'},
		TransformFixture{'recursive_closure_assignment', 'fn main() {
	one := 1
	mut factorial := fn (n int) int {
		return 1
	}
	factorial = fn [one, factorial] (n int) int {
		if n <= 1 {
			return one
		}
		return n * factorial(n - 1)
	}
	println(int_str(factorial(5)))
}
', '120'},
		TransformFixture{'array_filter_map_capturing_callback_state', 'fn main() {
	mut filter_calls := 0
	filtered := [1, 2, 3].filter(fn [mut filter_calls] (value int) bool {
		filter_calls++
		return filter_calls > 1
	})
	mut map_calls := 0
	mapped := [10, 20, 30].map(fn [mut map_calls] (value int) int {
		map_calls++
		return value + map_calls
	})
	println(filtered)
	println(mapped)
}
', '[2, 3]\n[11, 22, 33]'},
		TransformFixture{'returned_mut_fixed_array_capture', 'fn make_counter() fn () int {
	mut values := [1, 20]!
	return fn [mut values] () int {
		values[0]++
		return values[0] + values[1]
	}
}

fn overwrite_stack() {
	mut values := [512]int{}
	for i in 0 .. values.len {
		values[i] = i
	}
}

fn main() {
	callback := make_counter()
	for _ in 0 .. 100 {
		overwrite_stack()
	}
	println(int_str(callback()))
	println(int_str(callback()))
}
', '22\n23'},
		TransformFixture{'void_installer_mut_fixed_array_capture', 'struct Holder {
mut:
	callback fn () int
}

fn install(mut holder Holder) {
	mut values := [1, 20]!
	holder.callback = fn [mut values] () int {
		values[0]++
		return values[0] + values[1]
	}
}

fn overwrite_stack() {
	mut values := [512]int{}
	for i in 0 .. values.len {
		values[i] = i
	}
}

fn main() {
	mut holder := Holder{
		callback: fn () int {
			return 0
		}
	}
	install(mut holder)
	for _ in 0 .. 100 {
		overwrite_stack()
	}
	println(int_str(holder.callback()))
	println(int_str(holder.callback()))
}
', '22\n23'},
		TransformFixture{'array_map_fn_value_return_type', "fn main() {\n\ti_to_str := fn (i int) string {\n\t\treturn int_str(i)\n\t}\n\ta := [1, 2, 3].map(i_to_str)\n\tassert a == ['1', '2', '3']\n\tprintln(a[0] + a[1] + a[2])\n}\n", '123'},
		TransformFixture{'capturing_callback_variable_parameters', 'fn report(callback fn (int, string)) {
	callback(42, "ready")
}

fn main() {
	prefix := "progress"
	callback := fn [prefix] (percent int, stage string) {
		println("\${prefix}:\${percent}:\${stage}")
	}
	report(callback)
}
', 'progress:42:ready'},
		TransformFixture{'fixed_array_branch_callbacks', 'fn main() {
	values := [1, 2, 3, 4]!
	filtered := values.filter(if it % 2 == 0 { true } else { false })
	mapped := values.map(match it % 2 {
		0 { it * 10 }
		else { it + 1 }
	})
	assert filtered == [2, 4]
	assert mapped == [2, 20, 4, 40]
	println(int_str(filtered.len + mapped[3]))
}
', '42'},
		TransformFixture{'generic_function_type_argument', "fn identity[T](value T) T {
	return value
}

fn accepts(value int, label string) bool {
	return value == label.len
}

fn main() {
	callback := identity(accepts)
	println(callback(3, 'abc'))
}
", 'true'},
		TransformFixture{'returned_mut_callback_parameter', 'struct Item {
mut:
	value int
}

fn change(mut item Item) {
	item.value = 7
}

fn get_callback() fn (mut Item) {
	return change
}

fn main() {
	mut item := Item{}
	callback := get_callback()
	callback(mut item)
	println(int_str(item.value))
}
', '7'},
		TransformFixture{'typeof_function_fixed_array_types', 'fn values() [3]int {
	return [1, 2, 3]!
}

fn first_two(input [3]int) [2]int {
	return [input[0], input[1]]!
}

const values_fn_type_name = typeof(values).name
const first_two_fn_type_name = typeof(first_two).name

fn main() {
	values_fn := values
	first_two_fn := first_two
	println(typeof(values_fn).name)
	println(typeof(first_two_fn).name)
	println(values_fn_type_name)
	println(first_two_fn_type_name)
}
', 'fn () [3]int\nfn ([3]int) [2]int\nfn () [3]int\nfn ([3]int) [2]int'},
		TransformFixture{'array_sort_mixed_pointer_depth_comparator', 'struct Thing {
	value int
}

fn main() {
	mut items := [&Thing{value: 3}, &Thing{value: 1}, &Thing{value: 2}]
	compare := fn (a &Thing, b &&Thing) int {
		return a.value - (*b).value
	}
	items.sort_with_compare(compare)
	println(int_str(items[0].value) + "," + int_str(items[1].value) + "," + int_str(items[2].value))
}
', '1,2,3'},
		TransformFixture{'array_sort_pointer_alias_comparator', 'struct Thing {
	value int
}

type ThingRef = &Thing

fn main() {
	mut first := Thing{value: 3}
	mut second := Thing{value: 1}
	mut third := Thing{value: 2}
	mut items := [ThingRef(&first), ThingRef(&second), ThingRef(&third)]
	compare := fn (a ThingRef, b ThingRef) int {
		return a.value - b.value
	}
	items.sort_with_compare(compare)
	println(int_str(items[0].value) + "," + int_str(items[1].value) + "," + int_str(items[2].value))
}
', '1,2,3'},
	]
}

const runtime_type_fixtures = &TransformRuntimeFixtures{}

fn runtime_type_fixture_bin() string {
	mut fixtures := runtime_type_fixtures
	if fixtures.bin == '' {
		// Keep the fixture declarations in main so their type names stay unqualified.
		mut cases := runtime_type_and_value_cases()
		cases << recursive_interface_auto_str
		cases << distinct_sum_auto_str
		mut files := map[string]string{}
		fixtures.bin = compile_good_main_fixture_project(build_v_review_transform(),
			'runtime_type_and_value_semantics', cases, mut files)
	}
	return fixtures.bin
}

fn runtime_type_and_value_cases() []TransformFixture {
	return [
		TransformFixture{'auto_str_distinct_struct_depth', 'struct D {
	value int
}

struct C {
	d D
}

struct B {
	c C
}

struct A {
	b B
}

fn main() {
	value := A{
		b: B{
			c: C{
				d: D{
					value: 42
				}
			}
		}
	}
	println(value)
}
', 'A{
    b: B{
        c: C{
            d: D{
                value: 42
            }
        }
    }
}'},
		TransformFixture{'generic_body_materialized_interface_implementer', 'interface Any {
	str() string
}

struct Box[T] {
	value T
}

fn main() {
	boxed := Any(Box[int]{
		value: 7
	})
	println(boxed.type_name() + ":" + boxed.str())
}
', 'Box[int]:Box[int]{\n    value: 7\n}'},
		TransformFixture{'typeof_idx_smartcast', 'struct Foo {}
struct Bar {}

type SmartcastValue = Foo | Bar

fn show(value SmartcastValue) {
	if value is Foo {
		println(typeof(value).name)
		println((typeof(value).idx == typeof[Foo]().idx).str())
	}
	match value {
		Bar {
			println(typeof(value).name)
			println((typeof(value).idx == typeof[Bar]().idx).str())
		}
		else {}
	}
}

fn main() {
	show(Foo{})
	show(Bar{})
}
', 'Foo\ntrue\nBar\ntrue'},
		TransformFixture{'empty_interface_mixed_array_stringification', 'interface Value {}

fn main() {
	values := [Value([1, 2]), Value(["x"])]
	for value in values {
		println(value)
	}
	println(values[0].type_idx() != values[1].type_idx())
}
', "Value([1, 2])\nValue(['x'])\ntrue"},
		TransformFixture{'generic_mut_parameter_typeof', 'struct Item {}

fn mut_parameter_type_name[T](mut value T) string {
	_ = value
	return typeof(value).name
}

fn main() {
	mut item := Item{}
	println(mut_parameter_type_name(mut item))
}
', '&Item'},
		TransformFixture{'struct_str_dereferenced_call_once', 'struct Node {
	value int
}

struct Counter {
mut:
	calls int
}

fn next_node(mut counter Counter) &Node {
	counter.calls++
	return &Node{
		value: counter.calls
	}
}

fn main() {
	mut counter := Counter{}
	println("\${*next_node(mut counter)}")
	println(int_str(counter.calls))
}
', 'Node{\n    value: 1\n}\n1'},
		TransformFixture{'generic_local_function_name_collision', 'import math

struct Log {}

fn type_name[T](_ T) string {
	return typeof(T).name
}

fn main() {
	logs := [Log{}]
	for log in logs {
		println(type_name(log))
	}
	_ = math.log(1.0)
}
', 'Log'},
		TransformFixture{'comptime_main_enum_field_type_group', 'enum State {
	idle
	running
}

struct Job {
	state State
}

fn enum_fields[T]() int {
	mut count := 0
	$for field in T.fields {
		$if field.unaliased_typ is $enum {
			count++
		}
	}
	return count
}

fn main() {
	println(enum_fields[Job]())
}
', '1'},
		TransformFixture{'map_value_lookup_lazy_default', "fn read_present(values map[string]map[string]int) int {\n\treturn values['present'].len\n}\n\nfn set_nested(mut values map[string]map[string]int) {\n\tvalues['created']['answer'] = 42\n}\n\nfn main() {\n\tmut values := {\n\t\t'present': {'answer': 7}\n\t}\n\tfor _ in 0 .. 100 {\n\t\tassert read_present(values) == 1\n\t}\n\tset_nested(mut values)\n\tprintln(int_str(values['created']['answer']))\n}\n", '42'},
		TransformFixture{'explicit_array_deref_equality', 'fn main() {
	values := [1, 2, 3]
	p := &values
	assert *p == values
	assert values == *p
	println("ok")
}
', 'ok'},
	]
}

fn test_runtime_type_and_value_semantics() {
	good_bin := runtime_type_fixture_bin()
	run_module_cases(good_bin, runtime_type_and_value_cases())
	c_source := os.read_file(good_bin + '.c') or { panic(err) }
	deref_body := c_fn_body(c_source, 'void explicit_array_deref_equality(void) {')
	assert deref_body.len > 0, 'missing explicit array dereference fixture'
	assert !deref_body.contains('**p'), deref_body
	read_body := c_fn_body(c_source, 'i64 read_present(map values) {')
	read_check := read_body.index('map__get_check') or { -1 }
	read_default := read_body.index('new_map(') or { -1 }
	assert read_check >= 0, read_body
	assert read_default > read_check, read_body
	assert read_body[read_check..read_default].contains('?'), read_body
	set_body := c_fn_body(c_source, 'void set_nested(map* values) {')
	set_check := set_body.index('map__get_check') or { -1 }
	set_default := set_body.index('new_map(') or { -1 }
	assert set_check >= 0, set_body
	assert set_default > set_check, set_body
	set_guard := set_body[set_check..set_default]
	assert set_guard.contains('?') || set_guard.contains('if (!') || set_guard.contains('== NULL)')
		|| set_guard.contains('== V_NULL)'), set_body
}

const recursive_interface_auto_str = TransformFixture{
	name:   'recursive_interface_auto_str'
	source: "interface Entry {
	name() string
}

struct Leaf {
	value int
}

fn (Leaf) name() string {
	return 'leaf'
}

struct Branch {
	child Entry
}

fn (Branch) name() string {
	return 'branch'
}

fn main() {
	value := Entry(Branch{
		child: Entry(Leaf{
			value: 42
		})
	})
	println(value)
}
"
}

fn test_recursive_interface_auto_str_uses_helper() {
	name := recursive_interface_auto_str.name
	out := run_good_binary(runtime_type_fixture_bin(), name, name)
	assert out.contains('child: Entry(Leaf{'), out
	assert out.contains('value: 42'), out
}

const distinct_sum_auto_str = TransformFixture{
	name:   'auto_str_distinct_sum_depth'
	source: 'struct SumLeaf {
	answer int
}

struct Other {
	text string
}

type SumValue = SumLeaf | Other

struct SumHolder {
	value SumValue
}

struct SumMiddle {
	c SumHolder
}

struct SumRoot {
	b SumMiddle
}

fn main() {
	println(SumRoot{
		b: SumMiddle{
			c: SumHolder{
				value: SumValue(SumLeaf{
					answer: 42
				})
			}
		}
	})
}
'
}

fn test_auto_str_preserves_distinct_sum_beyond_inline_depth() {
	name := distinct_sum_auto_str.name
	out := run_good_binary(runtime_type_fixture_bin(), name, name)
	assert out.contains('answer: 42'), out
	assert !out.contains('SumValue(...)'), out
}

fn test_imported_calls_and_type_resolution() {
	v_bin := build_v_review_transform()
	cases := [
		TransformFixture{'import_aliased_variadic_call', 'module main\n\nimport a.http as other_http\nimport b.http\n\nfn main() {\n\t_ := other_http.total([1, 2])\n\tprintln(int_str(http.total(3, 4, 5)))\n}\n', '3'},
		TransformFixture{'imported_interface_const_method', 'module main\n\nimport errorsource\n\nfn main() {\n\tprintln(int_str(errorsource.sentinel.code()))\n}\n', '37'},
		TransformFixture{'array_field_string_local_type_collision', "module main\n\nimport other\n\nstruct Event {\n\tkind int\n}\n\nstruct App {\n\tevents []Event\n}\n\nfn main() {\n\t_ := other.Event{\n\t\tname: 'imported'\n\t}\n\tapp := App{\n\t\tevents: [Event{\n\t\t\tkind: 7\n\t\t}]\n\t}\n\tprintln(app.events)\n}\n", '[Event{\n    kind: 7\n}]'},
		TransformFixture{'imported_generic_alias_decl_module', 'module main

import a

struct Inner[T] {
	wrong T
}

fn read(box a.Box[int]) int {
	return box.value
}

fn main() {
	println(int_str(read(a.make())))
}
', '7'},
		TransformFixture{'generic_specialization_module_collision', 'module main\n\nimport a\nimport b\n\nfn main() {\n\tprintln(int_str(a.id[int](1)))\n\tprintln(int_str(b.id[int](2)))\n}\n', '1\n12'},
		TransformFixture{'generic_function_value_module_collision', 'module main\n\nimport a\n\nfn pick[T](value T) T {\n\treturn value + 100\n}\n\nfn main() {\n\timported := a.make_picker()\n\tlocal := pick[int]\n\tprintln(int_str(imported(1)))\n\tprintln(int_str(local(1)))\n}\n', '2\n101'},
		TransformFixture{'selector_generic_function_value', 'module main\n\nimport worker\n\nfn identity[T](value T) T {\n\treturn value + 100\n}\n\nfn main() {\n\tcallback := worker.identity[int]\n\tlocal := identity[int]\n\tprintln(int_str(callback(42)))\n\tprintln(int_str(local(1)))\n}\n', '42\n101'},
		TransformFixture{'selective_import_generic_function_value', 'module main\n\nimport lib { id }\n\nfn main() {\n\tcallback := id[int]\n\tprintln(int_str(callback(41)))\n}\n', '42'},
		TransformFixture{'optional_if_guard_local_type_collision', "module main\n\nimport other\n\nstruct Server {\n\tid int\n}\n\nfn find_server() ?Server {\n\treturn Server{\n\t\tid: 9\n\t}\n}\n\nfn main() {\n\t_ := other.Server{\n\t\tname: 'imported'\n\t}\n\tif server := find_server() {\n\t\tprintln(int_str(server.id))\n\t}\n}\n", '9'},
		TransformFixture{'nested_string_array_alias', "module main\n\nimport syntax\n\nfn main() {\n\tmut h := syntax.Highlighter{}\n\th.load()\n\tprintln(h.multiline['v']['comment'][0][0])\n\tprintln(h.multiline['v']['comment'][0][1])\n}\n", '/*\n*/'},
		TransformFixture{'generic_specialization_aliased_import_paths', "module main\n\nimport a.tast as left\nimport b.tast\n\nfn keep[T](value T) T {\n\treturn value\n}\n\nfn main() {\n\tleft_value := keep(left.Value{\n\t\tn: 41\n\t})\n\tright_value := keep(tast.Value{\n\t\ttext: 'ok'\n\t})\n\tprintln(int_str(left_value.n))\n\tprintln(right_value.text)\n}\n", '41\nok'},
	]
	mut files := {
		'v.mod':                     "Module { name: 'imported_calls_and_type_resolution' }\n"
		'a/http/http.v':             'module http\n\npub fn total(values []int) int {\n\treturn values.len\n}\n'
		'b/http/http.v':             'module http\n\npub fn total(values ...int) int {\n\treturn values.len\n}\n'
		'errorsource/errorsource.v': "module errorsource\n\npub const sentinel = error_with_code('sentinel', 37)\n"
		'other/mod.v':               'module other\n\npub struct Event {\npub:\n\tname string\n}\n'
		'a/types.v':                 'module a

pub struct Inner[T] {
pub:
	value T
}

pub type Box[T] = Inner[T]

pub fn make() Box[int] {
	return Inner[int]{
		value: 7
	}
}
'
		'a/a.v':                     'module a\n\npub fn id[T](value T) T {\n\treturn value\n}\n'
		'b/b.v':                     'module b\n\npub fn id[T](value T) T {\n\treturn value + 10\n}\n'
		'a/picker.v':                'module a\n\nfn pick[T](value T) T {\n\treturn value + 1\n}\n\npub fn make_picker() fn (int) int {\n\treturn pick[int]\n}\n'
		'worker/worker.v':           'module worker\n\npub fn identity[T](value T) T {\n\treturn value\n}\n'
		'lib/lib.v':                 'module lib\n\npub fn id[T](value T) T {\n\treturn value + 1\n}\n'
		'other/other.v':             'module other\n\npub struct Server {\npub:\n\tname string\n}\n'
		'syntax/syntax.v':           "module syntax\n\ntype MapArrayStrings = map[string][][]string\n\npub struct Highlighter {\npub mut:\n\tmultiline map[string]MapArrayStrings\n}\n\npub fn (mut h Highlighter) load() {\n\th.multiline['v'] = {\n\t\t'comment': [['/*', '*/']]\n\t}\n}\n"
		'a/tast/value.v':            'module tast\n\npub struct Value {\npub:\n\tn int\n}\n'
		'b/tast/value.v':            'module tast\n\npub struct Value {\npub:\n\ttext string\n}\n'
	}
	run_good_main_fixture_project(v_bin, 'imported_calls_and_type_resolution', cases, mut files)
}

const array_and_result_fixtures = &TransformRuntimeFixtures{}

fn run_array_and_result_cases(cases []TransformFixture) {
	mut fixtures := array_and_result_fixtures
	if fixtures.bin == '' {
		mut all := array_stringification_and_sum_variant_cases()
		all << result_return_payload_cases()
		mut files := {
			'other/event.v': 'module other\n\npub struct ForeignEvent {\npub:\n\ttouches int\n}\n\npub type Event = ForeignEvent\n'
			'pat/pat.v':     "module pat\n\nfn source() ![]string {\n\treturn ['ok']\n}\n\npub fn from_path() ![]string {\n\treturn source() or {\n\t\treturn error(err.msg())\n\t}\n}\n"
			'kind.v':        'enum Kind {\n\tleft\n\tright\n}\n'
			'm/m.v':         'module m\n\npub struct Match {\npub:\n\tn int\n}\n\npub struct Inner {\npub:\n\tn int\n}\n\npub fn (inner Inner) pair(label string) !(Match, []string) {\n\treturn Match{\n\t\tn: inner.n\n\t}, [label]\n}\n'
		}
		fixtures.bin = compile_good_main_fixture_project(build_v_review_transform(),
			'array_and_result', all, mut files)
	}
	run_module_cases(fixtures.bin, cases)
}

fn test_array_stringification_and_sum_variants() {
	run_array_and_result_cases(array_stringification_and_sum_variant_cases())
}

fn array_stringification_and_sum_variant_cases() []TransformFixture {
	return [
		TransformFixture{'array_str_local_struct_imported_alias_collision', "module main

import other

struct Event {
	kind int
	arg string
}

fn main() {
	_ := other.Event(other.ForeignEvent{
		touches: 3
	})
	events := [Event{
		kind: 7
		arg: 'ok'
	}]
	println(events)
}
", "[Event{\n    kind: 7\n    arg: 'ok'\n}]"},
		TransformFixture{'chained_array_alias_str', "type A = []int

type B = A

fn main() {
	value := B([1, 2])
	println('\${value}')
}
", 'B([1, 2])'},
		TransformFixture{'sum_variant_field_method_name_collision', 'type Value = int | i32

fn (value Value) i32() i32 {
	return 0
}

fn extract[T](value T) i32 {
	$for variant in T.variants {
		if value is variant {
			$if variant.typ is i32 {
				variant_value := value
				return variant_value
			}
		}
	}
	return -1
}

fn main() {
	println(extract[Value](Value(i32(42))))
}
', '42'},
	]
}

const value_and_storage_fixtures = &TransformRuntimeFixtures{}

fn value_and_storage_fixture_bin() string {
	mut fixtures := value_and_storage_fixtures
	if fixtures.bin == '' {
		// Keep the storage cases first so their generated C checks use stable module numbers.
		mut cases := retained_c_storage_and_thread_cases()
		cases << review_value_and_call_cases()
		mut files := module_fixture_files(cases)
		fixtures.bin = compile_good_module_fixture_project(build_v_review_transform(),
			'value_and_storage', '', cases, mut files)
	}
	return fixtures.bin
}

fn test_review_value_and_call_runtime() {
	run_module_cases(value_and_storage_fixture_bin(), review_value_and_call_cases())
}

fn review_value_and_call_cases() []TransformFixture {
	mut cases := [
		TransformFixture{'mut_interface_smartcast_field_assignment', 'interface Base {
mut:
	x int
}

interface Rich {
	Base
mut:
	y int
}

struct Item {
mut:
	x int
	y int
}

fn update(mut base Base) {
	if mut base is Rich {
		base.y = 9
	}
}

fn main() {
	mut base := Base(Item{
		x: 1
		y: 2
	})
	update(mut base)
	if mut base is Rich {
		println(int_str(base.y))
	}
}
', '9'},
		TransformFixture{'escaped_pointer_receiver_addressable_local', 'struct Foo {
mut:
	value int
}

fn (foo &Foo) read() int {
	return foo.value
}

fn make(value int) fn () int {
	foo := Foo{
		value: value
	}
	return unsafe { foo.read }
}

fn make_via_pointer_alias(value int) fn () int {
	foo := Foo{
		value: value
	}
	p := &foo
	cb := unsafe { p.read }
	return cb
}

fn make_from_pointer(foo &Foo) fn () int {
	return unsafe { foo.read }
}

fn overwrite_stack() {
	mut values := [512]int{}
	for i in 0 .. values.len {
		values[i] = i
	}
}

fn main() {
	first := make(11)
	second := make(22)
	aliased := make_via_pointer_alias(55)
	mut durable := &Foo{
		value: 33
	}
	third := make_from_pointer(durable)
	durable.value = 44
	for _ in 0 .. 100 {
		overwrite_stack()
	}
	println(int_str(first()))
	println(int_str(second()))
	println(int_str(third()))
	println(int_str(aliased()))
}
', '11\n22\n44\n55'},
		TransformFixture{'mut_fixed_array_capture_shared_storage', 'fn main() {
	mut values := [2]int{}
	update := fn [mut values] () int {
		values[0]++
		return values[0]
	}
	assert update() == 1
	assert values[0] == 1
	values[0] = 41
	assert update() == 42
	assert values[0] == 42
	println("ok")
}
', 'ok'},
		TransformFixture{'smartcast_sum_direct_array_literal', 'type Value = int | string

fn first(values []Value) Value {
	return values[0]
}

fn roundtrip(value Value) Value {
	return match value {
		int { first([value]) }
		string { first([value]) }
	}
}

fn main() {
	println(roundtrip(Value(42)))
	println(roundtrip(Value("ok")))
}
', "Value(42)\nValue('ok')"},
		TransformFixture{'empty_interface_raw_container_type_idx', 'interface Value {}

fn box[T](value T) Value {
	return value
}

fn main() {
	array_value := box([1, 2])
	map_value := box({
		"a": 3
	})
	int_value := Value(1)
	println(array_value.type_idx() != 0)
	println(map_value.type_idx() != 0)
	println(array_value.type_idx() != map_value.type_idx())
	println(array_value.type_idx() != int_value.type_idx())
}
', 'true\ntrue\ntrue\ntrue'},
		TransformFixture{'array_branch_selected_function_values', 'fn is_even(value int) bool {
	return value % 2 == 0
}

fn is_odd(value int) bool {
	return value % 2 != 0
}

fn double(value int) int {
	return value * 2
}

fn increment(value int) int {
	return value + 1
}

fn main() {
	use_even := true
	filtered := [1, 2, 3, 4].filter(if use_even { is_even } else { is_odd })
	mode := 1
	mapped := [1, 2, 3].map(match mode {
		1 { double }
		else { increment }
	})
	assert filtered == [2, 4]
	assert mapped == [2, 4, 6]
	println(int_str(filtered.len + mapped[2]))
}
', '8'},
		TransformFixture{'array_sort_pointer_value_comparator_expression_shapes', 'struct Thing {
	value int
}

fn compare_thing_values(a &Thing, b &Thing) int {
	return a.value - b.value
}

fn get_thing_comparator() fn (&Thing, &Thing) int {
	return compare_thing_values
}

struct ThingComparators {
	compare fn (&Thing, &Thing) int
}

type ThingCompare = fn (&Thing, &Thing) int

fn sorted_values(items []&Thing) string {
	return items.map(it.value.str()).join(",")
}

fn main() {
	mut local_items := [&Thing{value: 3}, &Thing{value: 1}, &Thing{value: 2}]
	local_compare := compare_thing_values
	local_items.sort_with_compare(local_compare)
	println(sorted_values(local_items))

	mut call_items := [&Thing{value: 3}, &Thing{value: 1}, &Thing{value: 2}]
	call_items.sort_with_compare(get_thing_comparator())
	println(sorted_values(call_items))

	mut selector_items := [&Thing{value: 3}, &Thing{value: 1}, &Thing{value: 2}]
	comparators := ThingComparators{
		compare: compare_thing_values
	}
	selector_items.sort_with_compare(comparators.compare)
	println(sorted_values(selector_items))

	mut alias_items := [&Thing{value: 3}, &Thing{value: 1}, &Thing{value: 2}]
	alias_compare := ThingCompare(compare_thing_values)
	alias_items.sort_with_compare(alias_compare)
	println(sorted_values(alias_items))
}
', '1,2,3\n1,2,3\n1,2,3\n1,2,3'},
		TransformFixture{'generic_method_none_argument', 'struct Item {
	value string
}

struct Mapper {}

fn (mapper Mapper) is_none[T](value ?T) bool {
	return value == none
}

fn forward_none[T]() bool {
	mapper := Mapper{}
	return mapper.is_none[T](none)
}

fn main() {
	println(forward_none[Item]())
}
', 'true'},
	]
	cases << review_interface_storage_fixtures()
	cases << review_closure_result_fixtures()
	cases << review_clone_method_fixtures()
	return cases
}

fn test_import_and_shared_array_codegen() {
	v_bin := build_v_review_transform()
	mut files := {
		'codec/codec.v':   'module codec\n\npub struct Decoder {}\n\npub fn decode[T]() T {\n\tmut result := T{}\n\tdecoder := Decoder{}\n\tdecoder.decode_value(mut result)\n\treturn result\n}\n\nfn (decoder Decoder) decode_value[T](mut value T) {\n\t_ = decoder\n\t_ = value\n}\n'
		'other/other.v':   'module other\n\npub struct Item {\npub:\n\tname string\n}\n'
		'widget/widget.v': 'module widget\n\npub type Callback = fn (int)\n\npub struct Config {\npub:\n\tcallback Callback = unsafe { Callback(0) }\n}\n'
	}
	c_source := gen_c_from_main_fixtures(v_bin, 'import_and_shared_array_codegen', {
		'nested_generic_main_type_collision':         'module main\n\nimport codec\nimport other\n\nstruct Item {\n\tvalue int\n}\n\nfn main() {\n\t_ := other.Item{}\n\titem := codec.decode[Item]()\n\tprintln(int_str(item.value))\n}\n'
		'optional_append_to_shared_array_autolock_c': 'fn next_value() ?int {
	return 7
}

fn main() {
	shared values := []int{}
	values << next_value() or { return }
}
'
		'imported_struct_default_fn_alias':           'module main\n\nimport widget\n\nfn main() {\n\tconfig := widget.Config{}\n\tprintln(config.callback == unsafe { nil })\n}\n'
	}, mut files)
	check_nested_generic_main_type_collision(c_source)
	check_optional_append_to_shared_array_autolock_c(c_source)
	check_imported_struct_default_fn_alias(c_source)
}

fn check_nested_generic_main_type_collision(c_source string) {
	assert c_source.contains('codec__Decoder_Item__decode_value'), c_source
	assert !c_source.contains('codec__Decoder_other__Item__decode_value'), c_source
}

fn test_building_v_function_values_keep_plain_and_module_helpers() {
	v_bin := build_v_review_transform()
	out := run_good_project_with_flags(v_bin, 'building_v_function_value_reachability', '-building-v', {
		'v.mod':           "Module { name: 'building_v_function_value_reachability' }\n"
		'worker/worker.v': 'module worker\n\nfn local_helper() int {\n\treturn 19\n}\n\nfn apply(callback fn () int) int {\n\treturn callback()\n}\n\npub fn local_value() int {\n\treturn apply(local_helper)\n}\n\npub fn selected_helper() int {\n\treturn 23\n}\n'
		'main.v':          'module main\n\nimport worker\n\nfn apply(callback fn () int) int {\n\treturn callback()\n}\n\nfn main() {\n\tprintln(worker.local_value() + apply(worker.selected_helper))\n}\n'
	}, 'main.v')
	assert out == '42'
}

fn test_fixed_array_alias_is_not_requalified_in_importing_module() {
	v_bin := build_v_review_transform()
	generated := gen_c_from_source(v_bin, 'fixed_array_alias_import_context', 'import gg\nimport sokol.gfx\n\nfn main() {\n\t_ := gg.Color{}\n\t_ := gfx.ImageData{}\n}\n')
	assert generated.contains('Array_fixed_struct_sg_range_16'), generated
	assert !generated.contains('Array_fixed_gg__Range_16'), generated
}

fn test_nested_inferred_fixed_array_literal_parses() {
	v_bin := build_v_review_transform()
	run_bad(v_bin, 'ragged_nested_inferred_fixed_array_literal', 'fn main() {\n\t_ := [..][..]int[[1], [2, 3]]\n}\n', 'inferred fixed-array literal rows must have the same size')
}

fn shared_lock_aliases_and_pointer_lifetimes_fixtures() []TransformFixture {
	return [
		TransformFixture{'shared_field_without_sync_import', 'struct S {\nmut:\n\ta shared int\n}\n\nfn main() {\n\tmut s := S{}\n\tlock s.a {\n\t\ts.a = 7\n\t\tprintln(int_str(s.a))\n\t}\n}\n', '7'},
		TransformFixture{'direct_shared_lock_mut_receiver_and_append', 'struct State {
mut:
	values shared []string
	count int
}

fn (mut state State) touch() {
	state.count++
}

fn main() {
	mut state := State{}
	lock state.values {
		state.touch()
		if true {
			state.values << "ok"
		}
	}
	mut len := 0
	rlock state.values {
		len = state.values.len
	}
	println(int_str(state.count))
	println(int_str(len))
}
', '1\n1'},
		TransformFixture{'nested_shared_field_lock', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nfn main() {\n\tmut coordinator := Coordinator{}\n\tlock coordinator.state {\n\t\tcoordinator.state.value = 7\n\t}\n\tmut value := 0\n\trlock coordinator.state {\n\t\tvalue = coordinator.state.value\n\t}\n\tprintln(int_str(value))\n}\n', '7'},
		TransformFixture{'nested_shared_field_lock_distinct_literal_index', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut items := [&first, &second]\n\tlock items[0].state {\n\t\titems[1] = &first\n\t\titems[0].state.value = 7\n\t\tprintln(int_str(items[0].state.value))\n\t}\n}\n', '7'},
		TransformFixture{'nested_shared_field_lock_distinct_explicit_capture_pointer', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tcallback := fn [mut holder, mut unrelated, replacement] () {\n\t\tlock holder.current.state {\n\t\t\tunrelated.current = &replacement\n\t\t\tholder.current.state.value = 31\n\t\t\tprintln(int_str(holder.current.state.value))\n\t\t}\n\t}\n\tcallback()\n}\n', '31'},
		TransformFixture{'nested_shared_field_lock_distinct_indirect_pointer_write', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut slot := &unrelated\n\tlock holder.current.state {\n\t\tunsafe {\n\t\t\t*slot = &Holder{\n\t\t\t\tcurrent: &replacement\n\t\t\t}\n\t\t}\n\t\tholder.current.state.value = 23\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n', '23'},
		TransformFixture{
			name:     'nested_shared_field_lock_rebound_pointer_alias'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\talias = unrelated\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n'
			expected: '7'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_distinct_address_alias'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := &unrelated\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 11\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n'
			expected: '11'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_rebound_call_alias'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn passthrough(holder &Holder) &Holder {\n\treturn holder\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := passthrough(holder)\n\talias = unrelated\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 12\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n'
			expected: '12'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_rebound_parameter_alias'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn mutate(mut holder &Holder, mut other &Holder) {\n\tmut replacement := Coordinator{}\n\tmut unrelated := &Holder{\n\t\tcurrent: holder.current\n\t}\n\tmut alias := other\n\talias = unrelated\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value = 13\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut other := holder\n\tmutate(mut holder, mut other)\n}\n'
			expected: '13'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_defer_rebinds_after_lock'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := unrelated\n\tdefer {\n\t\talias = holder\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value = 14\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n'
			expected: '14'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_rebound_pointer_alias_all_paths'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn false\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tif choose() {\n\t\talias = unrelated\n\t} else {\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 8\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n'
			expected: '8'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_match_rebound_pointer_alias_all_paths'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn false\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tmatch choose() {\n\t\ttrue { alias = unrelated }\n\t\telse { alias = unrelated }\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 9\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n'
			expected: '9'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_loop_rebound_pointer_alias_all_exits'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tfor {\n\t\talias = unrelated\n\t\tbreak\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 10\n\t\tprintln(int_str(holder.current.state.value))\n\t}\n}\n'
			expected: '10'
		},
		TransformFixture{'reassigned_nil_pointer', 'fn main() {\n\tmut pointer := &int(unsafe { nil })\n\tmut value := 7\n\tpointer = &value\n\tprintln(int_str(*pointer))\n}\n', '7'},
		TransformFixture{'address_of_nil_pointer_cast_storage', 'struct Holder {
	ptr voidptr
}

fn main() {
	value := Holder{
		ptr: unsafe { &voidptr(nil) }
	}
	println(value.ptr == unsafe { nil })
}
', 'true'},
		TransformFixture{'unsafe_postfix_pointer_to_pointer', 'struct Item {
	value int
}

struct PointerState {
mut:
	list &&char
}

type RawHandle = voidptr

fn (item &Item) read() int {
	return item.value
}

fn main() {
	item := &Item{value: 9}
	state := PointerState{
		list: unsafe { &&char(nil) }
	}
	handle := RawHandle(unsafe { nil })
	println(unsafe { item }.read())
	println(state.list == unsafe { &&char(nil) })
	println(handle == RawHandle(unsafe { nil }))
}
', '9\ntrue\ntrue'},
		TransformFixture{'pointer_u8_array_bytestr', 'fn show(data &[]u8) string {\n\treturn data.bytestr()\n}\n\nfn main() {\n\tbytes := [u8(104), u8(105)]\n\tprintln(show(&bytes))\n}\n', 'hi'},
		TransformFixture{'string_pointer_comparison', "fn main() {\n\tleft := 'same'.clone()\n\tright := 'same'.clone()\n\tpleft := &left\n\tpright := &right\n\tprintln(pleft == pright)\n\tprintln(pleft != pright)\n\tprintln(*pleft == *pright)\n}\n", 'false\ntrue\ntrue'},
		// When a local `s` whose address escapes is moved to the heap, `s` becomes the `&S`
		// heap pointer and the alias `p := &s` must stay that pointer (`p := s`), NOT be
		// auto-dereferenced to `*s`. Over-dereferencing here initializes `p`'s `&S` decl from
		// an `S` value (a stale stack copy), reviving the escape/stale-mutation bug the heap
		// move avoids. A later `s = S{n: 2}` must be observable through the returned pointer.
		TransformFixture{'heap_escaping_amp_alias', 'struct S {\n\tn int\n}\n\nfn leak() &S {\n\tmut s := S{\n\t\tn: 1\n\t}\n\tp := &s\n\ts = S{\n\t\tn: 2\n\t}\n\treturn p\n}\n\nfn main() {\n\tp := leak()\n\tprintln(int_str(p.n))\n}\n', '2'},
		TransformFixture{'heap_escaping_amp_reassign_source', 'fn make() &int {\n\tmut a := 10\n\tmut b := 20\n\tmut p := &a\n\tp = &b\n\treturn p\n}\n\nfn main() {\n\tprintln(int_str(*make()))\n}\n', '20'},
		TransformFixture{'return_pointer_backed_field_address', 'struct Node[T] {\nmut:\n\tvalue T\n}\n\nstruct List[T] {\nmut:\n\ttail &Node[T] = unsafe { nil }\n}\n\nfn (list &List[T]) last() &T {\n\treturn &list.tail.value\n}\n\nfn main() {\n\tmut node := &Node[int]{\n\t\tvalue: 1\n\t}\n\tlist := List[int]{\n\t\ttail: node\n\t}\n\tmut last := list.last()\n\tunsafe {\n\t\t*last = 9\n\t}\n\tprintln(int_str(node.value))\n}\n', '9'},
		TransformFixture{'local_immutable_pointer_receiver_borrows', 'struct Foo {
mut:
	value int
}

fn (foo &Foo) read() int {
	return foo.value
}

fn main() {
	mut foo := Foo{
		value: 1
	}
	callback := unsafe { foo.read }
	foo.value = 2
	println(int_str(callback()))
}
', '2'},
		TransformFixture{'callback_argument_mutable_local_receiver', '@[heap]
struct Counter {
mut:
	value int
}

fn (mut counter Counter) next() int {
	counter.value++
	return counter.value
}

struct Holder {
mut:
	callback fn () int
}

fn install(mut holder Holder, callback fn () int) {
	holder.callback = callback
}

fn make_callback(mut holder Holder) {
	mut counter := Counter{
		value: 40
	}
	install(mut holder, counter.next)
}

fn overwrite_stack() {
	mut values := [512]int{}
	for i in 0 .. values.len {
		values[i] = i
	}
}

fn main() {
	mut holder := Holder{
		callback: fn () int {
			return 0
		}
	}
	make_callback(mut holder)
	for _ in 0 .. 100 {
		overwrite_stack()
	}
	println(int_str(holder.callback()))
	println(int_str(holder.callback()))
}
', '41\n42'},
	]
}

fn sum_smartcasts_and_json_payload_storage_fixtures() []TransformFixture {
	return [
		TransformFixture{'unsafe_block_tail_lexical_smartcast', 'struct LambdaNode {
mut:
	value int
}

struct OtherNode {}

type Expr = LambdaNode | OtherNode

fn main() {
	expr := Expr(LambdaNode{
		value: 6
	})
	if expr is LambdaNode {
		mut node := unsafe { expr }
		node.value++
		println(int_str(node.value))
	}
}
', '7'},
		TransformFixture{'negative_is_return_smartcast', 'struct MapKind {\n\tkey_type int\n\tvalue_type int\n}\nstruct OtherKind {}\ntype Kind = MapKind | OtherKind\n\nfn passthrough(k Kind) Kind {\n\treturn k\n}\n\nfn score(k Kind) int {\n\tclean := passthrough(k)\n\tif clean !is MapKind {\n\t\treturn 0\n\t}\n\treturn clean.key_type + clean.value_type\n}\n\nfn main() {\n\tprintln(int_str(score(Kind(MapKind{\n\t\tkey_type: 2\n\t\tvalue_type: 5\n\t}))))\n\tprintln(int_str(score(Kind(OtherKind{}))))\n}\n', '7\n0'},
		TransformFixture{'if_expr_selector_decl_smartcast_local', 'struct Cat {\n\tage int\n}\nstruct Dog {\n\ttricks int\n}\ntype Animal = Cat | Dog\n\nstruct Ident {\n\tobj Animal\n}\n\nfn has_age(cat Cat) bool {\n\treturn cat.age == 3\n}\n\nfn main() {\n\tleft := Ident{\n\t\tobj: Animal(Cat{\n\t\t\tage: 2\n\t\t})\n\t}\n\tmut obj := if left.obj is Cat {\n\t\tleft.obj\n\t} else {\n\t\tCat{}\n\t}\n\tif true {\n\t\tobj = Cat{\n\t\t\tage: 3\n\t\t}\n\t}\n\tprintln(has_age(obj))\n}\n', 'true'},
		TransformFixture{'recursive_sum_same_type_cast', 'type Tree = int | []Tree

fn leaf(value int) Tree {
	return Tree(value)
}

fn main() {
	tree := Tree([leaf(1), leaf(2)])
	assert tree == Tree([Tree(1), Tree(2)])
	println("ok")
}
', 'ok'},
		TransformFixture{'call_arg_sum_temp_before_block', 'struct Item {}

struct Other {}

type Node = Item | Other

fn inspect(node &Node, data voidptr) {
	println(node is Item)
	println(data == unsafe { nil })
}

fn main() {
	item := &Item{}
	inspect(Node(*item), unsafe { nil })
}
', 'true\ntrue'},
		TransformFixture{'array_map_in_sum_smartcast', 'type Value = int | []int

fn normalize(value Value) Value {
	return match value {
		[]int { Value(value.map(it + 1)) }
		else { value }
	}
}

fn main() {
	result := normalize(Value([1, 2]))
	if result is []int {
		println(result)
	}
}
', '[2, 3]'},
		TransformFixture{'for_in_sum_array_smartcast', 'type Size = []f64 | f64

fn values(size Size) []f32 {
	mut result := []f32{}
	match size {
		[]f64 {
			for _, value in size {
				result << f32(value)
			}
		}
		f64 {
			result << f32(size)
		}
	}
	return result
}

fn main() {
	println(values(Size([1.5, 2.5])))
}
', '[1.5, 2.5]'},
		TransformFixture{'smartcast_sum_method_receiver', 'struct Square {}

struct Circle {}

type Shape = Circle | Square

fn (shape Shape) shape_name() string {
	return match shape {
		Circle { "circle" }
		Square { "square" }
	}
}

fn print_name(shape Shape) {
	if shape is Square {
		println(shape.shape_name())
	}
}

fn main() {
	print_name(Square{})
}
', 'square'},
		TransformFixture{'smartcast_nested_sum_method_receiver', 'struct Integer {}

struct Text {}

struct Empty {}

type Expr = Integer | Text
type Node = Empty | Expr

fn (expr Expr) expr_name() string {
	return match expr {
		Integer { "integer" }
		Text { "text" }
	}
}

fn print_name(node Node) {
	if node is Expr {
		println(node.expr_name())
	}
}

fn main() {
	print_name(Expr(Integer{}))
}
', 'integer'},
		TransformFixture{'json2_skipped_pointer_field', 'import gg\nimport x.json2\n\nstruct Config {\n\tcontext &gg.Context @[skip]\n\tname string\n}\n\nfn main() {\n\tconfig := json2.decode[Config]("{\\"name\\":\\"ok\\"}") or { panic(err) }\n\tprintln(config.name)\n}\n', 'ok'},
		TransformFixture{'json2_shared_struct_field_value', 'import x.json2\n\nstruct State {\n\tvalue int\n}\n\nstruct Client {\n\tstate shared State\n}\n\nfn main() {\n\tclient := Client{}\n\tprintln(json2.encode(client))\n}\n', '{"state":{"value":0}}'},
		TransformFixture{'json_result_or_if_struct', 'import x.json2

struct Review {
	id int
}

fn main() {
	review := if true {
		json2.decode[Review]("{\\"id\\":7}") or { Review{id: 1} }
	} else {
		Review{id: 2}
	}
	println(review.id)
}
', '7'},
	]
}

fn test_shared_lock_rejections() {
	check_transform_rejections(shared_lock_rejections())
}

fn shared_lock_rejections() []TransformFixture {
	mut cases := shared_lock_location_and_projection_rejections_fixtures()
	cases << shared_lock_alias_and_iteration_rejections_fixtures()
	cases << shared_lock_closure_and_jump_rejections_fixtures()
	cases << TransformFixture{'nested_shared_field_lock_global_pointer_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\n__global (\n\tglobal_coordinator = Coordinator{}\n\tglobal_holder = &Holder{\n\t\tcurrent: &global_coordinator\n\t}\n\tglobal_alias = &Holder{\n\t\tcurrent: &global_coordinator\n\t}\n)\n\nfn connect_globals() {\n\tglobal_alias = global_holder\n}\n\nfn main() {\n\tconnect_globals()\n\tmut replacement := Coordinator{}\n\tlock global_holder.current.state {\n\t\tglobal_alias.current = &replacement\n\t\tglobal_holder.current.state.value++\n\t}\n}\n', 'may alias locked shared value `global_holder.current.state`'}
	return cases
}

fn shared_lock_location_and_projection_rejections_fixtures() []TransformFixture {
	return [
		TransformFixture{
			name:     'nested_shared_field_lock_base_reassignment'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut p := &first\n\tlock p.state {\n\t\tp = &second\n\t\tp.state.value = 7\n\t}\n}\n'
			expected: 'cannot reassign `p` while it is used to locate locked shared value `p.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_index_reassignment'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\titems := [&first, &second]\n\tmut i := 0\n\tlock items[i].state {\n\t\ti = 1\n\t\titems[i].state.value = 7\n\t}\n}\n'
			expected: 'cannot reassign `i` while it is used to locate locked shared value `items[i].state`'
		},
		TransformFixture{'nested_shared_field_lock_call_base', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nfn pick() &Coordinator {\n\treturn &Coordinator{}\n}\n\nfn main() {\n\tlock pick().state {\n\t\tpick().state.value = 7\n\t}\n}\n', 'selector bases and indices must be stable expressions'},
		TransformFixture{'nested_shared_field_lock_overloaded_index', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Registry {\n\tentries []&Coordinator\n}\n\nfn (registry Registry) [] (key int) &Coordinator {\n\treturn registry.entries[key]\n}\n\nfn main() {\n\tmut coordinator := Coordinator{}\n\tmut registry := Registry{\n\t\tentries: [&coordinator]\n\t}\n\tkey := 0\n\tlock registry[key].state {\n\t\tregistry[key].state.value = 7\n\t}\n}\n', 'selector bases and indices must be stable expressions'},
		TransformFixture{
			name:     'nested_shared_field_lock_aliased_index_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut items := [&first, &second]\n\ti := 0\n\tlock items[i].state {\n\t\titems[0] = &second\n\t\titems[i].state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `items[i].state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_equivalent_literal_index_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut items := [&first]\n\tlock items[0].state {\n\t\titems[0x0] = &replacement\n\t\titems[0].state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `items[0].state`'
		},
		TransformFixture{'nested_shared_field_lock_promoted_field_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator = unsafe { nil }\n}\n\nstruct Wrapper {\n\tHolder\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut wrapper := Wrapper{}\n\twrapper.Holder.current = &first\n\tlock wrapper.current.state {\n\t\twrapper.Holder.current = &replacement\n\t\twrapper.current.state.value++\n\t}\n}\n', 'used to locate locked shared value `wrapper.current.state`'},
		TransformFixture{'nested_shared_field_lock_if_guard_pointer_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn maybe_holder(holder &Holder) ?&Holder {\n\treturn holder\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tif mut alias := maybe_holder(holder) {\n\t\tlock holder.current.state {\n\t\t\talias.current = &replacement\n\t\t\tholder.current.state.value++\n\t\t}\n\t}\n}\n', 'may alias locked shared value `holder.current.state`'},
	]
}

fn shared_lock_alias_and_iteration_rejections_fixtures() []TransformFixture {
	return [
		TransformFixture{
			name:     'nested_shared_field_lock_cross_assignment_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\talias, unrelated = unrelated, alias\n\tlock holder.current.state {\n\t\tunrelated.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_address_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := &holder\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_call_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn passthrough(holder &Holder) &Holder {\n\treturn holder\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := passthrough(holder)\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_selector_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nstruct Box {\n\tholder &Holder\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tbox := Box{\n\t\tholder: holder\n\t}\n\tmut alias := box.holder\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_index_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tholders := [holder]\n\tmut alias := holders[0]\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_selector_base_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nstruct Box {\nmut:\n\tholder &Holder\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut box := Box{\n\t\tholder: holder\n\t}\n\tlock holder.current.state {\n\t\tbox.holder.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_index_base_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut holders := [holder]\n\tlock holder.current.state {\n\t\tholders[0].current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_parameter_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn mutate(mut holder &Holder, mut other &Holder) {\n\tmut replacement := Coordinator{}\n\tmut alias := other\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value = 7\n\t}\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut other := holder\n\tmutate(mut holder, mut other)\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_if_expr_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn true\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := if choose() { holder } else { unrelated }\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_match_expr_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn true\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := match choose() {\n\t\ttrue { holder }\n\t\telse { unrelated }\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_defer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tdefer {\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_mut_call_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn replace(mut holder &Holder, replacement &Coordinator) {\n\tholder.current = replacement\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tlock holder.current.state {\n\t\treplace(mut holder, &replacement)\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'used to locate locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_mut_receiver_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn (mut holder Holder) replace(replacement &Coordinator) {\n\tholder.current = replacement\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tlock holder.current.state {\n\t\tholder.replace(&replacement)\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'used to locate locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_mut_pointer_call_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn replace(mut current &Holder, replacement &Holder) {\n\tcurrent = replacement\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := &Holder{\n\t\tcurrent: &first\n\t}\n\treplace(mut holder, alias)\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_or_fallback_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn maybe() ?int {\n\treturn 1\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tmaybe() or {\n\t\talias = unrelated\n\t\t0\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_select_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tch := chan int{cap: 1}\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tselect {\n\t\tch <- 1 {}\n\t\telse {\n\t\t\talias = unrelated\n\t\t}\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_conditional_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn false\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tif choose() {\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_match_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn false\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tmatch choose() {\n\t\ttrue { alias = unrelated }\n\t\telse {}\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_loop_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn false\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tfor choose() {\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_for_in_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut second := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tvalues := []int{}\n\tfor _ in values {\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &second\n\t\tholder.current.state.value = 7\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{'nested_shared_field_lock_continue_pointer_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn choose() bool {\n\treturn true\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := unrelated\n\tfor i := 0; i < 1; i++ {\n\t\tif choose() {\n\t\t\talias = holder\n\t\t\tcontinue\n\t\t}\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n', 'may alias locked shared value `holder.current.state`'},
		TransformFixture{'nested_shared_field_lock_loop_post_pointer_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut candidate := unrelated\n\tmut alias := unrelated\n\tmut i := 0\n\tfor ; i < 1; i, alias = i + 1, candidate {\n\t\tcandidate = holder\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n', 'may alias locked shared value `holder.current.state`'},
		TransformFixture{'nested_shared_field_lock_select_receive_pointer_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tholders := chan &Holder{cap: 1}\n\tholders <- holder\n\tmut alias := unrelated\n\tselect {\n\t\talias = <-holders {}\n\t\telse {}\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n', 'may alias locked shared value `holder.current.state`'},
		TransformFixture{'nested_shared_field_lock_pointer_iteration_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut holders := [holder]\n\tfor mut alias in holders {\n\t\tlock holder.current.state {\n\t\t\talias.current = &replacement\n\t\t\tholder.current.state.value++\n\t\t}\n\t}\n}\n', 'may alias locked shared value `holder.current.state`'},
	]
}

fn test_nested_shared_field_lock_rejects_pointer_alias_mutation() {
	v_bin := build_v_review_transform()
	run_good(v_bin, 'nested_shared_field_lock_skipped_short_circuit_mut_call', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn maybe_replace(mut current &Holder, replacement &Holder) bool {\n\tcurrent = replacement\n\treturn true\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := &Holder{\n\t\tcurrent: &first\n\t}\n\tif false && maybe_replace(mut alias, holder) {}\n\tskipped := true || maybe_replace(mut alias, holder)\n\tassert skipped\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n')
}

fn shared_lock_closure_and_jump_rejections_fixtures() []TransformFixture {
	return [
		TransformFixture{'nested_shared_field_lock_lambda_parameter_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn apply(callback fn (&Holder, &Holder) int, locked &Holder, other &Holder) {\n\t_ := callback(locked, other)\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tapply(|mut locked, mut other| if true {\n\t\tmut replacement := Coordinator{}\n\t\tlock locked.current.state {\n\t\t\tother.current = &replacement\n\t\t\tlocked.current.state.value++\n\t\t}\n\t\t0\n\t} else {\n\t\t0\n\t}, holder, alias)\n}\n', 'may alias locked shared value `locked.current.state`'},
		TransformFixture{'nested_shared_field_lock_explicit_capture_pointer_alias_mutation', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tcallback := fn [mut holder, mut alias, replacement] () {\n\t\tlock holder.current.state {\n\t\t\talias.current = &replacement\n\t\t\tholder.current.state.value++\n\t\t}\n\t}\n\tcallback()\n}\n', 'may alias locked shared value `holder.current.state`'},
		TransformFixture{
			name:     'nested_shared_field_lock_indirect_pointer_write'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut slot := &holder\n\tlock holder.current.state {\n\t\tunsafe {\n\t\t\t*slot = unrelated\n\t\t}\n\t\tholder.current.state.value++\n\t}\n\t_ = replacement\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_prior_indirect_pointer_write'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := unrelated\n\tmut slot := &alias\n\tunsafe {\n\t\t*slot = holder\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_goto_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := holder\n\tunsafe {\n\t\tgoto locked\n\t}\n\talias = unrelated\n\tlocked:\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_backward_goto_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := unrelated\n\tlocked:\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n\talias = holder\n\tunsafe {\n\t\tgoto locked\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_labelled_break_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := unrelated\n\touter: for {\n\t\tfor {\n\t\t\talias = holder\n\t\t\tbreak outer\n\t\t}\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
		TransformFixture{
			name:     'nested_shared_field_lock_labelled_continue_pointer_alias_mutation'
			source:   'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\nfn main() {\n\tmut first := Coordinator{}\n\tmut replacement := Coordinator{}\n\tmut holder := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut unrelated := &Holder{\n\t\tcurrent: &first\n\t}\n\tmut alias := unrelated\n\touter: for i := 0; i < 1; i++ {\n\t\tfor {\n\t\t\talias = holder\n\t\t\tcontinue outer\n\t\t}\n\t\talias = unrelated\n\t}\n\tlock holder.current.state {\n\t\talias.current = &replacement\n\t\tholder.current.state.value++\n\t}\n}\n'
			expected: 'may alias locked shared value `holder.current.state`'
		},
	]
}

fn test_nested_shared_field_lock_rejects_global_parameter_alias_mutation() {
	v_bin := build_v_review_transform()
	rejected_name := 'nested_shared_field_lock_global_parameter_alias_mutation'
	rejected := spawn compile_rejection(v_bin, rejected_name, '-enable-globals', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\n__global (\n\tglobal_coordinator = Coordinator{}\n\tglobal_holder = &Holder{\n\t\tcurrent: &global_coordinator\n\t}\n)\n\nfn mutate(mut alias &Holder) {\n\tmut replacement := Coordinator{}\n\tlock global_holder.current.state {\n\t\talias.current = &replacement\n\t\tglobal_holder.current.state.value++\n\t}\n}\n\nfn main() {\n\tmutate(mut global_holder)\n}\n')
	out := run_good_with_flags(v_bin, 'nested_shared_field_lock_rebound_global_parameter',
		'-enable-globals', 'struct State {\nmut:\n\tvalue int\n}\n\nstruct Coordinator {\n\tstate shared State\n}\n\nstruct Holder {\nmut:\n\tcurrent &Coordinator\n}\n\n__global (\n\tglobal_coordinator = Coordinator{}\n\tglobal_holder = &Holder{\n\t\tcurrent: &global_coordinator\n\t}\n)\n\nfn mutate(mut alias &Holder) {\n\tmut replacement := Coordinator{}\n\tmut local_holder := &Holder{\n\t\tcurrent: &replacement\n\t}\n\talias = local_holder\n\tlock global_holder.current.state {\n\t\talias.current = &replacement\n\t\tglobal_holder.current.state.value = 19\n\t\tprintln(int_str(global_holder.current.state.value))\n\t}\n}\n\nfn main() {\n\tmut incoming := global_holder\n\tmutate(mut incoming)\n}\n')
	result := rejected.wait()
	check_rejection(rejected_name, result, 'may alias locked shared value `global_holder.current.state`')
	assert out == '19'
}

fn test_imported_shared_field_without_sync_import_compiles_and_locks() {
	v_bin := build_v_review_transform()
	out := run_good_project(v_bin, 'imported_shared_field_without_sync_import', {
		'v.mod':     'Module { name: "imported_shared_field_without_sync_import" }\n'
		'main.v':    'module main\n\nimport bag\n\nfn main() {\n\tprintln(int_str(bag.value()))\n}\n'
		'bag/bag.v': 'module bag\n\nstruct S {\nmut:\n\ta shared int\n}\n\npub fn value() int {\n\tmut s := S{}\n\tmut out := 0\n\tlock s.a {\n\t\ts.a = 9\n\t\tout = s.a\n\t}\n\treturn out\n}\n'
	}, 'main.v')
	assert out == '9'
}

fn test_reject_dynamic_arrays_for_fixed_array_expectations() {
	check_transform_rejections(fixed_array_input_rejections())
}

fn fixed_array_input_rejections() []TransformFixture {
	return [
		TransformFixture{
			name:     'bad_fixed_array_literal_len'
			source:   'fn take3(a [3]int) int {\n\treturn a[0]\n}\nfn main() {\n\t_ := take3([1, 2])\n}\n'
			expected: 'cannot use'
		},
		TransformFixture{
			name:     'bad_dynamic_array_for_fixed_array'
			source:   'fn take3(a [3]int) int {\n\treturn a[0]\n}\nfn main() {\n\txs := [1, 2, 3]\n\t_ := take3(xs)\n}\n'
			expected: 'cannot use'
		},
	]
}

fn retained_c_storage_and_thread_cases() []TransformFixture {
	return [
		TransformFixture{'mut_array_loop_sort_receiver', 'struct Item {
	n int
}

fn split() [][]Item {
	mut buckets := [][]Item{len: 2, init: []Item{}}
	for mut bucket in buckets {
		bucket.sort(a.n < b.n)
	}
	return buckets
}

fn main() {
	println(split().len)
}
', '2'},
		TransformFixture{'fixed_array_defer_result', 'fn fixed_array_result() [2]int {
	defer {
		assert $res()[0] == 1
		assert $res()[1] == 2
	}
	return [1, 2]!
}

fn multi_result() ([2]int, int) {
	defer {
		assert $res(0)[0] == 3
		assert $res(0)[1] == 4
	}
	return [3, 4]!, 5
}

fn main() {
	array := fixed_array_result()
	values, n := multi_result()
	assert array == [1, 2]!
	assert values == [3, 4]!
	assert n == 5
	println("ok")
}
', 'ok'},
		TransformFixture{'thread_handle_equality', 'fn answer() int {
	return 42
}

fn main() {
	worker := spawn answer()
	copy_handle := worker
	assert worker == copy_handle
	assert !(worker != copy_handle)
	println(int_str(worker.wait()))
}
', '42'},
		TransformFixture{'map_index_selector_write_retains_local_address', 'struct Item {
mut:
	value int
}

struct Slot {
mut:
	item &Item = unsafe { nil }
}

fn make_cache() map[string]Slot {
	mut cache := map[string]Slot{}
	cache["entry"] = Slot{}
	mut local := Item{
		value: 7
	}
	// The entry was inserted above. Exercise a direct selector write to its pointer field.
	unsafe { cache["entry"].item = &local }
	local.value = 9
	return cache
}

fn main() {
	cache := make_cache()
	slot := cache["entry"] or { panic("missing entry") }
	println(int_str(slot.item.value))
}
', '9'},
	]
}

fn test_retained_c_storage_and_thread_equality() {
	good_bin := value_and_storage_fixture_bin()
	run_module_cases(good_bin, retained_c_storage_and_thread_cases())
	c_source := os.read_file(good_bin + '.c') or { panic(err) }
	sort_body := c_fn_body(c_source, 'Array fixture_0__split(void) {')
	assert sort_body.contains('bucket'), sort_body
	assert !sort_body.contains('**bucket'), sort_body

	defer_functions := fixture_c_functions(c_source, 'fixture_1')
	fixed_body := defer_functions['fixed_array_result']
	multi_body := defer_functions['multi_result']
	assert fixed_body.contains('(_t1.ret_arr)[0]'), fixed_body
	assert multi_body.contains('(_t1.arg0)[0]'), multi_body

	$if windows {
		assert c_source.contains('return a.handle == b.handle;'), c_source
	} $else {
		assert c_source.contains('pthread_equal(a.handle, b.handle) != 0'), c_source
	}
	assert !c_source.contains('memcmp(&__thread_'), c_source

	cache_body := c_fn_body(c_source, 'map fixture_3__make_cache(void) {')
	assert cache_body.contains('memdup'), cache_body
}

struct ClosureCleanupCase {
	name                  string
	source                string
	expected              string
	cleanup_targets       []string
	minimum_cleanup_count int = 1
}

struct ClosureLifetimeProject {
mut:
	bin           string
	cleanup_cases []ClosureCleanupCase
	fixtures      []TransformFixture
}

const closure_lifetime_project = &ClosureLifetimeProject{}

fn build_closure_lifetime_project() &ClosureLifetimeProject {
	mut project := closure_lifetime_project
	if project.bin == '' {
		project.cleanup_cases = scope_local_closure_cases()
		project.fixtures = project.cleanup_cases.map(TransformFixture{it.name, it.source, it.expected})
		project.fixtures << closure_return_and_capture_cases()
		mut files := module_fixture_files(project.fixtures)
		project.bin = compile_good_module_fixture_project(build_v_review_transform(),
			'closure_lifetimes', '', project.fixtures, mut files)
	}
	return project
}

fn scope_local_closure_cases() []ClosureCleanupCase {
	value_source := 'struct Value {
	n int
}

fn (value Value) get() int {
	return value.n
}
'
	return [
		ClosureCleanupCase{
			name:            'local_closure_hot_loop'
			source:          'fn main() {
	for i in 0 .. 50_000 {
		value := i
		callback := fn [value] () int {
			return value
		}
		assert callback() == value
	}
	println("ok")
}
'
			expected:        'ok'
			cleanup_targets: ['callback);']
		},
		ClosureCleanupCase{
			name:            'branch_selected_local_method_closures'
			source:          local_callback_counter_source + '
fn read_selected_callbacks(flag bool) int {
	mut first := Counter{
		value: 1
	}
	mut second := Counter{
		value: 10
	}
	callback_if := if flag { first.read } else { second.read }
	callback_match := match flag {
		true { first.read }
		else { second.read }
	}
	first.value = 2
	second.value = 20
	return callback_if() + callback_match()
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		total += read_selected_callbacks(i % 2 == 0)
	}
	println(int_str(total))
}
'
			expected:        '1100000'
			cleanup_targets: ['callback_if);', 'callback_match);']
		},
		ClosureCleanupCase{
			name:            'local_bound_method_hot_loop'
			source:          value_source + '
fn main() {
	for i in 0 .. 50_000 {
		value := Value{
			n: i
		}
		callback := value.get
		assert callback() == i
	}
	println("ok")
}
'
			expected:        'ok'
			cleanup_targets: ['callback);']
		},
		ClosureCleanupCase{
			name:            'deferred_local_bound_method'
			source:          local_callback_counter_source + '
fn deferred_read(value int) {
	mut counter := Counter{
		value: value
	}
	callback := counter.read
	defer {
		assert callback() == value + 1
	}
	counter.value++
}

fn main() {
	for i in 0 .. 50_000 {
		deferred_read(i)
	}
	println("ok")
}
'
			expected:        'ok'
			cleanup_targets: ['callback);']
		},
		ClosureCleanupCase{
			name:            'locally_aliased_bound_method_hot_loop'
			source:          local_callback_counter_source + '
fn make_callback(value int) fn () int {
	mut counter := Counter{
		value: value
	}
	callback := counter.read
	alias := callback
	counter.value++
	return alias
}

fn main() {
	escaped := make_callback(77)
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		callback := counter.read
		alias := callback
		counter.value++
		total += alias()
		assert counter.value == i + 1
	}
	assert escaped() == 78
	println(int_str(total))
}
'
			expected:        '1250025000'
			cleanup_targets: ['callback);']
		},
		ClosureCleanupCase{
			name:                  'reassigned_local_bound_method_hot_loop'
			source:                value_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		first := Value{
			n: i
		}
		second := Value{
			n: i + 1
		}
		mut callback := first.get
		callback = second.get
		total += callback()
	}
	println(int_str(total))
}
'
			expected:              '1250025000'
			cleanup_targets:       ['callback);']
			minimum_cleanup_count: 2
		},
		ClosureCleanupCase{
			name:                  'conditionally_reassigned_bound_method'
			source:                value_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		first := Value{
			n: i
		}
		second := Value{
			n: i + 1
		}
		mut callback := first.get
		callback = if i % 2 == 0 { callback } else { second.get }
		total += callback()
	}
	println(int_str(total))
}
'
			expected:              '1250000000'
			cleanup_targets:       ['callback);']
			minimum_cleanup_count: 2
		},
		ClosureCleanupCase{
			name:                  'match_self_reassigned_bound_method'
			source:                local_callback_counter_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut first := Counter{
			value: i
		}
		other := Counter{
			value: i + 1
		}
		keep := i % 2 == 0
		mut callback := first.read
		callback = match keep {
			true { callback }
			else { other.read }
		}
		first.value += 10
		if keep {
			assert callback() == i + 10
		} else {
			assert callback() == i + 1
		}
		total += callback()
	}
	println(int_str(total))
}
'
			expected:              '1250250000'
			cleanup_targets:       ['callback);']
			minimum_cleanup_count: 2
		},
		ClosureCleanupCase{
			name:                  'disjoint_same_name_closure_bindings'
			source:                '@[heap]
struct Value {
mut:
	n int
}

fn (value &Value) read() int {
	return value.n
}

fn main() {
	mut total := 0
	for i in 0 .. 10_000 {
		if i >= 0 {
			mut first := Value{
				n: i
			}
			callback := first.read
			first.n += 10
			total += callback()
		}
		if i < 10_000 {
			mut second := Value{
				n: i + 1
			}
			callback := second.read
			second.n += 20
			total += callback()
		}
	}
	println(int_str(total))
}
'
			expected:              '100300000'
			cleanup_targets:       ['callback);']
			minimum_cleanup_count: 2
		},
		ClosureCleanupCase{
			name:                  'branch_immediate_method_closures'
			source:                '@[heap]
struct Value {
	n int
}

fn (value &Value) read() int {
	return value.n
}

fn main() {
	mut total := 0
	for i in 0 .. 20_000 {
		first := Value{
			n: i
		}
		second := Value{
			n: i + 100
		}
		keep := i % 2 == 0
		total += (if keep { first.read } else { second.read })()
		total += (match keep {
			true { first.read }
			else { second.read }
		})()
	}
	println(int_str(total))
}
'
			expected:              '401980000'
			cleanup_targets:       ['']
			minimum_cleanup_count: 2
		},
		ClosureCleanupCase{
			name:                  'array_branch_bound_method_callbacks'
			source:                '@[heap]
struct Rule {
	min    int
	offset int
mut:
	calls int
}

fn (mut rule Rule) accept(value int) bool {
	rule.calls++
	return value >= rule.min
}

fn (mut rule Rule) shift(value int) int {
	rule.calls++
	return value + rule.offset
}

fn main() {
	mut total := 0
	for i in 0 .. 20_000 {
		first := Rule{
			min: 3
			offset: 10
		}
		second := Rule{
			min: 2
			offset: 20
		}
		use_first := i % 2 == 0
		filtered := [1, 2, 3, 4].filter(if use_first { first.accept } else { second.accept })
		mapped := [1, 2, 3].map(match use_first {
			true { first.shift }
			else { second.shift }
		})
		assert first.calls + second.calls == 7
		total += filtered.len + mapped[0]
	}
	println(int_str(total))
}
'
			expected:              '370000'
			cleanup_targets:       ['']
			minimum_cleanup_count: 2
		},
	]
}

fn test_scope_local_closures_are_reclaimed() {
	project := build_closure_lifetime_project()
	run_module_cases(project.bin, project.fixtures[..project.cleanup_cases.len])
	c_source := os.read_file(project.bin + '.c') or { panic(err) }
	for i, case in project.cleanup_cases {
		module_name := 'fixture_${i}'
		signature := match case.name {
			'branch_selected_local_method_closures' {
				'i64 ${module_name}__read_selected_callbacks(bool flag) {'
			}
			'deferred_local_bound_method' { 'void ${module_name}__deferred_read(i64 value) {' }
			else { 'void ${module_name}__exercise(void) {' }
		}
		body := c_fn_body(c_source, signature)
		for target in case.cleanup_targets {
			cleanup := 'closure__closure_try_destroy(${target}'
			assert body.count(cleanup) >= case.minimum_cleanup_count, '${case.name}: ${body}'
		}
	}
}

// fixture_c_functions collects the generated functions belonging to one fixture module.
fn fixture_c_functions(c_source string, module_name string) map[string]string {
	prefix := '${module_name}__'
	mut functions := map[string]string{}
	for line in c_source.split_into_lines() {
		if !line.ends_with(' {') || line[0] in [` `, `\t`] {
			continue
		}
		name := line.all_before('(').all_after_last(' ')
		if name.starts_with(prefix) {
			functions[name[prefix.len..]] = c_fn_body(c_source, line)
		}
	}
	return functions
}

fn closure_return_and_capture_cases() []TransformFixture {
	return [
		TransformFixture{'discarded_returned_closure_hot_loop', 'fn make_counter() fn () int {
	mut n := 0
	return fn [mut n] () int {
		n++
		return n
	}
}

fn identity(callback fn () int) fn () int {
	return callback
}

fn main() {
	kept := make_counter()
	_ = identity(kept)
	assert kept() == 1
	for _ in 0 .. 50_000 {
		_ = make_counter()
	}
	println("ok")
}
', 'ok'},
		TransformFixture{'discarded_branch_fresh_closure_returns', 'fn make_if(flag bool) fn () int {
	x := 41
	return if flag {
		fn [x] () int {
			return x + 1
		}
	} else {
		fn [x] () int {
			return x + 2
		}
	}
}

fn make_match(flag bool) fn () int {
	x := 40
	return match flag {
		true {
			fn [x] () int {
				return x + 2
			}
		}
		else {
			fn [x] () int {
				return x + 3
			}
		}
	}
}

fn main() {
	for i in 0 .. 50_000 {
		_ = make_if(i % 2 == 0)
		_ = make_match(i % 2 == 0)
	}
	println("ok")
}
', 'ok'},
		TransformFixture{'discarded_multi_decl_closures', 'fn make_counter() fn () int {
	mut n := 0
	return fn [mut n] () int {
		n++
		return n
	}
}

fn main() {
	mut total := 0
	for value in 0 .. 50_000 {
		a, _ := 1, fn [value] () int {
			return value
		}
		_, b := fn [value] () int {
			return value + 1
		}, 2
		c, _ := 3, make_counter()
		total += a + b + c
	}
	println(int_str(total))
}
', '300000'},
		TransformFixture{'discarded_returned_closure_retained_alias', 'struct Holder {
mut:
	callback fn () int
}

fn factory(mut holder Holder) fn () int {
	mut n := 41
	cb := fn [mut n] () int {
		n++
		return n
	}
	holder.callback = cb
	return cb
}

fn main() {
	mut holder := Holder{}
	_ = factory(mut holder)
	println(int_str(holder.callback()))
}
', '42'},
		TransformFixture{'stored_pointer_receiver_local_pointee', 'struct Foo {
	value int
}

fn (foo &Foo) read() int {
	return foo.value
}

struct Holder {
mut:
	callback fn () int
}

fn install(mut holder Holder, value int) {
	local := Foo{
		value: value
	}
	p := &local
	holder.callback = unsafe { p.read }
}

fn overwrite_stack() {
	mut values := [512]int{}
	for i in 0 .. values.len {
		values[i] = i
	}
}

fn main() {
	mut holder := Holder{
		callback: fn () int {
			return 0
		}
	}
	install(mut holder, 73)
	for _ in 0 .. 100 {
		overwrite_stack()
	}
	println(int_str(holder.callback()))
}
', '73'},
		TransformFixture{'local_mut_fixed_array_capture', 'fn read_captured_array() int {
	for i in 0 .. 50_000 {
		mut values := [i, 0]!
		callback := fn [mut values] () int {
			values[0]++
			return values[0]
		}
		assert callback() == i + 1
	}
	return 42
}

fn main() {
	println(int_str(read_captured_array()))
}
', '42'},
		TransformFixture{'immediate_mut_fixed_array_capture', 'fn read_captured_array() int {
	for i in 0 .. 50_000 {
		mut values := [i, 0]!
		value := fn [mut values] () int {
			values[0]++
			return values[0]
		}()
		assert value == i + 1
	}
	return 42
}

fn main() {
	println(int_str(read_captured_array()))
}
', '42'},
		TransformFixture{'returned_closure_alias_pointer_capture', 'struct Value {
mut:
	n int
}

fn make(initial int) fn () int {
	mut value := Value{
		n: initial
	}
	p := &value
	cb := fn [p] () int {
		return p.n
	}
	value.n++
	return cb
}

fn overwrite_stack(seed int) {
	mut values := [512]int{}
	for i in 0 .. values.len {
		values[i] = seed + i
	}
}

fn main() {
	first := make(10)
	second := make(20)
	for i in 0 .. 100 {
		overwrite_stack(i)
	}
	println(int_str(first()))
	println(int_str(second()))
}
', '11\n21'},
		TransformFixture{'array_bound_method_callbacks', '@[heap]
struct Rule {
	min    int
	offset int
mut:
	calls int
}

fn (mut rule Rule) accept(value int) bool {
	rule.calls++
	return value >= rule.min
}

fn (mut rule Rule) shift(value int) int {
	rule.calls++
	return value + rule.offset
}

fn main() {
	mut total := 0
	for _ in 0 .. 20_000 {
		rule := Rule{
			min: 3
			offset: 10
		}
		filtered := [1, 2, 3, 4].filter(rule.accept)
		mapped := [1, 2, 3].map(rule.shift)
		assert filtered.len == 2
		assert filtered[0] == 3
		assert filtered[1] == 4
		assert mapped[0] == 11
		assert mapped[1] == 12
		assert mapped[2] == 13
		assert rule.calls == 7
		total += filtered[0] + filtered[1] + mapped[0] + mapped[1] + mapped[2]
	}
	println(int_str(total))
}
', '860000'},
	]
}

fn test_closure_return_and_capture_lifetimes() {
	project := build_closure_lifetime_project()
	// Module numbers follow the combined fixture order, even when this test runs alone.
	offset := project.cleanup_cases.len
	cases := project.fixtures[offset..]
	run_module_cases(project.bin, cases)
	c_source := os.read_file(project.bin + '.c') or { panic(err) }
	for i, case in cases {
		module_name := 'fixture_${offset + i}'
		functions := fixture_c_functions(c_source, module_name)
		assert 'exercise' in functions, '${case.name}: missing entry function'
		fixture_code := functions.values().join('\n')
		discard_cleanup := 'closure__closure_try_destroy(__discarded_closure_'
		match case.name {
			'discarded_returned_closure_hot_loop' {
				assert !fixture_code.contains('closure__closure_generation_snapshot();'), fixture_code
				assert fixture_code.count(discard_cleanup) == 1, fixture_code
			}
			'discarded_branch_fresh_closure_returns' {
				assert fixture_code.count(discard_cleanup) == 2, fixture_code
			}
			'discarded_multi_decl_closures' {
				assert fixture_code.count(discard_cleanup) == 3, fixture_code
			}
			'discarded_returned_closure_retained_alias' {
				assert !fixture_code.contains(discard_cleanup), fixture_code
			}
			'stored_pointer_receiver_local_pointee' {
				assert !fixture_code.contains('p = &local;'), fixture_code
			}
			'local_mut_fixed_array_capture', 'immediate_mut_fixed_array_capture' {
				cleanup := if case.name == 'local_mut_fixed_array_capture' {
					'closure__closure_try_destroy(callback);'
				} else {
					'closure__closure_try_destroy(__immediate_closure_'
				}
				assert fixture_code.contains(cleanup), fixture_code
				// Builtin code can heap-promote locals unrelated to the captured array.
				assert 'read_captured_array' in functions, '${case.name}: missing capture function'
				body := functions['read_captured_array']
				assert !body.contains('memdup(&__esc') && !body.contains('memdup_noscan(&__esc'), body
			}
			'returned_closure_alias_pointer_capture' {
				body := functions['make']
				assert body.contains('${module_name}__Value* value = (${module_name}__Value*)memdup'), body
			}
			'array_bound_method_callbacks' {
				body := functions['exercise']
				assert body.count('closure__closure_create_with_data(') == 2, body
				assert body.contains('closure__closure_try_destroy(__filter_callback_'), body
				assert body.contains('closure__closure_try_destroy(__map_callback_'), body
			}
			else {
				panic('unknown closure lifetime fixture: ${case.name}')
			}
		}
	}
}

fn test_discarded_static_fn_return_does_not_require_closure_runtime() {
	v_bin := build_v_review_transform()
	source := 'fn answer() int {
	return 42
}

fn callback() fn () int {
	return answer
}

fn main() {
	_ = callback()
	println("ok")
}
'
	out, c_source := run_good_with_c(v_bin, 'discarded_static_fn_return', '', source)
	assert !c_source.contains('closure__closure_try_destroy(__discarded_closure_'), c_source
	assert out == 'ok'
}

const local_callback_counter_source = '@[heap]
struct Counter {
mut:
	value int
}

fn (counter &Counter) read() int {
	return counter.value
}
'

struct LocalCallbackFixture {
	name                string
	source              string
	cleanup_target      string
	returns_holder      bool
	checks_receiver     bool
	expected            string = '1250025000'
	exact_cleanup_count int
}

enum LocalCallbackGroup {
	scope_local
	container
}

const local_callback_fixtures = &TransformRuntimeFixtures{}

fn test_scope_local_callbacks_preserve_receivers_and_are_reclaimed() {
	run_local_callback_cleanup_batch(.scope_local)
}

fn scope_local_callback_cases() []LocalCallbackFixture {
	return [
		LocalCallbackFixture{
			name:           'local_callback_field_hot_loop'
			source:         local_callback_counter_source + '
fn zero() int {
	return 0
}

struct Holder {
mut:
	callback fn () int
}

fn make_holder(value int) Holder {
	mut counter := Counter{
		value: value
	}
	mut holder := Holder{
		callback: zero
	}
	holder.callback = counter.read
	return holder
}

fn main() {
	escaped := make_holder(77)
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		mut holder := Holder{
			callback: zero
		}
		holder.callback = counter.read
		counter.value++
		total += holder.callback()
	}
	assert escaped.callback() == 77
	println(int_str(total))
}
'
			cleanup_target: '__field_closure_'
			returns_holder: true
		},
		LocalCallbackFixture{
			name:           'local_callback_initializer_field_hot_loop'
			source:         local_callback_counter_source + '
struct Holder {
	callback fn () int
}

fn make_holder(value int) Holder {
	mut counter := Counter{
		value: value
	}
	holder := Holder{
		callback: counter.read
	}
	counter.value++
	return holder
}

fn main() {
	escaped := make_holder(77)
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		holder := Holder{
			callback: counter.read
		}
		counter.value++
		total += holder.callback()
		assert counter.value == i + 1
	}
	assert escaped.callback() == 78
	println(int_str(total))
}
'
			cleanup_target: '__field_closure_'
			returns_holder: true
		},
		LocalCallbackFixture{
			name:           'local_callback_aggregate_reassign_hot_loop'
			source:         local_callback_counter_source + '
fn zero() int {
	return 0
}

struct Holder {
	callback fn () int
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		mut holder := Holder{
			callback: zero
		}
		holder = Holder{
			callback: counter.read
		}
		counter.value++
		total += holder.callback()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__field_closure_'
		},
		LocalCallbackFixture{
			name:           'local_callback_array_initializer_hot_loop'
			source:         local_callback_counter_source + '
fn make_callbacks(value int) []fn () int {
	mut counter := Counter{
		value: value
	}
	callbacks := [counter.read]
	counter.value++
	return callbacks
}

fn main() {
	escaped := make_callbacks(77)
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		callbacks := [counter.read]
		counter.value++
		total += callbacks[0]()
		assert counter.value == i + 1
	}
	assert escaped[0]() == 78
	println(int_str(total))
}
'
			cleanup_target: '__array_closure_'
		},
		LocalCallbackFixture{
			name:           'local_callback_array_field_alias_hot_loop'
			source:         local_callback_counter_source + '
fn make_callback(value int) fn () int {
	counter := Counter{
		value: value
	}
	callbacks := [counter.read]
	callback := callbacks[0]
	return callback
}

fn main() {
	escaped := make_callback(77)
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		callbacks := [counter.read]
		callback := callbacks[0]
		counter.value++
		total += callback()
		assert counter.value == i + 1
	}
	assert escaped() == 77
	println(int_str(total))
}
'
			cleanup_target: '__array_closure_'
		},
		LocalCallbackFixture{
			name:           'local_callback_array_index_assign_hot_loop'
			source:         local_callback_counter_source + '
fn zero() int {
	return 0
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		mut callbacks := [zero]
		callbacks[0] = counter.read
		counter.value++
		total += callbacks[0]()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__field_closure_'
		},
		LocalCallbackFixture{
			name:            'local_dynamic_callback_array_index_assign_hot_loop'
			source:          local_callback_counter_source + '
fn zero() int {
	return 0
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		mut callbacks := [zero]
		index := i % callbacks.len
		callbacks[index] = counter.read
		counter.value++
		total += counter.value
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target:  '__field_closure_'
			checks_receiver: true
		},
		LocalCallbackFixture{
			name:           'local_callback_array_append_hot_loop'
			source:         local_callback_counter_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		mut callbacks := []fn () int{}
		callbacks << counter.read
		counter.value++
		total += callbacks[0]()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__Av_'
		},
		LocalCallbackFixture{
			name:           'local_bulk_callback_array_append_hot_loop'
			source:         local_callback_counter_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		mut callbacks := []fn () int{}
		callbacks << [counter.read]
		counter.value++
		total += callbacks[0]()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__array_closure_'
		},
		LocalCallbackFixture{
			name:           'local_callback_fixed_array_initializer_hot_loop'
			source:         local_callback_counter_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		callbacks := [counter.read]!
		counter.value++
		total += callbacks[0]()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__array_closure_'
		},
		LocalCallbackFixture{
			name:           'local_multi_callback_decl_hot_loop'
			source:         local_callback_counter_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		unused, callback := 0, counter.read
		counter.value++
		total += unused + callback()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: 'callback);'
		},
	]
}

fn run_local_callback_cleanup_batch(group LocalCallbackGroup) {
	mut cases := scope_local_callback_cases()
	split := cases.len
	cases << container_callback_cases()
	fixtures := cases.map(TransformFixture{it.name, it.source, it.expected})
	mut shared_build := local_callback_fixtures
	if shared_build.bin == '' {
		mut files := module_fixture_files(fixtures)
		shared_build.bin = compile_good_module_fixture_project(build_v_review_transform(),
			'local_callback_cleanup', '', fixtures, mut files)
	}
	// Keep the module indices from the combined project when inspecting the generated C.
	start, end := if group == .scope_local { 0, split } else { split, cases.len }
	run_module_cases(shared_build.bin, fixtures[start..end])
	c_source := os.read_file(shared_build.bin + '.c') or { panic(err) }
	for i in start .. end {
		case := cases[i]
		module_name := 'fixture_${i}'
		body := c_fn_body(c_source, 'void ${module_name}__exercise(void) {')
		cleanup := 'closure__closure_try_destroy(${case.cleanup_target}'
		if case.exact_cleanup_count > 0 {
			assert body.count(cleanup) == case.exact_cleanup_count, '${case.name}: ${body}'
		} else {
			assert body.contains(cleanup), '${case.name}: ${body}'
		}
		if case.returns_holder {
			make_body := c_fn_body(c_source, '${module_name}__Holder ${module_name}__make_holder(i64 value) {')
			assert make_body.len > 0, '${case.name}: make_holder body missing from generated C'
			assert !make_body.contains('__field_closure_'), '${case.name}: ${make_body}'
		}
		if case.checks_receiver {
			assert body.contains('.receiver = counter'), '${case.name}: ${body}'
		}
	}
}

fn test_container_callbacks_are_reclaimed() {
	run_local_callback_cleanup_batch(.container)
}

fn container_callback_cases() []LocalCallbackFixture {
	return [
		LocalCallbackFixture{
			name:           'local_callback_array_spread_prefix_hot_loop'
			source:         local_callback_counter_source + '
fn main() {
	other_callbacks := []fn () int{}
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		callbacks := [counter.read, ...other_callbacks]
		counter.value++
		total += callbacks[0]()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__array_closure_'
		},
		LocalCallbackFixture{
			name:           'local_callback_map_initializer_hot_loop'
			source:         local_callback_counter_source + '
fn make_callbacks(value int) map[string]fn () int {
	mut counter := Counter{
		value: value
	}
	callbacks := {
		"read": counter.read
	}
	counter.value++
	return callbacks
}

fn main() {
	escaped := make_callbacks(77)
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		callbacks := {
			"read": counter.read
		}
		counter.value++
		// The key exists. Call the stored callback directly without creating an alias.
		total += unsafe { callbacks["read"]() }
		assert counter.value == i + 1
	}
	escaped_read := escaped["read"] or { panic("missing escaped callback") }
	assert escaped_read() == 78
	println(int_str(total))
}
'
			cleanup_target: '__Mv_'
		},
		LocalCallbackFixture{
			name:            'local_computed_key_callback_map_hot_loop'
			source:          local_callback_counter_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		key := "read"
		callbacks := {
			key: counter.read
		}
		counter.value++
		total += counter.value
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target:  '__Mv_'
			checks_receiver: true
		},
		LocalCallbackFixture{
			name:           'local_dynamic_callback_map_index_assign_hot_loop'
			source:         local_callback_counter_source + '
fn zero() int {
	return 0
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		mut callbacks := {
			"read": zero
		}
		key := "read"
		callbacks[key] = counter.read
		counter.value++
		// The key exists. Call the stored callback directly without creating an alias.
		total += unsafe { callbacks["read"]() }
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__Mv_'
		},
		LocalCallbackFixture{
			name:                'overwritten_callback_map_entries_hot_loop'
			source:              local_callback_counter_source + '
fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut first := Counter{
			value: i
		}
		mut second := Counter{
			value: i
		}
		key := "read"
		callbacks := {
			"read": first.read
			key:    second.read
		}
		first.value += 10
		second.value++
		// The key exists. Call the stored callback directly without creating an alias.
		total += unsafe { callbacks["read"]() }
		assert first.value == i + 10
		assert second.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target:      '__Mv_'
			exact_cleanup_count: 2
		},
		LocalCallbackFixture{
			name:           'computed_key_nested_callback_map_hot_loop'
			source:         local_callback_counter_source + '
struct Holder {
	callback fn () int
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		key := "read"
		callbacks := {
			key: Holder{
				callback: counter.read
			}
		}
		counter.value++
		total += callbacks["read"].callback()
		assert counter.value == i + 1
	}
	println(int_str(total))
}
'
			cleanup_target: '__field_closure_'
		},
		LocalCallbackFixture{
			name:           'fresh_pointer_reassignment_closure'
			source:         '@[heap]
struct Holder {
mut:
	callback fn () int = unsafe { nil }
}

fn main() {
	mut total := 0
	for i in 0 .. 3 {
		mut holder := &Holder{}
		holder = holder
		other := &Holder{}
		holder = other
		holder.callback = fn [i] () int { return i }
		total += holder.callback()
	}
	println(total)
}
'
			cleanup_target: '__field_closure_'
			expected:       '3'
		},
		LocalCallbackFixture{
			name:           'indexed_pointer_field_closure'
			source:         '@[heap]
struct Holder {
mut:
	callback fn () int = unsafe { nil }
}

struct Wrapper {
mut:
	holders []&Holder
}

fn main() {
	mut total := 0
	for i in 0 .. 3 {
		mut wrapper := Wrapper{ holders: [&Holder{}] }
		wrapper.holders[0].callback = fn [i] () int { return i }
		total += wrapper.holders[0].callback()
	}
	println(total)
}
'
			cleanup_target: '__field_closure_'
			expected:       '3'
		},
		LocalCallbackFixture{
			name:           'nested_callback_array_field_hot_loop'
			source:         local_callback_counter_source + '
struct Holder {
	callbacks []fn () int
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		mut counter := Counter{
			value: i
		}
		holder := Holder{
			callbacks: [counter.read]
		}
		counter.value++
		total += holder.callbacks[0]()
	}
	println(int_str(total))
}
'
			cleanup_target: '__array_closure_'
		},
	]
}

fn test_immediately_invoked_bound_method_closures_are_reclaimed() {
	v_bin := build_v_review_transform()
	source := 'struct Value {
	n int
}

fn (value Value) get() int {
	return value.n
}

fn main() {
	mut total := 0
	for i in 0 .. 50_000 {
		value := Value{
			n: i
		}
		total += (value.get)()
	}
	println(int_str(total))
}
'
	out, c_source := run_good_with_c(v_bin, 'immediate_bound_method_hot_loop', '', source)
	init_body := c_fn_body(c_source, 'void _vinit() {')
	assert init_body.contains('closure__closure_init();'), init_body
	main_body := c_fn_body(c_source, 'int main(int argc, char** argv) {')
	assert main_body.contains('_vinit();'), main_body
	assert c_source.contains('closure__closure_try_destroy(__immediate_closure_'), c_source
	assert out == '1249975000'
}

struct ImmediateClosureEscapeCase {
	name     string
	source   string
	expected string
	last_use string
}

fn test_immediately_invoked_closures_keep_escaped_captures_alive() {
	v_bin := build_v_review_transform()
	cases := [
		ImmediateClosureEscapeCase{
			name:     'immediate_bound_method_escaped_receiver'
			source:   'struct Registry {
mut:
	callbacks []fn () int
}

struct State {
	value int
}

fn (state &State) install(registry &Registry) {
	unsafe {
		registry.callbacks << fn [state] () int {
			return state.value
		}
	}
}

fn main() {
	registry := &Registry{}
	(State{
		value: 42
	}.install)(registry)
	println(int_str(registry.callbacks[0]()))
}
'
			expected: '42'
			last_use: 'println(int__str'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_aliased_pointer'
			source:   'fn main() {
	x := 41
	p := (fn [x] () &int {
		return unsafe { &x }
	})()
	println(int_str(unsafe { *p + 1 }))
}
'
			expected: '42'
			last_use: '*p'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_integer_capture_address'
			source:   'fn main() {
	mut value := 41
	address := (fn [mut value] () uint {
		return uint(voidptr(&value))
	})()
	p := unsafe { &int(voidptr(address)) }
	println(int_str(unsafe { *p + 1 }))
}
'
			expected: '42'
			last_use: '*p'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_aliased_integer_capture_address'
			source:   'fn main() {
	mut value := 41
	address := (fn [mut value] () uint {
		encoded := uint(voidptr(&value))
		return encoded
	})()
	p := unsafe { &int(voidptr(address)) }
	println(int_str(unsafe { *p + 1 }))
}
'
			expected: '42'
			last_use: '*p'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_aliased_string'
			source:   'fn main() {
	mut bytes := [2]u8{}
	bytes[0] = `O`
	bytes[1] = `K`
	text := (fn [bytes] () string {
		return unsafe { tos(&bytes[0], bytes.len) }
	})()
	println(text)
}
'
			expected: 'OK'
			last_use: 'println'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_spawned_capture'
			source:   'fn main() {
	mut value := 41
	worker := (fn [mut value] () thread int {
		return spawn fn [mut value] () int {
			return value + 1
		}()
	})()
	println(int_str(worker.wait()))
}
'
			expected: '42'
			last_use: '__v_thread_join'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_aliased_spawn_capture'
			source:   'fn main() {
	mut value := 42
	worker := (fn [value] () thread int {
		p := unsafe { &value }
		return spawn fn [p] () int {
			return unsafe { *p }
		}()
	})()
	println(int_str(worker.wait()))
}
'
			expected: '42'
			last_use: '__v_thread_join'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_side_effect_escape'
			source:   'struct Registry {
mut:
	callbacks []fn () int
}

fn install(mut registry Registry, callback fn () int) {
	registry.callbacks << callback
}

fn main() {
	mut registry := &Registry{}
	mut value := 42
	(fn [mut registry, mut value] () {
		install(mut registry, fn [mut value] () int {
			return value
		})
	})()
	println(int_str(registry.callbacks[0]()))
}
'
			expected: '42'
			last_use: 'println'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_factory_closure_side_effect_escape'
			source:   'struct Registry {
mut:
	callbacks []fn () int
}

fn install(mut registry Registry, callback fn () int) {
	registry.callbacks << callback
}

fn make_callback(mut registry Registry) fn () {
	mut value := 42
	return fn [mut registry, mut value] () {
		install(mut registry, fn [mut value] () int {
			return value
		})
	}
}

fn main() {
	mut registry := Registry{}
	make_callback(mut registry)()
	println(int_str(registry.callbacks[0]()))
}
'
			expected: '42'
			last_use: 'println'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_projected_escapes'
			source:   'struct PointerHolder {
mut:
	value &int
}

fn main() {
	external := 0
	mut holder := &PointerHolder{
		value: unsafe { &external }
	}
	mut selector_value := 40
	(fn [mut holder, mut selector_value] () {
		holder.value = unsafe { &selector_value }
	})()

	mut pointers := [unsafe { &external }]!
	mut index_value := 41
	(fn [mut pointers, mut index_value] () {
		pointers[0] = unsafe { &index_value }
	})()

	println(int_str(unsafe { *holder.value }))
	println(int_str(unsafe { *pointers[0] }))
}
'
			expected: '40\n41'
			last_use: 'println'
		},
		ImmediateClosureEscapeCase{
			name:     'immediate_closure_channel_escape'
			source:   'fn main() {
	ch := chan &int{cap: 1}
	mut value := 42
	(fn [ch, mut value] () {
		ch <- unsafe { &value }
	})()
	p := <-ch
	println(int_str(unsafe { *p }))
}
'
			expected: '42'
			last_use: 'println'
		},
	]
	fixtures := cases.map(TransformFixture{it.name, it.source, it.expected})
	good_bin := run_good_module_batch_with_flags(v_bin, 'immediate_closure_escapes', '', fixtures)
	c_source := os.read_file(good_bin + '.c') or { panic(err) }
	for i, case in cases {
		body := c_fn_body(c_source, 'void fixture_${i}__exercise(void) {')
		last_use := body.last_index(case.last_use) or { -1 }
		destroy := body.index('closure__closure_try_destroy(__immediate_closure_') or { -1 }
		assert last_use >= 0 && destroy > last_use, '${case.name}: ${body}'
	}
}

fn review_closure_result_fixtures() []TransformFixture {
	return [
		TransformFixture{'immediate_closure_aliased_result_error', 'struct CaptureError {
	Error
	ptr &int
}

fn (err CaptureError) msg() string {
	return "capture error"
}

fn main() {
	x := 41
	value := (fn [x] () !int {
		return CaptureError{
			ptr: unsafe { &x }
		}
	})() or {
		if err is CaptureError {
			println(int_str(unsafe { *err.ptr + 1 }))
		}
		return
	}
	println(int_str(value))
}
', '42'},
		TransformFixture{'immediate_closure_aliased_slice', 'fn main() {
	fixed := [41, 42, 43]!
	slice := (fn [fixed] () []int {
		return fixed[..]
	})()
	println(slice)
}
', '[41, 42, 43]'},
		TransformFixture{'callback_argument_mutable_receiver_identity', '@[heap]
struct Counter {
mut:
	value int
}

fn (mut counter Counter) next() int {
	counter.value++
	return counter.value
}

fn invoke(callback fn () int) int {
	return callback()
}

fn main() {
	mut counter := Counter{}
	println(int_str(invoke(counter.next)))
	println(int_str(counter.value))
}
', '1\n1'},
		TransformFixture{'callback_aggregate_argument_receiver_identity', '@[heap]
struct Counter {
mut:
	value int
}

fn (counter &Counter) read() int {
	return counter.value
}

struct Holder {
	callback fn () int
}

fn invoke(holder Holder, mut counter Counter) int {
	counter.value++
	return holder.callback()
}

fn main() {
	mut counter := Counter{}
	value := invoke(Holder{
		callback: counter.read
	}, mut counter)
	println(int_str(value))
	println(int_str(counter.value))
}
', '1\n1'},
	]
}

fn test_arm64_backend_rejects_defer_results_before_ssa() {
	v_bin := build_v_review_transform()
	run_bad_backend(v_bin, 'arm64_defer_result', 'arm64', 'fn f() int {
	defer {
		assert $res() == 42
	}
	return 42
}

fn main() {
	println(int_str(f()))
}
', '`\$res()` is not supported by the V3 arm64 backend')
}

fn test_eval_backend_rejects_active_defer_results() {
	source := 'fn f() int {
	defer {
		assert $res() == 42
	}
	return 42
}

fn main() {
	println(int_str(f()))
}
'
	// A compiler built without the eval backend must refuse `-b eval` instead of
	// silently producing nothing.
	run_bad_backend(build_v_review_transform(), 'eval_backend_not_compiled_in', 'eval',
		source, 'eval support is not compiled into this executable')
	run_bad_backend(build_v_review_transform_eval(), 'eval_defer_result', 'eval', source,
		'`\$res()` is not supported by the V3 eval backend')
}

fn test_wasm_backend_rejects_defer_results_before_codegen() {
	v_bin := build_v_review_transform()
	run_bad_backend(v_bin, 'wasm_defer_result', 'wasm', 'fn f() int {
	defer {
		assert $res() == 42
	}
	return 42
}

fn main() {
	println(int_str(f()))
}
', '`\$res()` is not supported by the V3 wasm backend')
}

fn test_c_flag_d_macro_uses_cli_override() {
	v_bin := build_v_review_transform()
	out := run_good_with_flags(v_bin, 'c_flag_d_override', '-d N=42', "module main

#flag -DCNUMBER=$d('N', 1234)

fn main() {
	println(int_str(int(C.CNUMBER)))
}
")
	assert out == '42'
}

fn test_closure_runtime_imports_and_embedded_receivers() {
	run_import_and_closure_cases(closure_import_and_receiver_cases())
}

fn closure_import_and_receiver_cases() []TransformFixture {
	return [
		TransformFixture{'closure_runtime_user_alias', 'module main

import app.callbacks as closure

fn main() {
	value := 3
	callback := fn [value] () int {
		return value
	}
	println(int_str(closure.answer() + callback()))
}
', '42'},
		TransformFixture{'closure_runtime_imported_capture', 'module main

import app.worker

fn main() {
	println(int_str(worker.answer()))
}
', '42'},
		TransformFixture{'embedded_method_value_across_modules', 'import shapes

struct Local {
	shapes.Plain
}

fn main() {
	p := shapes.Plain{
		Base: shapes.Base{
			id: 3
		}
	}
	d := p.describe
	w := shapes.Wrap[string]{
		Base: shapes.Base{
			id: 4
		}
		item: "x"
	}
	wd := w.describe
	l := Local{
		Plain: p
	}
	ld := l.describe
	println(d() + "," + wd() + "," + ld())
}
', 'base 3,base 4,base 3'},
		TransformFixture{'embedded_mut_method_value_in_scope_borrows_receiver', embedded_mut_receiver_source + 'fn main() {
	mut holder := Holder{}
	callback := holder.next
	println(int_str(callback()))
	println(int_str(holder.value))
}
', '1\n1'},
	]
}

fn add_closure_import_files(mut files map[string]string) {
	files['app/callbacks/callbacks.v'] = 'module callbacks

pub fn answer() int {
	return 39
}
'
	files['app/closure/closure.v'] = 'module closure

pub fn answer() int {
	return 43
}
'
	files['app/worker/worker.v'] = 'module worker

pub fn answer() int {
	value := 42
	callback := fn [value] () int {
		return value
	}
	return callback()
}
'
	files['shapes/shapes.v'] = 'module shapes

pub struct Base {
pub:
	id int
}

pub fn (b Base) describe() string {
	return "base " + b.id.str()
}

pub struct Plain {
	Base
}

pub struct Wrap[T] {
	Base
pub:
	item T
}
'
}

const natural_closure_import_case = TransformFixture{
	name:     'closure_runtime_natural_alias'
	source:   'module main

import app.closure

fn main() {
	println(int_str(closure.answer()))
}
'
	expected: '43'
}

fn test_synthetic_closure_runtime_import_preserves_user_alias() {
	run_import_and_closure_cases([natural_closure_import_case])
}

const mut_method_receiver_source = '@[heap]
struct Counter {
mut:
	value int
}

fn (mut counter Counter) next() int {
	counter.value++
	return counter.value
}
'

fn method_value_receivers_fixtures() []TransformFixture {
	return [
		TransformFixture{
			name:     'mut_method_value_in_scope_borrows_receiver'
			source:   mut_method_receiver_source + 'fn main() {
	mut counter := Counter{}
	callback := counter.next
	println(int_str(callback()))
	println(int_str(counter.value))
}
'
			expected: '1\n1'
		},
		TransformFixture{
			name:     'value_method_value_escape'
			source:   'struct ValueCounter {
	value int
}

fn (counter ValueCounter) current() int {
	return counter.value
}

fn make(value int) fn () int {
	return ValueCounter{
		value: value
	}.current
}

fn main() {
	first := make(11)
	second := make(22)
	println(int_str(first()))
	println(int_str(second()))
}
'
			expected: '11\n22'
		},
	]
}

fn test_escaping_mut_method_value_rejects_stack_receiver() {
	check_transform_rejections(mutable_method_receiver_escape_rejections())
}

fn mutable_method_receiver_escape_rejections() []TransformFixture {
	return [
		TransformFixture{
			name:     'mut_method_value_stack_receiver_direct'
			source:   mut_method_receiver_source + 'fn make() fn () int {
	mut counter := Counter{}
	return counter.next
}

fn main() {
	_ = make()
}
'
			expected: 'mutable local receiver cannot escape'
		},
		TransformFixture{
			name:     'mut_method_value_stack_receiver_alias'
			source:   mut_method_receiver_source + 'fn make() fn () int {
	mut counter := Counter{}
	callback := counter.next
	return callback
}

fn main() {
	_ = make()
}
'
			expected: 'mutable local receiver cannot escape'
		},
		TransformFixture{'embedded_mut_method_value_stack_receiver_direct', embedded_mut_receiver_source + 'fn make() fn () int {
	mut holder := Holder{}
	return holder.next
}

fn main() {
	_ = make()
}
', 'mutable local receiver cannot escape'},
		TransformFixture{'embedded_mut_method_value_stack_receiver_alias', embedded_mut_receiver_source + 'fn make() fn () int {
	mut holder := Holder{}
	callback := holder.next
	return callback
}

fn main() {
	_ = make()
}
', 'mutable local receiver cannot escape'},
	]
}

const embedded_mut_receiver_source = 'struct Counter {
mut:
	value int
}

fn (mut counter Counter) next() int {
	counter.value++
	return counter.value
}

struct Holder {
	Counter
}
'

fn test_mutable_method_call_rejects_constant_receiver() {
	v_bin := build_v_review_transform()
	run_bad(v_bin, 'mut_method_constant_receiver', 'struct Counter {
mut:
	value int
}

fn (mut counter Counter) increment() {
	counter.value++
}

const counter = Counter{}

fn main() {
	counter.increment()
}
', 'cannot modify constant `counter`')
}

fn test_escape_and_return_codegen() {
	v_bin := build_v_review_transform()
	mut files := map[string]string{}
	c_source := gen_c_from_main_fixtures(v_bin, 'escape_and_return_codegen', {
		'scalar_return_address_arg':                  'struct Item {
	value int
}

fn inspect(item &Item) int {
	return item.value
}

fn forward() int {
	item := Item{
		value: 7
	}
	return inspect(&item)
}

fn main() {
	println(int_str(forward()))
}
'
		'smartcast_selector_sum_return':              'struct First {
	value int
}

struct Second {
	value int
}

type Value = First | Second

struct Holder {
	value Value
}

fn selected(holder &Holder) Value {
	if holder.value is First {
		return holder.value
	}
	return holder.value
}

fn main() {
	holder := Holder{
		value: First{value: 7}
	}
	println(selected(&holder))
}
'
		'heap_escaping_amp_reassign_source_c':        'fn make() &int {\n\tmut a := 10\n\tmut b := 20\n\tmut p := &a\n\tp = &b\n\treturn p\n}\n\nfn main() {\n\t_ := make()\n}\n'
		'implicit_voidptr_argument_heap_escape':      'struct State {
mut:
	value int
}

fn retain(_ voidptr) {}

fn register() {
	mut state := State{}
	retain(state)
	state.value = 7
}

fn main() {
	register()
}
'
		'shadowed_allocation_helper_fn_value_escape': 'fn pass(p &int) &int {
	return p
}

fn make_memdup() &int {
	local := 41
	memdup := pass
	return memdup(&local)
}

fn make_memdup_noscan() &int {
	local := 42
	memdup_noscan := pass
	return memdup_noscan(&local)
}

fn make_aligned_memdup() &int {
	local := 43
	v_aligned_memdup := pass
	return v_aligned_memdup(&local)
}

fn make_builtin_memdup() &int {
	local := 44
	return unsafe { &int(memdup(&local, int(sizeof(int)))) }
}

fn main() {
	println(unsafe { *make_memdup() })
	println(unsafe { *make_memdup_noscan() })
	println(unsafe { *make_aligned_memdup() })
	println(unsafe { *make_builtin_memdup() })
}
'
	}, mut files)
	check_scalar_return_address_arg(c_source)
	check_smartcast_selector_sum_return(c_source)
	check_heap_escaping_amp_reassign_source_c(c_source)
	check_implicit_voidptr_argument_heap_escape(c_source)
	check_shadowed_allocation_helper_fn_value_escape(c_source)
}

fn check_scalar_return_address_arg(c_source string) {
	body := c_fn_body(c_source, 'i64 forward(void) {')
	assert body.contains('main__Item item ='), body
	assert !body.contains('main__Item* item ='), body
	assert !body.contains('memdup(&__esc') && !body.contains('memdup_noscan(&__esc'), body
}

fn check_smartcast_selector_sum_return(c_source string) {
	body := c_fn_body(c_source, 'Value selected(main__Holder* holder) {')
	assert body.contains('return holder->value;'), body
	assert !body.contains('memdup'), body
}

fn check_heap_escaping_amp_reassign_source_c(c_source string) {
	body := c_fn_body(c_source, 'i64* make(void) {')
	assert body.contains('i64* b ='), body
	assert !body.contains('p = &b;'), body
}

fn test_result_return_payloads() {
	run_array_and_result_cases(result_return_payload_cases())
}

fn result_return_payload_cases() []TransformFixture {
	return [
		TransformFixture{'imported_result_array_return_or', "module main

import pat

fn main() {
	lines := pat.from_path() or { panic(err.msg()) }
	assert lines == ['ok']
	println(lines[0])
}
", 'ok'},
		TransformFixture{'result_multi_return_match_branch_unwrap', "fn left_pair() !(int, string) {
	return 1, 'left'
}

fn right_pair() !(int, string) {
	return 2, 'right'
}

fn choose(kind Kind) !(int, string) {
	return match kind {
		.left {
			left_pair()!
		}
		.right {
			right_pair()!
		}
	}
}

fn main() {
	n, label := choose(.right) or { panic(err.msg()) }
	println(int_str(n) + ':' + label)
}
", '2:right'},
		TransformFixture{'result_multi_return_match_imported_payload', "module main

import m

struct Wrap {
	kind  Kind
	inner m.Inner
}

fn (wrap Wrap) choose() !(m.Match, []string) {
	return match wrap.kind {
		.left {
			wrap.inner.pair('left')!
		}
		.right {
			wrap.inner.pair('right')!
		}
	}
}

fn main() {
	wrap := Wrap{
		kind:  .right
		inner: m.Inner{
			n: 2
		}
	}
	mat, groups := wrap.choose() or { panic(err.msg()) }
	println(int_str(mat.n) + ':' + groups[0])
}
", '2:right'},
	]
}

fn test_ownership_dispatch_and_copies() {
	v_bin := build_v_review_transform_ownership()
	run_good_module_batch_with_flags(v_bin, 'ownership_dispatch_and_copies', '-ownership', [
		TransformFixture{'string_to_owned_ownership_cgen', "fn main() {
	name := 'owned'.to_owned()
	copy := name.to_owned()
	println(copy)
}
", 'owned'},
		TransformFixture{'generic_interface_log_debug_dispatch', "import log

interface Sink {
	binary_data()
}

struct Box[T] {}

fn (mut b Box[T]) binary_data() {
	_ = b
	log.debug('hidden')
}

struct Runner {}

fn (mut r Runner) run(mut s Sink) {
	_ = r
	s.binary_data()
}

struct Worker {
mut:
	runner Runner
}

fn main() {
	mut worker := Worker{
		runner: Runner{}
	}
	mut b := Box[int]{}
	worker.runner.run(mut b)
	println('ok')
}
", 'ok'},
		TransformFixture{'generic_interface_mut_pointer_dispatch', 'interface Writer[T] {
	write(mut value T) !bool
}

struct Text {
mut:
	value string
}

struct Count {
	padding [7]u8
mut:
	value int
}

struct TextWriter {}
struct CountWriter {}

fn (_ TextWriter) write(mut value Text) !bool {
	value.value = "done"
	return true
}

fn (_ CountWriter) write(mut value Count) !bool {
	value.value = 42
	return true
}

fn apply[T](writer &Writer[T], mut value T) !bool {
	return writer.write(mut value)
}

fn main() {
	mut text := Text{
		value: "before"
	}
	mut count := Count{
		value: 1
	}
	assert (apply(TextWriter{}, mut text) or { panic(err.msg()) })
	assert (apply(CountWriter{}, mut count) or { panic(err.msg()) })
	println(text.value + ":" + int_str(count.value))
}
', 'done:42'},
		TransformFixture{'generic_interface_implementer_result_dispatch', 'interface Writer {
mut:
	write(buf []u8) !int
}

struct Buffer {}

fn (mut b Buffer) write(buf []u8) !int {
	_ = b
	return buf.len
}

struct CounterWriter[W] {
mut:
	inner W
}

fn (mut w CounterWriter[W]) write(buf []u8) !int {
	\$if W is Writer {
		return w.inner.write(buf)
	} \$else {
		return error("not a writer")
	}
}

fn write_len(mut writer Writer) !int {
	return writer.write([u8(1), 2, 3])
}

fn main() {
	mut plain := Buffer{}
	assert (write_len(mut plain) or { panic(err.msg()) }) == 3
	mut counter := CounterWriter[Buffer]{
		inner: Buffer{}
	}
	assert (write_len(mut counter) or { panic(err.msg()) }) == 3
	println("ok")
}
', 'ok'},
	])
}

const owned_method_receiver_fixtures = &TransformRuntimeFixtures{}

const owned_method_receiver_source = 'struct Holder implements IClone {
	text   string
	values []int
}

fn (holder Holder) read() string {
	return holder.text + ":" + int_str(holder.values[0])
}

fn make_holder_reader() fn () string {
	holder := Holder{
		text:   "owned".to_owned()
		values: [7]
	}
	return holder.read
}

fn use_callbacks() {
	holder_cb := make_holder_reader()
	println(holder_cb())
	println(holder_cb())
}

fn make_holder() Holder {
	return Holder{
		text:   "owned".to_owned()
		values: [8]
	}
}

fn main() {
	match arguments()[1] {
		"value" { use_callbacks() }
		"rvalue" {
			callback := make_holder().read
			println(callback())
			println(callback())
		}
		else { panic("unknown fixture") }
	}
}
'

fn run_owned_method_receiver_case(name string) (string, string) {
	mut fixtures := owned_method_receiver_fixtures
	if fixtures.bin == '' {
		fixtures.bin = compile_good_source(build_v_review_transform_ownership(), 'owned_method_receivers',
			'-nocache -ownership', owned_method_receiver_source)
	}
	c_source := os.read_file(fixtures.bin + '.c') or { panic(err) }
	return run_good_binary(fixtures.bin, name, name), c_source
}

fn test_owned_value_receiver_method_closure_clones_and_drops_context() {
	out, c_source := run_owned_method_receiver_case('value')
	reader := c_fn_body(c_source, ' make_holder_reader(void) {')
	assert reader.contains('closure__closure_create_with_data_and_drop('), reader
	assert reader.contains('.receiver = __v_method_receiver_clone_'), reader
	// Check the wrapper and cleanup used by this closure, since both bind Holder.read.
	id := reader.find_between('(void*)_mvwrap_', ',')
	assert id != '', reader
	assert reader.contains('(void*)_mvdrop_${id}'), reader
	wrapper := c_fn_body(c_source, 'static string _mvwrap_${id}(')
	assert wrapper.contains('Holder__read(__v_method_receiver_clone_'), wrapper
	drop := c_fn_body(c_source, 'static void _mvdrop_${id}(')
	assert drop.contains('string__free(&((ctx->receiver).text));'), drop
	assert out == 'owned:7\nowned:7'
}

fn test_owned_rvalue_method_receiver_is_materialized_before_cloning() {
	out, c_source := run_owned_method_receiver_case('rvalue')
	main_body := c_fn_body(c_source, 'int main(int argc, char** argv) {')
	assert main_body.contains('((void*)&__method_receiver_'), main_body
	assert main_body.contains('string__free(&((__method_receiver_'), main_body
	assert !main_body.contains('&(make_holder())'), main_body
	assert out == 'owned:8\nowned:8'
}

fn test_owned_fn_literal_capture_context_has_type_aware_drop() {
	v_bin := build_v_review_transform_ownership()
	source := 'fn exercise() int {
	mut total := 0
	for i in 0 .. 10 {
		text := ("item" + int_str(i)).to_owned()
		values := [i]
		callback := fn [text, values] () int {
			return text.len + values[0]
		}
		total += callback()
	}
	return total
}

fn main() {
	println(int_str(exercise()))
}
'
	out, c_source := run_good_with_c(v_bin, 'owned_fn_literal_capture_context', '-nocache -ownership -gc none', source)
	assert c_source.contains('static void _flctxdrop_'), c_source
	assert c_source.contains('closure__closure_create_with_data_and_drop'), c_source
	assert c_source.contains('string__free(&((*ctx).text));'), c_source
	assert c_source.contains('array__free(&((*ctx).values));'), c_source
	assert out == '95'
}

fn test_array_literal_separator_handling() {
	v_bin := build_v_review_transform()
	run_bad(v_bin, 'array_literal_doubled_comma', 'fn main() {\n\t_ := [1,,2]\n}\n', 'unexpected token `,`, expecting `]`')
}

fn test_imported_values_and_comptime_metadata() {
	v_bin := build_v_review_transform()
	cases := [
		TransformFixture{'imported_struct_field_alias_scope', 'module main

import other

struct Type {
	sym &int @[required]
}

fn main() {
	holder := other.Holder{}
	println(holder.typ)
}
', '0'},
		TransformFixture{'container_import_alias_types', 'module main\n\nimport foo\n\nfn main() {\n\th := foo.make()\n\tmut out := int_str(h.items[0].n) + int_str(h.items[1].n)\n\tif v := h.one {\n\t\tout += int_str(v.n)\n\t}\n\tprintln(out)\n}\n', '127'},
		TransformFixture{'const_len_fixed_array_map_equality', 'module main\n\nimport store\n\nfn main() {\n\tprintln(store.check())\n}\n', 'true'},
		TransformFixture{'comptime_type_condition_module_alias', 'module main\n\nimport foo\n\nfn main() {\n\tprintln(foo.check())\n}\n', 'alias'},
		TransformFixture{'generic_indirections_integer_literals', 'module main\n\nimport probe\n\nfn main() {\n\tn := 7\n\tprintln(int_str(probe.depth(n)))\n\tprintln(int_str(probe.depth(&n)))\n}\n', '0\n1'},
		TransformFixture{'shadowed_minmaxof_calls', 'module main\n\nimport shadow { maxof, minof }\n\nfn main() {\n\tprintln(int_str(maxof[int]()))\n\tprintln(int_str(minof[int]()))\n}\n', '7\n-7'},
		TransformFixture{'comptime_pointer_field_call_return_type', 'module main\n\nimport codec\nimport model\n\nfn main() {\n\tmut context := model.Context{\n\t\tapp: &model.App{}\n\t}\n\tcodec.fill(mut context)\n\tprintln(context.app.value)\n}\n', '42'},
		TransformFixture{'imported_struct_default_constants', 'module main\n\nimport widget\n\nfn main() {\n\tconfig := widget.Config{}\n\tprintln(config.style)\n\tprintln(config.origin.len)\n}\n', 'none\n2'},
		// `main` cannot redeclare the builtin `FieldData`; a module type with that name
		// still has to reflect its own fields, not the builtin metadata struct.
		TransformFixture{'comptime_user_fielddata_metadata', 'module main

import meta

fn main() {
	$for field in meta.FieldData.fields {
		println(field.name)
		println(field.is_pub)
		println(field.is_mut)
		println(field.attrs.join(","))
	}
}
', 'value\ntrue\ntrue\nmain_attr'},
		TransformFixture{'generic_main_default_short_name_collision', 'module main\n\nimport factory\n\nstruct Doc {\n\titems []int\n}\n\nfn main() {\n\tvalue := factory.make[Doc]()\n\tprintln(value.items.len)\n}\n', '0'},
		TransformFixture{'comptime_method_multi_return_guard', 'module main

struct Marker {}

struct Item {}

struct App {}

fn (App) route() Marker {
	return Marker{}
}

fn (App) helper() !(Item, []u8) {
	return Item{}, []u8{}
}

fn inspect[A]() {
	$for method in A.methods {
		$if method.return_type is Marker {
			println(method.name)
		}
	}
}

fn main() {
	inspect[App]()
}
', 'route'},
	]
	mut files := {
		'v.mod':           "Module { name: 'imported_values_and_comptime_metadata' }\n"
		'other/mod.v':     'module other

pub type Type = u32

pub struct Holder {
pub:
	typ Type
}
'
		'bar/bar.v':       'module bar\n\npub struct Baz {\npub:\n\tn int\n}\n'
		'foo/foo.v':       'module foo\n\nimport bar as b\n\npub struct Holder {\npub:\n\titems []b.Baz\n\tone   ?b.Baz\n}\n\npub fn make() Holder {\n\treturn Holder{\n\t\titems: [b.Baz{\n\t\t\tn: 1\n\t\t}, b.Baz{\n\t\t\tn: 2\n\t\t}]\n\t\tone: b.Baz{\n\t\t\tn: 7\n\t\t}\n\t}\n}\n'
		'store/store.v':   "module store\n\nconst n = 2\n\nfn join(a string, b string) string {\n\treturn a + b\n}\n\npub fn check() bool {\n\tmut left := map[string][n]string{}\n\tleft['k'] = [n]string{init: 'ab'.clone()}\n\tmut right := map[string][n]string{}\n\tright['k'] = [n]string{init: join('a', 'b')}\n\treturn left == right\n}\n"
		'foo/check.v':     "module foo\n\ntype ID = int\n\npub fn check() string {\n\t\$if ID is \$alias {\n\t\treturn 'alias'\n\t} \$else {\n\t\treturn 'not alias'\n\t}\n}\n"
		'probe/probe.v':   'module probe\n\npub fn depth[T](value T) int {\n\t_ = value\n\t\$if T.indirections == 0 {\n\t\treturn 0\n\t} \$else \$if T.indirections == 1 {\n\t\treturn 1\n\t}\n\treturn 2\n}\n'
		'shadow/shadow.v': 'module shadow\n\npub fn maxof[T]() int {\n\treturn 7\n}\n\npub fn minof[T]() int {\n\treturn -7\n}\n'
		'model/model.v':   'module model\n\npub struct App {\npub mut:\n\tvalue int\n}\n\npub struct Context {\npub mut:\n\tapp &App\n}\n'
		'codec/codec.v':   'module codec\n\npub fn fill[T](mut value T) {\n\t\$for field in T.fields {\n\t\t\$if field.indirections == 1 {\n\t\t\tmut decoded_ptr := create_ptr(value.\$(field.name))\n\t\t\tdecoded_ptr.value = 42\n\t\t\tvalue.\$(field.name) = decoded_ptr\n\t\t}\n\t}\n}\n\nfn create_ptr[T](_ &T) &T {\n\treturn &T{}\n}\n'
		'widget/widget.v': "module widget\n\npub const no_style = 'none'\npub const origin = [0.0, 0.0]\n\npub struct Config {\npub:\n\tstyle  string = no_style\n\torigin []f64  = origin\n}\n"
		'meta/meta.v':     'module meta

pub struct FieldData {
pub mut:
	@["main_attr"]
	value int
}
'
		'factory/x.v':     'module factory\n\nstruct Doc {\n\tast &int\n}\n\npub fn make[T]() T {\n\treturn T{}\n}\n'
	}
	run_good_main_fixture_project(v_bin, 'imported_values_and_comptime_metadata', cases, mut files)
}

fn test_cyclic_interface_default_does_not_deref_nil_global() {
	v_bin := build_v_review_transform()
	out := run_good_project(v_bin, 'cyclic_interface_default', {
		'v.mod':         "Module { name: 'cyclic_interface_default' }\n"
		'cycle/cycle.v': "module cycle\n\ninterface Named {\n\tid string\n}\n\nconst empty_stack = stack('empty')\n\nstruct Stack {\n\tparent Named = empty_stack\n\tid     string\n}\n\nfn stack(id string) &Stack {\n\treturn &Stack{\n\t\tid: id\n\t}\n}\n\npub fn empty_id() string {\n\treturn empty_stack.id\n}\n"
		'main.v':        "module main\n\nimport cycle\n\nfn main() {\n\t_ = cycle.empty_id()\n\tprintln('alive')\n}\n"
	}, 'main.v')
	assert out == 'alive'
}

fn test_array_repeat_safe_wrapper_compiles_in_prod() {
	v_bin := build_v_review_transform()
	rejected_name := 'array_repeat_to_depth_prod'
	rejected := spawn compile_rejection(v_bin, rejected_name, '-prod', 'fn main() {\n\t_ := [1, 2, 3].repeat_to_depth(2, 0)\n}\n')
	out := run_good_with_flags(v_bin, 'array_repeat_prod', '-prod', 'fn main() {\n\tprintln([1, 2, 3].repeat(2))\n}\n')
	result := rejected.wait()
	check_rejection(rejected_name, result, 'must be called from an `unsafe` block')
	assert out == '[1, 2, 3, 1, 2, 3]'
}

fn test_single_module_test_file_skips_premodule_attributes() {
	v_bin := build_v_review_transform()
	root := os.join_path(review_transform_fixture_dir, 'v_premodule_attr_module_test')
	os.rmdir_all(root) or {}
	os.mkdir_all(os.join_path(root, 'tar')) or { panic(err) }
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "premodule_attr_module_test" }\n') or {
		panic(err)
	}
	os.write_file(os.join_path(root, 'tar', 'reader.v'), 'module tar /* implementation module */\n\nfn reader_value() string {\n\treturn "reader"\n}\n') or {
		panic(err)
	}
	test_file := os.join_path(root, 'tar', 'reader_test.v')
	os.write_file(test_file, '@[has_globals]\n/* block comment before module */\nmodule tar // test module\n\nfn test_reader_value() {\n\tprintln(reader_value())\n}\n') or {
		panic(err)
	}
	bin_path := os.join_path(root, 'reader_test_bin')
	compile := os.exec([v_bin, test_file, '-b', 'c', '-o', bin_path])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin_path])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'reader'
}

fn test_delete_last_empty_array_panics_before_tail_clear() {
	v_bin := build_v_review_transform()
	src := 'fn main() {\n\tmut values := []int{}\n\tvalues.delete_last()\n\tprintln("after")\n}\n'
	good_src := os.join_path(review_transform_fixture_dir, 'v_delete_last_empty.v')
	os.write_file(good_src, src) or { panic(err) }
	good_bin := os.join_path(review_transform_fixture_dir, 'v_delete_last_empty')
	compile := os.exec([v_bin, '${good_src}', '-b', 'c', '-o', good_bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([good_bin])
	assert run.exit_code != 0, run.output
	assert run.output.contains('array.delete_last: array is empty'), run.output
}

fn test_collection_receiver_evaluation() {
	v_bin := build_v_review_transform()
	run_good_module_batch_with_flags(v_bin, 'collection_receiver_evaluation', '-enable-globals', [
		TransformFixture{'map_literal_str_side_effects', "__global key_calls int\n__global val_calls int\n\nfn next_key() string {\n\tkey_calls++\n\treturn 'k' + int_str(key_calls)\n}\n\nfn next_val() int {\n\tval_calls++\n\treturn val_calls * 10\n}\n\nfn main() {\n\tprintln({\n\t\tnext_key(): next_val()\n\t})\n\tprintln(int_str(key_calls) + ',' + int_str(val_calls))\n}\n", "{'k1': 10}\n1,1"},
		TransformFixture{'map_literal_decl_side_effects', "__global key_calls int\n__global val_calls int\n\nfn next_key() string {\n\tkey_calls++\n\treturn 'key'\n}\n\nfn next_val() int {\n\tval_calls++\n\treturn val_calls * 10\n}\n\nfn main() {\n\tvalues := {\n\t\tnext_key(): next_val()\n\t}\n\tprintln(int_str(values['key']))\n\tprintln(int_str(key_calls) + ',' + int_str(val_calls))\n}\n", '10\n1,1'},
		TransformFixture{'interface_repeat_side_effects', 'interface Thing {
	value() int
}

struct Item {
	n int
}

fn (i Item) value() int {
	return i.n
}

__global repeat_calls int

fn make_item() Thing {
	repeat_calls++
	return Item{
		n: repeat_calls
	}
}

fn main() {
	items := [make_item()].repeat(3)
	println(int_str(repeat_calls))
	println(int_str(items[0].value() + items[1].value() + items[2].value()))
}
', '1\n3'},
		TransformFixture{'last_lvalue_side_effecting_receiver', '__global receiver_calls int

fn next() int {
	index := receiver_calls
	receiver_calls++
	return index
}

fn main() {
	mut arrays := [[[1, 2]], [[3, 4]]]
	arrays[next()].last() << 9
	println(int_str(receiver_calls))
	println(arrays[0])
	println(arrays[1])
}
', '1\n[[1, 2, 9]]\n[[3, 4]]'},
	])
}

fn test_parallel_monomorphization_grows_uneven_worker_regions() {
	$if windows {
		return
	}
	v_bin := build_v_review_transform()
	mut declarations := []string{cap: 40}
	mut calls := []string{cap: 40}
	for i in 0 .. 40 {
		declarations << 'struct MonoGrow${i} { value int }'
		calls << '\ttotal += outer(MonoGrow${i}{value: ${i}})'
	}
	src := '${declarations.join('\n')}\n\nfn inner[T](value T) int {\n\t_ = value\n\treturn 1\n}\n\nfn outer[T](value T) int {\n\treturn inner(value)\n}\n\nfn main() {\n\tmut total := 0\n${calls.join('\n')}\n\tprintln(total)\n}\n'
	out :=
		run_good_with_env(v_bin, 'parallel_monomorph_grow', 'VJOBS=4 V3_TEST_MONOMORPH_GROW=1', src)
	assert out == '40'
}

fn test_parallel_monomorphization_expands_single_seed() {
	$if windows {
		return
	}
	v_bin := build_v_review_transform()
	mut declarations := []string{cap: 40}
	mut calls := []string{cap: 40}
	for i in 0 .. 40 {
		declarations << 'struct MonoSeed${i} {}'
		calls << '\ttotal += inner(MonoSeed${i}{})'
	}
	src := '${declarations.join('\n')}\n\nfn inner[T](value T) int {\n\t_ = value\n\treturn 1\n}\n\nfn seed[T]() int {\n\t_ = T{}\n\tmut total := 0\n${calls.join('\n')}\n\treturn total\n}\n\nfn main() {\n\tprintln(seed[MonoSeed0]())\n}\n'
	out := run_good_with_env(v_bin, 'parallel_monomorph_single_seed', 'VJOBS=4', src)
	assert out == '40'
}

fn test_parallel_monomorphization_registers_worker_fixed_array_signatures() {
	$if windows {
		return
	}
	v_bin := build_v_review_transform()
	mut declarations := []string{cap: 40}
	mut calls := []string{cap: 40}
	for i in 0 .. 40 {
		declarations << 'struct MonoSignature${i} {}'
		calls << '\ttotal += fixed_pair(MonoSignature${i}{})[0]'
	}
	src := '${declarations.join('\n')}\n\nfn fixed_pair[T](value T) [2]int {\n\t_ = value\n\treturn [1, 2]!\n}\n\nfn main() {\n\tmut total := 0\n${calls.join('\n')}\n\tprintln(total)\n}\n'
	out := run_good_with_env(v_bin, 'parallel_monomorph_signatures', 'VJOBS=4', src)
	assert out == '40'
}

fn test_runtime_type_index_collisions() {
	run_type_collision_cases(runtime_type_index_collision_cases())
}

fn runtime_type_index_collision_cases() []TransformFixture {
	return [
		TransformFixture{'boxed_container_runtime_type_index_hash_collisions', 'struct Aaxtc {}
struct Abddb {}

fn main() {
	left := Value([Aaxtc{}])
	right := Value([Abddb{}])
	println(left.type_idx() != right.type_idx())
}
', 'true'},
		TransformFixture{'runtime_type_index_hash_collisions', 'struct ULz {}
struct AAbA {}
struct Uc {}
struct ACRB {}

type Pair = ULz | AAbA

fn main() {
	left := Pair(ULz{})
	right := Pair(AAbA{})
	first := Value(Uc{})
	second := Value(ACRB{})
	println(left.type_idx() != right.type_idx())
	println(first.type_idx() != second.type_idx())
}
', 'true\ntrue'},
		TransformFixture{'late_generic_runtime_type_index_hash_collisions', 'struct Dxw {}
struct Kdd {}

struct Box[T] {
	value T
}

fn type_index[T](value T) int {
	boxed := Value(value)
	return boxed.type_idx()
}

fn main() {
	left := type_index(Box[Dxw]{
		value: Dxw{}
	})
	right := type_index(Box[Kdd]{
		value: Kdd{}
	})
	println(left != right)
}
', 'true'},
	]
}

fn test_hierarchical_import_runtime_inits_before_importer_init() {
	v_bin := build_v_review_transform()
	out := run_good_project_with_flags(v_bin, 'hierarchical_runtime_init_order', '-enable-globals', {
		'main.v':            'module main\n\nimport foo.user\nimport bar as shortbar\n\nfn main() {\n\t_ := shortbar.value()\n\tprintln(int_str(user.value()))\n}\n'
		'foo/user/user.v':   'module user\n\nimport foo.bar as foobar\n\n__global seen int\n\nfn init() {\n\tseen = foobar.value() + 1\n}\n\npub fn value() int {\n\treturn seen\n}\n'
		'foo/bar/bar.v':     'module bar\n\n__global flag = make_flag()\n\nfn make_flag() int {\n\treturn 40\n}\n\npub fn value() int {\n\treturn flag\n}\n'
		'bar/bar.v':         'module bar\n\n__global flag = make_flag()\n\nfn make_flag() int {\n\treturn 3\n}\n\npub fn value() int {\n\treturn flag\n}\n'
		'unrelated/other.v': 'module other\n\npub fn value() int {\n\treturn 0\n}\n'
	}, 'main.v')
	assert out == '41'
}

fn test_vmodroot_c_flag_preserves_project_path_with_spaces() {
	v_bin := build_v_review_transform()
	root := os.join_path(review_transform_fixture_dir, 'v3 flag pseudo path project')
	os.rmdir_all(root) or {}
	defer {
		os.rmdir_all(root) or {}
	}
	write_project_file(root, 'v.mod', "Module { name: 'flag_pseudo_path' }\n")
	write_project_file(root, 'main.v', 'module main\n\n#flag -I @VMODROOT/include -D FEATURE\n#insert "flag_value.c"\n\nfn C.flag_value() int\n\nfn main() {\n\tprintln(int_str(C.flag_value()))\n}\n')
	write_project_file(root, 'include/flag_value.c', '#include <flag_value.h>\n\nstatic inline int flag_value(void) {\n\treturn flag_value_inner();\n}\n')
	write_project_file(root, 'include/flag_value.h', 'static inline int flag_value_inner(void) {\n\treturn 57;\n}\n')
	bin := os.join_path(review_transform_fixture_dir, 'v_flag_pseudo_path')
	compile :=
		os.exec([v_bin, os.join_path(root, 'main.v'), '-b', 'c', '-o', bin])
	assert compile.exit_code == 0, compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == '57'
}

fn test_imported_header_tree_uses_real_stdint_with_inttypes() {
	v_bin := build_v_review_transform()
	outer_name := 'v_import_inttypes_outer.h'
	inner_name := 'v_import_inttypes_inner.h'
	outer_path := os.join_path(review_transform_fixture_dir, outer_name)
	inner_path := os.join_path(review_transform_fixture_dir, inner_name)
	os.write_file(outer_path, '#import "${inner_name}"\n') or { panic(err) }
	os.write_file(inner_path, '#include <inttypes.h>\n#include <stdint.h>\ntypedef uint64_t ImportedWord;\n') or {
		panic(err)
	}
	defer {
		os.rm(outer_path) or {}
		os.rm(inner_path) or {}
	}
	c_source := gen_c_from_source(v_bin, 'imported_header_inttypes_scan', '#insert "${outer_name}"

fn main() {}
')
	assert c_source.contains('#include <inttypes.h>'), c_source
	assert c_source.contains('#include <stdint.h>'), c_source
	assert !c_source.contains('#define __V_HEADERLESS_STDINT_H'), c_source
}

fn check_optional_append_to_shared_array_autolock_c(c_source string) {
	body := c_fn_body(c_source, 'void optional_append_to_shared_array_autolock_c(void) {')
	push_idx := body.index('_v_ap(') or { -1 }
	assert push_idx >= 0, body
	lock_idx := body[..push_idx].last_index('sync__RwMutex__lock(') or { -1 }
	assert lock_idx >= 0, body
	unlock_rel := body[push_idx..].index('sync__RwMutex__unlock(') or { -1 }
	assert unlock_rel >= 0, body
}

fn test_comptime_field_generic_calls_keep_resolved_field_types() {
	v_bin := build_v_review_transform()
	out := run_good_project(v_bin, 'comptime_field_resolved_types', {
		'v.mod':         "Module { name: 'comptime_field_resolved_types' }\n"
		'model/model.h': 'typedef struct {\n\tint key;\n\tvoid (*cb)(int);\n} model_event;\n'
		'model/model.v': 'module model\n\n#include "@VMODROOT/model/model.h"\n\npub enum KeyCode {\n\tenter\n}\n\npub type Callback = fn (int)\n\n@[typedef]\npub struct C.model_event {\npub:\n\tkey KeyCode\n\tcb Callback\n}\n\npub type Event = C.model_event\n'
		'codec/codec.v': 'module codec\n\npub fn visit[T](mut value T) {\n\t\$for field in T.fields {\n\t\ttouch(mut value.\$(field.name))\n\t}\n}\n\nfn touch[T](mut value T) {\n\t_ = value\n}\n'
		'main.v':        'module main\n\nimport codec\nimport model\n\nfn main() {\n\tmut event := model.Event{}\n\tcodec.visit(mut event)\n\tprintln(int_str(int(event.key)))\n}\n'
	}, 'main.v')
	assert out == '0'
}

fn check_imported_struct_default_fn_alias(c_source string) {
	assert !c_source.contains('(Callback)'), c_source
}

const json2_runtime_fixtures = &TransformRuntimeFixtures{}

fn run_json2_cases(cases []TransformFixture) {
	mut fixtures := json2_runtime_fixtures
	if fixtures.bin == '' {
		mut all := json2_module_field_cases()
		all << json2_type_homonym_cases()
		mut files := {
			'model/model.v':     'module model\n\npub type Values = map[string]int\n\npub struct Config {\npub mut:\n\tvalues Values\n}\n'
			'discord/packet.v':  'module discord\n\nimport x.json2\n\npub struct Packet {\npub:\n\tvalue int\n}\n\npub fn encode_packet(value int) string {\n\treturn json2.encode[Packet](Packet{\n\t\tvalue: value\n\t})\n}\n\npub fn decode_packet(src string) !Packet {\n\treturn json2.decode[Packet](src)!\n}\n'
			'discord/discord.v': 'module discord\n\npub struct Discord {\npub:\n\tname string\n}\n'
			'event.v':           'struct Event {\n\tvalue int\n}\n'
		}
		fixtures.bin = compile_good_main_fixture_project(build_v_review_transform(),
			'json2_field_types_and_homonyms', all, mut files)
	}
	run_module_cases(fixtures.bin, cases)
}

fn test_json2_module_field_types() {
	run_json2_cases(json2_module_field_cases())
}

fn json2_module_field_cases() []TransformFixture {
	return [
		TransformFixture{'json2_c_alias_field_types', 'import sokol.sapp
import x.json2

fn main() {
	event := json2.decode[sapp.Event]("{}") or { sapp.Event{} }
	println(int_str(int(event.frame_count)))
}
', '0'},
		TransformFixture{'json2_reflected_map_alias', 'module main

import model
import x.json2

fn main() {
	config := json2.decode[model.Config](r\'{"values":{"answer":42}}\') or { panic(err.msg()) }
	println(config.values["answer"])
}
', '42'},
		TransformFixture{'json2_any_map_value', 'import x.json2

fn main() {
	values := json2.decode[map[string]json2.Any](r\'{"ok":true}\') or { panic(err.msg()) }
	println(values["ok"] or { json2.Any(false) })
}
', 'true'},
		TransformFixture{'json2_explicit_generic_calling_module', 'module main

import discord

fn main() {
	src := discord.encode_packet(42)
	decoded := discord.decode_packet(src) or { panic(err.msg()) }
	println(decoded.value)
}
', '42'},
	]
}

fn test_json2_reflected_fields_keep_independent_decoder_specializations() {
	v_bin := build_v_review_transform()
	src_file := os.join_path(review_transform_fixture_dir, 'v_json2_reflected_independent_field_decoders.v')
	c_file := os.join_path(review_transform_fixture_dir, 'v_json2_reflected_independent_field_decoders.c')
	os.write_file(src_file, 'import x.json2\n\nstruct Result {\n\tvalue int\n}\n\nstruct Weather {\n\tlang string\n\tresult Result\n}\n\nfn main() {\n\t_ := json2.decode[Weather](r\'{"lang":"en","result":{"value":42}}\')!\n}\n') or {
		panic(err)
	}
	compile := os.exec([v_bin, '-nocache', src_file, '-b', 'c', '-o', c_file])
	assert compile.exit_code == 0, compile.output
	c_code := os.read_file(c_file) or { '' }
	// Each field is decoded by the helper specialized for its own type.
	assert c_code.contains('json2__Decoder_string__decode_struct_field(decoder, &val->lang'), c_code
	assert c_code.contains('json2__Decoder_Result__decode_struct_field(decoder, &val->result'), c_code
	// The inlined decode wrapper forwards the reflected field directly.
	body := c_fn_body(c_code, '__v_result json2__Decoder_Result__decode_struct_field(json2__Decoder* decoder, main__Result* field, bool is_raw, bool is_required, string field_name) {')
	assert body.contains('json2__Decoder_Result__decode_value(decoder, field)'), body
}

fn test_json2_main_and_imported_type_homonyms() {
	run_json2_cases(json2_type_homonym_cases())
}

fn json2_type_homonym_cases() []TransformFixture {
	return [
		TransformFixture{'json2_reflected_main_type_collision', 'module main

import discord
import x.json2

struct Discord {
	value int
}

struct Chat {
	discord_apis []Discord
}

fn main() {
	_ = json2.encode(discord.Discord{})
	chat := json2.decode[Chat](r\'{"discord_apis":[{"value":42}]}\') or { panic(err.msg()) }
	encoded := json2.encode(chat)
	decoded := json2.decode[Chat](encoded) or { panic(err.msg()) }
	println(decoded.discord_apis[0].value)
}
', '42'},
		TransformFixture{'json2_array_main_type_imported_homonym', 'import gg
import x.json2

fn main() {
	_ = json2.encode([gg.Event{}])
	encoded := json2.encode([Event{
		value: 42
	}])
	println(encoded)
}
', '[{"value":42}]'},
		TransformFixture{'json2_decode_main_type_imported_homonym', 'import gg
import x.json2

fn main() {
	_ = json2.decode[gg.Event]("{}") or { gg.Event{} }
	event := json2.decode[Event](r\'{"value":42}\') or { panic(err.msg()) }
	println(event.value)
}
', '42'},
	]
}

const json2_array_and_callback_fixtures = &TransformRuntimeFixtures{}

fn run_json2_array_or_callback_case(name string) string {
	mut fixtures := json2_array_and_callback_fixtures
	if fixtures.bin == '' {
		fixtures.bin = compile_good_project(build_v_review_transform(), 'json2_array_and_callback',
			'', json2_array_and_callback_files(), 'main.v')
	}
	return run_good_binary(fixtures.bin, name, name)
}

fn test_json2_encode_keeps_independent_array_element_specializations() {
	out := run_json2_array_or_callback_case('array')
	assert out == '42'
}

fn test_json2_callback_field_keeps_declaring_module_and_pointer_depth() {
	out := run_json2_array_or_callback_case('callback')
	assert out == 'true'
}

fn json2_array_and_callback_files() map[string]string {
	return {
		'v.mod':         "Module { name: 'json2_callback_field_module' }\n"
		'model/model.v': 'module model\n\npub struct Event {}\n\npub type Callback = fn (voidptr, &Event)\n\npub struct Config {\npub:\n\tcallback Callback\n}\n'
		'main.v':        'module main

import model
import x.json2

struct Event {}

type Callback = fn (voidptr, &Event)

struct Config {
	callback Callback
}

struct PayloadEvent {
	value int
}

struct Payload {
	flags [][]bool
	events []PayloadEvent
}

fn main() {
	match arguments()[1] {
		"array" {
			payload := Payload{
				flags: [[true]]
				events: [PayloadEvent{
					value: 42
				}]
			}
			encoded := json2.encode(payload)
			println(json2.decode[Payload](encoded)!.events[0].value)
		}
		"callback" {
			_ := json2.decode[Config]("{}") or { Config{} }
			config := json2.decode[model.Config]("{}") or { model.Config{} }
			println(config.callback == unsafe { nil })
		}
		else { panic("unknown fixture") }
	}
}
'
	}
}

fn test_parallel_json2_specializations_emit_registered_bodies() {
	v_bin := build_v_review_transform()
	mut declarations := []string{cap: 40}
	mut decodes := []string{cap: 40}
	for i in 0 .. 40 {
		declarations << 'struct Payload${i} {\n\tvalue int\n}'
		decodes << '\tvalue${i} := json2.decode[Payload${i}](r\'{"value":${i}}\')!\n\t_ = json2.encode(value${i})'
	}
	src := 'import discord\nimport x.json2\n\n${declarations.join('\n\n')}\n\nstruct Discord {\n\tvalue int\n}\n\nstruct Chat {\n\tdiscord_apis []Discord\n}\n\nfn main() {\n${decodes.join('\n')}\n\t_ = json2.encode(["hello"])\n\t_ = json2.encode(discord.Discord{})\n\t_ = json2.decode[map[string]bool](r\'{"ok":true}\')!\n\tany_values := json2.decode[map[string]json2.Any](r\'{"ok":true}\')!\n\tassert (any_values["ok"] or { json2.Any(false) }).str() == "true"\n\tchat := Chat{\n\t\tdiscord_apis: [Discord{\n\t\t\tvalue: 42\n\t\t}]\n\t}\n\tencoded := json2.encode(chat)\n\tprintln(json2.decode[Chat](encoded)!.discord_apis[0].value)\n}\n'
	out := run_good_project(v_bin, 'parallel_json2_registered_bodies', {
		'v.mod':             "Module { name: 'parallel_json2_registered_bodies' }\n"
		'discord/discord.v': 'module discord\n\npub struct Discord {\npub:\n\tname string\n}\n'
		'main.v':            src
	}, 'main.v')
	assert out == '42'
}

fn test_parallel_json2_exact_callee_does_not_rebind_main_type_to_imported_homonym() {
	v_bin := build_v_review_transform()
	c_source := gen_c_from_project(v_bin, 'parallel_json2_exact_callee_homonym', {
		'v.mod':             "Module { name: 'parallel_json2_exact_callee_homonym' }\n"
		'discord/discord.v': 'module discord\n\npub struct Discord {\npub:\n\tname string\n}\n'
		// json2 only decodes a struct key by key through `decode_struct_key` when the
		// struct embeds another one.
		'main.v':            'module main\n\nimport discord\nimport x.json2\n\nstruct Base {\n\tid int\n}\n\nstruct Discord {\n\tBase\n\tvalue int\n}\n\nfn main() {\n\t_ = json2.encode(discord.Discord{})\n\tvalue := json2.decode[Discord](r\'{"value":42}\')!\n\tprintln(value.value)\n}\n'
	}, 'main.v')
	assert c_source.contains('decode_struct_key_T_Discord(')
	assert !c_source.contains('decode_struct_key_T_discord__Discord(')
}

struct ArrayMapDropCase {
	name            string
	source          string
	expected        string
	result_variable string = 'selected'
}

struct ArrayMapOriginCases {
	retained    []TransformFixture
	dropped     []TransformFixture
	two_sources []TransformFixture
}

struct ArrayMapCleanupProject {
mut:
	bin           string
	drop_cases    []ArrayMapDropCase
	fixtures      []TransformFixture
	origin_offset int
	origins       ArrayMapOriginCases
	branches      ArrayMapLifetimeCases
	mutators      ArrayMapLifetimeCases
}

const array_map_cleanup_project = &ArrayMapCleanupProject{}

fn build_array_map_cleanup_project() &ArrayMapCleanupProject {
	mut project := array_map_cleanup_project
	if project.bin == '' {
		project.drop_cases = array_map_drop_cases()
		project.fixtures = project.drop_cases.map(TransformFixture{it.name, it.source, it.expected})
		project.fixtures << array_map_defer_cases()
		project.origin_offset = project.fixtures.len
		project.origins = array_map_pointer_origin_cases()
		project.fixtures << project.origins.retained
		project.fixtures << project.origins.dropped
		project.fixtures << project.origins.two_sources
		project.branches = array_map_branch_cases(project.fixtures.len)
		project.fixtures << project.branches.all()
		project.mutators = array_map_mutator_cases(project.fixtures.len)
		project.fixtures << project.mutators.all()
		mut files := module_fixture_files(project.fixtures)
		project.bin = compile_good_module_fixture_project(build_v_review_transform_ownership(),
			'array_map_cleanup', '-ownership', project.fixtures, mut files)
	}
	return project
}

fn array_map_drop_cases() []ArrayMapDropCase {
	return [
		ArrayMapDropCase{
			name:            'array_map_transient_address_drop'
			source:          'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "four"
	}]
}

fn text_len(item &Item) int {
	return item.text.len
}

fn main() {
	lengths := make_items().map(text_len(&it))
	println(lengths)
}
'
			expected:        '[4]'
			result_variable: 'lengths'
		},
		ArrayMapDropCase{
			name:     'array_map_shadowed_nested_alias'
			source:   'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	other := Item{
		text: "other"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut p := unsafe { &external }
			if flag {
				// V forbids shadowing `p`; a distinct nested alias keeps the same shape.
				mut nested := unsafe { &other }
				nested = unsafe { &it }
			}
			p
		}
		else {
			&external
		}
	})
	println(selected[0].text)
}
'
			expected: 'external'
		},
		ArrayMapDropCase{
			name:     'array_map_mutator_alias_overwrite'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) inspect(value &Item) {
	mut pointer := unsafe { value }
	pointer = box.value
	box.value = pointer
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.inspect(unsafe { &it })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
			expected: 'external'
		},
		ArrayMapDropCase{
			name:     'array_map_unrelated_local_aggregate_pointer'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

struct Holder {
	mut:
	external &PointerBox
	local    &PointerBox
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut holder := Holder{
				external: unsafe { &saved }
				local: unsafe { &local }
			}
			holder.local.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
}
'
			expected: '0'
		},
		ArrayMapDropCase{
			name:     'array_map_external_pointer_alias_overwrite'
			source:   'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &saved
			alias = &local
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nexternal'
		},
		ArrayMapDropCase{
			name:     'array_map_transient_mutating_method_arg'
			source:   'struct Item {
	text string
}

struct PointerBox {
	value &Item
}

fn (mut box PointerBox) inspect(value &Item) int {
	return box.value.text.len + value.text.len
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			_ = box.inspect(unsafe { &it })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
			expected: 'external'
		},
		ArrayMapDropCase{
			name:     'array_map_projected_passthrough_parameter'
			source:   'struct Item {
	text string
}

struct PointerPair {
	source &Item
	external &Item
}

fn pass(pair PointerPair) PointerPair {
	return pair
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map(pass(PointerPair{
		source: unsafe { &it }
		external: unsafe { &external }
	}).external)
	println(selected[0].text)
}
'
			expected: 'external'
		},
		ArrayMapDropCase{
			name:     'array_map_nested_alias_overwrite'
			source:   'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut p := unsafe { &external }
			if flag {
				p = unsafe { &it }
				p = unsafe { &external }
			}
			p
		}
		else {
			&external
		}
	})
	println(selected[0].text)
}
'
			expected: 'external'
		},
		ArrayMapDropCase{
			name:     'array_map_helper_external_field'
			source:   'struct Item {
	text string
}

struct PointerPair {
	source   &Item
	external &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn pair(source &Item, external &Item) PointerPair {
	return unsafe {
		PointerPair{
			source: source
			external: external
		}
	}
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map(pair(&it, &external).external)
	println(selected[0].text)
}
'
			expected: 'external'
		},
		ArrayMapDropCase{
			name:            'array_map_unrelated_pointer_result'
			source:          'struct Item {
	text string
}

struct Result {
	external &int
	length   int
}

fn make_items() []Item {
	return [Item{
		text: "four"
	}]
}

fn text_len(item &Item) int {
	return item.text.len
}

fn main() {
	external := 42
	results := make_items().map(Result{
		external: &external
		length:   text_len(&it)
	})
	println(results[0].length)
	println(*results[0].external)
}
'
			expected:        '4\n42'
			result_variable: 'results'
		},
		ArrayMapDropCase{
			name:     'array_map_selected_external_pointer'
			source:   'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map([&it, &external][1])
	println(selected[0].text)
}
'
			expected: 'external'
		},
	]
}

fn test_array_map_drops_temporary_sources_before_moving_results() {
	project := build_array_map_cleanup_project()
	run_module_cases(project.bin, project.fixtures[..project.drop_cases.len])
	c_source := os.read_file(project.bin + '.c') or { panic(err) }
	for i, case in project.drop_cases {
		body := c_fn_body(c_source, 'void fixture_${i}__exercise(void) {')
		compact := body.replace(' ', '').replace('\t', '').replace('\n', '')
		source_drop_pos := compact.index('array__free(&(__map_source_') or { -1 }
		result_move_pos := compact.index('Array${case.result_variable}=') or { -1 }
		assert source_drop_pos >= 0 && source_drop_pos < result_move_pos, '${case.name}: ${body}'
	}
}

fn test_array_map_ownership_fixtures() {
	// One -ownership build covers every array-map fixture; each case still runs on its own.
	run_array_map_ownership_batch('array_map_ownership_fixtures', [
		TransformFixture{
			name:     'array_map_implicit_reference_receiver'
			source:   'struct Item {
	value int
}

fn (item &Item) self() &Item {
	return item
}

fn make_items() []Item {
	return [Item{
		value: 1
	}, Item{
		value: 2
	}]
}

fn main() {
	items := make_items().map(it.self())
	println(items[0].value)
	println(items[1].value)
	println(items[0] == items[1])
}
'
			expected: '1\n2\nfalse'
		},
		TransformFixture{
			name:     'array_map_wrapped_pointer_results'
			source:   'struct Item {
	text string
}

struct PointerBox {
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "four"
	}]
}

fn main() {
	indexed := make_items().map([&it][0])
	selected := make_items().map(PointerBox{
		value: &it
	}.value)
	println(indexed[0].text)
	println(selected[0].text)
}
'
			expected: 'four\nfour'
		},
		TransformFixture{
			name:     'array_map_generic_pointer_result'
			source:   'struct Item {
	text string
}

struct Box[T] {
	value T
}

fn make_items() []Item {
	return [Item{
		text: "four"
	}]
}

fn main() {
	boxes := make_items().map(Box[&Item]{
		value: &it
	})
	println(boxes[0].value.text)
}
'
			expected: 'four'
		},
		TransformFixture{
			name:     'array_map_generic_sum_pointer_result'
			source:   'struct Item {
	text string
}

struct Empty {}

type Maybe[T] = T | Empty

fn make_items() []Item {
	return [Item{
		text: "four"
	}]
}

fn main() {
	values := make_items().map(Maybe[&Item](&it))
	for value in values {
		if value is &Item {
			println(value.text)
		}
	}
}
'
			expected: 'four'
		},
		TransformFixture{
			name:     'array_map_local_pointer_alias'
			source:   'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	values := make_items().map(match flag {
		true {
			p := &it
			q := p
			q
		}
		else {
			&external
		}
	})
	println(values[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_conditional_pointer_alias'
			source:   'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	values := make_items().map(match flag {
		true {
			mut p := unsafe { &external }
			if flag {
				p = unsafe { &it }
			}
			p
		}
		else {
			&external
		}
	})
	println(values[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_branch_local_pointer_alias'
			source:   'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	values := make_items().map(match flag {
		true {
			mut p := unsafe { &external }
			if flag {
				q := unsafe { &it }
				p = q
			}
			p
		}
		else {
			&external
		}
	})
	println(values[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_decl_initializer_pointer_origin'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			changed := replace(mut alias, &saved)
			assert changed
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_assignment_rhs_pointer_origin'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			mut changed := false
			changed = replace(mut alias, &saved)
			assert changed
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_local_aggregate_selector_alias'
			source:   'struct Item {
	text string
}

struct PointerBox {
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			box := PointerBox{
				value: unsafe { &it }
			}
			box.value
		}
		else {
			&external
		}
	})
	indexed := make_items().map(match flag {
		true {
			pointers := [unsafe { &it }]!
			pointers[0]
		}
		else {
			&external
		}
	})
	println(selected[0].text)
	println(indexed[0].text)
}
'
			expected: 'source\nsource'
		},
		TransformFixture{
			name:     'array_map_nested_aggregate_selector_write'
			source:   'struct Item {
	text string
}

struct PointerBox {
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			if flag {
				box = PointerBox{
					value: unsafe { &it }
				}
			}
			box.value
		}
		else {
			&external
		}
	})
	indexed := make_items().map(match flag {
		true {
			mut pointers := [unsafe { &external }]!
			if flag {
				pointers = [unsafe { &it }]!
			}
			pointers[0]
		}
		else {
			&external
		}
	})
	println(selected[0].text)
	println(indexed[0].text)
}
'
			expected: 'source\nsource'
		},
		TransformFixture{
			name:     'array_map_projected_aggregate_origins'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

struct Holder {
	mut:
	box &PointerBox
}

struct Outer {
	holder Holder
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut selector_saved := PointerBox{
		value: unsafe { &external }
	}
	selector_result := make_items().map(match true {
		true {
			outer := Outer{
				holder: Holder{
					box: &selector_saved
				}
			}
			mut holder := outer.holder
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selector_result[0])
	println(selector_saved.value.text)

	mut index_saved := PointerBox{
		value: unsafe { &external }
	}
	index_result := make_items().map(match true {
		true {
			outers := [Outer{
				holder: Holder{
					box: &index_saved
				}
			}]
			mut holder := outers[0].holder
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(index_result[0])
	println(index_saved.value.text)
}
'
			expected: '0\nsource\n0\nsource'
		},
		TransformFixture{
			name:     'array_map_nested_local_selector_chain'
			source:   'struct Item {
	text string
}

struct PointerBox {
	value &Item
}

struct Outer {
	inner PointerBox
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			outer := Outer{
				inner: PointerBox{
					value: unsafe { &it }
				}
			}
			outer.inner.value
		}
		else {
			&external
		}
	})
	println(selected[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_nested_selector_write'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

struct Outer {
	mut:
	inner PointerBox
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut outer := Outer{
				inner: PointerBox{
					value: unsafe { &external }
				}
			}
			outer.inner.value = unsafe { &it }
			outer.inner.value
		}
		else {
			&external
		}
	})
	println(selected[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_nested_mutating_call'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

fn store(mut box PointerBox, value &Item) {
	box.value = value
}

fn (mut box PointerBox) set(value &Item) {
	store(mut box, value)
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.set(unsafe { &it })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_mutator_local_alias'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) set(value &Item) {
	pointer := unsafe { value }
	box.value = pointer
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.set(unsafe { &it })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_direct_selector_write'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.value = unsafe { &it }
			box.value
		}
		else {
			&external
		}
	})
	println(selected[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_direct_index_write'
			source:   'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut pointers := [unsafe { &external }]!
			pointers[0] = unsafe { &it }
			pointers[0]
		}
		else {
			&external
		}
	})
	println(selected[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_dyn_index_write'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	idx := 1
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut holder := [&local, &saved]
			holder[idx].value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_mutating_method_write'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) set(value &Item) {
	box.value = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.set(unsafe { &it })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_mutating_function_write'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

fn set(mut box PointerBox, value &Item) {
	box.value = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			set(mut box, unsafe { &it })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_mutator_or_success'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn may_fail(ok bool) ! {
	if !ok {
		return error("failed")
	}
}

fn (mut box PointerBox) store_or_replace(value &Item, replacement &Item, ok bool) {
	box.value = value
	may_fail(ok) or {
		box.value = replacement
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map(match true {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.store_or_replace(unsafe { &it }, unsafe { &external }, true)
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_all_mutator_targets'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

struct Pair {
mut:
	first  PointerBox
	second PointerBox
}

struct IndexedBox {
mut:
	values []&Item
}

fn route(mut first PointerBox, mut second PointerBox, value &Item) {
	_ = first
	second.value = value
}

fn pick_index() int {
	return 0
}

fn store_at_computed_index(mut box IndexedBox, value &Item) {
	box.values[pick_index()] = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	pairs := make_items().map(match true {
		true {
			mut pair := Pair{
				first: PointerBox{
					value: unsafe { &external }
				}
				second: PointerBox{
					value: unsafe { &external }
				}
			}
			route(mut pair.first, mut pair.second, unsafe { &it })
			pair
		}
		else {
			Pair{
				first:  PointerBox{
					value: unsafe { &external }
				}
				second: PointerBox{
					value: unsafe { &external }
				}
			}
		}
	})
	indexed := make_items().map(match true {
		true {
			mut box := IndexedBox{
				values: [unsafe { &external }]
			}
			store_at_computed_index(mut box, unsafe { &it })
			box
		}
		else {
			IndexedBox{}
		}
	})
	println(pairs[0].second.value.text)
	println(indexed[0].values[0].text)
}
'
			expected: 'source\nsource'
		},
		TransformFixture{
			name:     'array_map_forward_goto_origin'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &saved
			unsafe {
				goto store
			}
			alias = &local
			store:
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_helper_goto_origin'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn store_after_goto(mut box PointerBox, value &Item, replacement &Item) {
	mut local := PointerBox{
		value: unsafe { replacement }
	}
	mut alias := &box
	unsafe {
		goto store
	}
	alias = &local
	store:
	alias.value = unsafe { value }
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			store_after_goto(mut saved, unsafe { &it }, unsafe { &external })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_loop_break_pointer_origins'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := unsafe { &local }
			for {
				alias = unsafe { &saved }
				if true {
					break
				}
				alias = unsafe { &local }
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_labeled_outer_loop_pointer_origin'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut local := PointerBox{
		value: unsafe { &external }
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut alias := unsafe { &local }
			outer: for {
				for {
					alias = unsafe { &saved }
					break outer
				}
				alias = unsafe { &local }
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_condition_pointer_alias_update'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			if replace(mut alias, &saved) {
				alias.value = unsafe { &it }
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_nested_condition_pointer_alias_update'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	flag := true
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			if flag && replace(mut alias, &saved) {
				alias.value = unsafe { &it }
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_infix_operand_pointer_alias_update'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			if replace(mut alias, &saved) == true {
				alias.value = unsafe { &it }
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_match_subject_pointer_alias_update'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			match replace(mut alias, &saved) {
				true { alias.value = unsafe { &it } }
				else {}
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_mutating_method_selector_result'
			source:   'struct Item {
	text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) set(value &Item) {
	box.value = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.set(unsafe { &it })
			box.value
		}
		else {
			unsafe { &external }
		}
	})
	println(selected[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_mutating_function_index_result'
			source:   'struct Item {
	text string
}

fn set(mut values [1]&Item, value &Item) {
	values[0] = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			mut values := [unsafe { &external }]!
			set(mut values, unsafe { &it })
			values[0]
		}
		else {
			unsafe { &external }
		}
	})
	println(selected[0].text)
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_mut_call_pointer_origin'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) {
	target = replacement
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			replace(mut alias, &saved)
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_nested_call_and_dereference_pointer_origin'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn replace(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn consume(changed bool) {
	assert changed
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut nested_saved := PointerBox{
		value: unsafe { &external }
	}
	nested := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			consume(replace(mut alias, &nested_saved))
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	mut dereferenced_saved := PointerBox{
		value: unsafe { &external }
	}
	dereferenced := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			{
				mut slot := &alias
				unsafe {
					*slot = &dereferenced_saved
				}
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	mut direct_saved := unsafe { &external }
	direct := make_items().map(match true {
		true {
			mut slot := &direct_saved
			unsafe {
				*slot = &it
			}
			0
		}
		else {
			0
		}
	})
	println(nested[0])
	println(nested_saved.value.text)
	println(dereferenced[0])
	println(direct[0])
	println(direct_saved.text)
}
'
			expected: '0\nsource\n0\n0\nsource'
		},
		TransformFixture{
			name:     'array_map_external_pointer_in_call_result'
			source:   'struct Item {
text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

struct Holder {
	mut:
	primary   &PointerBox
	secondary &PointerBox
}

fn make_holder(box &PointerBox) Holder {
	return Holder{
		primary: box
		secondary: box
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut holder := make_holder(&saved)
			holder.secondary.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_nested_helper_rebind'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn rebind(mut alias &PointerBox, target &PointerBox) {
	alias = target
}

fn store(mut target &PointerBox, value &Item) {
	target.value = value
}

fn forward(mut target PointerBox, value &Item) {
	local_item := Item{
		text: "local"
	}
	mut local := PointerBox{
		value: unsafe { &local_item }
	}
	mut alias := &local
	rebind(mut alias, &target)
	store(mut alias, value)
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	result := make_items().map(match true {
		true {
			forward(mut saved, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(result[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_external_mutator_escape'
			source:   'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) set(value &Item) {
	box.value = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			saved.set(unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_external_append_escape'
			source:   'struct Item {
text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	mut saved := []&Item{}
	selected := make_items().map(match true {
		true {
			saved << unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved[0].text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_external_pointer_alias'
			source:   'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut alias := &saved
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_external_pointer_in_local_aggregate'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

struct Holder {
	mut:
	box &PointerBox
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut holder := Holder{
				box: unsafe { &saved }
			}
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_conditional_local_aggregate_initializers'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

struct Holder {
mut:
	box &PointerBox
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	mut saved_if := PointerBox{
		value: unsafe { &external }
	}
	selected_if := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut holder := if flag {
				Holder{
					box: unsafe { &saved_if }
				}
			} else {
				Holder{
					box: unsafe { &local }
				}
			}
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	mut saved_match := PointerBox{
		value: unsafe { &external }
	}
	selected_match := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut holder := match flag {
				true {
					Holder{
						box: unsafe { &saved_match }
					}
				}
				else {
					Holder{
						box: unsafe { &local }
					}
				}
			}
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected_if[0])
	println(saved_if.value.text)
	println(selected_match[0])
	println(saved_match.value.text)
}
'
			expected: '0\nsource\n0\nsource'
		},
		TransformFixture{
			name:     'array_map_channel_pointer_sink'
			source:   'struct Item {
text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	saved := chan &Item{cap: 1}
	selected := make_items().map(match true {
		true {
			saved <- unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	retained := <-saved
	println(retained.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_local_channel_alias_sink'
			source:   'struct Item {
text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	saved := chan &Item{cap: 1}
	selected := make_items().map(match true {
		true {
			alias := saved
			alias <- unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	retained := <-saved
	println(retained.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_spawn_pointer_sink'
			source:   'struct Item {
text string
}

fn hold(item &Item, gate chan bool, saved chan string) {
	if <-gate {
		saved <- item.text
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	gate := chan bool{cap: 1}
	saved := chan string{cap: 1}
	selected := make_items().map(match true {
		true {
			spawn hold(unsafe { &it }, gate, saved)
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	gate <- true
	println(<-saved)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_spawn_pointer_receiver'
			source:   'struct Item {
text string
}

fn (item &Item) hold(gate chan bool, saved chan string) {
	if <-gate {
		saved <- item.text
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	gate := chan bool{cap: 1}
	saved := chan string{cap: 1}
	selected := make_items().map(match true {
		true {
			pointer := unsafe { &it }
			spawn pointer.hold(gate, saved)
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	gate <- true
	println(<-saved)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_earlier_argument_target_effect'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn rebind_and_return(mut target &PointerBox, replacement &PointerBox, value &Item) &Item {
	target = replacement
	return value
}

fn store(value &Item, mut target &PointerBox) {
	target.value = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	result := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			store(rebind_and_return(mut alias, &saved, unsafe { &it }), mut alias)
			0
		}
		else {
			0
		}
	})
	println(result[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_expression_child_origin_effect'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn rebind(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn store(mut target &PointerBox, value &Item) bool {
	target.value = value
	return true
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	result := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			_ := rebind(mut alias, &saved) == store(mut alias, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(result[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_multi_assign_pointer_origin'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &saved
			mut other := &local
			alias, other = other, alias
			other.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_multi_assign_rhs_effects'
			source:   'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn rebind(mut target &PointerBox, replacement &PointerBox) int {
	target = replacement
	return 0
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			mut ignored := 0
			ignored, alias.value = rebind(mut alias, &saved), unsafe { &it }
			ignored
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_external_pointer_in_local_map'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut holder := {
				"box": unsafe { &saved }
			}
			// The key exists. Keep the indexed write so the test tracks its origin.
			unsafe { holder["box"].value = &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_delimiter_map_key'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut holder := {
				"x]": unsafe { &saved }
			}
			key := "x]"
			// The key exists. Keep the indexed write so the test tracks its origin.
			unsafe { holder[key].value = &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_dynamic_local_array_index'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			// Initialize the only slot by index before reading it.
			mut holder := unsafe { [1]&PointerBox{} }
			holder[0] = unsafe { &saved }
			index := 0
			holder[index].value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_dynamic_assignment_replaces_exact_origin'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut local := PointerBox{
		value: unsafe { &external }
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			// Initialize the only slot by index before reading it.
			mut holder := unsafe { [1]&PointerBox{} }
			holder[0] = unsafe { &local }
			index := 0
			holder[index] = unsafe { &saved }
			holder[0].value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_repeated_local_array_initializer'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut holder := []&PointerBox{len: 1, init: unsafe { &saved }}
			holder[0].value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_select_pointer_origins'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	signal := chan bool{cap: 1}
	signal <- true
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := unsafe { &local }
			select {
				<-signal {
					alias = unsafe { &saved }
				}
				else {}
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_select_in_arm_pointer_rebind'
			source:   'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	signal := chan bool{cap: 1}
	signal <- true
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := unsafe { &local }
			select {
				<-signal {
					alias = unsafe { &saved }
					alias.value = unsafe { &it }
				}
				else {}
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_returned_closure_capture'
			source:   'struct Item {
	text string
}

struct Callback {
	run fn () string
}

struct PointerBox {
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected := make_items().map(match flag {
		true {
			box := PointerBox{
				value: unsafe { &it }
			}
			Callback{
				run: fn [box] () string {
					return box.value.text
				}
			}
		}
		else {
			box := PointerBox{
				value: unsafe { &external }
			}
			Callback{
				run: fn [box] () string {
					return box.value.text
				}
			}
		}
	})
	println(selected[0].run())
}
'
			expected: 'source'
		},
		TransformFixture{
			name:     'array_map_invoked_closure_capture'
			source:   'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := &PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			p := unsafe { &it }
			fn [p, mut saved] () {
				saved.value = p
			}()
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_loop_carried_pointer_origin'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			for _ in 0 .. 2 {
				alias.value = unsafe { &it }
				alias = &saved
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_loop_carried_helper_origin'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn store_on_second_iteration(mut box PointerBox, value &Item, replacement &Item) {
	mut local := PointerBox{
		value: unsafe { replacement }
	}
	mut alias := &local
	for _ in 0 .. 2 {
		alias.value = unsafe { value }
		alias = &box
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			store_on_second_iteration(mut saved, unsafe { &it }, unsafe { &external })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_conditional_continue_helper_origin'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn store_after_continue(mut box PointerBox, value &Item, replacement &Item) {
	mut local := PointerBox{
		value: unsafe { replacement }
	}
	mut alias := &local
	for i in 0 .. 2 {
		alias.value = unsafe { value }
		alias = &box
		if i == 0 {
			continue
		}
		alias = &local
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			store_after_continue(mut saved, unsafe { &it }, unsafe { &external })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
		TransformFixture{
			name:     'array_map_break_helper_origin'
			source:   'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn store_after_break(mut box PointerBox, value &Item, replacement &Item) {
	mut local := PointerBox{
		value: unsafe { replacement }
	}
	mut alias := &local
	mut i := 0
	for i = 0; i < 1; alias = &local {
		alias = &box
		break
	}
	alias.value = unsafe { value }
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			store_after_break(mut saved, unsafe { &it }, unsafe { &external })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
			expected: '0\nsource'
		},
	])
}

fn test_array_map_keeps_temporary_source_through_dump_result() {
	v_bin := build_v_review_transform_ownership()
	source := 'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "four"
	}]
}

fn main() {
	values := make_items().map(dump(&it))
	println(values[0].text)
}
'
	c_source := gen_c_from_source_with_flags(v_bin, 'array_map_dump_pointer_result_c', '-ownership', source)
	main_body := c_fn_body(c_source, 'int main(int argc, char** argv) {')
	assert !main_body.contains('array__free(&(__map_source_'), main_body
}

fn array_map_pointer_origin_cases() ArrayMapOriginCases {
	struct_update_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

struct Holder {
mut:
	box   &PointerBox
	other int
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved_inherited := PointerBox{
		value: unsafe { &external }
	}
	selected_inherited := make_items().map(match true {
		true {
			base := Holder{
				box: unsafe { &saved_inherited }
			}
			mut holder := Holder{
				...base
				other: 1
			}
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	mut saved_overridden := PointerBox{
		value: unsafe { &external }
	}
	selected_overridden := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			base := Holder{
				box: unsafe { &saved_overridden }
			}
			mut holder := Holder{
				...base
				box: unsafe { &local }
			}
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected_inherited[0])
	println(saved_inherited.value.text)
	println(selected_overridden[0])
	println(saved_overridden.value.text)
}
'

	conditional_initializer_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	flag := true
	selected_if := make_items().map(match true {
		true {
			mut local_a := PointerBox{
				value: unsafe { &external }
			}
			mut local_b := PointerBox{
				value: unsafe { &external }
			}
			mut alias := if flag { unsafe { &local_a } } else { unsafe { &local_b } }
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	selected_match := make_items().map(match true {
		true {
			mut local_a := PointerBox{
				value: unsafe { &external }
			}
			mut local_b := PointerBox{
				value: unsafe { &external }
			}
			mut alias := match flag {
				true { unsafe { &local_a } }
				else { unsafe { &local_b } }
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected_if[0])
	println(selected_match[0])
}
'

	call_result_source := 'struct Item {
text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

struct Holder {
	mut:
	primary   &PointerBox
	secondary &PointerBox
}

fn make_holder(primary &PointerBox, secondary &PointerBox) Holder {
	return Holder{
		primary: primary
		secondary: secondary
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut holder := make_holder(&saved, &local)
			holder.secondary.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'

	deferred_write_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	saved := &PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			defer {
				alias.value = unsafe { &it }
			}
			alias = saved
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'

	mutator_alias_source := 'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) set(value &Item) {
	mut pbox := &box
	pbox.value = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map(match true {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.set(unsafe { &it })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
	aggregate_source := mutator_alias_source.replace('mut pbox := &box\n\tpbox.value = value', 'tmp := PointerBox{\n\t\tvalue: unsafe { value }\n\t}\n\tbox.value = tmp.value')
	assert aggregate_source != mutator_alias_source

	inherited_field_source := 'struct Item {
	text string
}

struct PointerBox {
	value &Item
	other int
}

fn make_items() []Item {
	return [Item{
		text: "four"
	}]
}

fn main() {
	values := make_items().map(PointerBox{
		...PointerBox{
			value: &it
		}
		other: 1
	}.value)
	println(values[0].text)
}
'

	slice_backing_source := 'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := [unsafe { &external }]
	selected := make_items().map(match true {
		true {
			mut alias := unsafe { saved[..] }
			alias[0] = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved[0].text)
}
'

	for_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			mut i := 0
			for alias = &saved; i < 1; alias = &local {
				alias.value = unsafe { &it }
				i++
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'

	continue_post_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			local := Item{
				text: "local"
			}
			mut local_box := PointerBox{
				value: unsafe { &local }
			}
			mut alias := &local_box
			mut i := 0
			for i = 0; i < 1; alias = &local_box {
				alias = &saved
				i++
				continue
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
}
'

	aggregate_join_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

struct Holder {
mut:
	box &PointerBox
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn fallback_holder() !Holder {
	return error("fallback")
}

fn main() {
	external := Item{
		text: "external"
	}
	mut or_saved := PointerBox{
		value: unsafe { &external }
	}
	mut comptime_saved := PointerBox{
		value: unsafe { &external }
	}
	_ := make_items().map(match true {
		true {
			mut or_holder := fallback_holder() or {
				Holder{
					box: &or_saved
				}
			}
			mut comptime_holder := $if true {
				Holder{
					box: &comptime_saved
				}
			} $else {
				Holder{
					box: &or_saved
				}
			}
			or_holder.box.value = unsafe { &it }
			comptime_holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(or_saved.value.text)
	println(comptime_saved.value.text)
}
'

	retained_cases := [
		TransformFixture{'array_map_deferred_exit_origin', deferred_write_source, '0\nsource'},
		TransformFixture{'array_map_mutator_target_alias', mutator_alias_source, 'source'},
		TransformFixture{'array_map_mutator_aggregate_source', aggregate_source, 'source'},
		TransformFixture{'array_map_assoc_pointer_result', inherited_field_source, 'four'},
		TransformFixture{'array_map_external_slice_backing', slice_backing_source, '0\nsource'},
		TransformFixture{'array_map_c_for_pointer_origin', for_source, '0\nsource'},
		TransformFixture{'array_map_aggregate_join_origins', aggregate_join_source, 'source\nsource'},
	]
	dropped_cases := [
		TransformFixture{'array_map_call_result_per_field_origin', call_result_source, '0\nexternal'},
		TransformFixture{'array_map_c_for_continue_post_pointer_origin', continue_post_source, '0'},
	]
	struct_update := TransformFixture{'array_map_struct_update_pointer_origins', struct_update_source, '0\nsource\n0\nexternal'}
	conditional_initializers := TransformFixture{'array_map_local_conditional_pointer_initializers', conditional_initializer_source, '0\n0'}
	return ArrayMapOriginCases{
		retained:    retained_cases
		dropped:     dropped_cases
		two_sources: [struct_update, conditional_initializers]
	}
}

fn test_array_map_tracks_pointer_origins_across_storage_and_control_flow() {
	project := build_array_map_cleanup_project()
	origins := project.origins
	run_module_cases(project.bin, project.fixtures[project.origin_offset..project.branches.offset])
	c_source := os.read_file(project.bin + '.c') or { panic(err) }
	assert_array_map_source_lifetimes(c_source, project.origin_offset, []TransformFixture{}, origins.retained)

	drop_offset := project.origin_offset + origins.retained.len
	for i, case in origins.dropped {
		module_name := 'fixture_${drop_offset + i}'
		body := c_fn_body(c_source, 'void ${module_name}__exercise(void) {')
		compact := body.replace(' ', '').replace('\t', '').replace('\n', '')
		assert compact.contains('array__free(&(__map_source_'), '${case.name}: ${body}'
	}
	for i, case in origins.two_sources {
		module_name := 'fixture_${drop_offset + origins.dropped.len + i}'
		body := c_fn_body(c_source, 'void ${module_name}__exercise(void) {')
		compact := body.replace(' ', '').replace('\t', '').replace('\n', '')
		// A source can be freed both after its loop and on early exit. Track each by name.
		mut sources := []string{}
		for part in compact.split('Array__map_source_')[1..] {
			number := part.all_before('=')
			if part.starts_with('${number}=${module_name}__make_items()') {
				sources << '__map_source_${number}'
			}
		}
		assert sources.len == 2, '${case.name}: ${body}'
		first_drop := compact.index('array__free(&(${sources[0]}))') or { -1 }
		second_drop := compact.index('array__free(&(${sources[1]}))') or { -1 }
		if case.name == 'array_map_struct_update_pointer_origins' {
			assert first_drop == -1, 'the inherited `...base` box points into the first source\n${body}'
			assert second_drop >= 0, 'only the overridden box leaves the second source unreferenced\n${body}'
		} else {
			if_result := compact.index('Arrayselected_if=') or { -1 }
			match_result := compact.index('Arrayselected_match=') or { -1 }
			assert first_drop >= 0 && first_drop < if_result, '${case.name}: ${body}'
			assert second_drop > if_result && second_drop < match_result, '${case.name}: ${body}'
		}
	}
}

fn array_map_call_and_return_cases() []TransformFixture {
	return [
		TransformFixture{'array_map_global_pointer_call_result', '@[has_globals]
module main

struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

struct Holder {
mut:
	box &PointerBox
}

__global saved_global_box &PointerBox

fn get_global_holder() Holder {
	return Holder{
		box: saved_global_box
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	saved_global_box = &PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut holder := get_global_holder()
			holder.box.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved_global_box.value.text)
}
', '0\nsource'},
		TransformFixture{'array_map_call_argument_snapshot', 'struct Item {
	text string
}

@[heap]
struct PointerBox {
mut:
	value &Item
}

fn reset(mut target &PointerBox, replacement &PointerBox) bool {
	target = replacement
	return true
}

fn assign(mut target &PointerBox, source &PointerBox, changed bool) {
	if changed {
		target = source
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &saved
			mut target := &local
			assign(mut target, alias, reset(mut alias, &local))
			target.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
', '0\nsource'},
		TransformFixture{'array_map_callback_alias_scope', 'module main

import call_api as api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.invoke(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
', '0\nsource'},
		TransformFixture{'array_map_external_c_call_sink', '#insert "retainer.c"

fn C.retain_item(voidptr)
fn C.get_retained_item() voidptr

struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			C.retain_item(unsafe { &it })
			0
		}
		else {
			0
		}
	})
	retained := unsafe { &Item(C.get_retained_item()) }
	println(selected[0])
	println(retained.text)
}
', '0\nsource'},
		TransformFixture{'array_map_return_element_address', 'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

@[unsafe]
fn first_item() &Item {
	_ := make_items().map(match true {
		true {
			return unsafe { &it }
		}
		else {
			0
		}
	})
	return unsafe { nil }
}

fn main() {
	item := unsafe { first_item() }
	println(item.text)
}
', 'source'},
		TransformFixture{'array_map_indirect_mutator', 'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

type Setter = fn (mut PointerBox, &Item)

fn store(mut box PointerBox, value &Item) {
	box.value = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn apply(setter Setter) {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			setter(mut saved, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}

fn main() {
	apply(store)
}
', '0\nsource'},
	]
}

fn array_map_call_and_return_files(cases []TransformFixture) map[string]string {
	// A module named api would collide with the api aliases in the escape fixtures.
	mut files := {
		'call_api/store.v':     '@[has_globals]
module call_api

pub struct Item {
pub:
	text string
}

__global retained_api_item &Item

pub fn save(value &Item) {
	retained_api_item = value
}

pub fn retained_text() string {
	return retained_api_item.text
}
'
		'call_api/invoke.v':    'module call_api

pub fn invoke(callback fn (&Item), value &Item) {
	alias := unsafe { value }
	unsafe {
		local := Item{
			text: "local"
		}
		// V forbids shadowing `alias`; a distinct inner alias keeps the same scope shape.
		inner_alias := &local
		_ = inner_alias
	}
	callback(alias)
}
'
		'fixture_3/retainer.c': 'static void* retained_item;

static void retain_item(void* value) {
	retained_item = value;
}

static void* get_retained_item(void) {
	return retained_item;
}
'
	}
	for i, case in cases {
		module_name := 'fixture_${i}'
		src := if case.source.contains('module main\n') {
			case.source.replace_once('module main\n', 'module ${module_name}\n')
		} else {
			'module ${module_name}\n\n' + case.source
		}
		files['${module_name}/${case.name}.v'] = src.replace_once('\nfn main()', '\npub fn exercise()')
	}
	return files
}

fn test_array_map_retained_call_and_return_sources() {
	project := build_array_map_escape_project()
	cases := project.fixtures[..project.call_count]
	run_module_cases(project.bin, cases)
	c_source := os.read_file(project.bin + '.c') or { panic(err) }
	for i, case in cases {
		functions := fixture_c_functions(c_source, 'fixture_${i}')
		name := match case.name {
			'array_map_return_element_address' { 'first_item' }
			'array_map_indirect_mutator' { 'apply' }
			else { 'exercise' }
		}
		body := functions[name]
		assert body.contains('__map_source_'), '${case.name}: ${body}'
		compact := body.replace(' ', '').replace('\t', '').replace('\n', '')
		assert !compact.contains('array__free(&(__map_source_'), '${case.name}: ${body}'
	}
}

fn test_array_map_retains_temporary_sources_that_escape() {
	project := build_array_map_escape_project()
	run_module_cases(project.bin, project.fixtures[project.call_count..])
	c_source := os.read_file(project.bin + '.c') or { panic(err) }
	for i, case in project.escapes {
		module_name := 'fixture_${project.call_count + i}'
		mut signature := 'void ${module_name}__exercise(void) {'
		if case.map_function != '' {
			prefix := 'Array ${module_name}__${case.map_function}('
			definitions := c_source.split_into_lines().filter(it.starts_with(prefix) && it.ends_with(' {'))
			assert definitions.len == 1, '${case.name}: missing definition for ${case.map_function}'
			signature = definitions[0]
		}
		body := c_fn_body(c_source, signature)
		assert body.contains('__map_source_'), '${case.name}: map source missing from generated C'
		compact := body.replace(' ', '').replace('\t', '').replace('\n', '')
		assert !compact.contains('array__free(&(__map_source_'), '${case.name}: ${body}'
	}
}

fn array_map_escape_cases() []ArrayMapEscapeCase {
	return [
		ArrayMapEscapeCase{
			name:     'array_map_global_call_sink'
			files:    {
				'main.v': '@[has_globals]
module main

struct Item {
	text string
}

__global retained_direct &Item

fn save(value &Item) {
	retained_direct = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			save(unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(retained_direct.text)
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_global_wrapper_sink'
			files:    {
				'store.v':   '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_global_wrapper &Item

fn save(value &Item) {
	retained_global_wrapper = value
}

pub fn retained_text() string {
	return retained_global_wrapper.text
}
'
				'wrapper.v': 'module api

pub fn keep(value &Item) {
	save(value)
}
'
				'main.v':    'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.keep(unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_callback_wrapper_sink'
			files:    {
				'store.v':  '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_callback_capture &Item

pub fn save(value &Item) {
	retained_callback_capture = value
}

pub fn retained_text() string {
	return retained_callback_capture.text
}
'
				'invoke.v': 'module api

pub fn invoke(callback fn ()) {
	callback()
}
'
				'main.v':   'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			p := unsafe { &it }
			api.invoke(fn [p] () {
				api.save(p)
			})
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_forwarded_callback_wrapper_sink'
			files:    {
				'store.v':  '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_forwarded_callback &Item

pub fn save(value &Item) {
	retained_forwarded_callback = value
}

pub fn retained_text() string {
	return retained_forwarded_callback.text
}
'
				'invoke.v': 'module api

pub fn invoke(callback fn (&Item), value &Item) {
	callback(value)
}
'
				'main.v':   'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.invoke(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_aliased_callback_wrapper_sink'
			files:    {
				'store.v':  '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_aliased_callback &Item

pub fn save(value &Item) {
	retained_aliased_callback = value
}

pub fn retained_text() string {
	return retained_aliased_callback.text
}
'
				'invoke.v': 'module api

pub fn invoke(callback fn (&Item), value &Item) {
	callback_alias := callback
	value_alias := unsafe { value }
	callback_alias(value_alias)
}
'
				'main.v':   'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.invoke(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_helper_rebound_callback_alias'
			files:    {
				'store.v':  '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_rebound_callback &Item

pub fn save(value &Item) {
	retained_rebound_callback = value
}

pub fn retained_text() string {
	return retained_rebound_callback.text
}
'
				'invoke.v': 'module api

fn rebind(mut target &Item, value &Item) {
	target = value
}

pub fn invoke(callback fn (&Item), value &Item) {
	mut local := Item{
		text: "local"
	}
	mut alias := &local
	rebind(mut alias, value)
	callback(alias)
}
'
				'main.v':   'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.invoke(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_explicit_deref_helper_storage'
			files:    {
				'main.v': '@[has_globals]
module main

struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn store(mut target &PointerBox, value &Item) {
	unsafe {
		(*target).value = value
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	mut local := Item{
		text: "local"
	}
	mut target := &PointerBox{
		value: &local
	}
	selected := make_items().map(match true {
		true {
			store(mut target, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(target.value.text)
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_conditional_callback_alias'
			files:    {
				'store.v':  '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_conditional_callback &Item

pub fn save(value &Item) {
	retained_conditional_callback = value
}

pub fn retained_text() string {
	return retained_conditional_callback.text
}
'
				'invoke.v': 'module api

pub fn invoke(callback fn (&Item), value &Item, use_local bool) {
	mut local := Item{
		text: "local"
	}
	mut alias := unsafe { value }
	if use_local {
		alias = &local
	}
	callback(alias)
}
'
				'main.v':   'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.invoke(api.save, unsafe { &it }, false)
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_branch_callback_alias'
			files:    {
				'store.v':  '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_branch_callback &Item

pub fn save(value &Item) {
	retained_branch_callback = value
}

pub fn retained_text() string {
	return retained_branch_callback.text
}
'
				'invoke.v': 'module api

fn ignore(_ &Item) {}

fn maybe_callback() ?fn (&Item) {
	return none
}

pub fn invoke(callback fn (&Item), value &Item, use_callback bool) {
	selected := if use_callback { callback } else { ignore }
	chosen := match use_callback {
		true { selected }
		else { ignore }
	}
	chosen(value)
}

pub fn invoke_or(callback fn (&Item), value &Item) {
	chosen := maybe_callback() or { callback }
	chosen(value)
}

pub fn invoke_goto(callback fn (&Item), value &Item) {
	mut alias := callback
	unsafe {
		goto invoke
	}
	alias = ignore
	invoke:
	alias(value)
}

pub fn invoke_container(callback fn (&Item), value &Item) {
	callbacks := [callback]
	callbacks[0](value)
}
'
				'main.v':   'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.invoke(api.save, unsafe { &it }, true)
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
	or_selected := make_items().map(match true {
		true {
			api.invoke_or(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(or_selected[0])
	println(api.retained_text())
	goto_selected := make_items().map(match true {
		true {
			api.invoke_goto(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(goto_selected[0])
	println(api.retained_text())
	container_selected := make_items().map(match true {
		true {
			api.invoke_container(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(container_selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource\n0\nsource\n0\nsource\n0\nsource'
		},
		ArrayMapEscapeCase{
			name:     'array_map_nested_callback_wrapper_sink'
			files:    {
				'store.v':  '@[has_globals]
module api

pub struct Item {
pub:
	text string
}

__global retained_nested_callback &Item

pub fn save(value &Item) {
	retained_nested_callback = value
}

pub fn retained_text() string {
	return retained_nested_callback.text
}
'
				'invoke.v': 'module api

pub fn invoke1(callback fn (&Item), value &Item) {
	callback(value)
}

pub fn invoke2(callback fn (&Item), value &Item) {
	invoke1(callback, value)
}
'
				'main.v':   'module main

import api

fn make_items() []api.Item {
	return [api.Item{
		text: "source"
	}]
}

fn main() {
	selected := make_items().map(match true {
		true {
			api.invoke2(api.save, unsafe { &it })
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(api.retained_text())
}
'
			}
			expected: '0\nsource'
		},
		ArrayMapEscapeCase{
			name:         'array_map_indirect_call_sink'
			files:        {
				'main.v': '@[has_globals]
module main

struct Item {
	text string
}

__global retained_indirect &Item

fn save(value &Item) {
	retained_indirect = value
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn map_with(callback fn (&Item)) []int {
	return make_items().map(match true {
		true {
			callback(unsafe { &it })
			0
		}
		else {
			0
		}
	})
}

fn main() {
	selected := map_with(save)
	println(selected[0])
	println(retained_indirect.text)
}
'
			}
			expected:     '0\nsource'
			map_function: 'map_with'
		},
	]
}

fn array_map_defer_cases() []TransformFixture {
	loop_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := unsafe { &saved }
			for _ in 0 .. 1 {
				if it.text.len > 0 {
					break
				}
				defer {
					alias.value = unsafe { &it }
				}
				alias = unsafe { &local }
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
	return [
		TransformFixture{'array_map_return_before_late_defer', 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn map_or_return(mut saved PointerBox, early bool) []int {
	return make_items().map(match true {
		true {
			match early {
				true { return [7] }
				false { return [8] }
			}
			defer {
				saved.value = unsafe { &it }
			}
			0
		}
		else {
			0
		}
	})
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	result := map_or_return(mut saved, true)
	println(result[0])
	println(saved.value.text)
}
', '7\nexternal'},
		TransformFixture{'array_map_break_before_late_defer', loop_source, '0\nexternal'},
		TransformFixture{'array_map_continue_before_late_defer', loop_source.replace('\t\t\t\t\tbreak\n', '\t\t\t\t\tcontinue\n'), '0\nexternal'},
		TransformFixture{'array_map_return_expr_deferred_origin', 'struct Item {
text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn rebind_and_return(mut alias &PointerBox, saved &PointerBox) int {
	alias = saved
	return 7
}

fn map_or_return(saved &PointerBox) int {
	_ := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: saved.value
			}
			mut alias := &local
			defer {
				alias.value = unsafe { &it }
			}
			return rebind_and_return(mut alias, saved)
		}
		else {
			0
		}
	})
	return 0
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	result := map_or_return(&saved)
	println(result)
	println(saved.value.text)
}
', '7\nsource'},
	]
}

fn test_array_map_defer_lifetimes_across_exits() {
	project := build_array_map_cleanup_project()
	// Module numbers follow the combined fixture order, even when this test runs alone.
	offset := project.drop_cases.len
	cases := project.fixtures[offset..project.origin_offset]
	run_module_cases(project.bin, cases)
	c_source := os.read_file(project.bin + '.c') or { panic(err) }
	for i, case in cases {
		functions := fixture_c_functions(c_source, 'fixture_${offset + i}')
		name := if case.name.starts_with('array_map_return_') {
			'map_or_return'
		} else {
			'exercise'
		}
		body := functions[name]
		assert body.contains('__map_source_'), '${case.name}: missing map source'
		fixture_code := if case.name == 'array_map_return_expr_deferred_origin' {
			functions.values().join('\n')
		} else {
			body
		}
		compact := fixture_code.replace(' ', '').replace('\t', '').replace('\n', '')
		drops_source := compact.contains('array__free(&(__map_source_')
		assert drops_source == (case.name != 'array_map_return_expr_deferred_origin'), '${case.name}: ${fixture_code}'
	}
}

struct ArrayMapLifetimeCases {
	offset         int
	drop_cases     []TransformFixture
	retained_cases []TransformFixture
	runtime_only   []TransformFixture
}

fn (cases ArrayMapLifetimeCases) all() []TransformFixture {
	return [...cases.drop_cases, ...cases.retained_cases, ...cases.runtime_only]
}

fn (cases ArrayMapLifetimeCases) run(bin string) {
	run_module_cases(bin, cases.all())
	c_source := os.read_file(bin + '.c') or { panic(err) }
	assert_array_map_source_lifetimes(c_source, cases.offset, cases.drop_cases, cases.retained_cases)
}

fn test_array_map_source_lifetime_through_branches() {
	project := build_array_map_cleanup_project()
	project.branches.run(project.bin)
}

fn array_map_branch_cases(offset int) ArrayMapLifetimeCases {
	conditional_source := 'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	flag := true
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			if flag {
				alias = &saved
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
	match_source := conditional_source.replace('if flag {\n\t\t\t\talias = &saved\n\t\t\t}', 'match flag {\n\t\t\t\ttrue { alias = &saved }\n\t\t\t\telse {}\n\t\t\t}')
	assert match_source != conditional_source
	loop_source := conditional_source.replace('if flag {\n\t\t\t\talias = &saved\n\t\t\t}', 'for flag {\n\t\t\t\talias = &saved\n\t\t\t\tbreak\n\t\t\t}')
	assert loop_source != conditional_source
	or_source := conditional_source.replace('fn make_items() []Item {', "fn may_fail() ! {
	return error('failed')
}

fn make_items() []Item {").replace('if flag {\n\t\t\t\talias = &saved\n\t\t\t}', 'may_fail() or {\n\t\t\t\talias = &saved\n\t\t\t}')
	assert or_source != conditional_source

	comptime_alias_source := 'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			$if true {
				alias = &saved
			}
			alias.value = unsafe { &it }
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'
	inactive_comptime_alias_source := comptime_alias_source.replace('\$if true {', '\$if false {')

	comptime_mutator_source := 'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) set(value &Item, fallback &Item) {
	$if true {
		box.value = value
	} $else {
		box.value = fallback
	}
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map(match true {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.set(unsafe { &it }, unsafe { &external })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
	inactive_comptime_mutator_source := comptime_mutator_source.replace('\$if true {', '\$if false {')

	comptime_map_source := 'struct Item {
	text string
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map($if true {
		unsafe { &it }
	} $else {
		unsafe { &external }
	})
	println(selected[0].text)
}
'
	inactive_comptime_map_source := comptime_map_source.replace('\$if true {', '\$if false {')

	labeled_continue_source := 'struct Item {
	text string
}

struct PointerBox {
mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	selected := make_items().map(match true {
		true {
			mut local := PointerBox{
				value: unsafe { &external }
			}
			mut alias := &local
			outer: for _ in 0 .. 1 {
				alias = &local
				for _ in 0 .. 1 {
					alias.value = unsafe { &it }
					alias = &saved
					continue outer
				}
			}
			0
		}
		else {
			0
		}
	})
	println(selected[0])
	println(saved.value.text)
}
'

	drop_cases := [
		TransformFixture{'array_map_comptime_external_pointer_alias_false', inactive_comptime_alias_source, '0\nexternal'},
		TransformFixture{'array_map_comptime_mutator_false', inactive_comptime_mutator_source, 'external'},
		TransformFixture{'array_map_comptime_if_false', inactive_comptime_map_source, 'external'},
		TransformFixture{'array_map_labeled_continue_inner_fixed_point', labeled_continue_source, '0\nexternal'},
	]
	retained_cases := [
		TransformFixture{'array_map_conditional_external_pointer_alias', conditional_source, '0\nsource'},
		TransformFixture{'array_map_match_external_pointer_alias', match_source, '0\nsource'},
		TransformFixture{'array_map_loop_external_pointer_alias', loop_source, '0\nsource'},
		TransformFixture{'array_map_or_external_pointer_alias', or_source, '0\nsource'},
		TransformFixture{'array_map_comptime_external_pointer_alias_true', comptime_alias_source, '0\nsource'},
		TransformFixture{'array_map_comptime_mutator_true', comptime_mutator_source, 'source'},
		TransformFixture{'array_map_comptime_if_true', comptime_map_source, 'source'},
	]
	return ArrayMapLifetimeCases{
		offset:         offset
		drop_cases:     drop_cases
		retained_cases: retained_cases
	}
}

fn test_array_map_drops_temporary_source_after_mutator_storage_overwrite() {
	project := build_array_map_cleanup_project()
	project.mutators.run(project.bin)
}

fn array_map_mutator_cases(offset int) ArrayMapLifetimeCases {
	source := 'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn (mut box PointerBox) set_then_reset(value &Item, replacement &Item) {
	box.value = value
	box.value = replacement
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn main() {
	external := Item{
		text: "external"
	}
	selected := make_items().map(match true {
		true {
			mut box := PointerBox{
				value: unsafe { &external }
			}
			box.set_then_reset(unsafe { &it }, unsafe { &external })
			box
		}
		else {
			PointerBox{
				value: unsafe { &external }
			}
		}
	})
	println(selected[0].value.text)
}
'
	direct_exit_source := 'struct Item {
text string
}

struct PointerBox {
	mut:
	value &Item
}

fn make_items() []Item {
	return [Item{
		text: "source"
	}]
}

fn map_or_return(mut saved PointerBox, early bool) []int {
	return make_items().map(match true {
		true {
			mut local := PointerBox{
				value: saved.value
			}
			mut alias := &saved
			defer {
				alias.value = unsafe { &it }
			}
			if early {
				return [7]
			}
			alias = &local
			0
		}
		else {
			0
		}
	})
}

fn main() {
	external := Item{
		text: "external"
	}
	mut saved := PointerBox{
		value: unsafe { &external }
	}
	result := map_or_return(mut saved, true)
	println(result[0])
	println(saved.value.text)
}
'
	early_return_source := source.replace('box.value = value\n\tbox.value = replacement', 'box.value = value\n\tif true {\n\t\treturn\n\t}\n\tbox.value = replacement')
	assert early_return_source != source
	delegated_source := source.replace('fn (mut box PointerBox) set_then_reset(value &Item, replacement &Item) {\n\tbox.value = value', 'fn (mut box PointerBox) store(value &Item) {\n\tbox.value = value\n}\n\nfn (mut box PointerBox) set_then_reset(value &Item, replacement &Item) {\n\tbox.store(value)')
	assert delegated_source != source
	reverse_delegated_source := source.replace('fn (mut box PointerBox) set_then_reset(value &Item, replacement &Item) {\n\tbox.value = value\n\tbox.value = replacement', 'fn store(mut box PointerBox, value &Item) {\n\tbox.value = value\n}\n\nfn (mut box PointerBox) set_then_reset(value &Item, replacement &Item) {\n\tbox.value = value\n\tstore(mut box, replacement)')
	assert reverse_delegated_source != source
	loop_source := source.replace('box.value = value\n\tbox.value = replacement', 'for {\n\t\tbox.value = value\n\t\tif true {\n\t\t\tbreak\n\t\t}\n\t\tbox.value = replacement\n\t\tbreak\n\t}')
	assert loop_source != source
	deferred_source := source.replace('box.value = value\n\tbox.value = replacement', 'defer {\n\t\tbox.value = value\n\t}\n\tbox.value = replacement')
	assert deferred_source != source
	deferred_exit_alias_source := source.replace('box.value = value\n\tbox.value = replacement', 'mut alias := unsafe { value }\n\tdefer {\n\t\tbox.value = alias\n\t}\n\tif true {\n\t\treturn\n\t}\n\talias = unsafe { replacement }')
	assert deferred_exit_alias_source != source
	nested_deferred_exit_alias_source := source.replace('box.value = value\n\tbox.value = replacement', 'if true {\n\t\tmut local := PointerBox{\n\t\t\tvalue: unsafe { replacement }\n\t\t}\n\t\tmut alias := &local\n\t\tdefer {\n\t\t\talias.value = value\n\t\t}\n\t\talias = &box\n\t}')
	assert nested_deferred_exit_alias_source != source
	late_defer_source := source.replace('box.value = value\n\tbox.value = replacement', 'box.value = value\n\tif value.text.len > 0 {\n\t\treturn\n\t}\n\tdefer {\n\t\tbox.value = replacement\n\t}')
	assert late_defer_source != source
	select_source := source.replace('box.value = value\n\tbox.value = replacement', 'signal := chan bool{cap: 1}\n\tsignal <- true\n\tselect {\n\t\t<-signal {\n\t\t\tbox.value = value\n\t\t}\n\t\telse {\n\t\t\tbox.value = replacement\n\t\t}\n\t}')
	assert select_source != source

	drop_cases := [
		TransformFixture{'array_map_mutator_storage_overwrite', source, 'external'},
		TransformFixture{'array_map_delegated_mutator_storage_overwrite', delegated_source, 'external'},
		TransformFixture{'array_map_reverse_delegated_mutator_storage_overwrite', reverse_delegated_source, 'external'},
	]
	retained_cases := [
		TransformFixture{'array_map_mutator_storage_early_return', early_return_source, 'source'},
		TransformFixture{'array_map_mutator_storage_loop_break', loop_source, 'source'},
		TransformFixture{'array_map_mutator_storage_deferred', deferred_source, 'source'},
		TransformFixture{'array_map_mutator_storage_deferred_exit_alias', deferred_exit_alias_source, 'source'},
		TransformFixture{'array_map_mutator_storage_nested_deferred_exit_alias', nested_deferred_exit_alias_source, 'source'},
		TransformFixture{'array_map_mutator_storage_late_defer', late_defer_source, 'source'},
		TransformFixture{'array_map_mutator_storage_select', select_source, 'source'},
	]
	return ArrayMapLifetimeCases{
		offset:         offset
		drop_cases:     drop_cases
		retained_cases: retained_cases
		// The early return maps in map_or_return, outside the exercise body checked above.
		runtime_only:   [TransformFixture{'array_map_deferred_direct_exit_alias', direct_exit_source, '7\nsource'}]
	}
}

fn test_json_map_sort_ignores_pointer_names_in_the_caller() {
	v_bin := build_v_review_transform()
	source := 'import json2

struct SortReference {
	n int
}

a := &SortReference{n: 1}
b := &SortReference{n: 2}
assert a.n + b.n == 3
value := json2.Any({"b": json2.Any(1), "a": json2.Any(2)})
println(json2.encode(value))
'
	out := run_good(v_bin, 'json_map_sort_pointer_names', source)
	assert out == '{"a":2,"b":1}'
}

fn test_result_unwrapped_sum_collections_compare_semantically() {
	v_bin := build_v_review_transform()
	out := run_good(v_bin, 'result_unwrapped_sum_collection_equality', 'type Value = bool | string

fn values() ![]Value {
	return [Value("ok")]
}

fn value_map() !map[string]Value {
	return {
		"key": Value("ok")
	}
}

fn main() {
	println(values()! == [Value("ok")])
	println(value_map()! == {
		"key": Value("ok")
	})
}
')
	assert out == 'true\ntrue'
}

fn test_autofree_array_map_preserves_v1_sum_value_copy_compatibility() {
	v_bin := build_v_review_transform_ownership()
	out := run_good_with_flags(v_bin, 'autofree_collection_copy_compatibility', '-autofree', 'struct Box {
	value string
}

type Node = Box | int

struct Pos {
	index int
}

fn (mut _ Pos) free() {}

struct Comment {
	text string
	pos  Pos
}

struct RecursiveField {
	name string
	decl RecursiveDecl
}

struct RecursiveDecl {
	fields []RecursiveField
}

fn values() []int {
	return [1, 2]
}

fn has_two() bool {
	if true && values().any(it == 2) {
		return true
	}
	return false
}

fn main() {
	values := [Box{
		value: "ok"
	}]
	nodes := values.map(Node(it))
	println(nodes.len)
	println((nodes[0] as Box).value)
	println(has_two())
	comments := [Comment{
		text: "kept"
	}]
	println(comments.filter(it.text == "kept").len)
	fields := [RecursiveField{
		name: "field"
	}]
	println(fields.filter(it.name == "field").len)
}
')
	assert out == '1\nok\ntrue\n1\n1'
}

fn check_implicit_voidptr_argument_heap_escape(c_source string) {
	body := c_fn_body(c_source, 'void v_register(void) {')
	assert body.contains('main__State* state'), body
	assert body.contains('memdup'), body
}

const logger_collision_fixtures = &TransformRuntimeFixtures{}

fn run_logger_collision_case(name string) string {
	mut fixtures := logger_collision_fixtures
	if fixtures.bin == '' {
		fixtures.bin = compile_good_project(build_v_review_transform(), 'logger_name_collisions',
			'-enable-globals', logger_collision_files(), 'main.v')
	}
	return run_good_binary(fixtures.bin, name, name)
}

fn test_interface_pointer_arg_prefers_current_module_global_over_homonymous_const() {
	out := run_logger_collision_case('interface_pointer')
	assert out == '7\n99'
}

fn test_params_struct_default_prefers_declaring_module_const_over_homonymous_global() {
	out := run_logger_collision_case('params_default')
	assert out == '99\n7'
}

fn logger_collision_files() map[string]string {
	return {
		'v.mod':               "Module { name: 'logger_name_collisions' }\n"
		'api/api.v':           'module api

@[has_globals]

pub interface Logger {
	value() int
}

pub struct Impl {
pub:
	n int
}

pub fn (logger &Impl) value() int {
	return logger.n
}

__global default_logger &Logger

fn init() {
	default_logger = &Impl{
		n: 7
	}
}

fn read(logger &Logger) int {
	return logger.value()
}

pub fn current() int {
	return read(default_logger)
}
'
		'consumer/consumer.v': 'module consumer

import api

pub const default_logger = &api.Impl{
	n: 99
}

pub fn current() int {
	return default_logger.value()
}

pub const fallback_logger = &api.Impl{n: 7}

@[params]
pub struct Opt {
pub:
	logger &api.Logger = fallback_logger
}

pub fn with_params(opt Opt) int {
	return opt.logger.value()
}
'
		'other/other.v':       'module other

import api

__global fallback_logger &api.Logger

fn init() {
	fallback_logger = &api.Impl{n: 99}
}

pub fn current() int {
	return fallback_logger.value()
}
'
		'main.v':              'module main

import api
import consumer
import other

fn main() {
	match arguments()[1] {
		"interface_pointer" {
			println(api.current())
			println(consumer.current())
		}
		"params_default" {
			println(other.current())
			println(consumer.with_params())
		}
		else { panic("unknown fixture") }
	}
}
'
	}
}

fn test_building_v_keeps_valid_match_and_filtered_array_expression_types() {
	v_bin := build_v_review_transform()
	out := run_good_with_flags(v_bin, 'building_v_valid_expression_types', '-building-v -d valid_exprs', 'struct NumberInfo {
	values []int
}

struct NameInfo {
	names []string
}

type Info = NameInfo | NumberInfo

fn item_count(info Info) int {
	return match info {
		NumberInfo { info.values.len }
		NameInfo { info.names.len }
	}
}

fn filtered_path_count() int {
	$if valid_exprs ? {
		first := "one"
		second := ""
		if first.len > 0 {
			paths := [first, second].filter(it.len != 0)
			return paths.len
		}
	}
	return 0
}

fn main() {
	println(item_count(Info(NumberInfo{
		values: [1, 2]
	})))
	println(filtered_path_count())
}
')
	assert out == '2\n1'
}

fn check_shadowed_allocation_helper_fn_value_escape(c_source string) {
	for fn_name in ['make_memdup', 'make_memdup_noscan', 'make_aligned_memdup'] {
		body := c_fn_body(c_source, 'i64* ${fn_name}(void) {')
		assert body.contains('i64* local ='), body
	}
	builtin_body := c_fn_body(c_source, 'i64* make_builtin_memdup(void) {')
	assert builtin_body.contains('i64 local = 44;'), builtin_body
	assert builtin_body.contains('memdup((void*)(&local), (i64)(sizeof(i64)))'), builtin_body
}

fn test_parallel_monomorph_workers_use_disjoint_lifted_literal_names() {
	v_bin := build_v_review_transform()
	out := run_good_with_env(v_bin, 'parallel_monomorph_literal_names', 'VJOBS=4', 'fn apply[T](value T, callback fn (T) int) int {
	return callback(value)
}

fn alpha[T](value T, offset int) int {
	return apply(value, fn [offset] (_ T) int {
		return offset
	})
}

fn beta[T](value T, label string) int {
	return apply(value, fn [label] (_ T) int {
		return label.len
	})
}

fn gamma[T](value T, enabled bool) int {
	return apply(value, fn [enabled] (_ T) int {
		return if enabled { 1 } else { 0 }
	})
}

fn main() {
	println(alpha(1, 7))
	println(beta("x", "four"))
	println(gamma(u64(3), true))
}
')
	assert out == '7\n4\n1'
}

fn test_parallel_transform_lowers_const_map_expansions() {
	$if windows {
		return
	}
	v_bin := build_v_review_transform()
	mut entries := []string{cap: 512}
	for i in 0 .. 512 {
		entries << "'key_${i}': ${i}"
	}
	nested_entries := entries.map('\t\t${it}').join('\n')
	membership_entries := entries.map('\t${it}').join('\n')
	mut conditionals := []string{cap: 300}
	mut arms := []string{cap: 300}
	for i in 0 .. 300 {
		conditionals << 'if false { 0 } else { ${i} }'
		arms << '${i} { ${i} }'
	}
	source := "const large_lookup = {
	'group': {
${nested_entries}
	}
}

const membership_lookup = {
${membership_entries}
}

const conditional_lookup = {
	'value': [${conditionals.join(',\n\t\t')}]
}

const match_lookup = {
	'value': [match 299 {
		${arms.join('\n\t\t')}
		else { -1 }
	}]
}

fn read_large_lookup(key string) int {
	return large_lookup['group'][key]
}

fn has_key(key string) bool {
	return key in membership_lookup
}

fn lacks_key(key string) bool {
	return key !in membership_lookup
}

fn read_conditional_lookup() int {
	return conditional_lookup['value'][299]
}

fn read_match_lookup() int {
	return match_lookup['value'][0]
}

fn main() {
	println(read_large_lookup('key_511'))
	println(has_key('key_511'))
	println(lacks_key('missing'))
	print('conditional ')
	println(read_conditional_lookup())
	print('match ')
	println(read_match_lookup())
}
"
	out := run_good_with_env(v_bin, 'parallel_const_map_expansions', 'VJOBS=4', source)
	assert out == '511\ntrue\ntrue\nconditional 299\nmatch 299'
}

fn test_parallel_transform_lowers_external_const_collection_clone_expansion() {
	$if windows {
		return
	}
	v_bin := build_v_review_transform_ownership()
	mut fields := []string{cap: 256}
	for i in 0 .. 256 {
		fields << '\tfield_${i} string'
	}
	mut readers := []string{cap: 64}
	mut calls := []string{cap: 64}
	for i in 0 .. 64 {
		readers << 'fn read_${i}() int {\n\treturn if clone_lookup.len == 1 { ${i} } else { -10000 }\n}'
		calls << '\ttotal += read_${i}()'
	}
	source := "struct Wide implements IClone {\n${fields.join('\n')}\n}\n\nfn make_items() []Wide {\n\treturn [Wide{\n\t\tfield_255: 'ok'\n\t}]\n}\n\nconst clone_lookup = {\n\t'items': make_items().clone()\n}\n\n${readers.join('\n\n')}\n\nfn main() {\n\tmut total := 0\n${calls.join('\n')}\n\tprintln(total)\n}\n"
	// `IClone` is declared only in ownership builds of the program.
	out := run_good_with_env_and_flags(v_bin, 'parallel_const_collection_clone', 'VJOBS=4',
		'-ownership', source)
	assert out == '2016'
}

fn test_parallel_transform_merges_generic_call_metadata() {
	v_bin := build_v_review_transform()
	mut source := 'fn identity[T](value T) T {\n\treturn value\n}\n\n'
	mut expected := 0
	for i in 0 .. 300 {
		source += 'fn value_${i}() int {\n\treturn identity(${i})\n}\n\n'
		expected += i
	}
	source += 'fn main() {\n\tmut total := 0\n'
	for i in 0 .. 300 {
		source += '\ttotal += value_${i}()\n'
	}
	source += '\tprintln(total)\n}\n'
	out := run_good_with_env(v_bin, 'parallel_transform_generic_calls', 'VJOBS=4', source)
	assert out == expected.str()
}

fn test_test_command_skips_incompatible_single_file() {
	v_bin := build_v_review_transform()
	test_dir := os.join_path(review_transform_fixture_dir, 'v_incompatible_test_${os.getpid()}')
	os.rmdir_all(test_dir) or {}
	os.mkdir_all(test_dir) or { panic(err) }
	defer {
		os.rmdir_all(test_dir) or {}
	}
	test_src := os.join_path(test_dir, 'v_incompatible_windows_test.v')
	os.write_file(test_src, 'module main\n\nfn test_never_checked() {\n\tmissing_symbol()\n}\n') or {
		panic(err)
	}
	result := os.exec([v_bin, '-nocache', '-os', 'linux', 'test', '${test_src}'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('SKIP ${test_src}'), result.output

	backend_test_src := os.join_path(test_dir, 'v_incompatible_backend_test.js.v')
	os.write_file(backend_test_src, 'module main\n\nfn test_never_checked() {\n\tmissing_symbol()\n}\n') or { panic(err) }
	backend_result := os.exec([v_bin, '-nocache', 'test', '${backend_test_src}'])
	assert backend_result.exit_code == 0, backend_result.output
	assert backend_result.output.contains('SKIP ${backend_test_src}'), backend_result.output

	compatible_test_src := os.join_path(test_dir, 'v_compatible_backend_test.c.v')
	os.write_file(compatible_test_src, "module main\n\nfn test_test_command_skips_incompatible_single_file() {\n\tprintln('compatible backend test')\n}\n") or {
		panic(err)
	}
	compatible_result := os.exec([v_bin, '-nocache', 'test', '${compatible_test_src}'])
	assert compatible_result.exit_code == 0, compatible_result.output
	assert !compatible_result.output.contains('SKIP ${compatible_test_src}'), compatible_result.output
	assert compatible_result.output.contains('compatible backend test'), compatible_result.output
}

fn test_test_command_honors_vtest_build_constraint() {
	v_bin := build_v_review_transform()
	test_src := os.join_path(review_transform_fixture_dir, 'v_constrained_test.v')
	os.write_file(test_src, '// vtest build: windows\nmodule main\n\nfn test_never_checked() {\n\tmissing_symbol()\n}\n') or {
		panic(err)
	}
	result := os.exec([v_bin, '-nocache', '-os', 'linux', 'test', '${test_src}'])
	assert result.exit_code == 0, result.output
	assert result.output.contains('SKIP ${test_src}'), result.output
}

fn test_module_can_import_package_with_its_own_short_name() {
	v_bin := build_v_review_transform()
	out := run_good_project(v_bin, 'same_named_import', {
		'v.mod':                        "Module { name: 'same_named_import' }\n"
		'nested/time/same_name_test.v': 'module time

import time

struct Time {
	local int
}

fn test_imported_time_type_is_available() {
	assert time.Time{}.year == 0
	assert Time{}.local == 0
}
'
	}, 'nested/time/same_name_test.v')
	assert out == ''
}

fn test_export_wrapper_uses_declared_header_c_abi() {
	v_bin := build_v_review_transform()
	header := os.join_path(review_transform_fixture_dir, 'v_export_wrapper_c_abi.h')
	os.write_file(header, 'extern int v_exported_int(int value);\n') or { panic(err) }
	out := run_good(v_bin, 'export_wrapper_c_abi', '#include "${header}"

@[export: "v_exported_int"]
fn exported_int(value int) int {
	return value + 1
}

fn main() {
	println(exported_int(6))
}
')
	assert out == '7'
}

fn review_clone_method_fixtures() []TransformFixture {
	return [
		TransformFixture{'incompatible_user_clone_method', 'struct Item {
mut:
	name string
}

fn (mut item Item) clone(force bool) {
	_ = force
	item.name = item.name
}

fn main() {
	item := Item{
		name: "ok"
	}
	mut items := []Item{}
	items << item
	println(items[0].name)
}
', 'ok'},
		TransformFixture{'zero_argument_variadic_clone_method', 'struct Item {
	name string
}

fn (item Item) clone(_ ...bool) Item {
	return Item{
		name: "custom:" + item.name
	}
}

fn main() {
	item := Item{
		name: "ok"
	}
	mut items := []Item{}
	items << item
	println(items[0].name)
	items << item.clone()
	println(items[1].name)
}
', 'ok\ncustom:ok'},
	]
}

const type_collision_fixtures = &TransformRuntimeFixtures{}

fn run_type_collision_cases(cases []TransformFixture) {
	mut fixtures := type_collision_fixtures
	if fixtures.bin == '' {
		mut all := runtime_type_index_collision_cases()
		all << homonymous_declared_type_cases()
		mut files := {
			'value.v':             'interface Value {}
'
			'other/lang.v':        'module other

pub struct Lang {
pub:
	keywords []string
}
'
			'other/locale.v':      'module other

pub enum Locale {
	en
	ru
}
'
			'other/slice_index.v': 'module other

pub enum SliceIndex {
	value
}
'
			'sample/sample.v':     'module sample

pub fn slice_indexes_equal(left SliceIndex, right SliceIndex) bool {
	return left == right
}
'
		}
		fixtures.bin = compile_good_main_fixture_project(build_v_review_transform(),
			'type_collisions', all, mut files)
	}
	run_module_cases(fixtures.bin, cases)
}

fn test_homonymous_declared_types() {
	run_type_collision_cases(homonymous_declared_type_cases())
}

fn homonymous_declared_type_cases() []TransformFixture {
	return [
		TransformFixture{'local_enum_imported_struct_collision', 'module main

import other

enum Lang {
	en
	ru
}

fn lang_name(lang Lang) string {
	return match lang {
		.ru { "ru" }
		.en { "en" }
	}
}

fn main() {
	println(lang_name(.ru))
	_ = other.Lang{}
}
', 'ru'},
		TransformFixture{'local_struct_imported_enum_collision', 'module main

import other

struct Locale {
	code int
}

fn main() {
	println(Locale{code: 7} == Locale{code: 7})
	_ = other.Locale.en
}
', 'true'},
		TransformFixture{'builtin_struct_imported_enum_collision', 'module main

import other
import sample

fn main() {
	left := SliceIndex{value: 7}
	right := SliceIndex{value: 7}
	println(sample.slice_indexes_equal(left, right))
	_ = other.SliceIndex.value
}
', 'true'},
	]
}
