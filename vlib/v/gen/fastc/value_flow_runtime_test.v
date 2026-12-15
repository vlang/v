import os
import time
import v.cmdexec

const fastc_value_flow_root = os.join_path(os.vtmp_dir(),
	'fastc_value_flow_${os.getpid()}_${time.now().unix_nano()}')

const fastc_value_flow_marker = '__fastc_value_flow_case__'

fn testsuite_end() {
	os.rmdir_all(fastc_value_flow_root) or {}
}

fn fastc_value_flow_program() !string {
	root := fastc_value_flow_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	os.mkdir_all(root)!
	cases := {
		'array_capture_clone_depth':       fastc_value_flow_array_capture_clone_depth
		'comptime_field_arguments':        fastc_value_flow_comptime_field_arguments
		'comptime_zero':                   fastc_value_flow_comptime_zero
		'fixed_array_capture':             fastc_value_flow_fixed_array_capture
		'generic_branching_argument':      fastc_value_flow_generic_branching_argument
		'generic_method_or_block':         fastc_value_flow_generic_method_or_block
		'keyword_enum':                    fastc_value_flow_keyword_enum
		'main_type_capture':               fastc_value_flow_main_type_capture
		'nested_callback_alias':           fastc_value_flow_nested_callback_alias
		'or_block_nested_final_statement': fastc_value_flow_or_block_nested_final_statement
		'type_test_flow':                  fastc_value_flow_type_test_flow
	}
	mut dispatch := 'module main
fn C.getenv(&char) &char
fn main() {
	selected := unsafe { C.getenv(c"FASTC_VALUE_FLOW_CASE") }
	if selected == unsafe { nil } { panic("missing FastC value flow case") }
	match unsafe { cstring_to_vstring(selected) } {
'
	for name, source in cases {
		os.write_file(os.join_path(root, '${name}.v'), source)!
		dispatch += '\t\t"${name}" { check_${name}() }\n'
	}
	// Each probe uses its own local state. Delimit its stdout for the wrapper assertions.
	dispatch += '\t\t"local_cases" {\n'
	for name in cases.keys() {
		dispatch += '\t\t\tprintln("${fastc_value_flow_marker}${name}")\n\t\t\tcheck_${name}()\n'
	}
	dispatch += '\t\t\tprintln("${fastc_value_flow_marker}end")\n\t\t}\n'
	dispatch += '\t\telse { panic("unknown FastC value flow case") }\n\t}\n}\n'
	os.write_file(os.join_path(root, 'main.v'), dispatch)!
	// Use the original FastC configuration independently of the outer sanitizer.
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-o', program, root],
		@VEXEROOT, {
			'VFLAGS':  ''
			'VOSARGS': ''
		})
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_value_flow_program(name string) !string {
	program := fastc_value_flow_program()!
	run := cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_VALUE_FLOW_CASE': name
	})
	assert run.exit_code == 0, '${name}: ${run.output}'
	return run.output
}

fn run_fastc_value_flow_case(name string) !string {
	if os.getenv('VTEST_ONLY_FN') != '' {
		return run_fastc_value_flow_program(name)
	}
	output_path := os.join_path(fastc_value_flow_root, 'local_cases.out')
	output := if os.is_file(output_path) {
		os.read_file(output_path)!
	} else {
		combined := run_fastc_value_flow_program('local_cases')!
		assert combined.starts_with(fastc_value_flow_marker), combined
		assert combined.ends_with('${fastc_value_flow_marker}end\n'), combined
		os.write_file(output_path, combined)!
		combined
	}
	marker := '${fastc_value_flow_marker}${name}\n'
	begin := output.index(marker) or { return error('missing output for ${name}: ${output}') }
	start := begin + marker.len
	end := output.index_after(fastc_value_flow_marker, start) or {
		return error('missing end of output for ${name}: ${output}')
	}
	return output[start..end]
}

const fastc_value_flow_array_capture_clone_depth = r'module main
@[heap]
struct Target {
mut:
	active     bool
	generation u64
}
// Same layout size as a string: a pointer followed by two ints.
struct StringSized {
	target     &Target
	generation int
	marker     int
}
// Same layout size as an array: a pointer followed by five ints.
struct ArraySized {
	target &Target
	a      int
	b      int
	c      int
	d      int
	e      int
}
fn check_array_capture_clone_depth() {
    // Ensure these elements trigger both size-based paths in the old clone_to_depth(1).
    assert sizeof(StringSized) == sizeof(string)
    assert sizeof(ArraySized) == sizeof(array)
    mut target := &Target{active: true, generation: 48}
    // An old string-clone interpretation uses generation as a byte count: 8 is in bounds.
    items := [StringSized{target: target, generation: 8, marker: 99}]
    wide := [ArraySized{target: target}]
    check := fn [items, wide, target] () bool {
        return voidptr(items[0].target) == voidptr(target)
            && voidptr(wide[0].target) == voidptr(target)
            && items[0].target.active && items[0].generation == 8 && items[0].marker == 99
    }
    assert voidptr(items[0].target) == voidptr(target)
    assert voidptr(wide[0].target) == voidptr(target)
    target.active = false
    stop := fn [items] () {
        mut t := items[0].target
        t.active = true
    }
    stop()
    assert target.active
    assert check()
    mut matrix := [[1, 2], [3, 4]]
    nested := fn [matrix] () int { return matrix[1][0] }
    matrix[1][0] = 30
    assert nested() == 3
    names := ["a", "b"]
    joined := fn [names] () string { return names.join(",") }
    assert joined() == "a,b"
}
'

// A captured `[]T` is cloned one level deep only when its elements are arrays.
// Elements that merely have the size of a string or an array keep their
// pointer fields; they must not be reinterpreted and deep-copied.
fn test_closure_array_captures_clone_only_nested_arrays() {
	$if macos || linux {
		run_fastc_value_flow_case('array_capture_clone_depth')!
	}
}

const fastc_value_flow_comptime_field_arguments = r'module main

struct Entry {
	name string
	hidden string @[skip]
}

struct State {
	numbers shared map[string]int
	plain int
}

fn count(name string, attrs []string) int {
	assert name != ""
	return attrs.len
}

fn followed(attrs []string, suffix string) int {
	assert suffix == "ok"
	return attrs.len
}

fn inspect[T](value T) int {
	mut total := 0
	$for field in T.fields {
		total += count(field.name, field.attrs)
		total += followed(field.attrs, "ok")
	}
	return total
}

fn count_shared[T]() int {
	mut count := 0
	$for field in T.fields {
		$if field.is_shared { count++ }
	}
	return count
}

fn check_comptime_field_arguments() {
	assert inspect(Entry{}) == 2
	assert count_shared[Entry]() == 0
	assert count_shared[State]() == 1
}
'

fn test_fastc_comptime_field_metadata_preserves_argument_delimiters() {
	$if macos || linux {
		run_fastc_value_flow_case('comptime_field_arguments')!
	}
}

const fastc_value_flow_comptime_zero = r'module main

type Count = i64
enum ZeroState {
	ready = 7
	done
}
struct Row { count int = 3 }

fn zero[T]() T { return $zero(T) }
fn take(value i64) i64 { return value + 1 }

fn check_comptime_zero() {
	assert zero[int]() == 0
	assert zero[string]() == ""
	assert !zero[bool]()
	assert zero[Count]() == Count(0)
	assert zero[ZeroState]() == ZeroState.ready
	assert zero[Row]().count == 3
	assert isnil(zero[&Row]())
	mut values := zero[[]int]()
	values << 42
	assert values[0] == 42
	mut entries := zero[map[string]int]()
	entries["answer"] = 42
	assert entries["answer"] == 42
	assert take($zero(i64)) == 1
	assert $zero(i64) + 2 == 2
}
'

fn test_fastc_comptime_zero_preserves_types_and_usable_defaults() {
	$if macos || linux {
		run_fastc_value_flow_case('comptime_zero')!
	}
}

const fastc_value_flow_fixed_array_capture = r'module main
fn snapshot(value [4]f32) fn () f32 {
    return fn [value] () f32 { return value[0] + value[3] }
}
fn check_fixed_array_capture() {
    mut values := [f32(1), 2, 3, 4]!
    saved := snapshot(values)
    values[0] = 100
    assert saved() == 5
    increment := fn [mut values] () f32 { values[1] += 1; return values[1] }
    assert increment() == 3
    assert increment() == 4
    assert values[1] == 2
    matrix := [[1, 2]!, [3, 4]!]!
    nested := fn [matrix] () int {
        inner := fn [matrix] () int { return matrix[1][0] }
        return inner()
    }
    assert nested() == 3
}
'

fn test_fixed_array_closure_captures_keep_value_and_reference_semantics() {
	$if macos || linux {
		run_fastc_value_flow_case('fixed_array_capture')!
	}
}

const fastc_value_flow_generic_branching_argument = r'module main
import x.json2
fn describe[T](value T) string { return typeof(value).name + "=" + json2.encode(value) }
fn optional_text() ?string { return "a" }
fn missing() ?string { return none }
fn ready() !bool { return true }
fn title() string { return "doc" }
fn property(key string) !string {
    return json2.encode(match key {
        "title" { title() }
        "empty" { missing() or { "" } }
        else { return error("invalid property") }
    })
}
fn attribute(key string) !string {
    return json2.encode(optional_text() or { return error(key) })
}
fn record(key string) string {
    return json2.encode(match key {
        "mode" { json2.Any("open") }
        else { json2.Any(true) }
    })
}
fn check_generic_branching_argument() {
    flag := true
    assert describe(optional_text() or { "z" }) == "string=\"a\""
    assert describe(ready() or { false }) == "bool=true"
    assert describe(if flag { 1 } else { 2 }) == "int=1"
    assert property("title")! == "\"doc\""
    assert property("empty")! == "\"\""
    if _ := property("other") { assert false }
    assert attribute("k")! == "\"a\""
    assert record("mode") == "\"open\""
    assert record("other") == "true"
}
'

// A generic argument written as an `or`, `match` or `if` expression must select a
// concrete instance; the erased placeholder exits when it is called.
fn test_branching_generic_arguments_select_concrete_instances() {
	$if macos || linux {
		run_fastc_value_flow_case('generic_branching_argument')!
	}
}

const fastc_value_flow_generic_method_or_block = r'module main

struct Decoder {
mut:
	depth int
}

fn (mut d Decoder) check[T](mut val T, n int) ! {
	if n > 2 {
		return error("too deep: ${n}")
	}
}

fn (mut d Decoder) read[T](mut val T, n int) !int {
	d.check(mut val, n)!
	return n * 2
}

fn (mut d Decoder) nested[T](mut val T, n int) ! {
	d.depth++
	d.check(mut val, n) or {
		d.depth--
		return err
	}
	d.check[T](mut val, n) or {
		d.depth--
		return error("explicit: ${err}")
	}
	d.depth--
}

fn check_generic_method_or_block() {
	mut d := Decoder{}
	mut val := "x"
	d.nested(mut val, 1) or { panic(err) }
	d.nested(mut val, 5) or { println("${err.msg()} ${d.depth}") }
	d.check(mut val, 7) or { println(err.msg()) }
	d.check[string](mut val, 8) or { println(err.msg()) }
	println(d.read(mut val, 2) or { -1 })
	println(d.read(mut val, 3) or { -1 })
	value := d.read(mut val, 4) or {
		println(err.msg())
		0
	}
	println(value)
}
'

// A generic method call is rendered as its specialization (`d.check_mono_string(...)`).
// Its `or` block must still see the result type, so `err` is bound and `return err`
// propagates the error, as json2's `decode_sumtype` does.
fn test_fastc_generic_method_or_block_binds_err() {
	$if macos || linux {
		output := run_fastc_value_flow_case('generic_method_or_block')!
		assert output.trim_space().split_into_lines() == ['too deep: 5 0', 'too deep: 7', 'too deep: 8',
			'4', '-1', 'too deep: 4', '0'], output
	}
}

const fastc_value_flow_keyword_enum = 'module main

enum KeywordKind {
	or
	if
	match
	fn
}

struct Token {
	kind KeywordKind
	value int
}

fn check_keyword_enum() {
	mut tokens := []Token{}
	tokens << Token{.or, 10}
	tokens << Token{.if, 20}
	tokens << Token{.match, 30}
	tokens << Token{.fn, 40}
	assert tokens[0].kind == .or
	assert tokens[1].kind == .if
	assert tokens[2].kind == .match
	assert tokens[3].kind == .fn
	println(tokens[0].value + tokens[1].value + tokens[2].value + tokens[3].value)
}
'

fn test_fastc_keyword_enum_members_in_positional_struct_literals() {
	$if macos || linux {
		output := run_fastc_value_flow_case('keyword_enum')!
		assert output.trim_space() == '100', output
	}
}

const fastc_value_flow_main_type_capture = r'module main

struct Counter {
mut:
	value int
}

fn make(counter &Counter) fn (int) int {
	return fn [counter] (increment int) int {
		mut target := counter
		target.value += increment
		return target.value
	}
}

fn nested[T](value T) T {
	first := fn [value] () T {
		second := fn [value] () T {
			third := fn [value] () T { return value }
			return third()
		}
		return second()
	}
	return first()
}

fn (mut counter Counter) callback() fn () int {
	return fn [mut counter] () int {
		increment := fn [mut counter] () { counter.value++ }
		increment()
		return counter.value
	}
}

fn check_main_type_capture() {
	assert nested[int](42) == 42
	assert nested[string]("nested") == "nested"
	mut counter := &Counter{value: 40}
	first := make(counter)
	assert first(2) == 42
	second := make(counter)
	assert second(3) == 45
	assert counter.value == 45
	bump := counter.callback()
	assert bump() == 46
	assert bump() == 47
	assert counter.value == 47
	value := Counter{value: 7}
	snapshot := fn [value] () int { return value.value }
	assert snapshot() == 7
}
'

fn test_fastc_closures_capture_main_module_structs_and_pointers() {
	$if macos || linux {
		run_fastc_value_flow_case('main_type_capture')!
	}
}

const fastc_value_flow_nested_callback_alias = r'module main

type Notify = fn (int, fn ())
type Apply = fn (fn (int) int, int) int
type Nested = fn (fn (fn (int) int, int) int) int

fn notify(value int, callback fn ()) {
	assert value == 42
	callback()
}

fn done() {
	println("callback invoked")
}

fn increment(value int) int {
	return value + 1
}

fn apply(callback fn (int) int, value int) int {
	return callback(value)
}

fn invoke_nested(callback fn (fn (int) int, int) int) int {
	return callback(increment, 41)
}

fn check_nested_callback_alias() {
	callback := Notify(notify)
	callback(42, done)
	transform := Apply(apply)
	assert transform(increment, 41) == 42
	nest := Nested(invoke_nested)
	assert nest(apply) == 42
}
'

fn test_fastc_function_alias_with_nested_callback_types() {
	$if macos || linux {
		output := run_fastc_value_flow_case('nested_callback_alias')!
		assert output.trim_space() == 'callback invoked', output
	}
}

const fastc_value_flow_or_block_nested_final_statement = 'module main
struct Res {
	data     []u8
	consumed int
}
fn maybe(x int) ?int {
	if x > 2 { return x * 10 }
	return none
}
fn fails(x int) !int {
	if x < 0 { return error("neg") }
	return error("always")
}
fn decode(data []u8) ![]u8 {
	if data.len > 3 { return error("trailing") }
	if data.len < 3 { return error("truncated") }
	return data.clone()
}
fn leading(data []u8) !Res {
	whole := decode(data) or {
		if !err.msg().contains("trailing") { return err }
		mut low := 1
		mut high := data.len - 1
		for low <= high {
			middle := low + (high - low) / 2
			if decoded := decode(data[..middle]) {
				return Res{decoded, middle}
			} else {
				if err.msg().contains("trailing") { high = middle - 1 } else { low = middle + 1 }
			}
		}
		return error("not found")
	}
	return Res{whole, data.len}
}
fn final_if_guard(x int) int {
	return fails(x) or {
		if v := maybe(x) { v } else { -1 }
	}
}
fn final_match(x int) int {
	return fails(x) or {
		match x {
			1 { 100 }
			else { 200 }
		}
	}
}
fn nested_for(x int) int {
	return fails(x) or {
		mut found := 0
		for i in 0 .. 5 {
			step := i + x
			if v := maybe(step) { found += v } else { found += step }
		}
		found
	}
}
fn nested_if(x int) int {
	return fails(x) or {
		mut total := 1
		if x > 0 {
			limit := x * 2
			if v := maybe(limit) { total = v } else { total = limit }
		}
		total
	}
}
fn nested_match(x int) int {
	return fails(x) or {
		mut acc := 0
		for i in 0 .. 3 {
			k := i + x
			match k {
				2 { acc += 50 }
				else { acc += k }
			}
		}
		acc
	}
}
fn check_or_block_nested_final_statement() {
	r := leading([u8(1), 2, 3, 4, 5, 6]) or { panic(err) }
	println("\${r.data} \${r.consumed}")
	for x in [1, 2, 3] {
		println("\${final_if_guard(x)} \${final_match(x)} \${nested_for(x)} \${nested_if(x)} \${nested_match(x)}")
	}
}
'

// Only an `or` block's own final `if`/`match` is its value. One that ends a block
// nested inside the `or` block (a `for` or `if` body) is an ordinary statement of
// that block; it was hoisted out of its scope (an undeclared C variable) or dropped.
fn test_fastc_or_block_nested_final_if_and_match_stay_statements() {
	$if macos || linux {
		output := run_fastc_value_flow_case('or_block_nested_final_statement')!
		assert output.trim_space() == '[1, 2, 3] 3\n-1 100 123 2 54\n-1 200 182 40 57\n30 200 250 60 12', output
	}
}

const fastc_value_flow_type_test_flow = 'module main

struct Leaf { mut: name string }
struct Link { base Kind }
type Kind = Leaf | Link

fn name(value Kind) string {
	if value !is Leaf {
		return "other"
	} else if value.name.len > 0 {
		return value.name
	}
	return "empty"
}

fn wrong(value Kind) bool {
	return value !is Leaf || value.name != "ready"
}

fn unwrap(mut item Kind) string {
	if item is Link {
		for item is Link {
			item = item.base
		}
		if item is Leaf && item.name == "ready" {
			return item.name
		}
	}
	return "missing"
}

fn leaf_name(mut value Kind) string {
	if value !is Leaf { return "other" }
	return value.name
}

fn change_after_guard(mut value Kind) {
	if value !is Leaf { return }
	value.name = "guard"
}

fn change_in_else(mut value Kind) {
	if value !is Leaf { return } else { value.name = "else" }
}

fn repeated_test(value Kind) string {
	if value is Leaf {
		if value !is Leaf { return "other" }
		return value.name
	}
	return "other"
}

struct NodeStore { nodes []bool }
struct Store { a &NodeStore }

fn min_count(store &Store, mut nodes []bool) int {
	return if nodes.len < store.a.nodes.len { nodes.len } else { store.a.nodes.len }
}

fn maybe_leaf() ?Leaf { return Leaf{name: "optional"} }

fn optional_name(enabled bool) string {
	value := if enabled { maybe_leaf() } else { none }
	if leaf := value { return leaf.name }
	return "missing"
}

fn check_type_test_flow() {
	leaf := Kind(Leaf{name: "ready"})
	assert name(leaf) == "ready"
	assert repeated_test(leaf) == "ready"
	assert !wrong(leaf)
	assert wrong(Kind(Link{base: leaf}))
	mut item := Kind(Link{base: Kind(Link{base: leaf})})
	assert unwrap(mut item) == "ready"
	assert name(item) == "ready"
	assert leaf_name(mut item) == "ready"
	mut guarded := Kind(Leaf{name: "old"})
	change_after_guard(mut guarded)
	assert name(guarded) == "guard"
	change_in_else(mut guarded)
	assert name(guarded) == "else"
	mut local_guard := Kind(Leaf{name: "old"})
	guard_alias := &local_guard
	if local_guard !is Leaf { return }
	local_guard.name = "local guard"
	assert name(*guard_alias) == "local guard"
	mut local_else := Kind(Leaf{name: "old"})
	else_alias := &local_else
	if local_else !is Leaf { return } else { local_else.name = "local else" }
	assert name(*else_alias) == "local else"
	mut local := Kind(Link{base: leaf})
	if local is Link {
		for local is Link { local = local.base }
		assert name(local) == "ready"
	}
	store := Store{a: &NodeStore{nodes: [true, true, true]}}
	mut flags := [true, true]
	assert min_count(&store, mut flags) == 2
	assert optional_name(true) == "optional"
	assert optional_name(false) == "missing"
	println("type flow works")
}
'

fn test_fastc_type_tests_narrow_else_or_and_mutated_loop_subjects() {
	$if macos || linux {
		output := run_fastc_value_flow_case('type_test_flow')!
		assert output.trim_space() == 'type flow works', output
	}
}
