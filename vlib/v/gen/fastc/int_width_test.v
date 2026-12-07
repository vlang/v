module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_value_lowering_root = os.join_path(os.vtmp_dir(),
	'fastc_value_lowering_${os.getpid()}_${time.now().unix_nano()}')

// These probes compute and print results using only local state.
const fastc_value_lowering_combined_cases = ['map_alias', 'map_compound_assignment',
	'mut_reference_index', 'pointer_index_method', 'struct_array_defaults', 'unsafe_block_value',
	'enum_smartcast_comparison', 'guard_copy', 'member_smartcast_assignment', 'member_smartcast_value',
	'negated_propagation', 'generic_multi_return_call', 'int_width', 'multi_return_component_type',
	'operator_method_name_collision', 'slice_call_receiver', 'sum_type_print', 'option_payload_type',
	'escape_bytes', 'embed_member_chain']

const fastc_value_lowering_marker = '__fastc_value_lowering_case__:'

fn testsuite_end() {
	os.rmdir_all(fastc_value_lowering_root) or {}
}

fn fastc_value_lowering_program() !string {
	root := fastc_value_lowering_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	cases := {
		'generic_multi_return_call':      fastc_value_lowering_generic_multi_return_call_source
		'int_width':                      fastc_value_lowering_int_width_source
		'multi_return_component_type':    fastc_value_lowering_multi_return_component_type_source
		'operator_method_name_collision': fastc_value_lowering_operator_method_name_collision_source
		'slice_call_receiver':            fastc_value_lowering_slice_call_receiver_source
		'map_alias':                      $embed_file('testdata/shared_hosted/map_alias.vv').to_string()
		'map_compound_assignment':        $embed_file('testdata/shared_hosted/map_compound_assignment.vv').to_string()
		'mut_reference_index':            $embed_file('testdata/shared_hosted/mut_reference_index.vv').to_string()
		'pointer_index_method':           $embed_file('testdata/shared_hosted/pointer_index_method.vv').to_string()
		'struct_array_defaults':          $embed_file('testdata/shared_hosted/struct_array_defaults.vv').to_string()
		'unsafe_block_value':             $embed_file('testdata/shared_hosted/unsafe_block_value.vv').to_string()
		'enum_smartcast_comparison':      $embed_file('testdata/shared_hosted/enum_smartcast_comparison.vv').to_string()
		'guard_copy':                     $embed_file('testdata/shared_hosted/guard_copy.vv').to_string()
		'member_smartcast_assignment':    $embed_file('testdata/shared_hosted/member_smartcast_assignment.vv').to_string()
		'member_smartcast_value':         $embed_file('testdata/shared_hosted/member_smartcast_value.vv').to_string()
		'negated_propagation':            $embed_file('testdata/shared_hosted/negated_propagation.vv').to_string()
		'option_payload_type':            $embed_file('testdata/shared_hosted/option_payload_type.vv').to_string()
		'escape_bytes':                   $embed_file('testdata/shared_hosted/escape_bytes.vv').to_string()
		'embed_member_chain':             $embed_file('testdata/shared_hosted/embed_member_chain.vv').to_string()
	}
	mut imports := []string{cap: cases.len}
	// Keep the printing probe in main, which determines its displayed type names.
	printing := fastc_value_lowering_sum_type_print_source.replace_once('\nfn main() {',
		'\nfn check_sum_type_print() {')
	os.mkdir_all(os.join_path(root, 'util'))!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'app' }")!
	os.write_file(os.join_path(root, 'util', 'util.v'), fastc_value_lowering_util_source)!
	os.write_file(os.join_path(root, 'sum_type_print.v'), printing)!
	mut branches := ['"sum_type_print" { check_sum_type_print() }']
	mut calls := {
		'sum_type_print': 'check_sum_type_print()'
	}
	for name, fixture in cases {
		// Isolate the probe's declarations, including types with the same name.
		probe := 'probe_${name}'
		probe_dir := os.join_path(root, probe)
		os.mkdir_all(probe_dir)!
		if name == 'embed_member_chain' {
			os.write_file(os.join_path(probe_dir, 'payload.txt'), 'alpha beta\ngamma\n')!
		}
		assert fixture.starts_with('module main\n') && fixture.contains('\nfn main() {'), name
		source := fixture.replace_once('module main\n', 'module ${probe}\n').replace_once('\nfn main() {',
			'\npub fn exercise() {')
		os.write_file(os.join_path(probe_dir, '${probe}.v'), source)!
		imports << 'import ${probe}'
		call := '${probe}.exercise()'
		calls[name] = call
		branches << '"${name}" { ${call} }'
	}
	mut combined := ['"local_cases" {']
	for name in fastc_value_lowering_combined_cases {
		call := calls[name] or { return error('missing FastC lowering probe ${name}') }
		combined << 'println("${fastc_value_lowering_marker}${name}")'
		combined << call
	}
	combined << 'println("${fastc_value_lowering_marker}end")'
	combined << '}'
	branches << combined.join('\n')
	source := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
    selected := unsafe { C.getenv(c"FASTC_VALUE_LOWERING_CASE") }
    if selected == unsafe { nil } { panic("missing FastC lowering probe") }
    match unsafe { cstring_to_vstring(selected) } {
        ${branches.join('\n')}
        else { panic("unknown FastC lowering probe") }
    }
}
'
	os.write_file(os.join_path(root, 'main.v'), source)!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
	c_source := generate_files([root], prefs)!
	c_file := os.join_path(root, 'main.c')
	os.write_file(c_file, c_source)!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-w', '-o', program, c_file])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_value_lowering_case(name string) os.Result {
	program := fastc_value_lowering_program() or { panic(err) }
	if os.getenv('VTEST_ONLY_FN') == '' {
		index := fastc_value_lowering_combined_cases.index(name)
		if index >= 0 {
			return fastc_combined_value_lowering_output(program, index)
		}
	}
	return run_fastc_value_lowering_program(program, name)
}

fn fastc_combined_value_lowering_output(program string, index int) os.Result {
	output_path := os.join_path(fastc_value_lowering_root, 'local_cases.out')
	if !os.is_file(output_path) {
		run := run_fastc_value_lowering_program(program, 'local_cases')
		if run.exit_code != 0 {
			return run
		}
		assert run.output.starts_with('${fastc_value_lowering_marker}${fastc_value_lowering_combined_cases[0]}\n'), run.output
		assert run.output.ends_with('${fastc_value_lowering_marker}end\n'), run.output
		os.write_file(output_path, run.output) or { panic(err) }
	}
	output := os.read_file(output_path) or { panic(err) }
	name := fastc_value_lowering_combined_cases[index]
	marker := '${fastc_value_lowering_marker}${name}\n'
	begin := output.index(marker) or { panic('missing output for ${name}: ${output}') }
	start := begin + marker.len
	next := fastc_value_lowering_combined_cases[index + 1] or { 'end' }
	end := output.index_after('${fastc_value_lowering_marker}${next}\n', start) or {
		panic('missing end of output for ${name}: ${output}')
	}
	return os.Result{
		output: output[start..end]
	}
}

fn run_fastc_value_lowering_program(program string, name string) os.Result {
	return cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_VALUE_LOWERING_CASE': name
	})
}

const fastc_value_lowering_util_source = r'module util

pub fn pair[T](x T) (T, T) {
	return x, x + x
}

pub fn mixed[T](x T) (T, string, f64) {
	return x, "v${x}", 1.5
}

pub struct Maker {
pub:
	base int
}

pub fn (m Maker) two[T](x T) (T, int) {
	return x, m.base
}
'

const fastc_value_lowering_generic_multi_return_call_source = r'module main

import util

struct LocalMaker {
	k int
}

fn (m LocalMaker) three[T](x T) (T, int, string) {
	return x, m.k, "lm"
}

fn local_pair[T](x T) (T, int) {
	return x, 7
}

fn main() {
	a, b := util.pair[int](1)
	println(a + b)
	c, d := util.pair[f64](1.25)
	println(c + d)
	e, s, f := util.mixed[i64](9)
	println("${e} ${s.len} ${s} ${f}")
	g, h := local_pair[u8](3)
	println(int(g) + h)
	mut i, mut j := util.pair[int](5)
	i++
	j++
	println(i + j)
	m := util.Maker{
		base: 4
	}
	p, q := m.two[f64](0.5)
	println("${p} ${q}")
	lm := LocalMaker{
		k: 6
	}
	r, t, u := lm.three[u16](2)
	println("${r} ${t} ${u}")
}
'

// The locals of `a, b := mod.f[T](x)`, an explicit generic call into another module, are
// declared as the specialized function's return types. FastC used to find no types for the
// call, which keeps its type arguments, and declared every local as `uint`.
fn test_fastc_explicit_generic_multi_return_call_declares_component_types() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('generic_multi_return_call')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['3', '3.75', '9 2 v9 1.5', '10', '17',
		'0.5 4', '2 6 lm'], run.output
}

const fastc_value_lowering_int_width_source = 'module main

type Value = int | string | bool

type Num = int | i64

interface Scaler {
	scale(x int) int
}

struct Doubler {
	k int
}

fn (d Doubler) scale(x int) int {
	return x * d.k
}

struct Holder {
	n int
}

fn (h Holder) pair() (int, string) {
	return h.n, "x"
}

fn pair() (int, int) {
	return 3000000000, -5000000000
}

fn maybe_pair(ok bool) ?(int, int) {
	if ok {
		return 4000000000, 7
	}
	return none
}

fn apply(s Scaler, x int) int {
	return s.scale(x)
}

fn describe(v Value) int {
	match v {
		int { return v + 1 }
		string { return v.len }
		bool { return 0 }
	}
}

fn narrowed(v Value) int {
	if v is int {
		w := v
		return w + 2
	}
	return 0
}

fn fallthrough(v Value) int {
	if v !is int {
		return 0
	}
	return v + 3
}

fn both(a Value, b Value) int {
	if a is int && b is int {
		return a + b
	}
	return 0
}

fn numeric(n Num) i64 {
	match n {
		int, i64 { return n }
	}
}

fn main() {
	a, b := pair()
	assert a == 3000000000
	assert b == -5000000000
	if c, d := maybe_pair(true) {
		assert c == 4000000000
		assert d == 7
	} else {
		assert false
	}
	h := Holder{
		n: 5000000000
	}
	e, f := h.pair()
	assert e == 5000000000
	assert f == "x"
	x, y := maybe_pair(true) or { 0, 0 }
	assert x == 4000000000
	assert y == 7
	z := if p, _ := maybe_pair(true) { p } else { 0 }
	assert z == 4000000000
	big := Value(5000000000)
	assert describe(big) == 5000000001
	assert narrowed(big) == 5000000002
	assert fallthrough(big) == 5000000003
	assert both(big, Value(1)) == 5000000001
	matched := match big {
		int { big + 10 }
		else { 0 }
	}
	assert matched == 5000000010
	assert numeric(Num(6000000000)) == 6000000000
	assert apply(Doubler{2}, 3000000000) == 6000000000
	m := {
		"a": 7000000000
	}
	mut flag := 0
	missing := m["zzz"] or {
		flag = 9
		8000000000
	}
	assert missing == 8000000000
	assert flag == 9
	found := m["a"] or {
		flag = 1
		0
	}
	assert found == 7000000000
	assert flag == 9
	println("ok")
}
'

// A V `int` is 64 bits wide, and FastC spells it as the 64-bit C type wherever it declares
// one. Values that pass through a box or a slot (a multi-return value, a sum type payload,
// an option payload, an interface dispatcher) must be read back as the same C type, or the
// upper half of the value is lost.
fn test_fastc_int_keeps_64_bits_through_slots_and_boxes() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('int_width')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_value_lowering_multi_return_component_type_source = 'module main

interface Frame {
	marker() int
}

struct Padding {
	length int
}

fn (p Padding) marker() int {
	return p.length * 10
}

type Value = int | string

fn parse() ?(Frame, int) {
	return Padding{
		length: 3
	}, 2
}

fn frame() (Frame, int) {
	return Padding{
		length: 4
	}, 5
}

fn numbers() (f64, f32, u8) {
	return 1, 2, 3
}

fn value() (Value, int) {
	return "abc", 1
}

fn main() {
	f, n := parse() or { return }
	assert f.marker() == 30
	assert n == 2
	g, m := frame()
	assert g.marker() == 40
	assert m == 5
	a, b, c := numbers()
	assert a == 1.0
	assert b == f32(2.0)
	assert c == 3
	v, k := value()
	assert v is string
	if v is string {
		assert v == "abc"
	}
	assert k == 1
	println("ok")
}
'

// A multi-return slot is read back as the component's declared type, so a returned value
// is stored as that type: numbers are converted, and a concrete value returned for an
// interface or sum type component is boxed.
fn test_fastc_multi_return_components_are_stored_as_declared_types() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('multi_return_component_type')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_value_lowering_operator_method_name_collision_source = 'module main

struct Num {
	v int
}

fn (a Num) + (b Num) Num {
	return Num{a.v + b.v}
}

fn (a Num) - (b Num) Num {
	return Num{a.v - b.v}
}

fn (a Num) * (b Num) Num {
	return Num{a.v * b.v}
}

fn (a Num) / (b Num) Num {
	return Num{a.v / b.v}
}

fn (a Num) % (b Num) Num {
	return Num{a.v % b.v}
}

fn (a Num) ** (b Num) Num {
	mut r := 1
	for _ in 0 .. b.v {
		r *= a.v
	}
	return Num{r}
}

fn (a Num) == (b Num) bool {
	return a.v == b.v
}

fn (a Num) < (b Num) bool {
	return a.v < b.v
}

fn (a Num) plus(n int) int {
	return a.v + n + 1000
}

fn (a Num) minus(n int) int {
	return a.v - n + 1000
}

fn (a Num) mul(n int) int {
	return a.v * n + 1000
}

fn (a Num) pow(n int) int {
	return a.v + n * 2 + 1000
}

fn (a Num) mul_(n int) int {
	return a.v * n * n + 1000
}

fn (a Num) div(n int) int {
	return a.v / n + 1000
}

fn (a Num) mod(n int) int {
	return a.v % n + 1000
}

fn (a Num) eq(n int) bool {
	return a.v == n + 1000
}

fn (a Num) lt(n int) bool {
	return a.v < n + 1000
}

fn main() {
	a := Num{6}
	b := Num{2}
	assert (a + b).v == 8
	assert (a - b).v == 4
	assert (a * b).v == 12
	assert (a / b).v == 3
	assert (a % Num{4}).v == 2
	assert (a ** b).v == 36
	assert (b ** Num{3} ** b).v == 512
	assert a == Num{6}
	assert a != b
	assert b < a
	assert a.plus(2) == 1008
	assert a.minus(2) == 1004
	assert a.mul(2) == 1012
	assert a.pow(2) == 1010
	assert a.mul_(2) == 1024
	assert a.div(2) == 1003
	assert a.mod(4) == 1002
	assert !a.eq(6)
	assert a.lt(6)
	mut x := Num{9}
	x += Num{1}
	x *= Num{3}
	assert x.v == 30
	x **= Num{2}
	assert x.v == 900
	println("ok")
}
'

// An operator overload and an ordinary method named the way C spells the operator
// (`+` and `plus`, `**` and `pow`, `==` and `eq`) must get different C names.
fn test_fastc_operator_and_method_named_like_its_c_spelling() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('operator_method_name_collision')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_value_lowering_slice_call_receiver_source = 'module main

struct Counter {
mut:
	calls int
}

fn make_values(mut c Counter) []int {
	c.calls++
	return [1, 2, 3]
}

fn make_text(mut c Counter) string {
	c.calls++
	return "abc"
}

fn values_tail(mut c Counter) []int {
	return make_values(mut c)[1..]
}

fn main() {
	mut c := Counter{}
	values := make_values(mut c)[1..]
	assert values.len == 2 && values[0] == 2
	assert c.calls == 1
	text := make_text(mut c)[1..]
	assert text == "bc"
	assert c.calls == 2
	assert values_tail(mut c).len == 2
	assert c.calls == 3
	gated := make_values(mut c)#[1..]
	assert gated.len == 2
	assert c.calls == 4
	println("ok")
}
'

// A slice with an omitted end (`f()[1..]`) reads the length of its receiver. The reader
// folds a call receiver into one token, which must still be evaluated only once.
fn test_fastc_slice_of_call_evaluates_the_call_once() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('slice_call_receiver')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_value_lowering_sum_type_print_source = 'module main

struct Point {
	x int
	y int
}

struct Named {
	n int
}

fn (n Named) str() string {
	return "named \${n.n}"
}

type Ints = []int

type Val = int | string | Point | Named | f64 | Ints | rune

type Outer = Val | u8

struct Box {
mut:
	v Val
}

fn main() {
	mut b := Box{
		v: 3
	}
	println(b.v)
	x := Val("hi")
	println(x)
	println("\${b.v} and \${x}")
	println(b.v.str())
	b.v = Point{1, 2}
	println(b.v)
	println(Val(Named{5}))
	println(Val(1.5))
	println(Val(Ints([1, 2])))
	println(Val(`r`))
	println([Val(1), Val("a")])
	println(Outer(Val(7)))
	println(Outer(u8(9)))
	print(x)
	println("")
	println(Point{3, 4})
	println([1, 2, 3])
	m := {
		"k": 1
	}
	println(m)
}
'

// `println` of a value without a `str()` method (a sum type, struct, array or map)
// prints what `'${value}'` gives, and a sum value prints as `Sum(payload)`, as in
// the C backend: a string payload is quoted, a rune one is in backticks, an alias
// variant keeps its own wrapper and a nested sum value its own `Sum(...)`.
fn test_fastc_println_of_sum_type_and_other_values_without_str_method() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('sum_type_print')
	assert run.exit_code == 0, run.output
	expected := [
		'Val(3)',
		"Val('hi')",
		"Val(3) and Val('hi')",
		'Val(3)',
		'Val(Point{',
		'    x: 1',
		'    y: 2',
		'})',
		'Val(named 5)',
		'Val(1.5)',
		'Val(Ints([1, 2]))',
		'Val(`r`)',
		"[Val(1), Val('a')]",
		'Outer(Val(7))',
		'Outer(9)',
		"Val('hi')",
		'Point{',
		'    x: 3',
		'    y: 4',
		'}',
		'[1, 2, 3]',
		"{'k': 1}",
		'',
	].join('\n')
	assert run.output == expected, run.output
}

fn test_fastc_map_operations_through_a_type_alias() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('map_alias')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_compound_assignment_on_map_entries() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('map_compound_assignment')
	c_source := os.read_file(os.join_path(fastc_value_lowering_root, 'main.c'))!
	for rvalue_target in ['})+=', '})-=', '})*=', '})|=', '})<<=', '})=builtin__string_plus', '}).x+=',
		'}).x-=', '}).x*=', '}).y-=', '}).y=({', '}).name=builtin__string_plus'] {
		assert !c_source.contains(rvalue_target), rvalue_target
	}
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_index_of_mut_reference_locals() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('mut_reference_index')
	c_source := os.read_file(os.join_path(fastc_value_lowering_root, 'main.c'))!
	for pointer_index in ['((word)[', '((v)[', '((name)[', '((uses)['] {
		assert !c_source.contains(pointer_index), pointer_index
	}
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_method_calls_on_indexed_pointer_elements() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('pointer_index_method')
	c_source := os.read_file(os.join_path(fastc_value_lowering_root, 'main.c'))!
	for member_call in ['.plus_two(', '.sum(', '.psum(', '.replace(', '.to_upper(', '.repeat('] {
		assert !c_source.contains(member_call), member_call
	}
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_struct_array_elements_get_struct_defaults() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('struct_array_defaults')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_unsafe_block_with_statements_as_a_value() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('unsafe_block_value')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_narrowed_enum_variant_compares_its_value() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('enum_smartcast_comparison')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_copies_after_terminal_guards_keep_the_boxed_type() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('guard_copy')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'guard copies work', run.output
}

fn test_fastc_assignments_to_narrowed_members_store_in_the_member() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('member_smartcast_assignment')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['int -1 Foo 11 w 6', 'int 3 Foo 1 w 6',
		'string x Foo 11 w 6', 'int 1 Foo 11 w 6', 'int 10 Foo 11 w 6', '1', 'int 42 Foo 11 w 6',
		'4', 'int 5 Foo 11 w 6'], run.output
}

fn test_fastc_scalar_member_smartcasts_read_values() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('member_smartcast_value')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['7', '6', 'true', '2', '103', '1003',
		'9', 'v=4', '7', '1.75', '3', '57', '8', '2', '4'], run.output
}

fn test_fastc_negated_group_lowers_propagation() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('negated_propagation')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

fn test_fastc_option_payload_is_boxed_as_the_declared_type() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_value_lowering_case('option_payload_type')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

// A declaration whose `$embed_file(...).to_string()` value is continued on the next
// lines by leading `.replace(...)` calls (as in vlib/v/gen/c/bootstrap_windows_helpers.v)
// keeps the whole chain as its value.
fn test_fastc_embed_file_declaration_continued_by_member_chain() {
	$if macos || linux {
		run := run_fastc_value_lowering_case('embed_member_chain')
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ok', run.output
	}
}

fn test_fastc_hosted_escape_key_and_ansi_strings_keep_escape_bytes() {
	$if macos || linux {
		run := run_fastc_value_lowering_case('escape_bytes')
		assert run.exit_code == 0, run.output
	}
}
