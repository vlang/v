module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_value_lowering_root = os.join_path(os.vtmp_dir(),
	'fastc_value_lowering_${os.getpid()}_${time.now().unix_nano()}')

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
	for name, fixture in cases {
		// Isolate the probe's declarations, including types with the same name.
		probe := 'probe_${name}'
		probe_dir := os.join_path(root, probe)
		os.mkdir_all(probe_dir)!
		assert fixture.starts_with('module main\n') && fixture.contains('\nfn main() {'), name
		source := fixture.replace_once('module main\n', 'module ${probe}\n').replace_once('\nfn main() {',
			'\npub fn exercise() {')
		os.write_file(os.join_path(probe_dir, '${probe}.v'), source)!
		imports << 'import ${probe}'
		branches << '"${name}" { ${probe}.exercise() }'
	}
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
	// Each probe starts with fresh runtime state.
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
