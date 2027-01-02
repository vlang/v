module eval

import v.parser

fn test_eval_array_callbacks_with_lambdas() ! {
	mut e := create()
	e.run_text('
fn positive(value int, calls &int) bool {
	unsafe { *calls += 1 }
	return value > 0
}

fn main() {
	values := [-1, 2, 3]
	mut calls := 0
	assert values.any(|x| positive(x, &calls))
	assert calls == 2
	calls = 0
	assert !values.all(|x| positive(x, &calls))
	assert calls == 1
	assert values.filter(|x| x > 0) == [2, 3]
	assert values.map(|x| x * 2) == [-2, 4, 6]
	assert values.count(|x| x > 0) == 2
	assert [1, 2]!.map(|x| x * 2) == [2, 4]
	assert [3, 1, 2].sorted(|a, b| a > b) == [3, 2, 1]
	assert [3, 1, 2].sorted(|a, b| { a > b }) == [3, 2, 1]

	k := 5
	assert [1, 2].map(|x| x + k) == [6, 7]
	assert [1, 2].map(|x| [3, 4].map(|y| x + y)) == [[4, 5], [5, 6]]
	assert [1, 2].map(|x| [3, 4].map(|x| x * 2)) == [[6, 8], [6, 8]]
	assert [1, 2].map(|x| [3, 4].map(x + it)) == [[4, 5], [5, 6]]
	assert [1, 2].map(|it| [3, 4].map(|y| it + y)) == [[4, 5], [5, 6]]
	assert [1, 2].map(it + [3, 4].map(|y| it + y)[0]) == [5, 7]

	outer := 99
	assert [1, 2].map(|outer| outer * 3) == [3, 6]
	assert outer == 99
	assert [1, 2].map(|_| 7) == [7, 7]
	assert [i8(2), 3].map(|x| int(sizeof(x))) == [1, 1]
	assert [1, 2, 3].map(|x| if x > 1 { x } else { 0 }) == [0, 2, 3]
	assert [1, 2, 3].map(|x| match x {
		1 { 10 }
		else { 20 }
	}) == [10, 20, 20]
	assert [1, 2].map(|x| {
		y := x * 2
		y + 1
	}) == [3, 5]

	empty := []int{}
	assert !empty.any(|x| x > 0)
	assert empty.all(|x| x > 0)
	assert empty.filter(|x| x > 0).len == 0
	assert empty.count(|x| x > 0) == 0
	lengths := []string{}.map(|s| s.len)
	assert sizeof(lengths[0]) == sizeof(int)
	wide := []int{}.map(|item| u64(item))
	assert sizeof(wide[0]) == sizeof(u64)
	fs := []fn (int) u8{}
	fn_res := fs.map(|f| f(1))
	assert sizeof(fn_res[0]) == sizeof(u8)
	fn_res_it := fs.map(it(1))
	assert sizeof(fn_res_it[0]) == sizeof(u8)
}
')!
}

fn test_eval_lambdas_as_callbacks_closures_and_generics() ! {
	mut e := create()
	e.run_text('
enum Color {
	red
	green
	blue
}

struct Box {
mut:
	v int
}

struct Window {
mut:
	calls   int
	on_init fn (mut w Window)        = unsafe { nil }
	cb      fn (mut w Window, x int) = unsafe { nil }
}

fn (mut w Window) run() {
	w.on_init(mut w)
	w.cb(mut w, w.calls)
}

fn (mut w Window) bump() {
	w.calls++
}

struct Container[T] {
	value T
}

fn (c Container[T]) map_val[U](f fn (T) U) U {
	return f(c.value)
}

type Mapper = fn (int) int

fn apply0(f fn () int) int { return f() * 10 }
fn apply(f fn (int) int) int { return f(2) }
fn apply2(f fn (int, int) int) int { return f(3, 4) }
fn apply_alias(f Mapper) int { return f(5) }
fn apply_color(f fn (Color) Color) Color { return f(.red) }
fn apply_mut(mut b Box, f fn (mut Box)) { f(mut b) }
fn apply_generic[T](x T, f fn (T) T) T { return f(x) }
fn apply_map[T, U](x T, f fn (T) U) U { return f(x) }
fn apply_ho(f fn (fn (int) int) int) int { return f(|x| x + 1) }
fn pair_val(x int) (int, int) { return x, x * 2 }
fn apply_pair(f fn (int) (int, int)) (int, int) { return f(3) }
fn make_adder(k int) fn (int) int { return |x| x + k }
fn take_result(f fn () !) ! { f()! }
fn fail_now() ! { return error("boom") }

fn main() {
	k := 5
	assert apply0(|| 4) == 40
	assert apply(|x| x * 2) == 4
	assert apply(|| 9) == 9
	assert apply(|_| 11) == 11
	assert apply2(|a, b| a + b) == 7
	assert apply2(|a| a + 10) == 13
	assert apply2(|| 42) == 42
	assert apply(|x| x + k) == 7
	assert apply(|x| apply(|y| x + y + k)) == 9
	assert apply(|x| {
		y := x * k
		y + 1
	}) == 11
	assert apply(|x| {
		if x > 1 {
			return x * 10
		}
		x
	}) == 20
	assert apply_alias(|x| x * 3) == 15
	assert apply_color(|c| if c == .red { .blue } else { .green }) == .blue
	assert apply_ho(|g| g(5)) == 6

	a, b := apply_pair(|x| pair_val(x))
	assert a == 3 && b == 6

	adder := make_adder(10)
	assert adder(5) == 15
	assert [1, 2].map(adder) == [11, 12]
	empty_mapped := []int{}.map(adder)
	assert sizeof(empty_mapped[0]) == sizeof(int)

	mut captured := 10
	mut f := fn (x int) int { return x }
	f = |x| x + captured
	captured = 99
	assert f(5) == 15

	mut fns := []fn (int) int{}
	for i in 0 .. 3 {
		fns << |x| x + i
	}
	assert fns[0](10) == 10
	assert fns[1](10) == 11
	assert fns[2](10) == 12

	mut box := Box{ v: 10 }
	apply_mut(mut box, |mut a| { a.v += 5 })
	assert box.v == 15

	mut w := Window{
		on_init: |mut w| w.bump()
		cb:      |mut w, mut y| {
			assert y == 1
			y += 10
			assert y == 11
			w.calls++
		}
	}
	w.run()
	assert w.calls == 2

	assert apply_generic(5, |x| x * 2) == 10
	assert apply_map(5, |x| x.str()) == "5"
	c := Container[int]{ value: 7 }
	assert c.map_val(|x| x.str()) == "7"

	take_result(|| {}) or { assert false }
	mut got_err := false
	take_result(|| fail_now()) or { got_err = true }
	assert got_err
}
')!
}

fn test_eval_lambda_reassignment_callbacks_and_fn_elem_inference() ! {
	source := '
enum Color {
	red
	green
	blue
}

enum Mood {
	happy
	blue
}

struct Box {
mut:
	v int
}

struct Holder {
	f fn (int) u8 @[required]
}

struct IntHolder {
	f fn (int) int @[required]
}

struct Counter {
mut:
	n int
}

fn (mut c Counter) next() int {
	c.n++
	return c.n
}

type Ints = []int

fn bump_box(mut b Box) { b.v += 1 }
fn push_one(mut a []int) { a << 1 }
fn id_color(c Color) Color { return c }
fn make_adder(k int) fn (int) int { return |x| x + k }
fn make_pred(min int) fn (int) bool { return |x| x > min }
fn chain[A, B, C](f2 fn (B) C, f1 fn (A) B, x A) C { return f2(f1(x)) }

fn run_checks() int {
	// Reassign mut []T lambda to variable initialized from fn_literal
	mut arr_lit := [1]
	mut f_lit := fn (mut v []int) {}
	f_lit = |mut v| { v << 2 }
	f_lit(mut arr_lit)
	assert arr_lit == [1, 2]

	// Reassign mut struct / mut array lambda to variable initialized from named function
	mut b := Box{ v: 10 }
	mut fb := bump_box
	fb = |mut x| { x.v += 5 }
	fb(mut b)
	assert b.v == 15

	mut arr_named := [10]
	mut fa := push_one
	fa = |mut xs| { xs << 20 }
	fa(mut arr_named)
	assert arr_named == [10, 20]

	// Ambiguous enum shorthand after reassigning variable or array initialized from named fn
	mut fc := id_color
	fc = |c| if c == .red { .blue } else { .green }
	assert int(fc(.red)) == 2
	mut fns := [id_color]
	fns[0] = |c| if c == .red { .blue } else { .green }
	assert int(fns[0](.red)) == 2

	// Array callbacks passed as struct field, array element, or call returning a lambda
	ih := IntHolder{ f: |x| x * 3 }
	assert [1, 2, 3].map(ih.f) == [3, 6, 9]
	cb_arr := [fn (x int) int { return x + 10 }]
	assert [1, 2, 3].map(cb_arr[0]) == [11, 12, 13]
	assert [1, 2, 3].map(make_adder(10)) == [11, 12, 13]
	// Argument referencing `it` must stay an element-wise expression, not a callback
	adders := [1, 2].map(make_adder(it))
	assert adders[0](10) == 11
	assert adders[1](10) == 12

	// Empty array .map over function-typed elements and struct field / index callees
	fs := []fn (int) u8{}
	r1 := fs.map(|f| f(1))
	assert sizeof(r1[0]) == sizeof(u8)
	hs := []Holder{}
	r2 := hs.map(|h| h.f(1))
	assert sizeof(r2[0]) == sizeof(u8)
	nested_fs := [][]fn (int) u8{}
	r3 := nested_fs.map(|xs| xs[0](1))
	assert sizeof(r3[0]) == sizeof(u8)

	// Fixed-point generic lambda inference
	assert chain(|s| s.len, |n| n.str() + n.str(), 42) == 4

	// Map-stored lambda/callback passed to .filter
	pm_lit := { "gt2": make_pred(2) }
	assert [1, 2, 3, 4].filter(pm_lit["gt2"] or { make_pred(0) }) == [3, 4]
	mut pm_typed := map[string]fn (int) bool{}
	pm_typed["gt2"] = make_pred(2)
	assert [1, 2, 3, 4].filter(pm_typed["gt2"] or { make_pred(0) }) == [3, 4]

	// Side-effecting non-it expression must still run once per element
	mut ctr := Counter{}
	assert [10, 20, 30].map(ctr.next()) == [1, 2, 3]
	assert ctr.n == 3

	// Array type alias empty .map sizeof
	alias_arr := Ints([]int{})
	alias_mapped := alias_arr.map(|x| u8(x))
	assert sizeof(alias_mapped[0]) == sizeof(u8)
	return 1
}
'
	mut e := create()
	e.run_text(source + '\nfn main() { assert run_checks() == 1 }\n')!
	value := lambda_comptime_value(source + '\nconst answer = run_checks()\n')!
	assert value == Value(i64(1))
}

fn test_eval_cross_module_named_function_in_map_and_value() ! {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_text('helper/helper.v', '
module helper
pub fn double(x int) int { return x * 2 }
')
	a := p.parse_text('main.v', '
import helper
fn run_cross() []int {
	f := helper.double
	assert f(3) == 6
	return [1, 2, 3].map(helper.double)
}
const answer = run_cross()
fn main() {
	assert run_cross() == [2, 4, 6]
}
')
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a)!
	e.prepare_comptime(a)!
	mut got := Value(VoidValue{})
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			got = e.evaluate_comptime(a.child(&node, 0), 'main', 'main.v', 0)!
		}
	}
	assert got is ArrayValue
	arr := got as ArrayValue
	assert arr.values == [Value(i64(2)), Value(i64(4)), Value(i64(6))]
}

fn lambda_comptime_value(source string) !Value {
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	a := p.parse_text('runtime_lambda_test.v', source)
	e.prepare_comptime(a)!
	for node in a.nodes {
		if node.kind == .const_field && node.value == 'answer' {
			return e.evaluate_comptime(a.child(&node, 0), 'main', 'runtime_lambda_test.v', 0)
		}
	}
	return error('test has no answer constant')
}

fn test_comptime_eval_lambdas() ! {
	value := lambda_comptime_value('
fn apply(f fn (int) int) int { return f(2) }
fn apply2(f fn (int, int) int) int { return f(3, 4) }
fn apply_map[T, U](x T, f fn (T) U) U { return f(x) }
fn run() int {
	k := 3
	mapped := [1, 2, 3].map(|x| x * 2).filter(|x| x > 2)
	assert mapped == [4, 6]
	assert mapped.any(|x| x == 6)
	assert mapped.all(|x| x > 2)
	assert mapped.count(|x| x > 2) == 2
	assert apply_map(5, |x| x.str()) == "5"
	return apply(|x| x * k) + apply2(|a, b| a + b) + mapped[0]
}
const answer = run()
')!
	assert value == Value(i64(17))
}

fn test_eval_array_lambda_rejects_wrong_arity() {
	for expr in ['[1, 2].map(|| 5)', '[1, 2].map(|x, y| x + y)'] {
		mut e := create()
		mut p := parser.Parser.new(&e.prefs)
		a := p.parse_text('arity_test.v', 'const answer = ${expr}')
		e.prepare_comptime(a) or { panic(err) }
		mut failed := false
		for node in a.nodes {
			if node.kind == .const_field && node.value == 'answer' {
				e.evaluate_comptime(a.child(&node, 0), 'main', 'arity_test.v', 0) or {
					assert err.msg().contains('expects one parameter'), err.msg()
					failed = true
				}
			}
		}
		assert failed
	}
}
