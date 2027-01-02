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
	sum fn (int, int) int @[required]
}

struct UnaryHolder {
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

type Mapper = fn (int) int
type Ints = []int

fn make_pred(min int) fn (int) bool {
	return |x| x > min
}

fn bump_box(mut b Box) {
	b.v += 1
}

fn push_one(mut a []int) {
	a << 1
}

fn id_color(c Color) Color {
	return c
}

fn chain[A, B, C](x A, f1 fn (A) B, f2 fn (B) C) C {
	return f2(f1(x))
}

fn apply0(f fn () int) int {
	return f() * 10
}

fn apply(f fn (int) int) int {
	return f(2)
}

fn apply2(f fn (int, int) int) int {
	return f(3, 4)
}

fn apply_alias(f Mapper) int {
	return f(5)
}

fn apply_color(f fn (Color) Color) Color {
	return f(.red)
}

fn apply_mut(mut b Box, f fn (mut Box)) {
	f(mut b)
}

fn apply_generic[T](x T, f fn (T) T) T {
	return f(x)
}

fn apply_map[T, U](x T, f fn (T) U) U {
	return f(x)
}

fn make_adder(k int) fn (int) int {
	return |x| x + k
}

fn run_apply() int {
	return apply(|x| x * 2)
}

fn run_callbacks() string {
	k := 5
	assert [1, 2].map(|x| x * 2) == [2, 4]
	assert [1, 2, 3, 4].filter(|x| x > 2) == [3, 4]
	assert [1, 2, 3].any(|x| x == 2)
	assert [1, 2, 3].all(|x| x > 0)
	assert [1, 2, 3, 4].count(|x| x % 2 == 0) == 2
	assert [1, 2].map(|x| [3, 4].map(|y| x + y)) == [[4, 5], [5, 6]]
	assert [1, 2].map(|x| x + k) == [6, 7]
	assert [1, 2].map(|_| 7) == [7, 7]
	assert [i8(2), 3].map(|x| int(sizeof(x))) == [1, 1]

	assert apply0(|| 4) == 40
	assert apply(|x| x * 2) == 4
	assert apply(|| 9) == 9
	assert apply(|_| 11) == 11
	assert apply2(|a, b| a + b) == 7
	assert apply2(|a| a + 10) == 13
	assert apply(|x| x + k) == 7
	assert apply(|x| {
		y := x * k
		y + 1
	}) == 11
	assert apply_alias(|x| x * 3) == 15
	assert apply_color(|c| if c == .red { .blue } else { .green }) == .blue

	adder := make_adder(10)
	assert adder(5) == 15
	assert [1, 2].map(adder) == [11, 12]

	h := Holder{
		sum: |a, b| a + b
	}
	assert h.sum(6, 7) == 13

	mut b := Box{
		v: 10
	}
	apply_mut(mut b, |mut a| {
		a.v += 5
	})
	assert b.v == 15

	assert apply_generic(5, |x| x * 2) == 10
	assert apply_map(5, |x| x.str()) == '5'
	assert chain(42, |n| '${n}${n}', |s| s.len) == 4

	mut arr_lit := [1]
	mut f_lit := fn (mut v []int) {}
	f_lit = |mut v| {
		v << 2
	}
	f_lit(mut arr_lit)
	assert arr_lit == [1, 2]

	mut box_named := Box{
		v: 10
	}
	mut fb := bump_box
	fb = |mut x| {
		x.v += 5
	}
	fb(mut box_named)
	assert box_named.v == 15

	mut arr_named := [10]
	mut fa := push_one
	fa = |mut xs| {
		xs << 20
	}
	fa(mut arr_named)
	assert arr_named == [10, 20]

	mut fc := id_color
	fc = |c| if c == .red { .blue } else { .green }
	assert int(fc(.red)) == 2
	mut fn_arr := [id_color]
	fn_arr[0] = |c| if c == .red { .blue } else { .green }
	assert int(fn_arr[0](.red)) == 2

	uh := UnaryHolder{
		f: |x| x * 3
	}
	assert [1, 2, 3].map(uh.f) == [3, 6, 9]
	cb_arr := [fn (x int) int {
		return x + 10
	}]
	assert [1, 2, 3].map(cb_arr[0]) == [11, 12, 13]
	assert [1, 2, 3].map(make_adder(10)) == [11, 12, 13]

	pm_lit := {
		'gt2': make_pred(2)
	}
	assert [1, 2, 3, 4].filter(pm_lit['gt2'] or { make_pred(0) }) == [3, 4]
	mut pm_typed := map[string]fn (int) bool{}
	pm_typed['gt2'] = make_pred(2)
	assert [1, 2, 3, 4].filter(pm_typed['gt2'] or { make_pred(0) }) == [3, 4]

	mut ctr := Counter{}
	assert [10, 20, 30].map(ctr.next()) == [1, 2, 3]
	assert ctr.n == 3

	alias_arr := Ints([]int{})
	alias_mapped := alias_arr.map(|x| u8(x))
	assert int(sizeof(alias_mapped[0])) == 1

	return 'ok'
}

fn test_comptime_array_lambdas() {
	assert $comptime([1, 2].map(|x| x * 2)) == [2, 4]
	assert $comptime([1, 2, 3, 4].filter(|x| x > 2)) == [3, 4]
	assert $comptime([1, 2, 3].any(|x| x == 2))
	assert !$comptime([1, 2, 3].any(|x| x == 9))
	assert $comptime([1, 2, 3].all(|x| x > 0))
	assert !$comptime([1, 2, 3].all(|x| x > 1))
	assert $comptime([1, 2, 3, 4].count(|x| x % 2 == 0)) == 2
	assert $comptime([3, 1, 2].sorted(|a, b| a > b)) == [3, 2, 1]
	assert $comptime(apply_map(5, |x| x.str())) == '5'
}

fn test_comptime_fn_lambdas() {
	assert run_apply() == 4
	assert $run_apply() == 4
	assert run_callbacks() == 'ok'
	assert $run_callbacks() == 'ok'
}
