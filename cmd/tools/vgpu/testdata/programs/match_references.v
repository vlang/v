struct Foo {
mut:
	x int
	y string
}

type Any = Foo | int | string

struct W {
	r &Any
	a Any
}

fn val(a Any) int {
	return if a is int { a } else { 0 }
}

fn ref(a &Any) int {
	return if a is int { a } else { 0 }
}

fn make(n int) Any {
	return Any(n)
}

fn check_0() {
	a := Any(4)
	r := &a
	println(val(r))
	println(ref(r))
	println(ref(a))
	println(ref(make(5)))
	println(ref(Any(7)))
}

fn check_1() {
	a := Any(4)
	w := W{ r: &a, a: a }
	println(val(w.r))
	println(ref(w.r))
	println(ref(w.a))
	println(val(w.a))
}

fn check_2() {
	a := Any(4)
	w := W{ r: &a, a: &a }
	println(val(w.r))
}

fn check_3() {
	a := Any(4)
	r := &a
	mut m := Any(3)
	m = r
	println(val(m))
}

fn check_4() {
	a := Any(4)
	r := &a
	mut xs := []Any{}
	xs << r
	println(xs.len)
}

fn one5(r &Any) Any { return *r }

fn check_5() { println(val(one5(make(3)))) }

fn one6(r Any) &Any { return &r }

fn check_6() { println(val(one6(make(3)))) }

fn eq7(a &Any, b Any) bool { return *a == b }

fn check_7() {
	println(eq7(make(3), make(3)))
	println(eq7(make(4), make(3)))
}

fn many8(a Any, b &Any, c int) int { return val(a) + ref(b) + c }

fn check_8() {
	x := make(1)
	r := &x
	println(many8(r, x, 3))
	println(many8(*r, make(2), 3))
}

fn (a Any) m() int { return val(a) }

fn (a &Any) n() int { return ref(a) }

fn check_9() {
	x := make(1)
	r := &x
	println(r.m())
	println(x.n())
	println(r.n())
	println(make(8).m())
}

fn check_10() {
	mut xs := [make(1), make(2)]
	for x in xs { println(ref(x)) }
	for i, x in xs { println(val(x) + i) }
	println(ref(xs[0]))
	println(val(xs[1]))
}

fn main() {
	check_0()
	check_1()
	check_2()
	check_3()
	check_4()
	check_5()
	check_6()
	check_7()
	check_8()
	check_9()
	check_10()
}
