@[heap]
struct Tc {
mut:
	n    int
	name string
}

fn fork(n int) &Tc {
	return &Tc{ n: n, name: 'f' }
}

fn (tc &Tc) child(n int) &Tc {
	return &Tc{ n: tc.n + n, name: tc.name }
}

fn (tc &Tc) show() string {
	return '${tc.n} ${tc.name}'
}

fn one(a voidptr) voidptr {
	return a
}

fn two(a voidptr) voidptr {
	return unsafe { nil }
}

struct Task {
	run fn (voidptr) voidptr = unsafe { nil }
	arg voidptr
}

fn f_0(tc &Tc, b bool) string {
	view := if b { tc } else { tc.child(5) }
	return view.show()
}

fn check_0() {
	t := fork(3)
	println(f_0(t, true))
	println(f_0(t, false))
}

fn f_1(tc &Tc, b bool) &Tc { return if b { tc } else { tc.child(5) } }

fn check_1() {
	mut t := fork(3)
	r := f_1(t, true)
	t.n = 9
	println(r.show())
	println(f_1(t, false).show())
}

fn f_2(tc &Tc, n int) string {
	view := match n {
		1 { tc }
		2 { tc.child(5) }
		else { fork(9) }
	}
	return view.show()
}

fn check_2() {
	t := fork(3)
	println(f_2(t, 1))
	println(f_2(t, 2))
	println(f_2(t, 3))
}

fn check_3() {
	t := fork(3)
	b := t.n == 3
	mut v := if b { t } else { fork(2) }
	v.n = 8
	println(t.n)
}

fn check_4() {
	t := Tc{ n: 3 }
	b := t.n == 3
	mut v := if b { t } else { Tc{ n: 4 } }
	v.n = 8
	println(t.n)
	println(v.n)
}

fn check_5() {
	t := Tc{ n: 3 }
	b := t.n == 3
	v := if b { &t } else { fork(4) }
	println(v.n)
}

fn check_6() {
	mut ts := []Task{}
	for i in 0 .. 3 { ts << Task{ run: if i == 2 { one } else { two }, arg: voidptr(&ts) } }
	for t in ts { println(isnil(t.run(t.arg))) }
}

fn check_7() {
	for i in 0 .. 3 {
		r := if i == 2 { one } else { two }
		println(isnil(r(voidptr(8))))
	}
}

fn check_8() {
	mut v := unsafe { nil }
	for i in 0 .. 2 {
		if i == 1 { v = voidptr(fork(1)) }
		println(isnil(v))
	}
}

fn check_9() {
	mut v := unsafe { nil }
	v = voidptr(fork(1))
	println(v == unsafe { nil })
	if v == unsafe { nil } || !isnil(v) { println(1) }
}

fn check_10() {
	t := fork(3)
	mut v := unsafe { nil }
	v = t
	println(isnil(v))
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
