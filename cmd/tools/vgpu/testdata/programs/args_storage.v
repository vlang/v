module main

struct I {
mut:
	x int
	f [3]int
}

struct W {
mut:
	i I
	n int
	a []I
	g [2]I
	r &I = unsafe { nil }
}

struct E {
	W
mut:
	k int
}

fn set(mut i I, v int) {
	i.x = v
	i.f[1] = v
}

fn (mut i I) bump() {
	i.x++
	i.f[0]++
}

fn (mut w W) deep() {
	w.i.bump()
	w.a[0].bump()
	w.n++
}

fn rd(i &I) int { return i.x * 100 + i.f[0] * 10 + i.f[1] }

fn hold(i &I) &I { return unsafe { i } }

fn t0() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := &w.i
	w.i.x = 5
	w.i.f[2] = 6
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t1() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := &w.i
	w.i = I{ x: 9 }
	println(rd(r))
	w.i.x++
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t2() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := &w.i
	c := w
	w.i.x = 7
	println(rd(c.i) + rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t3() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := &w.i
	mut c := w
	c.i.x = 7
	c.i.f[0] = 2
	println(rd(c.i) + rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t4() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := &w
	w.i.x = 7
	w.n += 3
	println(rd(r.i) + r.n)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t5() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut r := &w
	r.i.x = 7
	r.n += 3
	r.a[1].x = 9
	r.a << I{ x: 1 }
	println(w.a.len)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t6() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := unsafe { &w.a[0] }
	w.a[0].x = 8
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t7() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := unsafe { &w.a[0] }
	w.a[0] = I{ x: 8 }
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t8() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	set(mut w.i, 4)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t9() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	set(mut w.a[1], 4)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t10() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	set(mut w.g[1], 4)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t11() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	set(mut e.i, 4)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t12() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.deep()
	w.deep()
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t13() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.i.bump()
	c := w.i
	w.i.bump()
	println(rd(c))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t14() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.a[1].bump()
	c := w.a
	w.a[1].bump()
	println(rd(c[1]))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t15() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.a[1].bump()
	c := w.a.clone()
	w.a[1].bump()
	println(rd(c[1]))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t16() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.g[1].bump()
	c := w.g
	w.g[1].bump()
	println(rd(c[1]))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t17() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	e.i.bump()
	c := e
	e.i.bump()
	e.W.i.bump()
	println(rd(c.i))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t18() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut x := w.i
	x.f[0] = 5
	w.i.f[1] = 6
	println(rd(x))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t19() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut x := w.i
	w.i = x
	x.f[0] = 5
	println(rd(x))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t20() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut x := w.i
	r := &x
	w.i = x
	x.f[0] = 5
	x.x = 6
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t21() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut x := w.i
	r := &x
	x = w.a[0]
	x.f[0] = 5
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t22() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut x := I{}
	r := &x
	x, w.i = w.i, x
	x.f[0]++
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t23() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.a[0], w.a[1] = w.a[1], w.a[0]
	w.a[0].f[0] = 1
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t24() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := unsafe { &w.a[0] }
	w.a[0], w.a[1] = w.a[1], w.a[0]
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t25() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut m := map[string]I{}
	m['a'] = w.i
	m['a'].x = 4
	m['a'].f[0] = 4
	println(rd(m['a']))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t26() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut m := map[string]I{}
	m['a'].bump()
	m['a'].bump()
	c := m['a']
	m['a'].bump()
	println(rd(m['a']) + rd(c))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t28() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.r = &w.i
	w.r.x = 3
	w.i.f[0] = 2
	println(rd(w.r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t29() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.r = &w.i
	c := *w.r
	w.r.x = 3
	println(rd(c))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t30() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.r = &I{ x: 2 }
	q := w.r
	w.r.x = 3
	println(rd(q))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t31() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	for mut i in w.a {
		i.x = 9
		i.f[0] = 2
	}
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t32() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	for i in w.a {
		mut c := i
		c.x = 9
		c.f[0] = 2
		println(rd(c))
	}
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t33() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	for mut i in w.a {
		i.bump()
		set(mut i, 3)
	}
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t34() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	r := hold(w.i)
	w.i.x = 6
	println(rd(r))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t35() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut p := &w.i
	p.x = 6
	unsafe { *p = I{ x: 4 } }
	w.i.f[2]++
	println(rd(p))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t36() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut p := &w.a[1]
	p.x = 6
	p.f[1] = 4
	println(rd(p))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t37() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.a[1].f = [1, 2, 3]!
	c := w.a[1].f
	w.a[1].f[0] = 7
	println(c[0])
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t38() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	w.i.f = w.a[0].f
	w.a[0].f[0] = 7
	w.i.f[1] = 3
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t40() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	x := if w.n == 2 { w.i } else { w.a[0] }
	w.i.x = 7
	println(rd(x))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t41() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut ws := [w, w]
	ws[0].i.x = 7
	ws[1].a[0].x = 8
	r := unsafe { &ws[0].i }
	ws[0].i.f[0]++
	println(rd(r) + rd(ws[1].i))
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t43() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut q := &w.n
	unsafe { *q = 12 }
	println(*q)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t44() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	mut q := &w.n
	unsafe { *q += 5 }
	w.n++
	println(*q)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn t46() {
	mut w := W{
		i: I{ x: 1 }
		n: 2
		a: [I{ x: 3 }, I{ x: 4 }]
	}
	mut e := E{ k: 1 }
	q := &w.a
	w.a << I{ x: 7 }
	println(q.len)
	println('${rd(w.i)} ${w.n} ${rd(w.a[0])} ${rd(w.a[1])} ${rd(w.g[0])} ${rd(w.g[1])} ${rd(e.i)} ${e.k}')
}

fn main() {
	t0()
	t1()
	t2()
	t3()
	t4()
	t5()
	t6()
	t7()
	t8()
	t9()
	t10()
	t11()
	t12()
	t13()
	t14()
	t15()
	t16()
	t17()
	t18()
	t19()
	t20()
	t21()
	t22()
	t23()
	t24()
	t25()
	t26()
	t28()
	t29()
	t30()
	t31()
	t32()
	t33()
	t34()
	t35()
	t36()
	t37()
	t38()
	t40()
	t41()
	t43()
	t44()
	t46()
}
