struct R {
mut:
	a int
	b int
	s string
}

fn (r R) twice() R {
	mut x := r
	x.a = 50
	return x
}

fn (r R) keep() R {
	return r
}

fn (r R) get() int {
	return r.a
}

fn (mut r R) set(n int) R {
	old := r
	r.a = n
	return old
}

fn by_ref(p &R) R {
	mut y := *p
	y.b = 77
	z := p.twice()
	return if y.b > 3 { z } else { y }
}

fn change(mut r R) {
	r.b = 9
	c := r
	r.b = 10
	println(c)
}

struct H {
mut:
	r    R
	list []R
}

fn main() {
	mut a := []R{}
	for i in 0 .. 5 {
		a << R{1, i, 'x${i}'}
	}
	println(a[2].twice())
	println(a[2].keep().b)
	println(a[2].get())
	println(a[1].set(6))
	println(a[1].a)
	println(unsafe { by_ref(&a[1]) })
	change(mut a[3])
	println(a[3].b)
	p := unsafe { &a[3] }
	k := p.keep()
	a[3].b = 33
	println(k.b)
	println(p.b)
	mut h := H{}
	h.r = a[3]
	h.list << a[3]
	h.list << a
	a[3].b = 34
	println(h.r.b)
	println(h.list[0].b)
	println(h.list.len)
	for x in a {
		mut y := x
		y.b++
		print(x.b)
		print(' ')
		println(y.b)
	}
	for mut x in a {
		x.b++
		y := x
		x.a = 7
		print(y.a)
		print(' ')
		println(x.b)
		change(mut x)
		x.set(5)
	}
	println(a)
	a.sort(a.b > b.b)
	println(a.map(it.b))
	println(a.filter(it.b > 9).len)
	b := a.map(R{it.b, it.a, 'q'})
	println(b)
	println(a == b)
	mut c := a.clone()
	println(a == c)
	c[1].s = 'changed'
	println(a == c)
	c.insert(1, R{8, 8, 'eight'})
	c.prepend(R{0, 0, 'zero'})
	c.delete(3)
	println(c.map(it.s))
	c.reverse_in_place()
	println(c.map(it.s))
	println(c.reverse().map(it.s))
	c.trim(2)
	println(c.repeat(2).map(it.s))
	println(c.first().s + c.last().s)
	l := c.pop()
	println(l.s)
	println(c.len)
	println(R{1, 2, 'z'} in c)
	mut f := [3]R{}
	f[1].a = 4
	g := f
	f[1] = R{9, 9, 'nine'}
	f[2] = f[1]
	f[1].a += 3
	println(f)
	println(g)
	println(f[1..].map(it.a))
	println(sizeof(R) > 0)
	d := []R{len: 3, init: R{index, 2, 'i'}}
	println(d)
	e := []R{len: 2}
	println(e)
	w := [...d, R{5, 5, 'five'}]
	println(w.len)
	println(w[3])
	mut mm := map[string][]R{}
	mm['a'] << R{1, 2, 'm'}
	mm['a'][0].a = 9
	println(mm)
	if v := a[9] {
		println(v)
	} else {
		println('none')
	}
	v := a[1] or { R{} }
	a[1].b = 1000
	println(v.b == 1000)
	mut o := [][]R{len: 2, init: []R{len: 2}}
	o[1][1].b = 3
	println(o[1][1].b + o[0][1].b)
}
