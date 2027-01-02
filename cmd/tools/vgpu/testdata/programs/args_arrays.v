struct S {
mut:
	a []int
}

fn main() {
	unsafe {
		mut f := [1, 2, 3, 4]!
		mut g := f[1..3]
		g[0] = 99
		println('${f[1]} ${g.len} ${g.cap}')
		mut a := [1, 2, 3, 4, 5]
		mut b := a[1..3]
		b[0] = 77
		println('${a[1]} ${b.cap}')
		b << 5
		println('${a} ${b} ${b.cap}')
		mut c := []int{cap: 4}
		println('${c.len} ${c.cap}')
		c << 1
		mut d := c
		c << 2
		d << 3
		println('${c} ${d} ${c.cap}')
		c << 1
		c << 1
		c << 1
		println(c.cap)
		e := c.clone()
		println(e.cap)
		c.pop()
		println('${c.len} ${c.cap}')
		c.clear()
		println('${c.len} ${c.cap}')
		c << 8
		println(c)
		c << [1, 2, 3, 4, 5, 6, 7, 8]
		println('${c.len} ${c.cap}')
		c.trim(3)
		println('${c.len} ${c.cap}')
		c.drop(1)
		println('${c} ${c.cap}')
		c.delete(0)
		println('${c} ${c.cap}')
		c.insert(0, 5)
		println('${c} ${c.cap}')
		c.prepend(5)
		println('${c} ${c.cap}')
		c.ensure_cap(20)
		println(c.cap)
		c.grow_cap(3)
		println(c.cap)
		c.grow_len(2)
		println('${c.len} ${c.cap}')
		x := c.pop_left()
		println('${x} ${c.len} ${c.cap}')
		mut i := []int{}
		i << 1
		println(i.cap)
		i << [1, 2, 3, 4]
		println(i.cap)
		mut j := []int{}
		j << [1, 2, 3]
		println(j.cap)
		println([1, 2, 3].filter(it > 1).cap)
		println([1, 2, 3].map(it + 1).cap)
		println('a,b,c'.split(',').cap)
		println([1, 2].repeat(3).cap)
		println([1, 2].reverse().cap)
		println('abc'.bytes().cap)
		println([3, 2, 1].sorted().cap)
		mut k := [1, 2, 3, 4, 5, 6]
		mut l := k[2..5]
		println('${l.cap} ${k.data == l.data} ${k.len}')
		k.delete_many(1, 2)
		println('${k} ${l}')
		k.delete_last()
		println(k.len)
		k.len = 1
		println(k)
		p := []int{}
		println(p.data == nil)
		println(k[..].cap)
		mut s := S{
			a: k
		}
		s.a[0] = 50
		println(k)
		mut m := {
			'a': [1, 2]
		}
		mut n := m['a']
		n[0] = 7
		println(m)
		mut o := [[1, 2], [3]]
		q := o[0]
		o[0][0] = 9
		println(q)
		o << q
		o[2][1] = 70
		println(o)
		mut r := [0]
		r.insert(1, [1, 2, 3])
		println('${r} ${r.cap}')
	}
	safe()
}

fn take(a []int) []int {
	return a
}

fn chg(mut a []int) {
	a[0] = 100
	a << 5
}

fn safe() {
	mut a := [1, 2, 3, 4, 5]
	mut b := a[1..3]
	b[0] = 77
	println('${a} ${b}')
	mut s := S{
		a: a
	}
	s.a[0] = 9
	println('${a} ${s.a}')
	s.a = a[2..]
	s.a[0] = 10
	println('${a} ${s.a}')
	mut c := take(a)
	c[1] = 11
	println(a)
	mut d := s.a.clone()
	chg(mut d)
	println('${d} ${d.cap} ${s.a}')
	mut f := [4]int{}
	mut g := f[..]
	g[0] = 1
	println(f)
	mut m := [][]int{len: 2, init: []int{len: 2}}
	mut n := m[0]
	n[1] = 3
	println(m)
	mut q := [1, 2, 3]
	unsafe {
		mut u := q[..2]
		u[0] = 100
	}
	println(q)
	other()
}

fn other() {
	mut a := [1, 2, 3, 4, 5]
	mut b := [0]
	b = a[1..3]
	b[0] = 77
	println('${a} ${b}')
	mut z := if a.len > 2 { a[1..3] } else { a }
	z[0] = 88
	println('${a} ${z}')
	mut s := S{
		a: a[..2]
	}
	s.a[0] = 44
	println('${a} ${s.a}')
	c := a[1..3]
	a[1] = 33
	println(c)
	mut bb, mut cc := a[1..3], 1
	bb[0] = 55
	cc++
	println('${a} ${bb}')
}
