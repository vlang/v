struct S {
mut:
	n int
	m map[string]int
}

fn add(mut s S) {
	s.m['k'] = 1
}

fn add2(mut m map[string]int) {
	m['k2'] = 1
}

struct H {
	p &map[string]int
}

fn replaced() {
	mut m := {
		'a': 1
	}
	p := &m
	m = {
		'b': 2
		'c': 3
	}
	println(p.len)
	println(unsafe { p['b'] })
	m['d'] = 5
	println(p.len)
	mut other := m.clone()
	m = map[string]int{}
	println('${m.len} ${other.len} ${p.len}')
	m = other.clone()
	other.clear()
	println('${m.len} ${other.len} ${p.len}')
}

fn elements() {
	mut a := []S{len: 2}
	p := &a[1].n
	a[1].n = 5
	println(*p)
}

fn main() {
	replaced()
	elements()
	mut s := S{}
	q := &s.m
	add(mut s)
	println(q.len)
	mut m := map[string]int{}
	p := &m
	add2(mut m)
	println(p.len)
	mut a := []S{len: 2}
	z := unsafe { &a[1].m }
	add(mut a[1])
	println(z.len)
	h := H{&s.m}
	add2(mut s.m)
	println(h.p.len)
	s.m.clear()
	s.m['x'] = 1
	println(h.p.len)
}
