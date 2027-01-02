struct R {
mut:
	a int
	b int
	s string
}

struct K {
	x int
	y string
}

fn main() {
	mut m := map[string]R{}
	m['a'] = R{1, 2, 'x'}
	m['b'] = R{3, 4, 'y'}
	mut v := m.values()
	v[1].a = 50
	println(v)
	println(m.values().map(it.s))
	println(m)
	n := {
		'q': [R{1, 2, 'z'}, R{2, 3, 'w'}]
	}
	w := n.values()
	println(w)
	println(n.clone())
	l := [[R{1, 2, 'z'}], [R{2, 3, 'w'}]]
	mut c := l.clone()
	c[0][0].a = 9
	println(l)
	println(c == l)
	println(l == l.clone())
	a := unsafe { []R(array{ data: &l[0][0], len: 1, cap: 1, element_size: int(sizeof(R)) }) }
	println(a.len)
	mut r := [R{1, 2, 'z'}, R{2, 3, 'w'}, R{5, 6, 't'}]
	unsafe {
		q := &R(r.data)
		println(q.b)
		vmemmove(&r[0], &r[1], int(2 * sizeof(R)))
	}
	println(r)
	mut big := []R{cap: 10}
	unsafe { big.push_many(&r[1], 2) }
	println(big)
	tail := r[..1]
	big << tail
	println(big.len)
}
