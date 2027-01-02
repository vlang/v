struct R {
mut:
	a int
	b int
}

fn (r R) twice() R {
	mut x := r
	x.a = 50
	return x
}

fn twice(r R) R {
	mut x := r
	x.a = 50
	return x
}

fn keep(r R) R {
	return r
}

fn (r R) pass() R {
	return keep(r)
}

struct H {
mut:
	r R
}

fn main() {
	mut v := R{1, 2}
	q := unsafe { &v }
	println(v.twice().a)
	println(v.a)
	println(twice(v).a)
	println(v.a)
	k := keep(v)
	l := v.pass()
	m := q.pass()
	h := H{v.pass()}
	v.a = 7
	println(k.a)
	println(l.a)
	println(m.a)
	println(h.r.a)
	println(q.a)
}
