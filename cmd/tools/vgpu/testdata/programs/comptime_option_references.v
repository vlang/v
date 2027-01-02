struct AB {
	x int
}

fn g_b(a ?&AB) int {
	z := a or { return -1 }
	return z.x
}

fn b_case() {
	a := &AB{4}
	w := ?&AB(a)
	println(g_b(w))
	println(g_b(none))
	println(g_b(a))
}

struct AC {
mut:
	x int
}

struct HC {
mut:
	a ?&AC
	n int
}

fn g_c(n int) ?&AC {
	if n == 0 { return none }
	return &AC{n}
}

fn find_c(h HC) ?&AC { return h.a }

fn plain_c(mut h HC) &AC {
	h.n++
	return &AC{h.n}
}

fn c_case() {
	mut h := HC{}
	println(h.a == none)
	h.a = &AC{5}
	if mut p := h.a { p.x++ }
	println((h.a or { return }).x)
	x := g_c(3)
	if y := x { println(y.x) }
	println(g_c(0) == none)
	h.a = g_c(0)
	println(h.a == none)
	h.a = plain_c(mut h)
	z := find_c(h) or { panic('none') }
	println(z.x)
	h2 := h
	if q := h2.a {
		mut r := unsafe { q }
		r.x = 50
	}
	if q := h.a { println(q.x) }
	h.a = none
	println(find_c(h) == none)
	l := [1]
	println(l.len)
}

struct TN1 {
mut:
	l ?&TN1
	v int
}

fn (mut t TN1) add(v int) { if mut l := t.l { l.add(v) } else { t.l = &TN1{ v: v } } }

fn n1_case() {
	mut t := &TN1{ v: 5 }
	println(t.l == none)
	t.add(3)
	println('added')
	if l := t.l { println(l.v) }
	t.add(4)
	if l := t.l {
		if k := l.l { println(k.v) }
	}
}

struct TN2 {
mut:
	l ?&TN2
	v int
}

fn (t &TN2) walk(mut o []int) {
	if l := t.l { l.walk(mut o) }
	o << t.v
}

fn n2_case() {
	t := &TN2{ v: 5, l: &TN2{ v: 6 } }
	mut o := []int{}
	t.walk(mut o)
	println(o)
}

fn main() {
	b_case()
	c_case()
	n1_case()
	n2_case()
}
