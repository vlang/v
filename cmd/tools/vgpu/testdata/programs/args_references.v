struct S {
mut:
	n    int
	text string
}

struct P {
mut:
	x int
	s S
	a []int
}

struct T {
mut:
	p P
	q &P = unsafe { nil }
	a []P
	m map[string]P
}

fn by_ref(p &P) int {
	return p.x
}

fn by_value(p P) int {
	return p.x
}

fn int_ref(p &int) int {
	return *p
}

fn grow(mut p P) {
	p.x += 10
}

fn grow_ref(mut p &P) {
	grow(mut p)
}

fn replace(mut p P) {
	p = P{
		x: 77
	}
}

fn count(mut s S) {
	s.n++
}

fn push(mut a []int) {
	a << 7
}

fn make(x int) P {
	return P{
		x: x
	}
}

fn field(t &T) &P {
	return &t.p
}

fn sample() T {
	mut t := T{
		p: make(1)
		a: [make(2), make(3)]
		q: &P{
			x: 4
		}
	}
	t.m['a'] = make(5)
	return t
}

// Arguments convert between values and references in both directions.
fn conversions() {
	t := sample()
	r := &P{
		x: 6
	}
	mut l := make(7)
	println(by_ref(l) + by_ref(t.p) * 10 + by_ref(t.a[1]) * 100)
	println(by_ref(*r) + by_ref(t.q) * 10 + by_ref(*t.q) * 100)
	println(by_ref(make(8)) + by_ref(t.m['a']) * 10)
	println(by_value(r) + by_value(t.q) * 10)
	println(field(t).x + field(&t).x)
	l.x = 9
	println(int_ref(&l.x) + int_ref(&t.a[0].x))
}

// A reference sees later changes to its variable, field or element.
fn identity() {
	mut t := sample()
	mut l := make(1)
	local := &l
	field := &t.p
	element := unsafe { &t.a[1] }
	number := &l.x
	l.x = 20
	grow(mut t.p)
	grow(mut t.a[1])
	println('${local.x} ${field.x} ${element.x}')
	println(*number)
	l = make(30)
	t.p = make(40)
	println('${local.x} ${field.x}')
	println(*number)
	replace(mut l)
	replace(mut t.p)
	println('${local.x} ${field.x}')
	mut shared_field := &t.p
	grow_ref(mut shared_field)
	println(t.p.x)
	refs := [&l, field]
	l.x++
	println(refs[0].x + refs[1].x)
}

// Values read from storage that has references are still copies.
fn copies() {
	mut t := sample()
	mut l := make(1)
	grow(mut l)
	first := l
	grow(mut l)
	mut items := [l]
	grow(mut l)
	items << l
	grow(mut l)
	println('${first.x} ${items[0].x} ${items[1].x} ${l.x}')
	grow(mut t.a[1])
	whole := t.a.clone()
	mut more := []P{}
	more << t.a
	last := t.a.last()
	kept := t.a.filter(it.x > 3)
	outer := T{
		p: t.a[1]
	}
	for e in t.a {
		grow(mut t.a[1])
		println(e.x)
	}
	println('${whole[1].x} ${more[1].x} ${last.x} ${kept[0].x} ${outer.p.x} ${t.a[1].x}')
	count(mut l.s)
	before := l
	mut after := l
	count(mut l.s)
	count(mut after.s)
	count(mut after.s)
	println('${before.s.n} ${after.s.n} ${l.s.n}')
}

fn mutable_arguments() {
	mut t := sample()
	count(mut t.p.s)
	count(mut t.q.s)
	count(mut t.a[1].s)
	count(mut t.a[1].s)
	push(mut t.a[1].a)
	push(mut t.p.a)
	push(mut t.p.a)
	grow(mut t.q)
	grow_ref(mut t.q)
	println('${t.p.s.n} ${t.q.s.n} ${t.a[1].s.n}')
	println('${t.a[1].a.len} ${t.p.a.len} ${t.q.x}')
	for i in 0 .. 3 {
		mut p := make(i)
		grow(mut p)
		r := &p
		println(r.x)
	}
}

fn main() {
	conversions()
	identity()
	copies()
	mutable_arguments()
}
