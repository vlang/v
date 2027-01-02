struct S {
mut:
	a []int
}

fn full(s &S) bool {
	return s.a.flags.has(.nogrow) && s.a.len == s.a.cap
}

fn main() {
	mut a := []int{cap: 4}
	println(a.flags.has(.nogrow))
	unsafe { a.flags.set(.nogrow) }
	println(a.flags.has(.nogrow))
	a << 1
	a << [2, 3]
	println('${a} ${a.cap} ${a.flags.has(.nogrow)}')
	b := a.clone()
	println(b.flags.has(.nogrow))
	c := a[1..].clone()
	println('${c.flags.has(.nogrow)} ${c.flags.has(.is_slice)} ${c.offset}')
	a = b.clone()
	unsafe { a.flags.set(.nogrow) }
	a.trim(1)
	println('${a} ${a.cap} ${a.flags.has(.nogrow)}')
	a << 9
	println('${a} ${a.cap} ${a.flags.has(.nogrow)}')
	unsafe { a.flags.clear(.nogrow) }
	println(a.flags.has(.nogrow))
	for i in 0 .. 5 {
		a << i
	}
	println('${a} ${a.cap}')
	mut s := S{
		a: []int{cap: 1}
	}
	unsafe { s.a.flags.set(.nogrow | .nofree) }
	println('${s.a.flags.has(.nogrow)} ${s.a.flags.has(.nofree)} ${s.a.flags.has(.noshrink)}')
	println(full(&s))
	s.a << 1
	println(full(&s))
	unsafe {
		s.a.flags = .noshrink
	}
	println('${s.a.flags.has(.nogrow)} ${s.a.flags.has(.nofree)} ${s.a.flags.has(.noshrink)}')
	s.a << 2
	println(s.a)
	d := unsafe { s.a[1..] }
	println('${d.offset} ${s.a[..1].offset}')
	e := unsafe { d[1..] }
	println('${e.len} ${e.offset}')
}
